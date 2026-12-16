(* Code Mode JS executor, aligned with the original semantics:
   - packages/codemode/src/codemode/codemode.ts (compile, execute,
     Result Success/Failure, limits, session eval/suspend/save)
   - packages/codemode/src/codemode/tool-runtime.ts (tools tree,
     search, UnknownTool diagnostics, maxToolCalls)
   - packages/core/src/codemode/tool.ts (execute tool, mode,
     input blocks, result formatting via Codemode.format_result)
   - packages/core/src/codemode/repl.ts (persistent bindings,
     redeclarable top-level declarations)
   - packages/core/src/codemode/job.ts (background jobs, wait,
     backgrounded notice) and snapshots.ts (save/restore state)
   - packages/core/src/codemode/agents.ts (agent/agent.start/llm)
   The original runs programs in the psychoscript confined
   interpreter; here a Bun/Node subprocess host runs them in a vm
   context with only the Code Mode globals, reverse-calling this
   process over NDJSON for tools/search/agent/llm, the same host
   shape as Plugin_js. Observable semantics (globals, diagnostics,
   result shape, search, limits) follow the original; see the
   section report for confinement gaps. *)

(* ---------- diagnostics / result (codemode.ts Result) ---------- *)

type diagnostic = {
  kind : string;
  message : string;
  line : int option;
  column : int option;
  suggestions : string list;
}

let diagnostic ?line ?column ?(suggestions = []) kind message =
  { kind; message; line; column; suggestions }

type tool_call_record = { name : string; status : string; input : Message.json option }

type outcome =
  | Success of {
      value : Message.json;
      warnings : diagnostic list;
      logs : string list;
      truncated : bool;
      tool_calls : tool_call_record list;
    }
  | Failure of {
      error : diagnostic;
      logs : string list;
      truncated : bool;
      tool_calls : tool_call_record list;
    }

type limits = {
  timeout_ms : int option;
  max_tool_calls : int option;
  max_output_bytes : int option;
}

let no_limits = { timeout_ms = None; max_tool_calls = None; max_output_bytes = None }

let validate_limits limits =
  let check name value minimum =
    match value with
    | Some v when v < minimum ->
        invalid_arg
          (Printf.sprintf "%s must be a safe integer greater than or equal to %d."
             name minimum)
    | _ -> ()
  in
  check "timeoutMs" limits.timeout_ms 1;
  check "maxToolCalls" limits.max_tool_calls 0;
  check "maxOutputBytes" limits.max_output_bytes 0

(* ---------- tools / search (tool-runtime.ts) ---------- *)

type tool_entry = {
  path : string; (* dotted canonical path *)
  description : string;
  signature : string;
  freeform : bool;
}

type agents_handler = {
  agent : Message.json list -> (Message.json, string) result;
  llm : Message.json list -> (Message.json, string) result;
  agent_start : Message.json list -> (Message.json, string) result;
  worker : string -> Message.json list -> (Message.json, string) result;
}

type handler = {
  (* path -> input -> output; Error diagnostic is ToolFailure unless
     the handler sets another kind *)
  call_tool : string -> Message.json -> (Message.json, diagnostic) result;
  agents : agents_handler option;
}

let default_search_limit = 10

let words text =
  let buf = Buffer.create 16 in
  let out = ref [] in
  let flush () =
    if Buffer.length buf > 0 then (
      out := Buffer.contents buf :: !out;
      Buffer.clear buf)
  in
  String.iter
    (fun c ->
      let c = Char.lowercase_ascii c in
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then Buffer.add_char buf c
      else flush ())
    text;
  flush ();
  List.rev !out

let rank entries query =
  let terms = words query in
  if terms = [] then entries
  else
    let score entry =
      let path_words = words entry.path in
      let desc_words = words entry.description in
      List.fold_left
        (fun acc term ->
          acc
          + (if List.mem term path_words then 10 else 0)
          + (if
               List.exists
                 (fun w ->
                   String.length w >= String.length term
                   && String.sub w 0 (String.length term) = term)
                 path_words
             then 5
             else 0)
          + if List.mem term desc_words then 2 else 0)
        0 terms
    in
    entries
    |> List.map (fun e -> (score e, e))
    |> List.filter (fun (s, _) -> s > 0)
    |> List.sort (fun (a, _) (b, _) -> compare b a)
    |> List.map snd

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* makeSearchTool: exact path/expression lookup, namespace scope,
   ranked slice with remaining/next *)
let search entries input =
  let field name =
    match input with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  let query, namespace, limit, offset =
    match input with
    | Message.String q -> (q, None, default_search_limit, 0)
    | _ ->
        ( (match field "query" with Some (Message.String q) -> q | _ -> ""),
          (match field "namespace" with Some (Message.String n) -> Some n | _ -> None),
          (match field "limit" with Some (Message.Int n) -> n | _ -> default_search_limit),
          match field "offset" with Some (Message.Int n) -> n | _ -> 0 )
  in
  let namespace =
    match namespace with
    | Some ns
      when not (List.exists (fun e -> starts_with e.path "tools.") entries) ->
        if ns = "tools" then None
        else if starts_with ns "tools." then
          Some (String.sub ns 6 (String.length ns - 6))
        else Some ns
    | other -> other
  in
  let in_scope entry =
    match namespace with
    | None -> true
    | Some ns -> entry.path = ns || starts_with entry.path (ns ^ ".")
  in
  let scoped = List.filter in_scope entries in
  let trimmed = Codemode.trim query in
  let path_query =
    if starts_with trimmed "tools." then
      String.sub trimmed 6 (String.length trimmed - 6)
    else trimmed
  in
  let item entry =
    Message.Object
      [
        ("path", Message.String (Codemode.tool_expression entry.path));
        ("signature", Message.String entry.signature);
        ("description", Message.String entry.description);
      ]
  in
  let exact =
    if path_query = "" then None
    else
      List.find_opt
        (fun e ->
          in_scope e
          && (e.path = path_query
             || Codemode.tool_expression e.path = trimmed))
        entries
  in
  match exact with
  | Some entry ->
      Message.Object
        [
          ("items", Message.Array [ item entry ]);
          ("remaining", Message.Int 0);
          ("next", Message.Null);
        ]
  | None ->
      let ranked = rank scoped path_query in
      let total = List.length ranked in
      let slice =
        ranked
        |> List.filteri (fun i _ -> i >= offset && i < offset + limit)
      in
      let remaining = max 0 (total - offset - List.length slice) in
      Message.Object
        [
          ("items", Message.Array (List.map item slice));
          ("remaining", Message.Int remaining);
          ( "next",
            if remaining > 0 then
              Message.Object [ ("offset", Message.Int (offset + List.length slice)) ]
            else Message.Null );
        ]

(* missError *)
let unknown_tool entries name =
  let segments = String.split_on_char '.' name in
  let is_namespace =
    List.exists (fun e -> starts_with e.path (name ^ ".")) entries
  in
  if is_namespace then
    let under = List.filter (fun e -> starts_with e.path (name ^ ".")) entries in
    let ranked = rank under (match List.rev segments with last :: _ -> last | [] -> "") in
    let shown =
      (ranked @ List.filter (fun e -> not (List.mem e ranked)) under)
      |> List.filteri (fun i _ -> i < 3)
      |> List.map (fun e -> Codemode.tool_expression e.path)
    in
    let more = List.length under - List.length shown in
    diagnostic ~suggestions:
      [
        (if more > 0 then
           Printf.sprintf
             "%d more under '%s'. Use search({ namespace: \"%s\" }) to list them."
             more name name
         else "Use search to find available tools.");
      ]
      "UnknownTool"
      (Printf.sprintf
         "Tool '%s' is not callable, it is a namespace. Did you mean %s?" name
         (String.concat ", " shown))
  else
    let ns =
      match segments with
      | first :: _ :: _
        when List.exists (fun e -> starts_with e.path (first ^ ".")) entries ->
          Some first
      | _ -> None
    in
    let pool =
      match ns with
      | Some ns -> List.filter (fun e -> starts_with e.path (ns ^ ".")) entries
      | None -> entries
    in
    let query =
      match (ns, segments) with
      | Some _, _ :: rest -> String.concat " " rest
      | _ -> name
    in
    match rank pool query with
    | closest :: _ ->
        diagnostic ~suggestions:[ "Use search to find available tools." ]
          "UnknownTool"
          (Printf.sprintf "Unknown tool '%s'. Did you mean %s?" name
             (Codemode.tool_expression closest.path))
    | [] ->
        diagnostic ~suggestions:[ "Use search to find available tools." ]
          "UnknownTool"
          (Printf.sprintf "Unknown tool '%s'." name)

(* ---------- JSON conversion ---------- *)

let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number raw -> (
      match int_of_string_opt raw with
      | Some i -> Message.Int i
      | None -> Message.Float (float_of_string raw))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

(* ---------- JS host script ---------- *)

let host_script =
  {host|const vm = require("node:vm");
const fs = require("node:fs");
const pathMod = require("node:path");
let nextReverse = 1;
const pending = new Map();
let buffer = "";
function send(obj) { process.stdout.write(JSON.stringify(obj) + "\n"); }
function reverse(method, params) {
  return new Promise((resolve, reject) => {
    const id = nextReverse++;
    pending.set(id, { resolve, reject });
    send({ reverseId: id, method, params });
  });
}
const sessions = new Map();
function toolProxy(path) {
  const fn = function (input) { return reverse("tool", { path: path.join("."), input: input === undefined ? {} : input }); };
  return new Proxy(fn, {
    get(_t, prop) {
      if (typeof prop !== "string") return undefined;
      if (prop === "then") return undefined;
      return toolProxy([...path, prop]);
    },
    apply(_t, _this, args) { return fn(args[0]); },
  });
}
function makeContext(opts) {
  const logs = opts.logs;
  const ctx = {
    console: {
      log: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      info: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      warn: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
      error: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
    },
    tools: toolProxy([]),
    search: (q) => reverse("search", { input: q === undefined ? {} : q }),
    sessionID: opts.sessionID,
    inputs: opts.inputs || {},
    fetch: async (url, init) => {
      const u = String(url);
      if (u.startsWith("opencode://")) {
        const r = await reverse("api", { url: u, init: init ? { method: init.method, body: typeof init.body === "string" ? init.body : undefined } : {} });
        return new Response(typeof r === "string" ? r : JSON.stringify(r), { status: 200, headers: { "content-type": "application/json" } });
      }
      return fetch(url, init);
    },
    setTimeout: undefined, setInterval: undefined, setImmediate: undefined,
    queueMicrotask: undefined, process: undefined, require: undefined,
    module: undefined, exports: undefined, Buffer: undefined,
  };
  if (opts.agents) {
    ctx.agent = Object.assign(
      (prompt, options) => reverse("agent", { args: [prompt, options || {}] }),
      { start: (options) => reverse("agent_start", { args: [options || {}] }).then(h => ({
          id: h && h.id,
          ask: (message, options) => reverse("worker", { op: "ask", id: h && h.id, args: [message, options || {}] }),
          jobs: () => reverse("worker", { op: "jobs", id: h && h.id, args: [] }),
          stop: () => reverse("worker", { op: "stop", id: h && h.id, args: [] }),
          close: () => reverse("worker", { op: "close", id: h && h.id, args: [] }),
        })) });
    ctx.llm = (prompt, options) => reverse("llm", { args: [prompt, options || {}] });
  }
  if (opts.full) {
    ctx.path = pathMod;
    ctx.Bun = {
      file: (p) => ({ text: async () => fs.readFileSync(p, "utf8"),
                      json: async () => JSON.parse(fs.readFileSync(p, "utf8")),
                      exists: async () => fs.existsSync(p) }),
      write: async (p, data) => { fs.mkdirSync(pathMod.dirname(p), { recursive: true }); fs.writeFileSync(p, String(data)); return String(data).length; },
      Glob: class { constructor(pattern) { this.pattern = pattern; }
        async *scan(dir) { const root = (dir && dir.cwd) || "."; for (const e of fs.readdirSync(root, { recursive: true })) yield String(e); } },
    };
  }
  ctx.globalThis = ctx;
  return vm.createContext(ctx);
}
function transform(code) {
  let src = code;
  if (typeof Bun !== "undefined" && Bun.Transpiler) {
    try { const out = new Bun.Transpiler({ loader: "ts" }).transformSync(src); const text = typeof out === "string" ? out : out && out.code; if (typeof text === "string") src = text; } catch (e) { /* compile reports */ }
  }
  // redeclarable top-level declarations persist on the context
  src = src.replace(/^([ \t]*)(?:let|const|var)\s+([A-Za-z_$][\w$]*)\s*=/gm, "$1globalThis.$2 =");
  src = src.replace(/^([ \t]*)(?:let|const|var)\s+([A-Za-z_$][\w$]*)\s*;/gm, "$1globalThis.$2 = globalThis.$2;");
  src = src.replace(/^([ \t]*)function\s+([A-Za-z_$][\w$]*)\s*\(/gm, "$1globalThis.$2 = function $2(");
  src = src.replace(/^([ \t]*)class\s+([A-Za-z_$][\w$]*)/gm, "$1globalThis.$2 = class $2");
  return src;
}
function wrap(code) {
  const src = transform(code);
  const AsyncFunction = Object.getPrototypeOf(async function () {}).constructor;
  try { new AsyncFunction(src); } catch (e) { return { error: e }; }
  if (/\breturn\b/.test(src)) return { src };
  try { new AsyncFunction("return (" + src + "\n)"); return { src: "return (" + src + "\n)" }; } catch (e) {}
  const lines = src.split("\n");
  for (let i = lines.length - 1; i >= 0; i--) {
    const line = lines[i].trim();
    if (!line || line.startsWith("//")) continue;
    if (/^(if|for|while|switch|try|catch|finally|else|do|throw|var|function|class|}|;)/.test(line)) break;
    const candidate = [...lines.slice(0, i), "return (" + lines[i].replace(/;\s*$/, "") + ")", ...lines.slice(i + 1)].join("\n");
    try { new AsyncFunction(candidate); return { src: candidate }; } catch (e) { break; }
  }
  return { src };
}
function diagOf(e) {
  const message = e && e.message ? String(e.message) : String(e);
  let kind = "ExecutionFailure";
  if (e && e.__kind) kind = e.__kind;
  else if (e instanceof SyntaxError) kind = "ParseError";
  const m = /<program>:(\d+):(\d+)/.exec(e && e.stack ? e.stack : "");
  return { kind, message, line: m ? Number(m[1]) : undefined, column: m ? Number(m[2]) : undefined,
           suggestions: e && e.__suggestions ? e.__suggestions : [] };
}
async function runEval(params) {
  const logs = [];
  let ctx;
  if (params.repl && sessions.has(params.sessionID)) ctx = sessions.get(params.sessionID);
  else { ctx = makeContext({ sessionID: params.sessionID, inputs: params.inputs, agents: params.agents, full: params.full, logs }); if (params.repl) sessions.set(params.sessionID, ctx); }
  ctx.inputs = params.inputs || {};
  ctx.__logs = logs;
  ctx.console = { log: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  info: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  warn: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")),
                  error: (...a) => logs.push(a.map(x => typeof x === "string" ? x : JSON.stringify(x)).join(" ")) };
  const wrapped = wrap(params.code);
  if (wrapped.error) return { ok: false, error: diagOf(wrapped.error), logs };
  try {
    const script = new vm.Script("(async () => {\n" + wrapped.src + "\n})()", { filename: "<program>" });
    let value = await script.runInContext(ctx);
    if (value === undefined) value = null;
    JSON.stringify(value);
    return { ok: true, value, logs };
  } catch (e) {
    if (e instanceof TypeError && /circular|BigInt/.test(e.message)) return { ok: false, error: { kind: "InvalidDataValue", message: e.message, suggestions: [] }, logs };
    return { ok: false, error: diagOf(e), logs };
  }
}
function snapshotOf(sessionID) {
  const ctx = sessions.get(sessionID);
  if (!ctx) return { bindings: {} };
  const skip = new Set(["console","tools","search","sessionID","inputs","fetch","agent","llm","path","Bun","globalThis","__logs"]);
  const bindings = {};
  for (const key of Object.keys(ctx)) {
    if (skip.has(key)) continue;
    try { const v = ctx[key]; if (typeof v === "function") continue; JSON.stringify(v); bindings[key] = v; } catch (e) {}
  }
  return { bindings };
}
async function handle(msg) {
  try {
    let result;
    if (msg.method === "eval") result = await runEval(msg.params);
    else if (msg.method === "compile") {
      const wrapped = wrap(msg.params.code);
      result = wrapped.error ? { ok: false, error: diagOf(wrapped.error) } : { ok: true };
    } else if (msg.method === "snapshot") result = snapshotOf(msg.params.sessionID);
    else if (msg.method === "restore") {
      const logs = [];
      const ctx = makeContext({ sessionID: msg.params.sessionID, inputs: {}, agents: msg.params.agents, full: msg.params.full, logs });
      Object.assign(ctx, msg.params.bindings || {});
      sessions.set(msg.params.sessionID, ctx);
      result = { ok: true };
    } else if (msg.method === "bindings") result = { names: Object.keys(snapshotOf(msg.params.sessionID).bindings) };
    else if (msg.method === "drop") { sessions.delete(msg.params.sessionID); result = { ok: true }; }
    else result = { ok: false, error: { kind: "ExecutionFailure", message: "unknown method " + msg.method, suggestions: [] } };
    send({ id: msg.id, result });
  } catch (e) { send({ id: msg.id, result: { ok: false, error: diagOf(e), logs: [] } }); }
}
process.stdin.setEncoding("utf8");
process.stdin.on("data", (chunk) => {
  buffer += chunk;
  let idx;
  while ((idx = buffer.indexOf("\n")) >= 0) {
    const line = buffer.slice(0, idx); buffer = buffer.slice(idx + 1);
    if (!line.trim()) continue;
    const msg = JSON.parse(line);
    if (msg.reverseId !== undefined && pending.has(msg.reverseId)) {
      const p = pending.get(msg.reverseId); pending.delete(msg.reverseId);
      if (msg.error) { const e = new Error(msg.error.message); e.__kind = msg.error.kind; e.__suggestions = msg.error.suggestions || []; p.reject(e); }
      else p.resolve(msg.result);
    } else if (msg.id !== undefined) handle(msg);
  }
});
process.stdin.on("end", () => process.exit(0));
send({ ready: true });
|host}

(* ---------- subprocess host ---------- *)

type host = {
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  mutable next_id : int;
  mutable buffer : string;
  entries : tool_entry list;
  handler : handler;
  limits : limits;
  mutable calls : tool_call_record list;
  mutable call_count : int;
  api : (string -> (Message.json, diagnostic) result) option;
}

let find_in_path name =
  match Sys.getenv_opt "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let candidate = Filename.concat dir name in
             if Sys.file_exists candidate then Some candidate else None)

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      go (offset + written)
  in
  go 0

let send_json host json = write_all host.stdin (Json.to_string json ^ "\n")

let read_line host ~deadline =
  let rec find_newline () =
    match String.index_opt host.buffer '\n' with
    | Some i ->
        let line = String.sub host.buffer 0 i in
        host.buffer <-
          String.sub host.buffer (i + 1) (String.length host.buffer - i - 1);
        Some line
    | None ->
        let timeout = deadline -. Unix.gettimeofday () in
        if timeout <= 0. then None
        else
          let ready, _, _ = Unix.select [ host.stdout ] [] [] timeout in
          if ready = [] then None
          else
            let chunk = Bytes.create 65536 in
            let n = Unix.read host.stdout chunk 0 (Bytes.length chunk) in
            if n = 0 then None
            else (
              host.buffer <- host.buffer ^ Bytes.sub_string chunk 0 n;
              find_newline ())
  in
  find_newline ()

let spawn ?runtime ~entries ~handler ?(limits = no_limits) ?api () =
  validate_limits limits;
  let runtime =
    match runtime with
    | Some r -> r
    | None -> (
        match find_in_path "bun" with
        | Some _ -> "bun"
        | None -> "node")
  in
  let program =
    match find_in_path runtime with Some p -> p | None -> runtime
  in
  let stdin_read, stdin_write = Unix.pipe () in
  let stdout_read, stdout_write = Unix.pipe () in
  let pid =
    Unix.create_process program [| program; "-e"; host_script |] stdin_read
      stdout_write Unix.stderr
  in
  Unix.close stdin_read;
  Unix.close stdout_write;
  let host =
    {
      pid;
      stdin = stdin_write;
      stdout = stdout_read;
      next_id = 1;
      buffer = "";
      entries;
      handler;
      limits;
      calls = [];
      call_count = 0;
      api;
    }
  in
  (* ready frame *)
  ignore (read_line host ~deadline:(Unix.gettimeofday () +. 10.));
  host

let shutdown host =
  (try Unix.close host.stdin with _ -> ());
  (try Unix.kill host.pid Sys.sigterm with _ -> ());
  (try Unix.close host.stdout with _ -> ());
  try ignore (Unix.waitpid [] host.pid) with _ -> ()

let diagnostic_json d =
  Json.Object
    [
      ("kind", Json.String d.kind);
      ("message", Json.String d.message);
      ( "suggestions",
        Json.Array (List.map (fun s -> Json.String s) d.suggestions) );
    ]

let reverse_result host reverse_id outcome =
  match outcome with
  | Ok value ->
      send_json host
        (Json.Object
           [
             ("reverseId", Json.Number (string_of_int reverse_id));
             ("result", json_of_message value);
           ])
  | Error d ->
      send_json host
        (Json.Object
           [
             ("reverseId", Json.Number (string_of_int reverse_id));
             ("error", diagnostic_json d);
           ])

let handle_reverse host msg =
  let reverse_id =
    match Json.find "reverseId" msg with
    | Some (Json.Number raw) -> int_of_string raw
    | _ -> 0
  in
  let method_name =
    match Json.find "method" msg with Some (Json.String m) -> m | _ -> ""
  in
  let params =
    match Json.find "params" msg with Some p -> message_of_json p | None -> Message.Null
  in
  let field name =
    match params with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  let outcome =
    match method_name with
    | "tool" ->
        let path =
          match field "path" with Some (Message.String p) -> p | _ -> ""
        in
        let input = Option.value (field "input") ~default:(Message.Object []) in
        host.call_count <- host.call_count + 1;
        (match host.limits.max_tool_calls with
        | Some max when host.call_count > max ->
            host.calls <-
              host.calls @ [ { name = path; status = "error"; input = Some input } ];
            Error
              (diagnostic "ToolCallLimitExceeded"
                 (Printf.sprintf "Tool call limit of %d exceeded." max))
        | _ ->
            if not (List.exists (fun e -> e.path = path) host.entries) then (
              host.calls <-
                host.calls
                @ [ { name = path; status = "error"; input = Some input } ];
              Error (unknown_tool host.entries path))
            else
              let entry = List.find (fun e -> e.path = path) host.entries in
              let input =
                if entry.freeform then
                  match input with
                  | Message.String s -> Message.Object [ ("input", Message.String s) ]
                  | other -> other
                else input
              in
              (match host.handler.call_tool path input with
              | Ok value ->
                  host.calls <-
                    host.calls
                    @ [ { name = path; status = "completed"; input = Some input } ];
                  Ok value
              | Error d ->
                  host.calls <-
                    host.calls
                    @ [ { name = path; status = "error"; input = Some input } ];
                  Error d))
    | "search" ->
        Ok (search host.entries (Option.value (field "input") ~default:Message.Null))
    | "api" -> (
        let url = match field "url" with Some (Message.String u) -> u | _ -> "" in
        match Codemode.api_path url with
        | Error message -> Error (diagnostic "ExecutionFailure" message)
        | Ok _ -> (
            match host.api with
            | Some api -> api url
            | None ->
                Error (diagnostic "ExecutionFailure" Codemode.api_unavailable_message)))
    | ("agent" | "llm" | "agent_start" | "worker") as kind -> (
        match host.handler.agents with
        | None ->
            Error
              (diagnostic "ExecutionFailure"
                 "agent() and llm() are not available in this session.")
        | Some agents ->
            let args =
              match field "args" with Some (Message.Array items) -> items | _ -> []
            in
            let wrap = function
              | Ok v -> Ok v
              | Error message -> Error (diagnostic "ToolFailure" message)
            in
            wrap
              (match kind with
              | "agent" -> agents.agent args
              | "llm" -> agents.llm args
              | "agent_start" -> agents.agent_start args
              | _ ->
                  let op =
                    match field "op" with Some (Message.String o) -> o | _ -> ""
                  in
                  agents.worker op args))
    | other ->
        Error (diagnostic "ExecutionFailure" ("unknown reverse method " ^ other))
  in
  reverse_result host reverse_id outcome

let request host ~timeout_ms method_name params =
  let id = host.next_id in
  host.next_id <- id + 1;
  send_json host
    (Json.Object
       [
         ("id", Json.Number (string_of_int id));
         ("method", Json.String method_name);
         ("params", json_of_message params);
       ]);
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let rec loop () =
    match read_line host ~deadline with
    | None -> None
    | Some line -> (
        match Json.parse line with
        | Error _ -> loop ()
        | Ok msg -> (
            match Json.find "reverseId" msg with
            | Some _ ->
                handle_reverse host msg;
                loop ()
            | None -> (
                match Json.find "id" msg with
                | Some (Json.Number raw) when int_of_string raw = id ->
                    Some
                      (match Json.find "result" msg with
                      | Some r -> message_of_json r
                      | None -> Message.Null)
                | _ -> loop ())))
  in
  loop ()

(* ---------- compile / execute ---------- *)

let diagnostic_of_json value =
  let field name =
    match value with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  {
    kind =
      (match field "kind" with Some (Message.String k) -> k | _ -> "ExecutionFailure");
    message =
      (match field "message" with Some (Message.String m) -> m | _ -> "");
    line = (match field "line" with Some (Message.Int n) -> Some n | _ -> None);
    column =
      (match field "column" with Some (Message.Int n) -> Some n | _ -> None);
    suggestions =
      (match field "suggestions" with
      | Some (Message.Array items) ->
          List.filter_map (function Message.String s -> Some s | _ -> None) items
      | _ -> []);
  }

let compile host code =
  match
    request host ~timeout_ms:30_000 "compile"
      (Message.Object [ ("code", Message.String code) ])
  with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "ok" fields with
      | Some (Message.Bool true) -> Ok ()
      | _ ->
          Error
            (diagnostic_of_json
               (Option.value (List.assoc_opt "error" fields) ~default:Message.Null)))
  | _ -> Error (diagnostic "ExecutionFailure" "Code Mode host did not respond.")

let truncate_output limits value logs =
  match limits.max_output_bytes with
  | None -> (value, logs, false)
  | Some max ->
      let text = Codemode.json_compact value in
      if String.length text <= max then (value, logs, false)
      else
        ( Message.String (String.sub text 0 max),
          logs,
          true )

let execute host ~session_id ?(mode = Codemode.plain_mode) ?bindings:_ code =
  host.calls <- [];
  host.call_count <- 0;
  match Codemode.parse_input_blocks code with
  | Error e ->
      Failure
        {
          error =
            diagnostic ~line:e.line ~column:e.column e.kind e.message;
          logs = [];
          truncated = false;
          tool_calls = [];
        }
  | Ok parsed ->
      let inputs =
        match parsed.inputs with
        | None -> Message.Object []
        | Some pairs ->
            Message.Object
              (List.map (fun (k, v) -> (k, Message.String v)) pairs)
      in
      let timeout_ms =
        match host.limits.timeout_ms with Some t -> t + 5_000 | None -> 600_000
      in
      let response =
        request host ~timeout_ms "eval"
          (Message.Object
             [
               ("code", Message.String parsed.code);
               ("sessionID", Message.String session_id);
               ("inputs", inputs);
               ("repl", Message.Bool mode.repl);
               ("agents", Message.Bool mode.agents);
               ("full", Message.Bool mode.full);
             ])
      in
      (match response with
      | None ->
          Failure
            {
              error =
                diagnostic "TimeoutExceeded"
                  "Code Mode execution timed out.";
              logs = [];
              truncated = false;
              tool_calls = host.calls;
            }
      | Some (Message.Object fields) -> (
          let logs =
            match List.assoc_opt "logs" fields with
            | Some (Message.Array items) ->
                List.filter_map
                  (function Message.String s -> Some s | _ -> None)
                  items
            | _ -> []
          in
          match List.assoc_opt "ok" fields with
          | Some (Message.Bool true) ->
              let value =
                Option.value (List.assoc_opt "value" fields) ~default:Message.Null
              in
              let value, logs, truncated =
                truncate_output host.limits value logs
              in
              Success
                {
                  value;
                  warnings = [];
                  logs;
                  truncated;
                  tool_calls = host.calls;
                }
          | _ ->
              let error =
                diagnostic_of_json
                  (Option.value (List.assoc_opt "error" fields)
                     ~default:Message.Null)
              in
              let error =
                let explained =
                  Codemode.explain_input_error parsed
                    {
                      Codemode.kind = error.kind;
                      message = error.message;
                      line = Option.value error.line ~default:0;
                      column = Option.value error.column ~default:0;
                    }
                in
                { error with message = explained.message }
              in
              Failure
                { error; logs; truncated = false; tool_calls = host.calls })
      | Some _ ->
          Failure
            {
              error = diagnostic "ExecutionFailure" "Code Mode host error.";
              logs = [];
              truncated = false;
              tool_calls = host.calls;
            })

(* ---------- repl snapshot / restore ---------- *)

type snapshot = { session_id : string; bindings : Message.json }

let snapshot host ~session_id =
  match
    request host ~timeout_ms:30_000 "snapshot"
      (Message.Object [ ("sessionID", Message.String session_id) ])
  with
  | Some (Message.Object fields) ->
      {
        session_id;
        bindings =
          Option.value (List.assoc_opt "bindings" fields)
            ~default:(Message.Object []);
      }
  | _ -> { session_id; bindings = Message.Object [] }

let snapshot_to_json snap =
  Message.Object
    [ ("sessionID", Message.String snap.session_id); ("bindings", snap.bindings) ]

let snapshot_of_json = function
  | Message.Object fields ->
      {
        session_id =
          (match List.assoc_opt "sessionID" fields with
          | Some (Message.String s) -> s
          | _ -> "");
        bindings =
          Option.value (List.assoc_opt "bindings" fields)
            ~default:(Message.Object []);
      }
  | _ -> { session_id = ""; bindings = Message.Object [] }

let restore host ?(mode = Codemode.plain_mode) snap =
  ignore
    (request host ~timeout_ms:30_000 "restore"
       (Message.Object
          [
            ("sessionID", Message.String snap.session_id);
            ("bindings", snap.bindings);
            ("agents", Message.Bool mode.agents);
            ("full", Message.Bool mode.full);
          ]))

let bindings host ~session_id =
  match
    request host ~timeout_ms:30_000 "bindings"
      (Message.Object [ ("sessionID", Message.String session_id) ])
  with
  | Some (Message.Object fields) -> (
      match List.assoc_opt "names" fields with
      | Some (Message.Array items) ->
          List.filter_map (function Message.String s -> Some s | _ -> None) items
      | _ -> [])
  | _ -> []

let drop_session host ~session_id =
  ignore
    (request host ~timeout_ms:30_000 "drop"
       (Message.Object [ ("sessionID", Message.String session_id) ]))

(* ---------- jobs (job.ts) ---------- *)

type job = {
  id : string;
  mutable status : string; (* running | completed | error *)
  mutable outcome : outcome option;
}

let jobs : (string, job) Hashtbl.t = Hashtbl.create 16
let job_counter = ref 0

let backgrounded id =
  Printf.sprintf "Script %s is still running; its result will arrive in this session." id

let start_job host ~session_id ?mode code =
  incr job_counter;
  let id = Printf.sprintf "cmr_%d" !job_counter in
  let job = { id; status = "running"; outcome = None } in
  Hashtbl.replace jobs id job;
  (* Synchronous host: the job runs now, wait returns its outcome;
     background:true callers get the id first via execute_tool. *)
  let outcome = execute host ~session_id ?mode code in
  job.outcome <- Some outcome;
  job.status <-
    (match outcome with Success _ -> "completed" | Failure _ -> "error");
  job

let wait_job id =
  match Hashtbl.find_opt jobs id with
  | Some job -> job.outcome
  | None -> None

let job_status id =
  match Hashtbl.find_opt jobs id with Some job -> Some job.status | None -> None

(* ---------- execute tool registration (tool.ts) ---------- *)

let tool_name = "execute"
let tool_id = "opencode.tool.execute"

let definition ?(mode = Codemode.plain_mode) ?(wait = false) () : Tool_loop.definition =
  {
    name = tool_name;
    id = tool_id;
    description =
      Codemode.execute_description ~full:mode.full ~repl:mode.repl ~wait;
    permission_action = "execute";
  }

let input_schema ?(mode = Codemode.plain_mode) () =
  Message.Object
    [
      ("type", Message.String "object");
      ( "properties",
        Message.Object
          ([
             ( "code",
               Message.Object
                 [
                   ("type", Message.String "string");
                   ( "description",
                     Message.String
                       "JavaScript to run in the Code Mode runtime." );
                 ] );
           ]
          @
          if mode.full then
            [
              ( "timeout",
                Message.Object
                  [
                    ("type", Message.String "number");
                    ( "description",
                      Message.String Codemode.full_input_timeout_description );
                  ] );
              ( "background",
                Message.Object
                  [
                    ("type", Message.String "boolean");
                    ( "description",
                      Message.String
                        Codemode.full_input_background_description );
                  ] );
            ]
          else []) );
      ("required", Message.Array [ Message.String "code" ]);
    ]

(* Default tool handler over Tool_loop's registry: inner calls run
   through execute_call so permissions/settlement match direct
   calls. *)
let registry_entries () =
  List.map
    (fun (d : Tool_loop.definition) ->
      {
        path = d.name;
        description = d.description;
        signature =
          Printf.sprintf "%s(input: object): Promise<unknown>"
            (Codemode.tool_expression d.name);
        freeform = false;
      })
    Tool_loop.registry

let registry_handler context =
  {
    call_tool =
      (fun path input ->
        let call =
          Tool_loop.call ~id:("codemode:" ^ path) ~name:path input
        in
        let settled = Tool_loop.execute_call context call in
        match settled.outcome with
        | Tool_loop.Completed { content; output; _ } -> (
            match output with
            | Some value -> Ok value
            | None ->
                let text =
                  String.concat "\n"
                    (List.filter_map
                       (function
                         | Message.ToolText { text } -> Some text | _ -> None)
                       content)
                in
                Ok (Message.String text))
        | Tool_loop.Failed error ->
            Error (diagnostic "ToolFailure" error.message)
        | Tool_loop.Declined ->
            Error (diagnostic "ToolFailure" Tool_loop.declined_error.message));
    agents = None;
  }

let format_outcome outcome =
  match outcome with
  | Success { value; warnings; logs; tool_calls; _ } ->
      Codemode.format_result ~ok:true ~value:(Some value) ~error_message:""
        ~error_kind:"" ~suggestions:[] ~warnings:
          (List.map (fun w -> (w.kind, w.message)) warnings)
        ~logs
        (List.map
           (fun c ->
             {
               Codemode.tool = c.name;
               status = c.status;
               input = c.input;
             })
           tool_calls)
  | Failure { error; logs; tool_calls; _ } ->
      Codemode.format_result ~ok:false ~value:None
        ~error_message:error.message ~error_kind:error.kind
        ~suggestions:error.suggestions ~warnings:[] ~logs
        (List.map
           (fun c ->
             {
               Codemode.tool = c.name;
               status = c.status;
               input = c.input;
             })
           tool_calls)

(* Execute one execute-tool call; background/timeout inputs only in
   full mode, mirroring FullInput. *)
let execute_tool host ~session_id ?(mode = Codemode.plain_mode) input =
  let field name =
    match input with Message.Object fields -> List.assoc_opt name fields | _ -> None
  in
  match field "code" with
  | Some (Message.String code) ->
      let background =
        mode.full && field "background" = Some (Message.Bool true)
      in
      if background then
        let job = start_job host ~session_id ~mode code in
        Ok (backgrounded job.id, Some job.id)
      else
        let outcome = execute host ~session_id ~mode code in
        Ok (format_outcome outcome, None)
  | _ -> Error "execute requires a string code input."

(* Hook so Tool_loop.execute_call dispatches "execute" when a host
   is registered for the session; runner wiring registers once. *)
let registered : (string, host * Codemode.mode) Hashtbl.t = Hashtbl.create 8

let register ~session_id ~mode host =
  Hashtbl.replace registered session_id (host, mode)

let unregister ~session_id = Hashtbl.remove registered session_id

let dispatch context (call : Tool_loop.call) =
  match Hashtbl.find_opt registered context.Tool_loop.session_id with
  | None ->
      Tool_loop.failed call "tool.execution"
        "No tool named \"execute\" is currently available. Please use a tool from the available tool list."
  | Some (host, mode) -> (
      match execute_tool host ~session_id:context.session_id ~mode call.input with
      | Ok (text, job_id) ->
          Tool_loop.settle call
            (Tool_loop.Completed
               {
                 content = [ Message.ToolText { text } ];
                 metadata =
                   Option.map
                     (fun id -> [ ("jobID", Message.String id) ])
                     job_id;
                 output = Some (Message.String text);
               })
      | Error message -> Tool_loop.failed call "tool.execution" message)

let () = Tool_loop.execute_hook := Some dispatch
