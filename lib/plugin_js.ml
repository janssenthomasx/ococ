(* JS plugin host: a Bun/Node subprocess imports the same JS/TS
   plugin modules the original loads in-process
   (core/src/plugin/module.ts, host.ts; plugin/src/effect/plugin.ts).
   The plugin definition is { id, effect } or { id, setup }; setup
   receives a context whose domains register hooks and tools. Only
   tool execute.before may fail (plugin/src/effect/tool.ts); every
   other hook failure is swallowed so one plugin cannot break the
   others (core/test/plugin-failure.test.ts).

   IPC is newline-delimited JSON on the child's stdin/stdout:
   requests {id, method, params}, replies {id, result|error}.
   Methods: load, hook, tool, dispose, ping. The child's stderr is
   drained to a tail buffer for diagnostics and never mixed into
   the protocol stream. *)

type runtime = Bun | Node

let runtime_name = function Bun -> "bun" | Node -> "node"

let find_in_path name =
  match Sys.getenv_opt "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let candidate = Filename.concat dir name in
             if Sys.file_exists candidate then Some candidate else None)

(* The original ships on Bun and also builds a Node runtime
   (cli/src/node/plugin-runtime.*.ts); prefer Bun when present. *)
let find_runtime () =
  match find_in_path "bun" with
  | Some path -> Some (Bun, path)
  | None -> (
      match find_in_path "node" with
      | Some path -> Some (Node, path)
      | None -> None)

let host_script =
  {|const readline = require("node:readline");
const { pathToFileURL } = require("node:url");
const plugins = new Map();
const send = (msg) => process.stdout.write(JSON.stringify(msg) + "\n");
const errText = (e) => (e && e.message ? String(e.message) : String(e));

function makeContext(record, options, location) {
  const hookDomain = (domain) => ({
    hook: (name, callback, opts) => {
      record.hooks.push({ domain, name, providerID: opts && opts.providerID, callback });
      return () => {
        const i = record.hooks.findIndex((h) => h.callback === callback);
        if (i >= 0) record.hooks.splice(i, 1);
      };
    },
  });
  const editor = {
    list: () => [...record.tools.values()].map((t) => ({ id: t.name, name: t.name, description: t.description })),
    get: (id) => { const t = record.tools.get(id); return t && { id: t.name, name: t.name, description: t.description }; },
    namespace: () => {},
    add: (tool) => { record.tools.set(tool.name, tool); },
    update: (id, update) => { const t = record.tools.get(id); if (t) update(t); },
    remove: (id) => { record.tools.delete(id); },
  };
  return {
    app: {},
    location: location || {},
    options: options || {},
    aisdk: hookDomain("aisdk"),
    session: hookDomain("session"),
    permission: hookDomain("permission"),
    shell: hookDomain("shell"),
    experimental: { push: hookDomain("push") },
    push: hookDomain("push"),
    tool: Object.assign(hookDomain("tool"), {
      transform: (callback) => { callback(editor); },
      reload: async () => {},
      list: async () => editor.list(),
    }),
    agent: { transform: () => {}, reload: async () => {}, list: async () => ({ data: [] }) },
    command: { transform: () => {}, reload: async () => {}, list: async () => ({ data: [] }) },
    provider: { transform: () => {}, reload: async () => {}, list: async () => ({ data: [] }) },
    model: { transform: () => {}, reload: async () => {}, list: async () => ({ data: [] }) },
    event: { subscribe: () => () => {} },
    storage: { get: async () => undefined, set: async () => {}, remove: async () => {} },
    rpc: { register: () => {}, call: async () => { throw new Error("rpc is not available in this host"); } },
  };
}

async function load(params) {
  const mod = await import(pathToFileURL(params.path).href);
  const def = mod && mod.default;
  if (!def || typeof def.id !== "string" ||
      (typeof def.setup !== "function" && typeof def.effect !== "function")) {
    throw new Error("Plugin must export a default definition with an id and an effect or setup function.");
  }
  const record = { id: def.id, hooks: [], tools: new Map() };
  const context = makeContext(record, params.options, params.location);
  if (typeof def.setup === "function") {
    await def.setup(context);
  } else {
    const out = def.effect(context);
    if (out && typeof out.then === "function") await out;
    else throw new Error("Plugin effect form requires the Effect runtime, which this host does not provide yet.");
  }
  plugins.set(def.id, record);
  return {
    id: def.id,
    hooks: record.hooks.map((h) => ({ domain: h.domain, name: h.name, providerID: h.providerID ?? null })),
    tools: [...record.tools.values()].map((t) => ({
      name: t.name,
      description: t.description || "",
      input: t.input && typeof t.input === "object" ? t.input : null,
    })),
  };
}

async function hook(params) {
  const record = plugins.get(params.pluginID);
  if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
  const event = params.event;
  for (const h of [...record.hooks]) {
    if (h.domain !== params.domain || h.name !== params.name) continue;
    if (h.providerID !== undefined && h.providerID !== null &&
        h.providerID !== params.providerID) continue;
    try {
      await h.callback(event);
    } catch (e) {
      if (params.domain === "tool" && params.name === "execute.before") throw e;
      process.stderr.write("plugin hook failed (" + record.id + " " +
        params.domain + " " + params.name + "): " + errText(e) + "\n");
    }
  }
  return event;
}

async function tool(params) {
  const record = plugins.get(params.pluginID);
  if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
  const t = record.tools.get(params.name);
  if (!t) throw new Error("Tool not found: " + params.name);
  const result = await t.execute(params.input, params.context || {});
  if (typeof result === "string") return { content: result };
  return result ?? {};
}

const methods = {
  ping: async () => ({ ok: true }),
  load,
  hook,
  tool,
  dispose: async (params) => { plugins.delete(params.pluginID); return { ok: true }; },
};

const rl = readline.createInterface({ input: process.stdin });
rl.on("line", async (line) => {
  if (!line.trim()) return;
  let msg;
  try { msg = JSON.parse(line); } catch { return; }
  try {
    const fn = methods[msg.method];
    if (!fn) throw new Error("Unknown method: " + msg.method);
    const result = await fn(msg.params || {});
    send({ id: msg.id, result: result ?? null });
  } catch (e) {
    send({ id: msg.id, error: errText(e) });
  }
});
|}

type host = {
  runtime : runtime;
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  stderr : Unix.file_descr;
  mutable buffer : string;
  mutable stderr_tail : string;
  mutable next_id : int;
  mutable closed : bool;
}

let max_frame = 16 * 1024 * 1024
let stderr_tail_limit = 1000

let spawn ?runtime ?(timeout_ms = 30_000) () =
  ignore timeout_ms;
  let chosen =
    match runtime with
    | Some (kind, path) -> Some (kind, path)
    | None -> find_runtime ()
  in
  match chosen with
  | None -> Error "No Bun or Node runtime found for JS plugins"
  | Some (kind, program) -> (
      let stdin_read, stdin_write = Unix.pipe () in
      let stdout_read, stdout_write = Unix.pipe () in
      let stderr_read, stderr_write = Unix.pipe () in
      match Unix.fork () with
      | 0 ->
          (try
             Unix.dup2 stdin_read Unix.stdin;
             Unix.dup2 stdout_write Unix.stdout;
             Unix.dup2 stderr_write Unix.stderr;
             List.iter Unix.close
               [
                 stdin_read;
                 stdin_write;
                 stdout_read;
                 stdout_write;
                 stderr_read;
                 stderr_write;
               ];
             Unix.execv program [| program; "-e"; host_script |]
           with _ -> ());
          Unix._exit 127
      | pid ->
          Unix.close stdin_read;
          Unix.close stdout_write;
          Unix.close stderr_write;
          Unix.set_nonblock stderr_read;
          Ok
            {
              runtime = kind;
              pid;
              stdin = stdin_write;
              stdout = stdout_read;
              stderr = stderr_read;
              buffer = "";
              stderr_tail = "";
              next_id = 1;
              closed = false;
            }
      | exception Unix.Unix_error (error, _, _) ->
          List.iter
            (fun fd -> try Unix.close fd with _ -> ())
            [
              stdin_read;
              stdin_write;
              stdout_read;
              stdout_write;
              stderr_read;
              stderr_write;
            ];
          Error (Unix.error_message error))

let drain_stderr host =
  let chunk = Bytes.create 4096 in
  let rec loop () =
    match Unix.read host.stderr chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        let text = host.stderr_tail ^ Bytes.sub_string chunk 0 n in
        let len = String.length text in
        host.stderr_tail <-
          (if len > stderr_tail_limit then
             String.sub text (len - stderr_tail_limit) stderr_tail_limit
           else text);
        loop ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error _ -> ()
  in
  loop ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      loop (offset + written)
  in
  loop 0

(* Read one NDJSON reply line, honouring the timeout; stderr is
   drained while waiting so a chatty plugin cannot deadlock. *)
let read_line host ~timeout_ms =
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    match String.index_opt host.buffer '\n' with
    | Some index ->
        let line = String.sub host.buffer 0 index in
        host.buffer <-
          String.sub host.buffer (index + 1)
            (String.length host.buffer - index - 1);
        Ok line
    | None ->
        if String.length host.buffer > max_frame then
          Error "Plugin host frame exceeds 16 MiB"
        else
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0. then Error "Plugin host request timed out"
          else
            match Unix.select [ host.stdout; host.stderr ] [] [] remaining with
            | [], _, _ -> Error "Plugin host request timed out"
            | ready, _, _ ->
                if List.mem host.stderr ready then drain_stderr host;
                if List.mem host.stdout ready then (
                  match Unix.read host.stdout chunk 0 (Bytes.length chunk) with
                  | 0 ->
                      drain_stderr host;
                      Error
                        (Printf.sprintf
                           "Plugin host process exited: %s"
                           (String.trim host.stderr_tail))
                  | n ->
                      host.buffer <-
                        host.buffer ^ Bytes.sub_string chunk 0 n;
                      loop ()
                  | exception Unix.Unix_error (error, _, _) ->
                      Error (Unix.error_message error))
                else loop ()
            | exception Unix.Unix_error (error, _, _) ->
                Error (Unix.error_message error)
  in
  loop ()

let request ?(timeout_ms = 30_000) host method_name params =
  if host.closed then Error "Plugin host is closed"
  else
    let id = host.next_id in
    host.next_id <- id + 1;
    let payload =
      Json.Object
        [
          ("id", Json.Number (string_of_int id));
          ("method", Json.String method_name);
          ("params", params);
        ]
    in
    match write_all host.stdin (Json.to_string payload ^ "\n") with
    | exception Unix.Unix_error (error, _, _) ->
        Error (Unix.error_message error)
    | () -> (
        let rec await_reply () =
          match read_line host ~timeout_ms with
          | Error _ as error -> error
          | Ok line -> (
              match Json.parse line with
              | Error _ -> await_reply ()
              | Ok reply -> (
                  match Json.find "id" reply with
                  | Some value when Json.as_int value = Some id -> (
                      match Json.find "error" reply with
                      | Some (Json.String message) -> Error message
                      | _ ->
                          Ok
                            (match Json.find "result" reply with
                             | Some result -> result
                             | None -> Json.Null))
                  | _ -> await_reply ()))
        in
        await_reply ())

type hook_registration = {
  domain : string;
  name : string;
  provider_id : string option;
}

type tool_info = {
  name : string;
  description : string;
  input : Json.t option;
}

type loaded = {
  id : string;
  hooks : hook_registration list;
  tools : tool_info list;
}

let string_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let load ?timeout_ms ?(options = Json.Object []) ?(location = Json.Object [])
    host ~path =
  if not (Sys.file_exists path) then
    Error (Plugin.entrypoint_not_found path)
  else
    let params =
      Json.Object
        [
          ("path", Json.String path);
          ("options", options);
          ("location", location);
        ]
    in
    match request ?timeout_ms host "load" params with
    | Error _ as error -> error
    | Ok result -> (
        match string_field "id" result with
        | None -> Error Plugin.invalid_definition
        | Some id ->
            let hooks =
              match Json.find "hooks" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match (string_field "domain" item, string_field "name" item)
                      with
                      | Some domain, Some name
                        when Plugin.is_hook_point domain name ->
                          Some
                            {
                              domain;
                              name;
                              provider_id = string_field "providerID" item;
                            }
                      | _ -> None)
                    items
              | _ -> []
            in
            let tools =
              match Json.find "tools" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match string_field "name" item with
                      | Some name ->
                          Some
                            {
                              name;
                              description =
                                Option.value
                                  (string_field "description" item)
                                  ~default:"";
                              input =
                                (match Json.find "input" item with
                                 | Some Json.Null -> None
                                 | other -> other);
                            }
                      | None -> None)
                    items
              | _ -> []
            in
            Ok { id; hooks; tools })

(* Trigger one plugin's callbacks for a hook point over the shared
   mutable event; the mutated event comes back. Only tool
   execute.before surfaces an error; the host swallows the rest. *)
let trigger_hook ?timeout_ms ?provider_id host ~plugin_id ~domain ~name event
    =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("domain", Json.String domain);
        ("name", Json.String name);
        ( "providerID",
          match provider_id with
          | Some id -> Json.String id
          | None -> Json.Null );
        ("event", event);
      ]
  in
  request ?timeout_ms host "hook" params

let call_tool ?timeout_ms ?(context = Json.Object []) host ~plugin_id ~name
    ~input =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("name", Json.String name);
        ("input", input);
        ("context", context);
      ]
  in
  request ?timeout_ms host "tool" params

let dispose ?timeout_ms host ~plugin_id =
  match
    request ?timeout_ms host "dispose"
      (Json.Object [ ("pluginID", Json.String plugin_id) ])
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let ping ?timeout_ms host =
  match request ?timeout_ms host "ping" (Json.Object []) with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let shutdown host =
  if not host.closed then begin
    host.closed <- true;
    (try Unix.close host.stdin with _ -> ());
    let deadline = Unix.gettimeofday () +. 3. in
    let rec wait () =
      match Unix.waitpid [ Unix.WNOHANG ] host.pid with
      | 0, _ ->
          if Unix.gettimeofday () < deadline then begin
            Unix.sleepf 0.05;
            wait ()
          end
          else begin
            (try Unix.kill host.pid Sys.sigkill with _ -> ());
            ignore (Unix.waitpid [] host.pid)
          end
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    wait ();
    (try Unix.close host.stdout with _ -> ());
    (try Unix.close host.stderr with _ -> ())
  end
