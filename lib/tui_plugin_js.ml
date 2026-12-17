(* JS TUI plugin host (packages/plugin/src/tui/{plugin,context}.ts,
   packages/tui/src/plugin/context.tsx): external TUI plugins are
   real JS modules whose default export is {id, setup(context)}.
   The original runs them in-process on Bun/Solid; this build runs
   each in a system bun/node host subprocess (never bundled) and
   captures the non-JSX registrations over JSON lines: keymap
   layer commands (palette/slash/bind), toast/dialog requests,
   slot claims, router pages, markdown renderers, storage.
   JSX slot render output cannot cross the process boundary; the
   claim placement is recorded and the render function stays in
   the host. Command dispatch and cleanup round-trip to the host,
   so setup/run/cleanup side effects are real. *)

type command = {
  key : string;
  id : string option;
  title : string option;
  description : string option;
  group : string option;
  slash_name : string option;
  slash_aliases : string list;
  slash_arguments : bool;
  bind : string option;
  palette : bool;
  suggested : bool;
}

type toast = { title : string option; message : string; variant : string option }

type loaded = {
  plugin_id : string;
  entry : string;
  commands : command list;
  toasts : toast list;
  slots : string list; (* "placement:path" claims *)
  pages : string list;
  oc : out_channel;
  ic : in_channel;
  pid : int;
  mutable alive : bool;
}

let host_script =
  {|
const entry = process.argv[2];
const version = process.argv[3] || "2.5.1";
const commands = new Map();
let toasts = [];
let dialogs = [];
const slots = [];
const pages = [];
const memoryStores = new Map();
const send = (obj) => process.stdout.write(JSON.stringify(obj) + "\n");
const proxy = () => new Proxy(function () {}, {
  get: (t, k) => {
    if (k === Symbol.toPrimitive) return () => "";
    if (k === "then") return undefined;
    return proxy();
  },
  apply: () => Promise.resolve(undefined),
});
const storage = {
  store: (key, opts) => {
    if (!memoryStores.has(key)) memoryStores.set(key, structuredClone(opts?.initial ?? {}));
    const value = memoryStores.get(key);
    return [value, async (mutate) => { mutate(value); }];
  },
  memory: (key, opts) => {
    if (!memoryStores.has(key)) memoryStores.set(key, structuredClone(opts?.initial ?? {}));
    const value = memoryStores.get(key);
    return [value, (mutate) => { mutate(value); }];
  },
};
const context = {
  options: {},
  location: undefined,
  app: { version, channel: "latest" },
  renderer: proxy(),
  client: proxy(),
  data: proxy(),
  attention: {
    notify: async (opts) => ({ ok: false, notification: false, sound: false, skipped: "attention_disabled" }),
  },
  theme: proxy(),
  themeMode: "dark",
  markdown: {
    registerCodeBlockRenderer: () => () => {},
    registerInlineMathRenderer: () => () => {},
  },
  keymap: {
    layer: (factory) => {
      const layer = factory() || {};
      for (const cmd of layer.commands || []) {
        const key = cmd.id || cmd.slash?.name || cmd.title || String(commands.size);
        commands.set(key, cmd);
      }
    },
    dispatch: (id, input) => { const c = commands.get(id); if (c) return c.run?.(input); },
    shortcuts: () => [],
    commands: () => [...commands.values()],
    pending: () => [],
    active: () => [],
    mode: { current: () => "base", push: () => () => {} },
  },
  storage,
  ui: {
    dialog: {
      show: () => {},
      set: () => {},
      clear: () => {},
      alert: async (opts) => { dialogs.push({ kind: "alert", ...opts }); },
      confirm: async (opts) => { dialogs.push({ kind: "confirm", ...opts }); return undefined; },
      prompt: async (opts) => { dialogs.push({ kind: "prompt", ...opts }); return undefined; },
      select: async (opts) => { dialogs.push({ kind: "select", title: opts.title }); return undefined; },
    },
    toast: { show: (opts) => toasts.push(opts) },
    format: { path: (v) => v },
    router: {
      register: (page) => { pages.push(page.name); return () => {}; },
      navigate: () => {},
      current: () => ({ type: "home" }),
    },
    panel: { open: () => false, close: () => {}, current: () => undefined },
    tabs: {
      enabled: () => true,
      list: () => [],
      open: () => false,
      focus: () => false,
      move: () => false,
      close: () => false,
    },
    model: {
      current: () => undefined,
      variant: { list: () => [], set: () => false },
    },
    slot: (claim) => {
      for (const k of ["prepend", "append", "before", "after", "replace"])
        if (claim[k]) slots.push(k + ":" + claim[k]);
      return () => {};
    },
  },
};
let cleanup;
try {
  const mod = await import(entry);
  const def = mod.default || mod.plugin || mod;
  if (!def || typeof def.setup !== "function") throw new Error("plugin has no setup");
  cleanup = await def.setup(context);
  send({
    type: "ready",
    id: def.id || entry,
    commands: [...commands.entries()].map(([key, c]) => ({
      key,
      id: c.id ?? null,
      title: c.title ?? null,
      description: c.description ?? null,
      group: c.group ?? null,
      slash: c.slash?.name ?? null,
      aliases: c.slash?.aliases ?? [],
      arguments: c.slash?.arguments === true,
      bind: typeof c.bind === "string" ? c.bind : null,
      palette: c.palette === true,
      suggested: c.suggested === true,
    })),
    toasts, dialogs, slots, pages,
  });
  toasts = []; dialogs = [];
} catch (e) {
  send({ type: "error", message: String(e?.message || e) });
  process.exit(1);
}
let buffer = "";
process.stdin.setEncoding("utf8");
process.stdin.on("data", async (chunk) => {
  buffer += chunk;
  let at;
  while ((at = buffer.indexOf("\n")) >= 0) {
    const line = buffer.slice(0, at);
    buffer = buffer.slice(at + 1);
    if (!line.trim()) continue;
    let msg;
    try { msg = JSON.parse(line); } catch { continue; }
    if (msg.type === "dispatch") {
      const cmd = commands.get(msg.id)
        || [...commands.values()].find((c) => c.slash?.name === msg.id || c.slash?.aliases?.includes(msg.id));
      let error = null;
      try { await cmd?.run?.(msg.input); } catch (e) { error = String(e?.message || e); }
      send({ type: "result", toasts, dialogs, error });
      toasts = []; dialogs = [];
    } else if (msg.type === "cleanup") {
      try { await cleanup?.(); } catch {}
      send({ type: "cleaned", toasts, dialogs });
      process.exit(0);
    }
  }
});
|}

let find_runtime () =
  match Bun_path.find () with
  | Some bun -> Some bun
  | None ->
      let dirs =
        match Sys.getenv_opt "PATH" with
        | Some path -> String.split_on_char ':' path
        | None -> []
      in
      List.find_map
        (fun dir ->
          let candidate = Filename.concat dir "node" in
          try
            Unix.access candidate [ Unix.X_OK ];
            Some candidate
          with Unix.Unix_error _ -> None)
        dirs

let string_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let toasts_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Option.map
                (fun message ->
                  {
                    title = string_field fields "title";
                    message;
                    variant = string_field fields "variant";
                  })
                (string_field fields "message")
          | _ -> None)
        items
  | _ -> []

let commands_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Some
                {
                  key =
                    Option.value (string_field fields "key")
                      ~default:
                        (Option.value (string_field fields "id")
                           ~default:"");
                  id = string_field fields "id";
                  title = string_field fields "title";
                  description = string_field fields "description";
                  group = string_field fields "group";
                  slash_name = string_field fields "slash";
                  slash_aliases =
                    (match List.assoc_opt "aliases" fields with
                     | Some (Json.Array aliases) ->
                         List.filter_map
                           (function Json.String a -> Some a | _ -> None)
                           aliases
                     | _ -> []);
                  slash_arguments =
                    (match List.assoc_opt "arguments" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  bind = string_field fields "bind";
                  palette =
                    (match List.assoc_opt "palette" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  suggested =
                    (match List.assoc_opt "suggested" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                }
          | _ -> None)
        items
  | _ -> []

let strings_of_json = function
  | Json.Array items ->
      List.filter_map (function Json.String s -> Some s | _ -> None) items
  | _ -> []

(* Entry resolution: a directory plugin resolves package.json
   exports["./tui"] / main, else index.{ts,js,mjs}; a file entry
   is used as-is. *)
let resolve_entry path =
  if Sys.is_directory path then
    let manifest = Filename.concat path "package.json" in
    let from_manifest =
      try
        let ic = open_in manifest in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        match Json.parse text with
        | Ok (Json.Object fields) -> (
            let exports_tui =
              match List.assoc_opt "exports" fields with
              | Some (Json.Object exports) -> (
                  match List.assoc_opt "./tui" exports with
                  | Some (Json.String entry) -> Some entry
                  | Some (Json.Object conditions) ->
                      List.find_map
                        (fun key -> string_field conditions key)
                        [ "import"; "default"; "bun"; "node" ]
                  | _ -> None)
              | _ -> None
            in
            match exports_tui with
            | Some _ as found -> found
            | None -> string_field fields "main")
        | _ -> None
      with _ -> None
    in
    match from_manifest with
    | Some entry -> Some (Filename.concat path entry)
    | None ->
        List.find_map
          (fun name ->
            let candidate = Filename.concat path name in
            if Sys.file_exists candidate then Some candidate else None)
          [ "index.ts"; "index.js"; "index.mjs"; "tui.ts"; "tui.js" ]
  else if Sys.file_exists path then Some path
  else None

let load ?(version = "2.5.1") entry =
  match (find_runtime (), resolve_entry entry) with
  | None, _ -> Error "no bun or node runtime for TUI plugin host"
  | _, None -> Error ("TUI plugin entry not found: " ^ entry)
  | Some runtime, Some resolved ->
      let script = Filename.temp_file "opencode-tui-plugin-host" ".mjs" in
      let oc_script = open_out script in
      output_string oc_script host_script;
      close_out oc_script;
      let ic, oc, _ec =
        Unix.open_process_args_full runtime
          [| runtime; script; resolved; version |]
          (Unix.environment ())
      in
      let pid = Unix.process_full_pid (ic, oc, _ec) in
      (match (try Some (input_line ic) with End_of_file -> None) with
       | None ->
           Error ("TUI plugin host exited loading " ^ entry)
       | Some line -> (
           match Json.parse line with
           | Ok (Json.Object fields) -> (
               match string_field fields "type" with
               | Some "ready" ->
                   Ok
                     {
                       plugin_id =
                         Option.value (string_field fields "id")
                           ~default:entry;
                       entry;
                       commands =
                         commands_of_json
                           (Option.value
                              (List.assoc_opt "commands" fields)
                              ~default:Json.Null);
                       toasts =
                         toasts_of_json
                           (Option.value
                              (List.assoc_opt "toasts" fields)
                              ~default:Json.Null);
                       slots =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "slots" fields)
                              ~default:Json.Null);
                       pages =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "pages" fields)
                              ~default:Json.Null);
                       oc;
                       ic;
                       pid;
                       alive = true;
                     }
               | _ ->
                   Error
                     (Option.value (string_field fields "message")
                        ~default:("TUI plugin failed to load: " ^ entry)))
           | _ -> Error ("TUI plugin host protocol error: " ^ entry)))

let request loaded payload =
  if not loaded.alive then Error "TUI plugin host is not running"
  else
    try
      output_string loaded.oc (Json.to_string payload ^ "\n");
      flush loaded.oc;
      match (try Some (input_line loaded.ic) with End_of_file -> None) with
      | None ->
          loaded.alive <- false;
          Error "TUI plugin host exited"
      | Some line -> (
          match Json.parse line with
          | Ok (Json.Object fields) -> Ok fields
          | _ -> Error "TUI plugin host protocol error")
    with Sys_error message -> Error message

(* keymap.dispatch: run a registered command in the host,
   returning toasts it showed and any error. *)
let dispatch loaded ~id ?input () =
  let payload =
    Json.Object
      ([ ("type", Json.String "dispatch"); ("id", Json.String id) ]
      @
      match input with
      | Some input -> [ ("input", Json.String input) ]
      | None -> [])
  in
  match request loaded payload with
  | Error _ as error -> error
  | Ok fields ->
      let toasts =
        toasts_of_json
          (Option.value (List.assoc_opt "toasts" fields) ~default:Json.Null)
      in
      (match string_field fields "error" with
       | Some message -> Error message
       | None -> Ok toasts)

(* deactivate: run the setup cleanup in the host, then reap it. *)
let deactivate loaded =
  if loaded.alive then begin
    ignore
      (request loaded (Json.Object [ ("type", Json.String "cleanup") ]));
    loaded.alive <- false;
    (try ignore (Unix.waitpid [] loaded.pid) with Unix.Unix_error _ -> ())
  end
