(* OCaml plugin processes (0.1.13: remove Bun/Node).

   A plugin is a compiled OCaml executable speaking the same
   NDJSON RPC the JS host used, so the hook/tool registration
   surface (Plugin_js.loaded, trigger_hook, call_tool, ...) is
   unchanged: only the process on the other end of the pipe
   differs. Server plugins answer {id, method, params} requests
   (load/hook/tool/command_execute/artifact_call/vcs_call/
   worktree_call/rpc_call/emit_event/dispose/ping) with
   {id, result|error} replies and may issue reverse requests
   {reverseId, method, params}. TUI plugins emit a
   {type:"ready",...} line, then answer dispatch/slot_render/
   cleanup lines. See docs/PLUGIN-OCAML.md.

   Entry conventions: a directory plugin ships an executable
   [server] (server part) and/or [tui] (TUI part); [index] is
   accepted as the server entry. A standalone executable file
   in a plugin/ discovery directory is a server plugin.

   JS/TS entries are never silently skipped and, by default,
   never spawn Bun/Node: they fail with an explicit migration
   error. OPENCODE_PLUGIN_RUNTIME=legacy|js re-enables the JS
   host as a transition escape hatch (tests of the legacy host
   opt in explicitly); =ocaml (the default) is OCaml-only. *)

type mode = Ocaml_only | Legacy_js

let mode () =
  match Sys.getenv_opt "OPENCODE_PLUGIN_RUNTIME" with
  | Some ("legacy" | "js" | "bun" | "node") -> Legacy_js
  | _ -> Ocaml_only

let legacy_allowed () = mode () = Legacy_js

let js_extensions =
  [ ".js"; ".mjs"; ".cjs"; ".jsx"; ".ts"; ".tsx"; ".mts"; ".cts" ]

let has_js_extension path =
  List.exists
    (fun suffix -> String.ends_with ~suffix (String.lowercase_ascii path))
    js_extensions

let is_executable_file path =
  try
    (Unix.stat path).Unix.st_kind = Unix.S_REG
    && (Unix.access path [ Unix.X_OK ]; true)
  with Unix.Unix_error _ -> false

type entry_kind =
  | Ocaml_executable
  | Js_entry
  | Ocaml_source
  | Other

let classify path =
  if has_js_extension path then Js_entry
  else if String.ends_with ~suffix:".ml" path then Ocaml_source
  else if is_executable_file path then Ocaml_executable
  else Other

let migration_error path =
  Printf.sprintf
    "JS/TS plugin %s is not supported: opencode-fast 0.1.13 removed \
     the Bun/Node plugin runtime. Migrate the plugin to OCaml: ship \
     a compiled OCaml executable named \"server\" (and/or \"tui\") in \
     the plugin directory speaking the NDJSON plugin protocol (see \
     docs/PLUGIN-OCAML.md). Set OPENCODE_PLUGIN_RUNTIME=legacy only \
     as a temporary transition escape hatch."
    path

(* TUI variant: there is no legacy JS host for TUI plugins, so
   no OPENCODE_PLUGIN_RUNTIME escape hatch is offered. *)
let tui_migration_error path =
  "JS/TS TUI plugin " ^ path
  ^ " is not supported: opencode-fast 0.1.13 removed the Bun/Node "
  ^ "plugin runtime. Migrate the plugin to OCaml: ship a compiled "
  ^ "OCaml executable named \"tui\" in the plugin directory speaking "
  ^ "the NDJSON TUI plugin protocol (see docs/PLUGIN-OCAML.md)."

let source_error path =
  Printf.sprintf
    "OCaml plugin source %s must be compiled first: build it with \
     ocamlopt/dune and ship the executable as \"server\" (and/or \
     \"tui\") in the plugin directory (see docs/PLUGIN-OCAML.md)."
    path

(* Directory entry resolution for OCaml plugins. *)
let resolve_entry directory bases =
  List.find_map
    (fun base ->
      let candidate = Filename.concat directory base in
      if is_executable_file candidate then Some candidate else None)
    bases

let resolve_server_entry directory =
  resolve_entry directory [ "server"; "index"; "plugin" ]

let resolve_tui_entry directory = resolve_entry directory [ "tui" ]
