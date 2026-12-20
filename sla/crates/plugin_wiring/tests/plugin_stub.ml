(* Mirror stub for lib/plugin.ml: the surface plugin_wiring.ml
   consumes, with the real operation/discovery logic. Only
   resolve_entrypoints is scripted (injected table, G295):
   the oracle driver fills [entrypoint_rows]. *)

type entry =
  | Spec of string
  | Entry of { package : string; options : (string * Json.t) list }

type operation =
  | Add of { target : string; options : (string * Json.t) list }
  | Remove of string

let operation_of_entry (entry : entry) : (operation, string) result =
  match entry with
  | Entry { package; options } -> Ok (Add { target = package; options })
  | Spec s ->
      if not (String.starts_with ~prefix:"-" s) then
        Ok (Add { target = s; options = [] })
      else if String.length s = 1 then
        Error "Plugin remove operation requires a target"
      else Ok (Remove (String.sub s 1 (String.length s - 1)))

let resolve_target ~config_directory target =
  if String.starts_with ~prefix:"file://" target then
    String.sub target 7 (String.length target - 7)
  else if
    String.starts_with ~prefix:"./" target
    || String.starts_with ~prefix:"../" target
  then Filename.concat config_directory target
  else target

let operation_resolved ~config_directory = function
  | Remove _ as op -> op
  | Add { target; options } ->
      Add { target = resolve_target ~config_directory target; options }

let apply_operations (operations : operation list) : operation list =
  let kept =
    List.fold_left
      (fun kept operation ->
        match operation with
        | Add _ -> operation :: kept
        | Remove target ->
            List.filter
              (function
                | Add { target = t; _ } -> t <> target | Remove _ -> true)
              kept)
      [] operations
  in
  List.rev kept

let is_skipped_target target =
  String.starts_with ~prefix:"-" target
  || target = "*"
  || String.ends_with ~suffix:".*" target
  || String.starts_with ~prefix:"opencode." target

let source_directory_names = [ "plugin"; "plugins" ]

let has_source_extension name =
  String.ends_with ~suffix:".ts" name || String.ends_with ~suffix:".js" name
  || String.ends_with ~suffix:".ml" name
  || Plugin_ocaml.is_executable_file name

let discover_in (directory : string) : string list =
  let children =
    List.concat_map
      (fun source ->
        let dir = Filename.concat directory source in
        match Sys.readdir dir with
        | exception Sys_error _ -> []
        | names ->
            Array.to_list names
            |> List.map (fun name -> Filename.concat dir name))
      source_directory_names
  in
  let children = List.sort String.compare children in
  List.filter
    (fun target ->
      match Unix.lstat target with
      | exception Unix.Unix_error _ -> false
      | { Unix.st_kind = Unix.S_REG; _ } -> has_source_extension target
      | { Unix.st_kind = Unix.S_DIR; _ } -> true
      | { Unix.st_kind = Unix.S_LNK; _ } -> (
          match Unix.stat target with
          | exception Unix.Unix_error _ -> false
          | { Unix.st_kind = Unix.S_REG; _ } -> has_source_extension target
          | { Unix.st_kind = Unix.S_DIR; _ } -> true
          | _ -> false)
      | _ -> false)
    children

type entrypoints = {
  server : string option;
  tui : string option;
  rpc : string option;
  gui : string option;
  gui_error : string option;
}

let no_entrypoints =
  { server = None; tui = None; rpc = None; gui = None; gui_error = None }

let entrypoint_rows : (string * entrypoints) list ref = ref []

let resolve_entrypoints ?name:_ directory =
  match List.assoc_opt directory !entrypoint_rows with
  | Some entrypoints -> entrypoints
  | None -> no_entrypoints

type source =
  | Builtin
  | Package of {
      target : string;
      version : string option;
      outdated : bool;
      updating : bool;
    }
  | Local of string
  | Sdk

type features = { server : bool; tui : bool; rpc : bool; gui : bool }

let no_features = { server = false; tui = false; rpc = false; gui = false }

type state = Active | Failed of { error : string; ref_ : string option }

type info = {
  id : string option;
  source : source;
  features : features;
  state : state;
}

let entrypoint_not_found target = "Plugin entrypoint not found: " ^ target

let invalid_definition =
  "Plugin must export a default definition with an id and an effect or setup \
   function."

let configured_path_must_be_directory = "configured plugin path must be a directory"

let no_entrypoint_package package =
  "Plugin package has no server, GUI, or TUI entrypoint: " ^ package

let failed_state error = Failed { error; ref_ = None }

let hook_points =
  [
    ("aisdk", "sdk");
    ("aisdk", "language");
    ("session", "fork");
    ("session", "prompt");
    ("session", "context");
    ("session", "compaction");
    ("session", "generate");
    ("session", "title");
    ("session", "experimental.model.resolve");
    ("session", "model.request");
    ("session", "http.request");
    ("session", "http.response");
    ("session", "experimental.ws.handshake");
    ("session", "experimental.ws.send");
    ("session", "experimental.ws.receive");
    ("session", "retry");
    ("session", "experimental.step");
    ("session", "experimental.idle");
    ("permission", "evaluate");
    ("push", "send");
    ("shell", "create.before");
    ("tool", "execute.before");
    ("tool", "execute.after");
  ]

let is_hook_point domain name = List.mem (domain, name) hook_points

let hook_may_fail domain name = domain = "tool" && name = "execute.before"
