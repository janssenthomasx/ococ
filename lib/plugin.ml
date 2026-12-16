(* Plugin system, aligned with opencode.

   Sources (read as plain text):
   - packages/schema/src/config/plugin.ts: a configured plugin is a
     string or { package, options? } where options is a string-keyed
     record of unknown values.
   - packages/schema/src/plugin.ts: Plugin.Info { id?, source,
     features, state }; source builtin/package/local/sdk; state
     active or failed { error, ref? }; event plugin.updated.
   - packages/core/src/config/plugin/source.ts: string entries
     starting with "-" are remove operations ("-" alone is an error),
     "./" "../" resolve against the config file directory, "file://"
     is unwrapped, discovered plugins come first and explicit config
     is applied last so it can remove auto-discovered packages, a
     configured local path that is a file is warned about and skipped
     ("configured plugin path must be a directory").
   - packages/core/src/plugin/source-directory.ts: discovery scans
     the "plugin" and "plugins" subdirectories of each config
     directory; children sorted by target path; a child counts when
     it is a .ts/.js file, a directory, or a symlink to either.
   - packages/plugin/src/host.ts: entrypoints server (subpath
     "server" then package root), tui, rpc, gui-experimental;
     packageID falls back to package.json name then directory name.
   - packages/core/src/plugin/module.ts: load failures are
     LoadError with messages "Plugin entrypoint not found: <target>"
     and "Plugin must export a default definition with an id and an
     effect or setup function."; a plugin definition is
     { id, effect } or { id, setup } (promise form).
   - packages/core/src/plugin/hooks.ts + packages/plugin/src/effect:
     hook domains aisdk/session/permission/push/shell/tool, called
     in registration order over a mutable event; only
     tool execute.before may fail (rejects the call); model hooks
     may be scoped to a providerID.
   - packages/cli/src/commands/handlers/plugin: list/add/check/
     update/remove output wording transcribed below.

   JS plugin execution lives in plugin_js.ml; exports-map
   resolution below mirrors host.ts resolve/resolveGui. *)

(* --- configured entries (schema/config/plugin.ts) --- *)

type entry =
  | Spec of string
  | Entry of { package : string; options : (string * Json.t) list }

let entry_target = function Spec s -> s | Entry e -> e.package

let decode_entry (value : Json.t) : (entry, string) result =
  match value with
  | Json.String s -> Ok (Spec s)
  | Json.Object fields -> (
      match List.assoc_opt "package" fields with
      | Some (Json.String package) -> (
          match List.assoc_opt "options" fields with
          | None -> Ok (Entry { package; options = [] })
          | Some (Json.Object options) -> Ok (Entry { package; options })
          | Some _ -> Error "options must be an object")
      | _ -> Error "package must be a string")
  | _ -> Error "plugin entry must be a string or an object"

(* Invalid entries are dropped with a diagnostic, matching how config
   decoding treats invalid fields elsewhere; valid ones keep order. *)
let decode_entries (values : Json.t list) : entry list * string list =
  let entries, diagnostics =
    List.fold_left
      (fun (entries, diagnostics) value ->
        match decode_entry value with
        | Ok entry -> (entry :: entries, diagnostics)
        | Error message -> (entries, message :: diagnostics))
      ([], []) values
  in
  (List.rev entries, List.rev diagnostics)

let entries_of_config (config : Config.t) : entry list * string list =
  match config.Config.plugins with
  | None -> ([], [])
  | Some values -> decode_entries values

let entry_to_json = function
  | Spec s -> Json.String s
  | Entry { package; options } ->
      Json.Object
        (("package", Json.String package)
        :: (if options = [] then [] else [ ("options", Json.Object options) ]))

(* --- operations (core/config/plugin/source.ts parse) --- *)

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

(* "./" and "../" resolve against the directory holding the config
   document; "file://" unwraps to a path; anything else (package
   specifiers, absolute paths) passes through unchanged. *)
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

(* Discovered operations first, configured last, so explicit config
   can remove auto-discovered plugins. A Remove drops earlier Adds
   with the same target; a later Add re-adds it. *)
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

(* Entries that never name a loadable plugin in list/inventory:
   remove operations, "*", "<prefix>.*" wildcards and builtin
   "opencode.*" ids are skipped (cli plugin list/inventory). *)
let is_skipped_target target =
  String.starts_with ~prefix:"-" target
  || target = "*"
  || String.ends_with ~suffix:".*" target
  || String.starts_with ~prefix:"opencode." target

(* --- discovery (core/plugin/source-directory.ts) --- *)

let source_directory_names = [ "plugin"; "plugins" ]

let has_source_extension name =
  String.ends_with ~suffix:".ts" name || String.ends_with ~suffix:".js" name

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

(* --- entrypoints (plugin/host.ts, conventional local layout) --- *)

type entrypoints = {
  server : string option;
  tui : string option;
  rpc : string option;
  gui : string option;
  gui_error : string option;
}

let no_entrypoints =
  { server = None; tui = None; rpc = None; gui = None; gui_error = None }

let conventional_file directory base =
  List.find_map
    (fun extension ->
      let candidate = Filename.concat directory (base ^ extension) in
      if Sys.file_exists candidate && not (Sys.is_directory candidate) then
        Some candidate
      else None)
    [ ".ts"; ".js"; ".mjs"; ".cjs" ]

(* package.json manifest fields resolution reads (plugin/host.ts
   Manifest): name and exports, both unknown-typed. A manifest that
   is not a JSON object counts as missing. *)
let package_manifest directory =
  let file = Filename.concat directory "package.json" in
  match open_in_bin file with
  | exception Sys_error _ -> None
  | channel ->
      let text =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> In_channel.input_all channel)
      in
      (match Json.parse text with
      | Ok (Json.Object _ as value) -> Some value
      | _ -> None)

(* Node/Bun exports-map resolution for a self-referencing package
   (host.ts resolve via resolveModule: Bun.resolveSync / Node
   import.meta.resolve from the package directory). Conditions the
   runtime offers, in the order the map lists them: bun, node,
   import, default. "types"/"require" never match an ESM import.
   Sugar forms: a string is ".", an object with no "./" keys is the
   condition map for ".". A null target blocks the subpath. Pattern
   keys ("./features/*.js") substitute the matched middle, longest
   prefix wins. Targets must start with "./" and name an existing
   file; a missing file is a missing entrypoint (MISSING_CODES). *)
let export_conditions = [ "bun"; "node"; "import"; "default" ]

let rec resolve_export_target directory capture = function
  | Json.String target ->
      if not (String.starts_with ~prefix:"./" target) then None
      else
        let target =
          match capture with
          | Some middle ->
              let buffer = Buffer.create (String.length target) in
              String.iter
                (fun c ->
                  if c = '*' then Buffer.add_string buffer middle
                  else Buffer.add_char buffer c)
                target;
              Buffer.contents buffer
          | None -> target
        in
        let path =
          Filename.concat directory
            (String.sub target 2 (String.length target - 2))
        in
        if Sys.file_exists path && not (Sys.is_directory path) then Some path
        else None
  | Json.Array targets ->
      List.find_map (resolve_export_target directory capture) targets
  | Json.Object conditions ->
      List.find_map
        (fun (condition, target) ->
          if List.mem condition export_conditions then
            resolve_export_target directory capture target
          else None)
        conditions
  | _ -> None

let resolve_exports directory exports subpath =
  let key = if subpath = "" then "." else "./" ^ subpath in
  match exports with
  | Json.String _ | Json.Array _ ->
      if key = "." then resolve_export_target directory None exports else None
  | Json.Object fields ->
      if List.exists (fun (name, _) -> String.starts_with ~prefix:"./" name || name = ".") fields
      then
        match List.assoc_opt key fields with
        | Some target -> resolve_export_target directory None target
        | None ->
            (* Pattern keys: "./x/*.js" matches "./x/y.js" with the
               middle captured; longest literal prefix wins, then
               longest key (Node PACKAGE_EXPORTS_RESOLVE order). *)
            let patterns =
              List.filter_map
                (fun (pattern, target) ->
                  match String.index_opt pattern '*' with
                  | None -> None
                  | Some star ->
                      let prefix = String.sub pattern 0 star in
                      let suffix =
                        String.sub pattern (star + 1)
                          (String.length pattern - star - 1)
                      in
                      if
                        String.starts_with ~prefix key
                        && String.ends_with ~suffix key
                        && String.length key
                           >= String.length prefix + String.length suffix
                      then
                        let middle =
                          String.sub key (String.length prefix)
                            (String.length key - String.length prefix
                           - String.length suffix)
                        in
                        Some (prefix, pattern, middle, target)
                      else None)
                fields
            in
            let patterns =
              List.sort
                (fun (prefix_a, pattern_a, _, _) (prefix_b, pattern_b, _, _) ->
                  match
                    compare (String.length prefix_b) (String.length prefix_a)
                  with
                  | 0 -> compare (String.length pattern_b) (String.length pattern_a)
                  | order -> order)
                patterns
            in
            (match patterns with
            | (_, _, middle, target) :: _ ->
                resolve_export_target directory (Some middle) target
            | [] -> None)
      else if key = "." then resolve_export_target directory None exports
      else None
  | _ -> None

let exports_declares exports subpath =
  match exports with
  | Json.Object fields ->
      List.exists
        (fun (name, value) -> name = "./" ^ subpath && value <> Json.Null)
        fields
  | _ -> false

(* classifyGui: plugin.toml is the Psychoscript manifest, .js/.cjs
   the legacy bundle; anything else (or a non-file) is unsupported. *)
let classify_gui path =
  if Sys.file_exists path && not (Sys.is_directory path) then
    if Filename.basename path = "plugin.toml" then Some path
    else if
      String.ends_with ~suffix:".js" path
      || String.ends_with ~suffix:".cjs" path
    then Some path
    else None
  else None

(* host.ts resolve: a local directory whose package.json names the
   package and maps exports resolves through them (server subpath
   then package root, tui, rpc, ./gui-experimental); without them
   it uses conventional root file names. A declared but invalid
   gui-experimental export is a guiError, not a silent miss; an
   undeclared one is simply absent. *)
let resolve_entrypoints ?name directory =
  let manifest = package_manifest directory in
  let manifest_name =
    match Option.bind manifest (Json.find "name") with
    | Some (Json.String name) -> Some name
    | _ -> None
  in
  let exports = Option.bind manifest (Json.find "exports") in
  let named =
    match name with
    | Some _ -> true
    | None -> manifest_name <> None && exports <> None
  in
  if named then
    let entry subpaths =
      List.find_map
        (fun subpath ->
          Option.bind exports (fun exports ->
              resolve_exports directory exports subpath))
        subpaths
    in
    let gui, gui_error =
      match entry [ "gui-experimental" ] with
      | Some file -> (
          match classify_gui file with
          | Some _ as gui -> (gui, None)
          | None ->
              (None, Some ("Unsupported ./gui-experimental target: " ^ file)))
      | None ->
          if
            Option.fold ~none:false
              ~some:(fun exports -> exports_declares exports "gui-experimental")
              exports
          then
            ( None,
              Some
                (Printf.sprintf
                   "Cannot find module '%s/gui-experimental'"
                   (Option.value (Option.fold ~none:manifest_name ~some:(fun n -> Some n) name)
                      ~default:"")) )
          else (None, None)
    in
    {
      server = entry [ "server"; "" ];
      tui = entry [ "tui" ];
      rpc = entry [ "rpc" ];
      gui;
      gui_error;
    }
  else
    let server =
      match conventional_file directory "server" with
      | Some _ as found -> found
      | None -> conventional_file directory "index"
    in
    let gui_file =
      let manifest_file = Filename.concat directory "plugin.toml" in
      if Sys.file_exists manifest_file then Some manifest_file
      else
        match
          List.find_map
            (fun base ->
              let candidate = Filename.concat directory base in
              if Sys.file_exists candidate then Some candidate else None)
            [ "gui-experimental.cjs"; "gui-experimental.js" ]
        with
        | Some _ as found -> found
        | None -> None
    in
    let gui, gui_error =
      match gui_file with
      | Some file -> (
          match classify_gui file with
          | Some _ as gui -> (gui, None)
          | None ->
              if Filename.basename file = "plugin.toml" then
                (None, Some ("plugin.toml is not a file: " ^ file))
              else (None, Some ("Invalid GUI entrypoint: " ^ file)))
      | None -> (None, None)
    in
    {
      server;
      tui = conventional_file directory "tui";
      rpc = conventional_file directory "rpc";
      gui;
      gui_error;
    }

let package_name directory =
  let manifest = Filename.concat directory "package.json" in
  match open_in_bin manifest with
  | exception Sys_error _ -> None
  | channel ->
      let text =
        Fun.protect
          ~finally:(fun () -> close_in_noerr channel)
          (fun () -> In_channel.input_all channel)
      in
      (match Json.parse text with
      | Ok value -> (
          match Json.find "name" value with
          | Some (Json.String name) when name <> "" -> Some name
          | _ -> None)
      | Error _ -> None)

(* Host.packageID: package name, else package.json name, else the
   directory base name. *)
let package_id ?name directory =
  match name with
  | Some name -> name
  | None -> (
      match package_name directory with
      | Some name -> name
      | None -> Filename.basename directory)

(* --- plugin info (schema/plugin.ts) --- *)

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

let source_to_json = function
  | Builtin -> Json.Object [ ("type", Json.String "builtin") ]
  | Sdk -> Json.Object [ ("type", Json.String "sdk") ]
  | Local path ->
      Json.Object [ ("type", Json.String "local"); ("path", Json.String path) ]
  | Package { target; version; outdated; updating } ->
      Json.Object
        ([ ("type", Json.String "package"); ("target", Json.String target) ]
        @ (match version with
          | Some version -> [ ("version", Json.String version) ]
          | None -> [])
        @ (if outdated then [ ("outdated", Json.Bool true) ] else [])
        @ if updating then [ ("updating", Json.Bool true) ] else [])

let features_to_json features =
  Json.Object
    (List.filter_map
       (fun (name, present) ->
         if present then Some (name, Json.Bool true) else None)
       [
         ("server", features.server);
         ("tui", features.tui);
         ("rpc", features.rpc);
         ("gui", features.gui);
       ])

let state_to_json = function
  | Active -> Json.Object [ ("status", Json.String "active") ]
  | Failed { error; ref_ } ->
      Json.Object
        ([ ("status", Json.String "failed"); ("error", Json.String error) ]
        @ match ref_ with
          | Some ref_ -> [ ("ref", Json.String ref_) ]
          | None -> [])

let info_to_json info =
  Json.Object
    ((match info.id with
     | Some id -> [ ("id", Json.String id) ]
     | None -> [])
    @ [
        ("source", source_to_json info.source);
        ("features", features_to_json info.features);
        ("state", state_to_json info.state);
      ])

let updated_event_type = "plugin.updated"

(* --- load diagnostics (core/plugin/module.ts) --- *)

let entrypoint_not_found target = "Plugin entrypoint not found: " ^ target

let invalid_definition =
  "Plugin must export a default definition with an id and an effect or setup \
   function."

let configured_path_must_be_directory = "configured plugin path must be a directory"

let options_must_be_json =
  "Plugin options must be JSON to reach its ./gui-experimental"

let no_entrypoint_package package =
  "Plugin package has no server, GUI, or TUI entrypoint: " ^ package

let legacy_gui_warning spec =
  Printf.sprintf
    "Warning: plugin %S exports a legacy CommonJS ./gui-experimental bundle \
     that is no longer supported by OpenCode Desktop; export a Psychoscript \
     plugin.toml manifest from ./gui-experimental instead."
    spec

let failed_state error = Failed { error; ref_ = None }

(* --- list output (cli plugin list format) --- *)

let display_version version =
  let is_hex c =
    (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
  in
  let length = String.length version in
  if (length = 40 || length = 64) && String.for_all is_hex version then
    String.sub version 0 7
  else version

type tui_target = { target : string; version : string option }

(* Exact transcription of cli plugin list format(): server rows
   (builtin filtered unless --builtin), TUI-only targets not already
   listed and deduplicated, sorted by id then target, 40/64-hex
   versions shortened to 7, ID/VERSION/SOURCE table padded with two
   spaces. Empty result is "" and the handler prints
   "No plugins found". *)
let format_list ?(builtin = false) (plugins : info list)
    (tui : tui_target list) : string =
  let server_rows =
    plugins
    |> List.filter (fun plugin -> builtin || plugin.source <> Builtin)
    |> List.map (fun plugin ->
           let id = Option.value plugin.id ~default:"-" in
           let version, target =
             match plugin.source with
             | Package { target; version; _ } ->
                 (Option.value version ~default:"-", target)
             | Local path -> ("local", path)
             | Builtin -> ("-", "builtin")
             | Sdk -> ("-", "sdk")
           in
           (id, version, target))
  in
  let already_listed target =
    List.exists
      (fun plugin ->
        match plugin.source with
        | Package { target = t; _ } -> t = target
        | Local path -> path = target
        | Builtin | Sdk -> false)
      plugins
  in
  let seen = ref [] in
  let tui_rows =
    tui
    |> List.filter (fun item -> not (already_listed item.target))
    |> List.filter (fun item ->
           if List.mem item.target !seen then false
           else begin
             seen := item.target :: !seen;
             true
           end)
    |> List.map (fun item ->
           ("-", Option.value item.version ~default:"-", item.target))
  in
  let rows =
    List.sort
      (fun (id_a, _, target_a) (id_b, _, target_b) ->
        match String.compare id_a id_b with
        | 0 -> String.compare target_a target_b
        | order -> order)
      (server_rows @ tui_rows)
    |> List.map (fun (id, version, target) ->
           [ id; display_version version; target ])
  in
  match rows with
  | [] -> ""
  | _ ->
      let table = [ "ID"; "VERSION"; "SOURCE" ] :: rows in
      let width index =
        List.fold_left
          (fun widest row -> max widest (String.length (List.nth row index)))
          0 table
      in
      let width_id = width 0 and width_version = width 1 in
      let pad text width =
        text ^ String.make (max 0 (width - String.length text)) ' '
      in
      table
      |> List.map (fun row ->
             Printf.sprintf "%s  %s  %s" (pad (List.nth row 0) width_id)
               (pad (List.nth row 1) width_version) (List.nth row 2))
      |> String.concat "\n"

let list_output ?builtin plugins tui =
  match format_list ?builtin plugins tui with
  | "" -> "No plugins found"
  | output -> output

(* --- check/update inventory (cli plugin inventory) --- *)

type runtime = Server | Tui

let runtime_name = function Server -> "Server" | Tui -> "TUI"

type inventory_item = {
  runtime : runtime;
  target : string;
  name : string;
  version : string option;
  outdated : bool;
  error : string option;
}

let format_inventory (items : inventory_item list) : string =
  [ Server; Tui ]
  |> List.concat_map (fun runtime ->
         let rows = List.filter (fun item -> item.runtime = runtime) items in
         match rows with
         | [] -> []
         | _ ->
             runtime_name runtime
             :: List.map
                  (fun item ->
                    let status =
                      match item.error with
                      | Some _ -> "check failed"
                      | None ->
                          if item.outdated then "update available"
                          else "current"
                    in
                    Printf.sprintf "  %s%s (%s)" item.name
                      (match item.version with
                      | Some version -> " " ^ version
                      | None -> "")
                      status)
                  rows)
  |> String.concat "\n"

let check_output items =
  match format_inventory items with
  | "" -> "No package plugins found"
  | output -> output

let not_configured target = "Plugin is not configured: " ^ target

(* --- add/remove/update wording (cli plugin handlers) --- *)

let add_target_error =
  "Plugin target must be an npm registry package or Git package specifier"

let added_message ~package ~config_path ~changed =
  if changed then
    Printf.sprintf "Plugin %S installed and added to %s" package config_path
  else
    Printf.sprintf "Plugin %S is already configured in %s" package config_path

let tui_added_message ~package ~config_path =
  Printf.sprintf "TUI plugin %S installed and added to %s" package config_path

let removed_message ~package ~paths =
  match paths with
  | [] -> Printf.sprintf "Plugin %S is not configured" package
  | _ ->
      Printf.sprintf "Plugin %S removed from %s" package
        (String.concat ", " paths)

let invalid_global_configuration path = "Invalid global configuration: " ^ path
let invalid_plugins_configuration path = "Invalid plugins configuration: " ^ path
let no_updates_available = "No plugin updates available"

let updated_message item =
  Printf.sprintf "Updated %s plugin %S" (runtime_name item.runtime) item.name

let check_failed_message item error =
  Printf.sprintf "Failed to check %s plugin %S: %s" (runtime_name item.runtime)
    item.name error

let update_failed_message item error =
  Printf.sprintf "Failed to update %s plugin %S: %s"
    (runtime_name item.runtime) item.name error

(* configurationTarget: server or GUI part goes to the global config,
   a TUI-only package to the TUI config, otherwise add fails. *)
type configuration_target = Server_config | Tui_config

let configuration_target (entrypoints : entrypoints) =
  if entrypoints.server <> None || entrypoints.gui <> None then
    Some Server_config
  else if entrypoints.tui <> None then Some Tui_config
  else None

(* --- hooks (core/plugin/hooks.ts) --- *)

(* Domain.name pairs exactly as registered in the original. *)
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

(* Only tool execute.before may fail; its failure rejects the call
   before the tool runs. Every other hook failure channel is never. *)
let hook_may_fail domain name = domain = "tool" && name = "execute.before"

(* Registration-order callbacks over a shared mutable event; a
   provider-scoped callback only runs for events of that provider.
   Disposal removes exactly that registration. *)
type 'event registry = {
  mutable callbacks :
    (string * string * string option * ('event -> (unit, string) result)) list;
}

let create_registry () = { callbacks = [] }

let register registry ~domain ~name ?provider_id callback =
  let entry = (domain, name, provider_id, callback) in
  registry.callbacks <- registry.callbacks @ [ entry ];
  let active = ref true in
  fun () ->
    if !active then begin
      active := false;
      registry.callbacks <-
        List.filter (fun candidate -> candidate != entry) registry.callbacks
    end

let has registry ~domain ~name ?provider_id () =
  List.exists
    (fun (d, n, scoped, _) ->
      d = domain && n = name
      && (scoped = None || scoped = provider_id))
    registry.callbacks

let trigger registry ~domain ~name ?provider_id event =
  let rec run = function
    | [] -> Ok event
    | (d, n, scoped, callback) :: rest ->
        if d <> domain || n <> name then run rest
        else if scoped <> None && scoped <> provider_id then run rest
        else (
          match callback event with
          | Ok () -> run rest
          | Error _ as error -> error)
  in
  run registry.callbacks
