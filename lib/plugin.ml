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

   Plugin execution is OCaml-only (plugin_ocaml.ml /
   plugin_wiring.ml); module resolution below mirrors host.ts
   resolve/resolveGui over
   util/runtime-import resolveModule (Bun.resolveSync, or Node
   import.meta.resolve scoped to the package directory with
   extension inference): self-referencing exports, node_modules
   upward lookup, package.json main, and #imports. *)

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
  (* OCaml plugins: a standalone compiled executable (or .ml
     source, which fails with an explicit compile-first error
     instead of being silently skipped). *)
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

(* Extension inference order of the Node resolveModule wrapper
   (runtime/import.node.ts), which retries a missing extensionless
   specifier with each of these; Bun.resolveSync infers likewise. *)
let module_extensions =
  [ ".ts"; ".tsx"; ".js"; ".jsx"; ".mts"; ".mjs"; ".cts"; ".cjs" ]

let is_file path =
  Sys.file_exists path
  && (try not (Sys.is_directory path) with Sys_error _ -> false)

let is_directory path =
  try Sys.is_directory path with Sys_error _ -> false

(* Lexical "." / ".." collapsing, as path.resolve / file URLs present
   resolved paths; symlinks are not chased. *)
let normalize_path path =
  let absolute = not (Filename.is_relative path) in
  let parts =
    List.fold_left
      (fun parts part ->
        match part with
        | "" | "." -> parts
        | ".." -> (
            match parts with
            | ".." :: _ -> ".." :: parts
            | _ :: rest -> rest
            | [] -> if absolute then [] else [ ".." ])
        | part -> part :: parts)
      [] (String.split_on_char '/' path)
  in
  let joined = String.concat "/" (List.rev parts) in
  if absolute then "/" ^ joined
  else if joined = "" then "."
  else joined

let absolutize path =
  if Filename.is_relative path then
    normalize_path (Filename.concat (Sys.getcwd ()) path)
  else normalize_path path

(* A file, or an extensionless path completed with an inferred
   extension. *)
let resolve_file path =
  let path = normalize_path path in
  if is_file path then Some path
  else if Filename.extension path = "" then
    List.find_map
      (fun extension ->
        let candidate = path ^ extension in
        if is_file candidate then Some candidate else None)
      module_extensions
  else None

(* A file (above) or a directory's index file, as Bun.resolveSync
   resolves directory specifiers. *)
let resolve_path path =
  match resolve_file path with
  | Some _ as found -> found
  | None ->
      if is_directory path then
        resolve_file (Filename.concat path "index")
      else None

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

let substitute_capture capture target =
  match capture with
  | None -> target
  | Some middle ->
      let buffer = Buffer.create (String.length target) in
      String.iter
        (fun c ->
          if c = '*' then Buffer.add_string buffer middle
          else Buffer.add_char buffer c)
        target;
      Buffer.contents buffer

let rec resolve_export_target directory capture = function
  | Json.String target ->
      if not (String.starts_with ~prefix:"./" target) then None
      else
        let target = substitute_capture capture target in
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

(* Exact key first, then pattern keys ("./x/*.js", "#x/*.js") with
   the middle captured; longest literal prefix wins, then longest key
   (Node PACKAGE_IMPORTS_EXPORTS_RESOLVE order). Shared by the
   exports and #imports maps. *)
let match_map_key fields key =
  match List.assoc_opt key fields with
  | Some target -> Some (None, target)
  | None ->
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
            match compare (String.length prefix_b) (String.length prefix_a) with
            | 0 -> compare (String.length pattern_b) (String.length pattern_a)
            | order -> order)
          patterns
      in
      (match patterns with
      | (_, _, middle, target) :: _ -> Some (Some middle, target)
      | [] -> None)

let resolve_exports directory exports subpath =
  let key = if subpath = "" then "." else "./" ^ subpath in
  match exports with
  | Json.String _ | Json.Array _ ->
      if key = "." then resolve_export_target directory None exports else None
  | Json.Object fields ->
      if
        List.exists
          (fun (name, _) -> String.starts_with ~prefix:"./" name || name = ".")
          fields
      then
        Option.bind (match_map_key fields key) (fun (capture, target) ->
            resolve_export_target directory capture target)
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

(* --- installed-package module resolution (resolveModule) ---

   Host.resolve hands resolveModule a specifier scoped to the plugin
   directory: "<name>", "<name>/server" etc. for a named (installed
   or self-describing) package, an absolute path for a local one.
   Node/Bun then apply, in order: #imports of the enclosing package,
   self-referencing exports, node_modules upward lookup, and inside
   the found package its exports map or, without one, the legacy
   layout (main field / index at the root, plain subpath files).
   Results are filesystem paths, not the file URLs the original
   returns; [None] is its missing-module error (MISSING_CODES). *)

(* The package scope of a directory: nearest ancestor holding a
   package.json, never escaping through a node_modules segment
   (Node's package-scope lookup). *)
let package_scope directory =
  let rec go directory =
    if Filename.basename directory = "node_modules" then None
    else if is_file (Filename.concat directory "package.json") then
      Some directory
    else
      let parent = Filename.dirname directory in
      if parent = directory then None else go parent
  in
  go (absolutize directory)

let manifest_string manifest key =
  match Option.bind manifest (Json.find key) with
  | Some (Json.String value) when value <> "" -> Some value
  | _ -> None

(* package.json "main": the root entry of a package without exports,
   defaulting to index (index.js, with the extension inference
   above). A main naming a directory resolves its index; a declared
   main that names nothing is missing, with no index fallback. *)
let main_entrypoint directory =
  match manifest_string (package_manifest directory) "main" with
  | Some main ->
      resolve_path
        (if Filename.is_relative main then Filename.concat directory main
         else main)
  | None -> resolve_file (Filename.concat directory "index")

(* Inside one package directory: exports map when declared (a
   subpath it does not export is blocked, never a legacy file),
   otherwise main/index at the root and plain files below it. *)
let resolve_package_directory ~directory ~subpath =
  let manifest = package_manifest directory in
  match Option.bind manifest (Json.find "exports") with
  | Some exports -> resolve_exports directory exports subpath
  | None ->
      if subpath = "" then main_entrypoint directory
      else resolve_path (Filename.concat directory subpath)

(* Bare specifier split: "@scope/name/sub" and "name/sub". *)
let split_bare_specifier specifier =
  match String.split_on_char '/' specifier with
  | scope :: name :: rest
    when String.starts_with ~prefix:"@" scope
         && String.length scope > 1 && name <> "" ->
      Some (scope ^ "/" ^ name, String.concat "/" rest)
  | name :: rest when name <> "" && not (String.starts_with ~prefix:"@" name) ->
      Some (name, String.concat "/" rest)
  | _ -> None

let rec resolve_import_target ~package_directory capture = function
  | Json.String target ->
      let target = substitute_capture capture target in
      if
        String.starts_with ~prefix:"./" target
        || String.starts_with ~prefix:"../" target
      then resolve_path (Filename.concat package_directory target)
      else if not (Filename.is_relative target) then resolve_path target
      else if
        String.starts_with ~prefix:"#" target
        || String.starts_with ~prefix:"node:" target
      then None
      else
        (* An imports target may itself be a bare specifier, resolved
           from the package that declares it. *)
        resolve_module ~from_directory:package_directory target
  | Json.Array targets ->
      List.find_map (resolve_import_target ~package_directory capture) targets
  | Json.Object conditions ->
      List.find_map
        (fun (condition, target) ->
          if List.mem condition export_conditions then
            resolve_import_target ~package_directory capture target
          else None)
        conditions
  | _ -> None

(* "#imports" of the enclosing package.json: exact and pattern keys,
   condition objects and array fallbacks, like exports; targets may
   be "./", "../", absolute or bare specifiers. *)
and resolve_imports ~from_directory specifier =
  match package_scope from_directory with
  | None -> None
  | Some package_directory -> (
      let manifest = package_manifest package_directory in
      match Option.bind manifest (Json.find "imports") with
      | Some (Json.Object fields) ->
          Option.bind (match_map_key fields specifier)
            (fun (capture, target) ->
              resolve_import_target ~package_directory capture target)
      | _ -> None)

and resolve_bare ~from_directory specifier =
  match split_bare_specifier specifier with
  | None -> None
  | Some (package, subpath) -> (
      (* Self-reference: the enclosing package naming itself resolves
         through its exports, and only through them. Without exports
         it falls through to node_modules, which is how an installed
         package without exports finds itself from its own directory
         (the ancestor node_modules holds it). *)
      let self_reference =
        match package_scope from_directory with
        | Some scope ->
            let manifest = package_manifest scope in
            if manifest_string manifest "name" = Some package then
              Option.map
                (fun exports -> resolve_exports scope exports subpath)
                (Option.bind manifest (Json.find "exports"))
            else None
        | None -> None
      in
      match self_reference with
      | Some resolved -> resolved
      | None ->
          (* node_modules upward: each ancestor's node_modules, never
             node_modules/node_modules. The first package directory
             found decides, even when the subpath is missing inside
             it; lookup does not continue past it. *)
          let rec go directory =
            let candidate =
              if Filename.basename directory = "node_modules" then None
              else
                Some
                  (Filename.concat
                     (Filename.concat directory "node_modules")
                     package)
            in
            match candidate with
            | Some candidate when is_directory candidate ->
                resolve_package_directory ~directory:candidate ~subpath
            | _ ->
                let parent = Filename.dirname directory in
                if parent = directory then None else go parent
          in
          go (absolutize from_directory))

and resolve_module_once ~from_directory specifier =
  if specifier = "" then None
  else if String.starts_with ~prefix:"#" specifier then
    if specifier = "#" || String.starts_with ~prefix:"#/" specifier then None
    else resolve_imports ~from_directory specifier
  else if String.starts_with ~prefix:"node:" specifier then None
  else if String.starts_with ~prefix:"file://" specifier then
    resolve_path
      (String.sub specifier 7 (String.length specifier - 7))
  else if
    specifier = "." || specifier = ".."
    || String.starts_with ~prefix:"./" specifier
    || String.starts_with ~prefix:"../" specifier
  then
    resolve_path (Filename.concat (absolutize from_directory) specifier)
  else if not (Filename.is_relative specifier) then resolve_path specifier
  else resolve_bare ~from_directory specifier

(* resolveModule(specifier, directory): a missing extensionless
   specifier is retried with each inferred extension, so an exports
   map declaring only "./server.js" still answers "<name>/server"
   and an imports map only "#foo.ts" answers "#foo". *)
and resolve_module ~from_directory specifier =
  match resolve_module_once ~from_directory specifier with
  | Some _ as found -> found
  | None ->
      if Filename.extension specifier = "" then
        List.find_map
          (fun extension ->
            resolve_module_once ~from_directory (specifier ^ extension))
          module_extensions
      else None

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

(* host.ts resolve: a named target -- an installed package, or a
   local directory whose package.json names the package and maps
   exports -- resolves "<name>", "<name>/server", ... through
   resolveModule from its directory, so exports, node_modules upward
   lookup and the legacy main/subpath layout all apply (server
   subpath then package root, tui, rpc, ./gui-experimental).
   Without a name it resolves conventional root paths instead and
   package.json main is not consulted. A declared but invalid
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
  let package =
    match name with
    | Some _ as name -> name
    | None ->
        if manifest_name <> None && exports <> None then manifest_name
        else None
  in
  match package with
  | Some package ->
      let entry subpaths =
        List.find_map
          (fun subpath ->
            resolve_module ~from_directory:directory
              (if subpath = "" then package else package ^ "/" ^ subpath))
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
                ~some:(fun exports ->
                  exports_declares exports "gui-experimental")
                exports
            then
              ( None,
                Some
                  (Printf.sprintf "Cannot find module '%s/gui-experimental'"
                     package) )
            else (None, None)
      in
      {
        server = entry [ "server"; "" ];
        tui = entry [ "tui" ];
        rpc = entry [ "rpc" ];
        gui;
        gui_error;
      }
  | None ->
      let entry bases =
        List.find_map
          (fun base ->
            resolve_module ~from_directory:directory
              (Filename.concat (absolutize directory) base))
          bases
      in
      let gui_file =
        List.find_map
          (fun base ->
            let candidate = Filename.concat directory base in
            if is_file candidate then Some candidate else None)
          [ "plugin.toml"; "gui-experimental.cjs"; "gui-experimental.js" ]
      in
      let gui, gui_error =
        match gui_file with
        | Some file -> (
            match classify_gui file with
            | Some _ as gui -> (gui, None)
            | None -> (None, Some ("Invalid GUI entrypoint: " ^ file)))
        | None ->
            let manifest_file = Filename.concat directory "plugin.toml" in
            if Sys.file_exists manifest_file then
              (None, Some ("plugin.toml is not a file: " ^ manifest_file))
            else (None, None)
      in
      {
        server = entry [ "server"; "index" ];
        tui = entry [ "tui" ];
        rpc = entry [ "rpc" ];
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

(* Plugin.Info features from resolved entrypoints (host.ts):
   a part exists iff its entrypoint resolved. *)
let features_of_entrypoints (entrypoints : entrypoints) =
  {
    server = entrypoints.server <> None;
    tui = entrypoints.tui <> None;
    rpc = entrypoints.rpc <> None;
    gui = entrypoints.gui <> None;
  }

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


(* core/plugin/internal.ts pre/post builtin plugins, in activation
   order; package plugins activate between the two lists. *)
let builtin_pre_ids =
  [
    "opencode.tool.input.repair";
    "opencode.config.worktree";
    "opencode.config.mcp";
    "opencode.mcp.codemode.defaults";
    "opencode.wellknown";
    "opencode.vcs.git";
    "opencode.agent";
    "opencode.fork-notice";
    "opencode.home-memory";
    "opencode.plan";
    "opencode.command";
    "opencode.goal";
    "opencode.skill";
    "opencode.vcs.hg";
    "opencode.models.dev";
    "opencode.provider.amazon.bedrock";
    "opencode.provider.azure";
    "opencode.provider.cerebras";
    "opencode.provider.chatgpt";
    "opencode.provider.cloudflare.ai.gateway";
    "opencode.provider.cloudflare.workers.ai";
    "opencode.provider.databricks";
    "opencode.provider.digitalocean";
    "opencode.provider.github.copilot";
    "opencode.provider.gitlab";
    "opencode.provider.google-ai-plan";
    "opencode.provider.google.vertex";
    "opencode.provider.kilo";
    "opencode.provider.litellm";
    "opencode.provider.llmgateway";
    "opencode.provider.lmstudio";
    "opencode.provider.modal";
    "opencode.provider.neon";
    "opencode.provider.nvidia";
    "opencode.provider.ollama";
    "opencode.provider.opencode";
    "opencode.provider.snowflake.cortex";
    "opencode.provider.openai";
    "opencode.provider.openai-context-caps";
    "opencode.provider.openrouter";
    "opencode.provider.poe";
    "opencode.provider.prompt-cache-key";
    "opencode.provider.sap.ai.core";
    "opencode.provider.vllm";
    "opencode.provider.xai";
    "opencode.provider.zenmux";
    "opencode.provider.claude-agent";
    "opencode.websearch.exa";
    "opencode.websearch.firecrawl";
    "opencode.websearch.parallel";
    "opencode.websearch.tavily";
    "opencode.websearch.tinyfish";
    "opencode.tool.patch";
    "opencode.prompt.openai";
    "opencode.prompt.anthropic";
    "opencode.prompt.arcee";
    "opencode.prompt.meta";
    "opencode.prompt.verbosity";
    "opencode.prompt.identity";
    "opencode.tool.edit";
    "opencode.tool.env-secret";
    "opencode.tool.glob";
    "opencode.tool.grep";
    "opencode.tool.image-generate";
    "opencode.tool.video-generate";
    "opencode.tool.classify";
    "opencode.tools";
    "opencode.tools.mcp-events";
    "opencode.tools.mcp-resources";
    "opencode.tool.question";
    "opencode.tool.read";
    "opencode.tool.artifact";
    "opencode.tool.automation";
    "opencode.tool.cancel";
    "opencode.tool.cd";
    "opencode.tool.machine";
    "opencode.tool.session-interrupt";
    "opencode.tool.session-search";
    "opencode.tool.shell";
    "opencode.tool.skill";
    "opencode.tool.subagent";
    "opencode.tool.codemode-agents";
    "opencode.tool.todo";
    "opencode.tool.webfetch";
    "opencode.tool.websearch";
    "opencode.tool.write";
    "opencode.warming";
  ]
let builtin_post_ids =
  [
    "opencode.config.instruction";
    "opencode.config.reference";
    "opencode.config.agent";
    "opencode.browser";
    "opencode.config.command";
    "opencode.config.compaction";
    "opencode.config.formatter";
    "opencode.config.image";
    "opencode.config.location-watcher";
    "opencode.config.shell";
    "opencode.config.session-search";
    "opencode.config.snapshot";
    "opencode.config.tool-output";
    "opencode.config.compatibility";
    "opencode.config.skill";
    "opencode.mcp.skill";
    "opencode.config.identity";
    "opencode.config.provider";
    "opencode.provider.dynamic";
    "opencode.config.websearch";
    "opencode.config.policy";
  ]

let builtin_ids = builtin_pre_ids @ builtin_post_ids

(* Guarded builtins cannot be removed by -target operations. *)
let guarded_builtin_ids =
  [ "opencode.provider.opencode"; "opencode.config.policy" ]

let builtin_info id =
  {
    id = Some id;
    source = Builtin;
    features = { no_features with server = true };
    state = Active;
  }

(* supervisor.ts remove matching: exact id, "<prefix>.*" wildcard,
   or "*" for all (guarded builtins survive). *)
let remove_matches target id =
  if List.mem id guarded_builtin_ids then false
  else if target = "*" then true
  else if String.ends_with ~suffix:".*" target then
    let prefix = String.sub target 0 (String.length target - 1) in
    String.starts_with ~prefix id
  else target = id

let builtin_infos ~removes =
  let kept ids =
    List.filter
      (fun id ->
        not (List.exists (fun target -> remove_matches target id) removes))
      ids
  in
  (List.map builtin_info (kept builtin_pre_ids),
   List.map builtin_info (kept builtin_post_ids))

(* supervisor.ts sequential evaluation: operations apply in
   order, a later Add of the id (exact, "<prefix>.*" or "*")
   re-enables a removed builtin; guarded builtins stay enabled. *)
let builtin_enabled operations id =
  if List.mem id guarded_builtin_ids then true
  else
    List.fold_left
      (fun enabled operation ->
        match operation with
        | Remove target ->
            if remove_matches target id then false else enabled
        | Add { target; _ } ->
            if remove_matches target id then true else enabled)
      true operations

(* tui plugin/context.tsx reconcile: cli config entries fold in
   order over desired plugins; "-target" disables matching ids
   (exact/"<prefix>.*"/"*"), a later add of the id re-enables. *)
let tui_enabled_of_targets targets id =
  List.fold_left
    (fun enabled target ->
      if String.starts_with ~prefix:"-" target then
        let name = String.sub target 1 (String.length target - 1) in
        if remove_matches name id then false else enabled
      else if remove_matches target id then true
      else enabled)
    true targets

let builtin_enabled_of_config (config : Config.t) id =
  let entries, _ = entries_of_config config in
  let operations =
    List.filter_map
      (fun entry ->
        match operation_of_entry entry with
        | Ok operation -> Some operation
        | Error _ -> None)
      entries
  in
  builtin_enabled operations id

let builtin_infos_of_operations operations =
  let kept ids =
    List.filter (fun id -> builtin_enabled operations id) ids
  in
  (List.map builtin_info (kept builtin_pre_ids),
   List.map builtin_info (kept builtin_post_ids))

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
