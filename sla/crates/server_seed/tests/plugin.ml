(* Stub Plugin: entry/operation/builtin_enabled/info surfaces
   Server_seed touches, verbatim from lib/plugin.ml. *)

type entry =
  | Spec of string
  | Entry of { package : string; options : (string * Json.t) list }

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

let guarded_builtin_ids =
  [ "opencode.provider.opencode"; "opencode.config.policy" ]

let remove_matches target id =
  if List.mem id guarded_builtin_ids then false
  else if target = "*" then true
  else if String.ends_with ~suffix:".*" target then
    let prefix = String.sub target 0 (String.length target - 1) in
    String.starts_with ~prefix id
  else target = id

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

type source =
  | Builtin
  | Sdk
  | Local of string
  | Package of {
      target : string;
      version : string option;
      outdated : bool;
      updating : bool;
    }

type features = { server : bool; tui : bool; rpc : bool; gui : bool }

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
