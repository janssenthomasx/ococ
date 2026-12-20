(* Stub: lib/worktree.ml surface tool_namespace_wire uses.
   Types, info/list JSON and error_force_required mirror the real
   module; create/refresh/list/remove are scripted queues on the
   service record and every call is logged. *)

type create_input = {
  project_id : string;
  from : string option;
  branch : string option;
  directory : string option;
  name : string option;
}

type remove_input = { project_id : string; directory : string; force : bool }
type info = { directory : string }
type directory_entry = { directory : string; strategy : string option }

type error =
  | Project_not_found of string
  | Source_directory_not_found of { project_id : string; directory : string option }
  | Destination_exists of string
  | Directory_unavailable of string
  | Invalid_directory of string
  | Strategy_unavailable of string
  | Operation of { message : string; force_required : bool option }
  | Git_worktree of {
      operation : [ `Create | `Remove | `List ];
      directory : string option;
      message : string;
      force_required : bool;
    }

let error_force_required = function
  | Operation { force_required; _ } -> force_required
  | Git_worktree { force_required; _ } -> Some force_required
  | _ -> None

let info_to_json (info : info) =
  Json.Object [ ("directory", Json.String info.directory) ]

let directory_entry_to_json (entry : directory_entry) =
  Json.Object
    ([ ("directory", Json.String entry.directory) ]
     @ (match entry.strategy with
        | Some strategy -> [ ("strategy", Json.String strategy) ]
        | None -> []))

let list_to_json entries = Json.Array (List.map directory_entry_to_json entries)

type project = { id : string; worktree : string; start_command : string option }

type service = {
  mutable create_queue : (info, error) result list;
  mutable refresh_queue : (unit, error) result list;
  mutable remove_queue : (unit, error) result list;
  mutable entries : directory_entry list;
  log : string list ref;
}

let make_service () =
  {
    create_queue = [];
    refresh_queue = [];
    remove_queue = [];
    entries = [];
    log = Log.entries;
  }

let opt_string = function None -> "-" | Some value -> value

let create service (project : project) (input : create_input) =
  service.log :=
    !(service.log)
    @ [
        Printf.sprintf
          "worktree.create project=%s input_project=%s name=%s branch=%s \
           from=%s directory=%s"
          project.id input.project_id (opt_string input.name)
          (opt_string input.branch) (opt_string input.from)
          (opt_string input.directory);
      ];
  match service.create_queue with
  | [] -> Error (Operation { message = "unscripted create"; force_required = None })
  | result :: rest ->
      service.create_queue <- rest;
      result

let refresh service (project : project) =
  service.log := !(service.log) @ [ "worktree.refresh project=" ^ project.id ];
  match service.refresh_queue with
  | [] -> Ok ()
  | result :: rest ->
      service.refresh_queue <- rest;
      result

let list service (project : project) =
  service.log := !(service.log) @ [ "worktree.list project=" ^ project.id ];
  service.entries

let remove service (project : project) (input : remove_input) =
  service.log :=
    !(service.log)
    @ [
        Printf.sprintf "worktree.remove project=%s input_project=%s directory=%s force=%b"
          project.id input.project_id input.directory input.force;
      ];
  match service.remove_queue with
  | [] -> Ok ()
  | result :: rest ->
      service.remove_queue <- rest;
      result
