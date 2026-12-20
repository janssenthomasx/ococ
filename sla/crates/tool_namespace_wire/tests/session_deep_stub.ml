(* Stub: lib/session_deep.ml surface tool_namespace_wire uses.
   expand_home / normalize_path / find_git_root /
   resolve_destination / move_payload are verbatim from the real
   module (real filesystem probes; the oracle runs against the
   scripted tree). admit / apply_move / is_active keep the real
   inbox semantics over a lite state (admit consumes one
   Message.now_ms tick and is idempotent by id, as the real one). *)

type location = {
  directory : string;
  workspace_id : string option;
  project_id : string;
  subpath : string option;
}

type inbox_item = {
  id : string;
  session_id : string;
  kind : string;
  payload : Json.t;
  mutable delivery : string;
  time_created : int64;
  admitted_after : int;
  enqueued_seq : int;
  mutable wake_on_restart : bool;
}

type state = {
  next_seq : int ref;
  inbox : inbox_item list ref;
  locations : (string, location) Hashtbl.t;
  active : (string, bool) Hashtbl.t;
}

let make_state () =
  {
    next_seq = ref 0;
    inbox = ref [];
    locations = Hashtbl.create 4;
    active = Hashtbl.create 4;
  }

let set_active state session_id = Hashtbl.replace state.active session_id true

let is_active state session_id = Hashtbl.mem state.active session_id

let admit ?(wake_on_restart = false) state ~session_id ~id ~kind ~payload
    ~delivery ~admitted_after =
  match List.find_opt (fun (item : inbox_item) -> item.id = id) !(state.inbox) with
  | Some existing -> existing
  | None ->
      let enqueued_seq = !(state.next_seq) in
      state.next_seq := enqueued_seq + 1;
      let item =
        {
          id;
          session_id;
          kind;
          payload;
          delivery;
          time_created = Message.now_ms ();
          admitted_after;
          enqueued_seq;
          wake_on_restart;
        }
      in
      state.inbox := !(state.inbox) @ [ item ];
      item

type move_error =
  | Destination_not_found of string
  | Destination_not_directory of string

let expand_home home input =
  if input = "~" then home
  else if String.length input >= 2 && String.sub input 0 2 = "~/" then
    Filename.concat home (String.sub input 2 (String.length input - 2))
  else input

let normalize_path path =
  let absolute =
    if Filename.is_relative path then Filename.concat (Sys.getcwd ()) path
    else path
  in
  let parts = String.split_on_char '/' absolute in
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> go (match acc with _ :: tail -> tail | [] -> []) rest
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let rec find_git_root directory =
  if Sys.file_exists (Filename.concat directory ".git") then Some directory
  else
    let parent = Filename.dirname directory in
    if parent = directory then None else find_git_root parent

let resolve_destination ~session_directory ~home input =
  let input = String.trim input in
  let expanded = expand_home home input in
  let directory =
    normalize_path
      (if Filename.is_relative expanded then
         Filename.concat session_directory expanded
       else expanded)
  in
  if not (Sys.file_exists directory) then
    Error (Destination_not_found directory)
  else if not (Sys.is_directory directory) then
    Error (Destination_not_directory directory)
  else
    let project_directory =
      Option.value (find_git_root directory) ~default:directory
    in
    let subpath =
      if directory = project_directory then None
      else
        Some
          (String.sub directory
             (String.length project_directory + 1)
             (String.length directory - String.length project_directory - 1))
    in
    Ok
      {
        directory;
        workspace_id = None;
        project_id = Project_id.resolve directory;
        subpath;
      }

let move_payload location =
  Json.Object
    [
      ( "location",
        Json.Object [ ("directory", Json.String location.directory) ] );
      ("projectID", Json.String location.project_id);
    ]
  |> fun fields ->
  match location.subpath with
  | Some subpath -> (
      match fields with
      | Json.Object fields ->
          Json.Object (fields @ [ ("subpath", Json.String subpath) ])
      | other -> other)
  | None -> fields

let apply_move state ~session_id location =
  state.inbox :=
    List.filter
      (fun (item : inbox_item) ->
        not (item.session_id = session_id && item.kind = "move"))
      !(state.inbox);
  Hashtbl.replace state.locations session_id location
