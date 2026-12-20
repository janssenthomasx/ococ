(* Mirror stub for lib/session.ml: the Session.t fields
   and operations Session_store exercises, with the real
   module's create defaults (global project, cwd
   location, scripted clock) and add_message
   replace-by-id semantics. *)

type location = { directory : string; workspaceID : string option }

type t = {
  id : string;
  parentID : string option;
  mutable projectID : string;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable cost : float;
  mutable title : string option;
  mutable location : location;
  mutable subpath : string option;
  mutable metadata : (string * Json.t) list option;
  mutable permissions : Json.t option;
  time_created : int64;
  mutable time_updated : int64;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
  mutable history_cache : (Message.t list * Message.t list) option;
}

let global_project_id = "global"

let create ?parentID ?(projectID = global_project_id) ?agent ?model
    ?(cost = 0.) ?title
    ?(location = { directory = !Message.cwd; workspaceID = None }) ?subpath
    ?metadata ?permissions ?time_created ?time_updated ?time_archived id =
  let now = Message.now_ms () in
  {
    id;
    parentID;
    projectID;
    agent;
    model;
    cost;
    title;
    location;
    subpath;
    metadata;
    permissions;
    time_created = Option.value time_created ~default:now;
    time_updated = Option.value time_updated ~default:now;
    time_archived;
    messages_rev = [];
    history_cache = None;
  }

let id session = session.id
let touch session = session.time_updated <- Message.now_ms ()

let add_message session message =
  let mid = Message.id message in
  if List.exists (fun existing -> Message.id existing = mid) session.messages_rev
  then
    session.messages_rev <-
      List.map
        (fun existing -> if Message.id existing = mid then message else existing)
        session.messages_rev
  else session.messages_rev <- message :: session.messages_rev;
  touch session;
  message

let history session =
  match session.history_cache with
  | Some (rev, cached) when rev == session.messages_rev -> cached
  | _ ->
      let cached = List.rev session.messages_rev in
      session.history_cache <- Some (session.messages_rev, cached);
      cached

let count session = List.length session.messages_rev
