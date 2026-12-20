(* Stub: lib/session.ml surface tool_namespace_wire uses. Record
   fields and create/touch/history mirror the real module (history
   is messages in insertion order; the real history_cache is
   unobservable). *)

type location = { directory : string; workspaceID : string option }

type fork = {
  sessionID : string;
  boundary_type : string;
  boundary_messageID : string;
}

type revert = {
  messageID : string;
  partID : string option;
  snapshot : string option;
  files : Json.t list option;
}

type tokens = {
  input : int;
  output : int;
  reasoning : int;
  cache_read : int;
  cache_write : int;
}

let zero_tokens =
  { input = 0; output = 0; reasoning = 0; cache_read = 0; cache_write = 0 }

type t = {
  id : string;
  parentID : string option;
  mutable fork : fork option;
  mutable projectID : string;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable cost : float;
  mutable tokens : tokens;
  mutable outcome : string option;
  mutable title : string option;
  mutable location : location;
  mutable subpath : string option;
  mutable metadata : (string * Json.t) list option;
  mutable permissions : Json.t option;
  mutable revert : revert option;
  time_created : int64;
  mutable time_updated : int64;
  mutable time_busy : int64 option;
  mutable time_idle : int64 option;
  mutable time_viewed : int64 option;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
  mutable history_cache : (Message.t list * Message.t list) option;
}

let default_agent = "build"
let global_project_id = "global"

let create ?parentID ?fork ?(projectID = global_project_id) ?agent ?model
    ?(cost = 0.) ?(tokens = zero_tokens) ?outcome ?title
    ?(location = { directory = Sys.getcwd (); workspaceID = None }) ?subpath
    ?metadata ?permissions ?revert ?time_created ?time_updated ?time_busy
    ?time_idle ?time_viewed ?time_archived id =
  let now = Message.now_ms () in
  {
    id;
    parentID;
    fork;
    projectID;
    agent;
    model;
    cost;
    tokens;
    outcome;
    title;
    location;
    subpath;
    metadata;
    permissions;
    revert;
    time_created = Option.value time_created ~default:now;
    time_updated = Option.value time_updated ~default:now;
    time_busy;
    time_idle;
    time_viewed;
    time_archived;
    messages_rev = [];
    history_cache = None;
  }

let id session = session.id

let touch session = session.time_updated <- Message.now_ms ()

let add_message session message =
  session.messages_rev <- message :: session.messages_rev;
  session.history_cache <- None

let history session =
  match session.history_cache with
  | Some (rev, cached) when rev == session.messages_rev -> cached
  | _ ->
      let cached = List.rev session.messages_rev in
      session.history_cache <- Some (session.messages_rev, cached);
      cached
