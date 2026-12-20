(* Oracle stub for lib/session.ml: the record surface
   compaction_exec reads, with add_message / touch / history /
   count verbatim in behavior (history_cache dropped: it is
   unobservable past history equality). *)

type location = { directory : string; workspaceID : string option }

type revert = {
  messageID : string;
  snapshot : string option;
  files : Message.json list option;
}

type t = {
  id : string;
  mutable parentID : string option;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable title : string option;
  mutable location : location;
  mutable metadata : (string * Message.json) list option;
  mutable revert : revert option;
  mutable time_updated : int64;
  mutable time_busy : int64 option;
  mutable time_idle : int64 option;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
}

let default_agent = "build"

let make ~id ?parentID ?agent ?model ?title
    ?(location = { directory = "/work"; workspaceID = None }) ?metadata
    ?revert ?(time_updated = 0L) ?time_busy ?time_idle ?time_archived
    ?(messages = []) () =
  {
    id;
    parentID;
    agent;
    model;
    title;
    location;
    metadata;
    revert;
    time_updated;
    time_busy;
    time_idle;
    time_archived;
    messages_rev = List.rev messages;
  }

let id session = session.id

let touch session = session.time_updated <- Message.now_ms ()

let add_message session message =
  let id = Message.id message in
  if
    List.exists (fun existing -> Message.id existing = id) session.messages_rev
  then
    session.messages_rev <-
      List.map
        (fun existing ->
          if Message.id existing = id then message else existing)
        session.messages_rev
  else session.messages_rev <- message :: session.messages_rev;
  touch session;
  message

let history session = List.rev session.messages_rev

let count session = List.length session.messages_rev
