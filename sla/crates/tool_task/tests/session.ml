(* Differential stub for lib/session.ml: the fields and functions
   tool_task/session_store touch. *)

type t = {
  id : string;
  parentID : string option;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable title : string option;
  mutable time_created : int64;
  mutable time_updated : int64;
  mutable messages_rev : Message.t list;
}

let create ?parentID ?agent ?model ?title ?time_created ?time_updated id =
  let now = Message.now_ms () in
  {
    id;
    parentID;
    agent;
    model;
    title;
    time_created = Option.value time_created ~default:now;
    time_updated = Option.value time_updated ~default:now;
    messages_rev = [];
  }

let touch session = session.time_updated <- Message.now_ms ()

let add_message session message =
  let id = Message.id message in
  if
    List.exists
      (fun existing -> Message.id existing = id)
      session.messages_rev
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
