(* Mirror stub for Session: the record surface
   codemode_agents_wire touches (id/parentID/agent/model/title/
   metadata/permissions/messages), with add_message idempotent
   by message id and history in chronological order, matching
   lib/session.ml semantics for these operations. *)

type t = {
  id : string;
  parentID : string option;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable title : string option;
  mutable metadata : (string * Json.t) list option;
  mutable permissions : Json.t option;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
}

let create ?parentID ?agent ?model ?title ?metadata ?permissions
    ?time_archived id =
  {
    id;
    parentID;
    agent;
    model;
    title;
    metadata;
    permissions;
    time_archived;
    messages_rev = [];
  }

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
  message

let history session = List.rev session.messages_rev
