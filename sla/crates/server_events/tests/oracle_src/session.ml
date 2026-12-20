(* Session stub: the fields server_events reads. *)
type location = { directory : string; workspaceID : string option }
type revert = { messageID : string }

type t = {
  id : string;
  parentID : string option;
  mutable agent : string option;
  mutable model : Message.model_ref option;
  mutable title : string option;
  mutable location : location;
  mutable subpath : string option;
  mutable revert : revert option;
  mutable time_archived : int64 option;
  mutable messages_rev : Message.t list;
}

let make id =
  {
    id;
    parentID = None;
    agent = None;
    model = None;
    title = None;
    location = { directory = "/work"; workspaceID = None };
    subpath = None;
    revert = None;
    time_archived = None;
    messages_rev = [];
  }
