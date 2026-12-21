type location = { directory : string; workspaceID : string option }
type tokens = { input : int; output : int; reasoning : int; cache_read : int; cache_write : int }
let zero_tokens = { input=0; output=0; reasoning=0; cache_read=0; cache_write=0 }
type fork_info = { sessionID : string; boundary_type : string; boundary_messageID : string }
type t = {
  id : string; parentID : string option; mutable fork : fork_info option;
  mutable projectID : string; mutable location : location; mutable subpath : string option;
  mutable title : string option; mutable agent : string option;
  mutable model : Message.model_ref option; mutable metadata : (string * Json.t) list option;
  mutable permissions : Json.t option; mutable time_archived : int64 option;
  time_created : int64; mutable time_updated : int64; mutable cwd_value : string;
  mutable messages : Message.t list; mutable closed : bool;
}
let id session = session.id
let cwd session = session.cwd_value
let set_cwd session value = session.cwd_value <- value
let touch session = session.time_updated <- Message.now_ms ()
let history session = session.messages
let count session = List.length session.messages
let add_message session message = session.messages <- session.messages @ [message]; message
let replace_message session _id message = message
let switch_model session _model = true
let make ~id ~directory = { id; parentID=None; fork=None; projectID=""; location={directory; workspaceID=None}; subpath=None; title=None; agent=None; model=None; metadata=None; permissions=None; time_archived=None; time_created=1700000000000L; time_updated=1700000000000L; cwd_value=directory; messages=[]; closed=false }
let create_new ~location () = make ~id:"ses_1" ~directory:location.directory
