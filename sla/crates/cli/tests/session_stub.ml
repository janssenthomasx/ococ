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
  time_created : int64; mutable time_updated : int64; mutable time_busy : int64 option; mutable cwd_value : string;
  mutable messages : Message.t list; mutable closed : bool; mutable cost : float;
}
let id session = session.id
let cwd session = Some (session.cwd_value, "local")
let set_cwd session value = session.cwd_value <- (match value with Some (path, _) -> path | None -> "")
let touch session = session.time_updated <- Message.now_ms ()
let history session = session.messages
let count session = List.length session.messages
let add_message session message = session.messages <- session.messages @ [message]; message
let replace_message session _id message = message
let switch_model session _model = true
let make ~id ~directory = { id; parentID=None; fork=None; projectID=""; location={directory; workspaceID=None}; subpath=None; title=None; agent=None; model=None; metadata=None; permissions=None; time_archived=None; time_created=1700000000000L; time_updated=1700000000000L; time_busy=None; cwd_value=directory; messages=[]; closed=false; cost=0. }
let create_new ?location ?projectID:_ ?subpath () = make ~id:"ses_1" ~directory:(match location with Some loc -> loc.directory | None -> "/")
let is_exact_root_fallback _session = false
let record_turn_failure ~agent:_ ~model:_ ?error:_ _session _message = ()

let create ?location ?projectID:_ ?title:_ ?time_created:_ ?time_updated:_ id = make ~id ~directory:(match location with Some loc -> loc.directory | None -> "/")
let create_new ?location ?projectID:_ ?subpath () = make ~id:"ses_1" ~directory:(match location with Some loc -> loc.directory | None -> "/")

let add_user _session _text = ()

let replace_message _session _message = ()
let add_assistant ~agent:_ ~model:_ _session _text = ()
