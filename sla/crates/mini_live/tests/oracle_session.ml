type location = { directory : string; workspaceID : string option }
type t = { id : string; location : location; projectID : string; agent : string option;
  model : Message.model_ref option; mutable messages_rev : Message.t list }
let default_agent = "build"
let new_counter = ref 0
let reset_counters () = new_counter := 0
let create ?(directory="/work") ?agent ?model id =
  { id; location={directory; workspaceID=None}; projectID="global"; agent; model; messages_rev=[] }
let create_new ?projectID:_ ?location ?agent ?model () =
  incr new_counter;
  { id = "ses_new" ^ string_of_int !new_counter;
    location = Option.value location ~default:{directory="/work"; workspaceID=None};
    projectID="global"; agent; model; messages_rev=[] }
let id s = s.id
let add_message s m =
  if List.exists (fun e -> Message.id e = Message.id m) s.messages_rev then s
  else (s.messages_rev <- m :: s.messages_rev; s)
let history s = List.rev s.messages_rev
let count s = List.length s.messages_rev
