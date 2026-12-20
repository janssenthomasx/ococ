type t = (string, Session.t) Hashtbl.t

let create () = Hashtbl.create 8
let add store session = Hashtbl.replace store session.Session.id session

let trace_nodeep = ref false

let get store session_id =
  if !trace_nodeep then Trace.add ("goal_admit|nodeep|" ^ session_id);
  Hashtbl.find_opt store session_id

let find_message_owner store message_id =
  Hashtbl.fold
    (fun _ session acc ->
      match acc with
      | Some _ -> acc
      | None ->
          if
            List.exists
              (fun m -> Message.id m = message_id)
              session.Session.messages_rev
          then Some session.Session.id
          else None)
    store None
