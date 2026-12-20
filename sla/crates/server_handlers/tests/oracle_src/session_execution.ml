(* Oracle stub for Session_execution: scripted active/interrupted
   sets; every entry point logs to Host_log. is_owner is false
   (the oracle main thread never owns a drain), matching the SLA
   model. *)

let running : string list ref = ref []
let interrupted : string list ref = ref []
let deleted_hooks : (string -> unit) list ref = ref []
let settle_hooks : (string -> unit) list ref = ref []

let script_set_active ids = running := ids

let on_deleted hook = deleted_hooks := !deleted_hooks @ [ hook ]

let notify_deleted session_id =
  Host_log.log ("notify_deleted " ^ session_id);
  List.iter (fun hook -> try hook session_id with _ -> ()) !deleted_hooks

let on_settle_asks hook = settle_hooks := !settle_hooks @ [ hook ]

let settle_asks session_id =
  Host_log.log ("settle_asks " ^ session_id);
  List.iter (fun hook -> try hook session_id with _ -> ()) !settle_hooks

let begin_drain session_id =
  if List.mem session_id !running then false
  else begin
    interrupted := List.filter (fun id -> id <> session_id) !interrupted;
    running := !running @ [ session_id ];
    true
  end

let finish_drain session_id =
  running := List.filter (fun id -> id <> session_id) !running;
  interrupted := List.filter (fun id -> id <> session_id) !interrupted

let is_active session_id = List.mem session_id !running

let active () = !running

let await_idle session_id = Host_log.log ("await_idle " ^ session_id)

let interrupt session_id =
  Host_log.log ("interrupt " ^ session_id);
  if List.mem session_id !running then begin
    if not (List.mem session_id !interrupted) then
      interrupted := !interrupted @ [ session_id ];
    true
  end
  else false

let is_interrupted session_id = List.mem session_id !interrupted

let is_owner _session_id = false

type claim = Owned | Adopted | Reentry | Busy

let claim_drain session_id =
  if List.mem session_id !running then Busy
  else begin
    ignore (begin_drain session_id);
    Owned
  end
