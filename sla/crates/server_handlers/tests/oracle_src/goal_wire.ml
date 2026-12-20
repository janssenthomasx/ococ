(* Oracle stub for Goal_wire: scripted execute_server_command
   (the goal command name is "goal", lib/goal.ml) and a logged
   notify_deleted. *)

let script_present : bool ref = ref false
let script_result : (bool, string) result ref = ref (Ok false)

let notify_deleted session_id =
  Host_log.log ("goal_notify_deleted " ^ session_id)

let execute_server_command ~session_id:_ ~name ~text:_ ~payload:_ =
  if !script_present && name = "goal" then begin
    Host_log.log ("goal_execute " ^ name);
    Some !script_result
  end
  else None
