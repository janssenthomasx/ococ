(* Oracle stub for Push_sender: the session_info record the gap
   hooks carry, copied from lib/push_sender.ml. *)

type session_info = {
  id : string;
  parent_id : string option;
  title : string;
  directory : string;
  last_text : string option;
  last_message_id : string option;
  background : (string * int) list;
  subagent_running : bool;
}
