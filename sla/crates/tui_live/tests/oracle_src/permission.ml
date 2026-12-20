(* Verbatim type subset of lib/permission.ml (the fields and
   constructors lib/tui_live.ml and the oracle driver observe). *)

type effect = Allow | Deny | Ask

type rule = { action : string; resource : string; effect : effect }

type ruleset = rule list

type reply = Once | Always | Reject

let reply_to_string = function
  | Once -> "once"
  | Always -> "always"
  | Reject -> "reject"

type source = { message_id : string; id : string }

type request = {
  id : string;
  session_id : string;
  action : string;
  resources : string list;
  save : string list option;
  source : source option;
  message : string option;
  required : bool;
  metadata : (string * string) list;
  metadata_json : (string * Message.json) list option;
  tool_name : string option;
  tool_input : Message.json option;
  scope : string option;
  files : Message.json option;
}
