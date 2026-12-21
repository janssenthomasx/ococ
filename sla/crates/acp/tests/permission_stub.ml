(* Stub face of lib/permission.ml: request/source/reply types and
   make_request, verbatim field surface acp uses. *)
type reply = Once | Always | Reject
type source = { message_id : string; id : string }
type request = {
  id : string; session_id : string; action : string;
  resources : string list; save : string list option;
  source : source option; message : string option; required : bool;
  metadata : (string * string) list;
  metadata_json : (string * Message.json) list option;
  tool_name : string option; tool_input : Message.json option;
  scope : string option; files : Message.json option;
}
let make_request ?(id = "per_stub") ?save ?source ?message ?scope
    ?(required = false) ?(metadata = []) ?metadata_json ?tool_name
    ?tool_input ?files ~session_id ~action ~resources () =
  { id; session_id; action; resources; save; source; message; required;
    metadata; metadata_json; tool_name; tool_input; scope; files }
