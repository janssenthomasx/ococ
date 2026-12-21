type value = Json of Message.json | Closure of string | Builtin of string | Response of string
exception Eval_error of string
let looks_like_ocaml _code = false
let parse _code = ()
type context = {
  call_tool : string -> Message.json -> (Message.json, string) result;
  search : Message.json -> Message.json;
  inputs : (string * Message.json) list;
  session_id : string;
  log : string -> unit;
  extensions : string list;
  host_call : string -> Message.json list -> (Message.json, string) result;
  bindings : (string * value) list;
  directory : string;
}
let run_with_bindings _ctx _code = (Error "stub", [])
