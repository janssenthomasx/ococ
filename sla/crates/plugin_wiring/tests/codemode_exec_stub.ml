(* Mirror stub for lib/codemode_exec.ml (hooks surface). *)

type diagnostic = {
  kind : string;
  message : string;
  line : int option;
  column : int option;
  suggestions : string list;
}

let diagnostic ?line ?column ?(suggestions = []) kind message =
  { kind; message; line; column; suggestions }

type call_result =
  | Success_result of Message.json
  | Failure_result of diagnostic
  | Interrupted_result

type tool_invocation = { name : string; input : Message.json; key : string }

type extension_invocation = {
  extension : string;
  name : string;
  args : Message.json list;
  key : string;
}

type hooks = {
  tool_before : (tool_invocation -> (unit, string) result) option;
  tool_after : (tool_invocation -> call_result -> unit) option;
  extension_before : (extension_invocation -> (unit, string) result) option;
  extension_after : (extension_invocation -> call_result -> unit) option;
}

let no_hooks =
  {
    tool_before = None;
    tool_after = None;
    extension_before = None;
    extension_after = None;
  }
