(* Mirror stub for lib/turn.ml: finish reasons/details and
   the result record fields lib/tool_loop.ml reads
   (content, finish.reason, invalid). See G340. *)

type finish_reason =
  | Stop
  | Length
  | Tool_calls
  | Content_filter
  | Error
  | Unknown

type finish_details = {
  reason : finish_reason;
  detail : string option;
  raw : string option;
}

type result = {
  content : Message.assistant_content list;
  finish : finish_details;
  invalid : (string * string * string) list;
}
