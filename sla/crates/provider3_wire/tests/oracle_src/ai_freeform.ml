(* Stub of lib/ai_freeform.ml: the format type verbatim. *)

type format =
  | Text of string option
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }
