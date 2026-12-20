(* Mirror stub for lib/ai_freeform.ml format type. *)

type format =
  | Text of string option
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }
