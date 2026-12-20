(* Mirror stub for lib/ai_freeform.ml: the format type verbatim
   (Provider_openai.tool carries it; provider_mistral never
   reads it). *)

type format =
  | Text of string option
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }
