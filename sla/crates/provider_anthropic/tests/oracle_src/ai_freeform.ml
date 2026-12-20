(* Stub of lib/ai_freeform.ml: the format type verbatim. *)

type format =
  | Text of string option (* field *)
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }

let format_type = function Text _ -> "text" | Lark _ -> "lark" | Regex _ -> "regex"

let format_field = function
  | Text field -> field
  | Lark { field; _ } -> field
  | Regex { field; _ } -> field
