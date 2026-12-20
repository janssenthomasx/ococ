(* Mirror stub for lib/ai_freeform.ml (format surface). *)

type format =
  | Text of string option
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }

let format_type = function Text _ -> "text" | Lark _ -> "lark" | Regex _ -> "regex"

let format_field = function
  | Text field -> field
  | Lark { field; _ } -> field
  | Regex { field; _ } -> field

let format_of_json = function
  | Json.Object _ as json -> (
      let field =
        match Json.find "field" json with
        | Some (Json.String field) -> Some field
        | _ -> None
      in
      match Json.find "type" json with
      | Some (Json.String "text") -> Some (Text field)
      | Some (Json.String "lark") -> (
          match Json.find "grammar" json with
          | Some (Json.String grammar) -> Some (Lark { grammar; field })
          | _ -> None)
      | Some (Json.String "regex") -> (
          match Json.find "pattern" json with
          | Some (Json.String pattern) -> Some (Regex { pattern; field })
          | _ -> None)
      | _ -> None)
  | _ -> None
