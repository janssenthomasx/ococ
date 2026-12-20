(* Ai_freeform stub: the format type and format_of_json of
   lib/ai_freeform.ml (the meta_freeform read-through). *)

type format =
  | Text of string option
  | Lark of { grammar : string; field : string option }
  | Regex of { pattern : string; field : string option }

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
