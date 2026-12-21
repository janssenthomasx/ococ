module Json = struct
  let parse_opt text = match Json.parse text with Ok (Json.Object fields) -> Some (Message.Object (List.map (fun (k,v) -> (k, match v with Json.String s -> Message.String s | Json.Bool b -> Message.Bool b | Json.Number t -> (match int_of_string_opt t with Some i -> Message.Int i | None -> Message.Float (Option.value (float_of_string_opt t) ~default:0.)) | Json.Null -> Message.Null | Json.Array _ -> Message.Array [] | Json.Object _ -> Message.Object [])) fields)) | _ -> None
end
let done_terminal payload = payload = "[DONE]"
let never_terminal _payload = false
let responses_terminal payload = Provider_openai.contains_ci payload "response.completed" || Provider_openai.contains_ci payload "response.failed"
let google_interactions_terminal payload = Provider_openai.contains_ci payload "\"completed\""
