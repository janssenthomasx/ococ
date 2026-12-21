(* Scripted-face Stream: Json.parse_opt over the real Json
   parser + Message conversion; terminal predicates are the
   real lib/stream.ml logic. *)

module Json = struct
  let parse_opt input = Rrlog.parse_message_json input
end

let string_field name json = Provider_openai.string_field name json

let done_terminal payload = payload = "[DONE]"

let responses_terminal payload =
  match Json.parse_opt payload with
  | Some json -> (
      match string_field "type" json with
      | Some type_ ->
          List.mem type_
            [ "error"; "response.completed"; "response.incomplete";
              "response.failed" ]
      | None -> false)
  | None -> false

let google_interactions_terminal payload =
  match Json.parse_opt payload with
  | Some json ->
      string_field "event_type" json = Some "interaction.completed"
      &&
      let status =
        match json with
        | Message.Object fields -> (
            match List.assoc_opt "interaction" fields with
            | Some interaction -> string_field "status" interaction
            | None -> None)
        | _ -> None
      in
      status <> Some "requires_continuation"
  | None -> false

let never_terminal _payload = false
