(* Stub for the api_with oracle: only the two Ai_http_runtime
   functions lib/ai_loop.ml references, copied verbatim from
   lib/ai_http_runtime.ml (tool result values section). The
   full module pulls Provider_transport and the HTTP stack,
   which the api_with differential never exercises. *)

let is_content = function
  | Json.Object fields -> (
      match List.assoc_opt "type" fields with
      | Some (Json.String "text") -> (
          match List.assoc_opt "text" fields with
          | Some (Json.String _) -> true
          | _ -> false)
      | Some (Json.String "file") -> (
          match (List.assoc_opt "uri" fields, List.assoc_opt "mime" fields) with
          | Some (Json.String _), Some (Json.String _) -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

let is_tool_result_value = function
  | Json.Object fields -> (
      match (List.assoc_opt "type" fields, List.assoc_opt "value" fields) with
      | Some (Json.String ("json" | "text" | "error")), Some _ -> true
      | Some (Json.String "content"), Some (Json.Array items) ->
          List.for_all is_content items
      | _ -> false)
  | _ -> false

let default_tool_result_value value =
  match value with
  | Json.String _ -> Json.Object [ ("type", Json.String "text"); ("value", value) ]
  | _ -> Json.Object [ ("type", Json.String "json"); ("value", value) ]
