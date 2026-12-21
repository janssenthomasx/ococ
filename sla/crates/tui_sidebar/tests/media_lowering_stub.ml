type attachment = { data : string; mime : string; source_uri : string option; source_inline : bool; stored_hash : string option; name : string option; description : string option; mention_text : string option; native : Message.json option }
type attachment_paths = (string * string) list
let string_field name fields = match List.assoc_opt name fields with Some (Message.String s)->Some s|_->None
let attachments_of_files ?paths:_ files = Option.value files ~default:[] |> List.filter_map (function Message.Object fields ->
  (match (string_field "mime" fields, string_field "uri" fields, string_field "data" fields) with
   | Some mime, uri, data -> Some { data=Option.value data ~default:""; mime; source_uri=uri; source_inline=(uri=None); stored_hash=None; name=string_field "name" fields; description=None; mention_text=string_field "mention" fields; native=None }
   | _ -> None) | _ -> None)
let stored_hashes messages = List.concat_map (function Message.User { files; _ } -> Option.value files ~default:[] |> List.filter_map (function Message.Object fields -> (match string_field "uri" fields with Some uri when String.length uri>6 && String.sub uri 0 6="media:" -> Some (String.sub uri 6 (String.length uri-6)) | _ -> None) | _ -> None) | _ -> []) messages
let user_attachment_content ?paths:_ files = List.map (fun f -> Ai_core.Content_part.Media { asset={ Ai_core.Media.source=Ai_core.Media.Base64 { data=f.data; media_type=f.mime }; media_type=f.mime }; filename=f.name; native=None }) files
let tool_content_parts content = List.map (function Message.ToolText { text } -> Ai_core.Content_part.Text text | Message.ToolFile { uri; mime; name } -> Ai_core.Content_part.Media { asset={ Ai_core.Media.source=Ai_core.Media.Url { url=uri; media_type=Some mime; expires_at=None }; media_type=mime }; filename=name; native=None }) content
let unsupported_history ~capabilities_input:_ ~provider:_ ~api:_ history = history
