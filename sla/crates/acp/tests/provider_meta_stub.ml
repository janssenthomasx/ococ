let default_base_url = "https://api.meta.ai/v1"
let provider_id = "meta"
let env_var = "META_API_KEY"
let metadata_key = "meta"
let responses_adapter = "meta-responses"
let messages_adapter = "meta-messages"
let responses_path = "/responses"
let messages_path = "/messages"
let function_tool (t:Provider_openai.tool) = Message.Object [ ("type", Message.String "function"); ("name", Message.String t.name) ]
let responses_body (base:Provider_responses.request) tools : (Message.json, Provider_openai.error) result = Ok (Message.Object [ ("route", Message.String "meta-responses"); ("model", Message.String base.model); ("messages", Message.Array (List.map (fun m -> Message.String (Provider_openai.msg_kind m)) base.messages)); ("tools", Message.Array tools) ])
let messages_body ?effort:_ (base:Provider_anthropic.request) tools : (Message.json, Provider_openai.error) result = Ok (Message.Object [ ("route", Message.String "meta-messages"); ("model", Message.String base.model); ("messages", Message.Array (List.map (fun m -> Message.String (Provider_anthropic.msg_kind m)) base.messages)); ("tools", Message.Array tools) ])
type parser = { include_raw : bool; custom_tools : string list; inner : inner }
and inner = { mutable finished : bool }
let create_parser ?(include_raw=false) ?(custom_tools=[]) () = { include_raw; custom_tools; inner={ finished=false } }
let step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="meta error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (p.inner.finished <- true; Ok [ Turn.Text ("meta:" ^ payload) ])
type messages_parser = { include_raw : bool; mutable finished : bool }
let create_messages_parser ?(include_raw=false) () = { include_raw; finished=false }
let messages_step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="meta messages error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (p.finished <- true; Ok [ Turn.Text ("meta-messages:" ^ payload) ])
let messages_finished p = p.finished
