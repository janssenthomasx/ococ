let google_adapter = "google-interactions"
let google_default_base_url = "https://generativelanguage.googleapis.com/v1beta"
let google_path = "/interactions"
let google_native_keys = [ "previousInteractionId"; "store"; "thinkingLevel"; "thinkingSummaries"; "serviceTier"; "safetySettings" ]
let continuation_status = "requires_continuation"
let max_stream_reconnects_without_progress = 3
type error = { message : string; problem : string; status : int option; code : string option; retry_after_ms : int option; body : string option; http : Provider_error.http_context option; cause : string option }
type part = Text_part of string | Reasoning_part of { text : string; signature : string option } | Tool_call_part of { id : string; name : string; input : Message.json; signature : string option } | Tool_result_part of tool_result_part
and tool_result_content = Text_content of string | Media_content of string
and tool_result = Text_result of string | Content_result of tool_result_content list | Error_result of string
and tool_result_part = { id : string; name : string; result : tool_result; provider_executed : bool; native_item : Message.json option }
type message = System of string | User of string | User_content of Ai_core.Content_part.t list | Assistant of part list | Tool of part list
type tool = { name : string; description : string; input_schema : Message.json; native : Message.json option }
let tool ?native ~name ~description input_schema = { name; description; input_schema; native }
let user_text text = User text
let system_text text = System text
let user_of_canonical parts = User_content parts
let media_of_asset ?filename:_ _asset = "media"
type options = { previous_interaction_id : string option; store : bool option; thinking_level : string option; thinking_summaries : string option; service_tier : string option; safety_settings : (string*string) list option }
type request = { provider : string; model : string; system : string list; messages : message list; tools : tool list; options : options; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; frequency_penalty : float option; presence_penalty : float option; seed : int option; stop : string list option; system_updates : bool }
let default_options = { previous_interaction_id=None; store=None; thinking_level=None; thinking_summaries=None; service_tier=None; safety_settings=None }
let default_google_request ~provider ~model messages = { provider; model; system=[]; messages; tools=[]; options=default_options; max_tokens=None; temperature=None; top_p=None; top_k=None; frequency_penalty=None; presence_penalty=None; seed=None; stop=None; system_updates=false }
let msg_kind = function System _->"system"|User _->"user"|User_content _->"user_content"|Assistant _->"assistant"|Tool _->"tool"
let google_body (r:request) : (Message.json, error) result = Ok (Message.Object ([("route",Message.String "google-interactions");("provider",Message.String r.provider);("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:tool)->Message.String t.name) r.tools))] @ Provider_openai.opt_int "max_tokens" r.max_tokens))
type parser = { metadata_key : string; route : string; include_raw : bool; mutable finished : bool }
let create_google_parser ?(metadata_key="google") ?(route="google/interactions") ?(include_raw=false) () = { metadata_key; route; include_raw; finished=false }
let google_step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { message="google error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (p.finished <- true; Ok [ Turn.Text ("google:" ^ payload) ])
let google_next_request _p = []
let event_error _adapter message payload = { message; body=Some payload; problem="invalid-output"; status=None; code=None; retry_after_ms=None; http=None; cause=None }
