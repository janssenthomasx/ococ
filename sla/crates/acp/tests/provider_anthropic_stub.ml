let adapter = "anthropic-messages"
let default_base_url = "https://api.anthropic.com/v1"
let path = "/messages"
type tool = Provider_openai.tool
type part = Ai_core.Content_part.t
type message =
  | System_update of string
  | Tools_update of { add : tool list; remove : string list; text : string option }
  | User of string | User_content of part list
  | Assistant of { text : string; thinking : string option; signature : string option; tool_calls : Provider_openai.tool_call list }
  | Tool_result of { id : string; content : string; is_error : bool }
  | Tool_result_content of { id : string; content : part list; is_error : bool }
  | Assistant_content of part list
  | Assistant_hosted of { calls : Provider_openai.tool_call list; results : (string * string * Message.json) list }
  | Assistant_compaction of { provider : string; text : string option }
  | Effort_update of string
type tool_choice = Auto | Any | Tool of string | None_choice
type thinking = Adaptive | Enabled of int | Disabled
type request = { provider : string; model : string; system : string list; messages : message list; tools : tool list; tool_choice : tool_choice option; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; stop_sequences : string list option; thinking : thinking option; native_thinking : Message.json option; block_binding_capability : bool option; native_context_management : Message.json option; metadata : Message.json option; service_tier : string option; output_effort : string option; speed : string option; container : Message.json option; inference_geo : string option; cache_control : Message.json option; output_format : Message.json option; system_updates : bool option; tool_updates : string list; cache_auto : bool; cache : Ai_core.Cache_policy.policy option; cache_explicit : Ai_core.Cache_policy.explicit option; cache_manual : Ai_core.Cache_policy.manual }
let default_request ?(provider="anthropic") ~model messages = { provider; model; system=[]; messages; tools=[]; tool_choice=None; max_tokens=None; temperature=None; top_p=None; top_k=None; stop_sequences=None; thinking=None; native_thinking=None; block_binding_capability=None; native_context_management=None; metadata=None; service_tier=None; output_effort=None; speed=None; container=None; inference_geo=None; cache_control=None; output_format=None; system_updates=None; tool_updates=[]; cache_auto=true; cache=None; cache_explicit=None; cache_manual=Ai_core.Cache_policy.empty_manual }
let required_betas ?existing _body = match existing with Some e when e <> "" -> "interleaved-thinking-2025-05-14," ^ e | _ -> "interleaved-thinking-2025-05-14"
let msg_kind = function System_update _->"system_update"|Tools_update _->"tools_update"|User _->"user"|User_content _->"user_content"|Assistant _->"assistant"|Tool_result _->"tool_result"|Tool_result_content _->"tool_result_content"|Assistant_content _->"assistant_content"|Assistant_hosted _->"hosted"|Assistant_compaction _->"compaction"|Effort_update _->"effort"
let body (r:request) = Message.Object (
  [("route",Message.String "anthropic");("provider",Message.String r.provider);("model",Message.String r.model);
   ("system",Message.Array (List.map (fun s->Message.String s) r.system));
   ("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));
   ("tools",Message.Array (List.map (fun (t:tool)->Message.String t.name) r.tools))]
  @ Provider_openai.opt_int "max_tokens" r.max_tokens @ Provider_openai.opt_float "temperature" r.temperature
  @ Provider_openai.opt_str "output_effort" r.output_effort
  @ (match r.thinking with None->[]|Some Adaptive->[("thinking",Message.String "adaptive")]|Some Disabled->[("thinking",Message.String "disabled")]|Some (Enabled n)->[("thinking",Message.String ("enabled:"^string_of_int n))]))

let headers = [ ("anthropic-version", "2023-06-01") ]

type parser = { metadata_key : string; include_raw : bool; mutable finished : bool }
let create_parser ?(metadata_key="anthropic") ?(include_raw=false) () = { metadata_key; include_raw; finished=false }
let sse_events = [ "message_start"; "message_delta"; "message_stop"; "content_block_start"; "content_block_delta"; "content_block_stop"; "ping"; "error"; "tool_use" ]
let step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="anthropic error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (if Provider_openai.contains_ci payload "message_stop" then p.finished <- true; Ok [ Turn.Text ("anthropic:" ^ payload) ])
let finish_events _p = Ok []
