let adapter = "gemini"
let default_base_url = "https://generativelanguage.googleapis.com/v1beta"
let path model = "/models/" ^ model ^ ":streamGenerateContent?alt=sse"
type message = System of string | User of string | User_content of Ai_core.Content_part.t list | Assistant of { text : string; text_signature : string option; reasoning : string option; reasoning_signature : string option; tool_calls : tool_call list } | Tool_result of { id : string; name : string; content : string } | Tool_result_content of { id : string; name : string; content : Ai_core.Content_part.t list }
and tool_call = { id : string; name : string; input : Message.json; signature : string option }
type thinking_config = { thinking_budget : int option; include_thoughts : bool option; thinking_level : string option }
type options = { cached_content : string option; service_tier : string option; thinking_config : thinking_config option }
let default_options = { cached_content=None; service_tier=None; thinking_config=None }
type request = { provider : string; model : string; system : string list; messages : message list; tools : Provider_openai.tool list; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; frequency_penalty : float option; presence_penalty : float option; seed : int option; stop : string list option; options : options }
let default_request ~provider ~model messages = { provider; model; system=[]; messages; tools=[]; max_tokens=None; temperature=None; top_p=None; top_k=None; frequency_penalty=None; presence_penalty=None; seed=None; stop=None; options=default_options }
let msg_kind = function System _->"system"|User _->"user"|User_content _->"user_content"|Assistant _->"assistant"|Tool_result _->"tool_result"|Tool_result_content _->"tool_result_content"
let body (r:request) = Message.Object ([("route",Message.String "gemini");("provider",Message.String r.provider);("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:Provider_openai.tool)->Message.String t.name) r.tools))] @ Provider_openai.opt_int "max_tokens" r.max_tokens)
type parser = { metadata_key : string; route : string; include_raw : bool; mutable finished : bool }
let create_parser ?(metadata_key="google") ?(route="google/generate-content") ?(include_raw=false) () = { metadata_key; route; include_raw; finished=false }
let step p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="gemini error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else (p.finished <- true; Ok [ Turn.Text ("gemini:" ^ payload) ])
let next_request _p = None
let finish_events _p = [ Turn.Text "gemini:finish" ]
