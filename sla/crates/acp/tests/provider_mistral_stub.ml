let adapter = "mistral-chat"
let default_base_url = "https://api.mistral.ai/v1"
let path = "/chat/completions"
let native_keys = [ "safePrompt"; "documentImageLimit"; "documentPageLimit"; "parallelToolCalls"; "reasoningEffort"; "promptMode"; "promptCacheKey" ]
type tool = Provider_openai.tool
type tool_call = Provider_openai.tool_call
type user_part = Text of string | Media of { media_type : string; source : string }
type assistant_part = AText of string | AReasoning of { text : string; native_thinking : Message.json option } | ATool_call of tool_call | AMedia of { media_type : string; source : string }
type tool_content_item = CText of string | CFile of { mime : string; uri : string; name : string option }
type tool_result = { id : string; name : string; result : [ `Json of Message.json | `Content of tool_content_item list ] }
type message = System of string | User of user_part list | Assistant of assistant_part list | Tool_results of tool_result list
type options = { safe_prompt : bool option; document_image_limit : float option; document_page_limit : float option; parallel_tool_calls : bool option; reasoning_effort : string option; prompt_mode_reasoning : bool; prompt_cache_key : string option }
let default_options = { safe_prompt=None; document_image_limit=None; document_page_limit=None; parallel_tool_calls=None; reasoning_effort=None; prompt_mode_reasoning=false; prompt_cache_key=None }
type request = { provider : string; model : string; system : string list; messages : message list; tools : tool list; tool_choice : Provider_openai.tool_choice option; disable_parallel_tool_use : bool; affinity : string option; cache_none : bool; cache_affinity : bool option; max_tokens : int option; temperature : float option; top_p : float option; frequency_penalty : float option; presence_penalty : float option; seed : int option; stop : string list option; options : options }
let default_request ~provider ~model messages = { provider; model; system=[]; messages; tools=[]; tool_choice=None; disable_parallel_tool_use=false; affinity=None; cache_none=false; cache_affinity=None; max_tokens=None; temperature=None; top_p=None; frequency_penalty=None; presence_penalty=None; seed=None; stop=None; options=default_options }
let user_of_canonical parts = User (List.map (function Ai_core.Content_part.Text t -> Text t | Ai_core.Content_part.Media { asset; _ } -> Media { media_type = asset.media_type; source = "" }) parts)
let msg_kind = function System _->"system"|User _->"user"|Assistant _->"assistant"|Tool_results _->"tool_results"
let body (r:request) = Ok (Message.Object ([("route",Message.String "mistral");("provider",Message.String r.provider);("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:tool)->Message.String t.name) r.tools))] @ Provider_openai.opt_int "max_tokens" r.max_tokens @ Provider_openai.opt_str "affinity" r.affinity @ [("cache_none",Message.Bool r.cache_none)] @ Provider_openai.opt_str "reasoning_effort" r.options.reasoning_effort))
type parser = { include_raw : bool }
let create_parser ?(include_raw=false) () = { include_raw }
let step _p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="mistral error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else Ok [ Turn.Text ("mistral:" ^ payload) ]
let finish_events _p = Ok []
