let venice_adapter = "venice-chat"
let venice_base_url = "https://api.venice.ai/api/v1"
let venice_path = "/chat/completions"
let venice_env = "VENICE_API_KEY"
let venice_native_keys = [ "veniceParameters"; "reasoningEffort" ]
type venice_parameters = { enable_web_search : string option; enable_web_scraping : bool option; enable_web_citations : bool option; enable_x_search : bool option; strip_thinking_response : bool option; disable_thinking : bool option; include_venice_system_prompt : bool option; character_slug : string option; include_search_results_in_stream : bool option; return_search_results_as_documents : bool option }
let empty_venice_parameters = { enable_web_search=None; enable_web_scraping=None; enable_web_citations=None; enable_x_search=None; strip_thinking_response=None; disable_thinking=None; include_venice_system_prompt=None; character_slug=None; include_search_results_in_stream=None; return_search_results_as_documents=None }
type reasoning = { effort : string option; enabled : bool option; summary : string option }
type options = { reasoning_effort : string option; reasoning : reasoning option; parameters : venice_parameters; prompt_cache_key : string option; prompt_cache_retention : string option; parallel_tool_calls : bool option; max_completion_tokens : int option; max_tokens : int option; min_p : float option; repetition_penalty : float option; stop_token_ids : int list option; logprobs : bool option; top_logprobs : int option; max_temp : float option; min_temp : float option; response_format : Message.json option; user : string option }
let default_options = { reasoning_effort=None; reasoning=None; parameters=empty_venice_parameters; prompt_cache_key=None; prompt_cache_retention=None; parallel_tool_calls=None; max_completion_tokens=None; max_tokens=None; min_p=None; repetition_penalty=None; stop_token_ids=None; logprobs=None; top_logprobs=None; max_temp=None; min_temp=None; response_format=None; user=None }
type message = Chat_message of Provider_openai.message | Assistant of { text : string; reasoning : string option; encrypted_reasoning : string option; reasoning_details : Message.json option; message_signature : string option; tool_calls : (Provider_openai.tool_call * string option) list }
let venice_body ~options:_ ~affinity:_ ~cache_none:_ ?top_k:_ (base:Provider_openai.request) messages =
  Message.Object ([("route",Message.String "venice");("provider",Message.String base.provider);("model",Message.String base.model);("messages",Message.Array (List.map (fun _ -> Message.String "chat") messages));("tools",Message.Array (List.map (fun (t:Provider_openai.tool)->Message.String t.name) base.tools))] @ Provider_openai.opt_int "max_tokens" base.max_tokens @ Provider_openai.opt_float "temperature" base.temperature)
type parser = { include_raw : bool }
let create_venice_parser ?(include_raw=false) () = { include_raw }
let venice_step _p payload = if Provider_openai.contains_ci payload "\"error\"" then Error { Provider_openai.message="venice error frame"; problem="internal"; status=None; code=Some "frame_error"; retry_after_ms=None; body=None; http=None; cause=None } else Ok [ Turn.Text ("venice:" ^ payload) ]
let venice_finish_events _p : (Turn.event list, Provider_openai.error) result = Ok []
