(* Scripted-face Provider_zai_venice (Venice surface). *)
let venice_adapter = "venice-chat"
let venice_env = "VENICE_API_KEY"
let venice_base_url = "https://api.venice.ai/api/v1"
let venice_path = "/chat/completions"

let venice_native_keys =
  [
    "reasoningEffort"; "reasoning"; "veniceParameters"; "promptCacheKey";
    "promptCacheRetention"; "parallelToolCalls"; "maxCompletionTokens";
    "maxTokens"; "minP"; "repetitionPenalty"; "stopTokenIds"; "logprobs";
    "topLogprobs"; "maxTemp"; "minTemp"; "responseFormat"; "user";
  ]

type venice_parameters = {
  enable_web_search : string option;
  enable_web_scraping : bool option;
  enable_web_citations : bool option;
  enable_x_search : bool option;
  strip_thinking_response : bool option;
  disable_thinking : bool option;
  include_venice_system_prompt : bool option;
  character_slug : string option;
  include_search_results_in_stream : bool option;
  return_search_results_as_documents : bool option;
}

let empty_venice_parameters =
  {
    enable_web_search = None;
    enable_web_scraping = None;
    enable_web_citations = None;
    enable_x_search = None;
    strip_thinking_response = None;
    disable_thinking = None;
    include_venice_system_prompt = None;
    character_slug = None;
    include_search_results_in_stream = None;
    return_search_results_as_documents = None;
  }

type venice_reasoning = {
  effort : string option;
  enabled : bool option;
  summary : string option;
}

type venice_options = {
  reasoning_effort : string option;
  reasoning : venice_reasoning option;
  parameters : venice_parameters;
  prompt_cache_key : string option;
  prompt_cache_retention : string option;
  parallel_tool_calls : bool option;
  max_completion_tokens : int option;
  max_tokens : int option;
  min_p : float option;
  repetition_penalty : float option;
  stop_token_ids : int list option;
  logprobs : bool option;
  top_logprobs : int option;
  max_temp : float option;
  min_temp : float option;
  response_format : Message.json option;
  user : string option;
}

let show_options o =
  "reasoning_effort=" ^ Rrlog.opt_s o.reasoning_effort ^ " reasoning="
  ^ (match o.reasoning with
     | None -> "-"
     | Some r ->
         Rrlog.opt_s r.effort ^ "/" ^ Rrlog.bool_opt_s r.enabled ^ "/"
         ^ Rrlog.opt_s r.summary)
  ^ " parameters={enable_web_search="
  ^ Rrlog.opt_s o.parameters.enable_web_search ^ " enable_web_scraping="
  ^ Rrlog.bool_opt_s o.parameters.enable_web_scraping
  ^ " enable_web_citations="
  ^ Rrlog.bool_opt_s o.parameters.enable_web_citations ^ " enable_x_search="
  ^ Rrlog.bool_opt_s o.parameters.enable_x_search
  ^ " strip_thinking_response="
  ^ Rrlog.bool_opt_s o.parameters.strip_thinking_response
  ^ " disable_thinking=" ^ Rrlog.bool_opt_s o.parameters.disable_thinking
  ^ " include_venice_system_prompt="
  ^ Rrlog.bool_opt_s o.parameters.include_venice_system_prompt
  ^ " character_slug=" ^ Rrlog.opt_s o.parameters.character_slug
  ^ " include_search_results_in_stream="
  ^ Rrlog.bool_opt_s o.parameters.include_search_results_in_stream
  ^ " return_search_results_as_documents="
  ^ Rrlog.bool_opt_s o.parameters.return_search_results_as_documents
  ^ "} prompt_cache_key=" ^ Rrlog.opt_s o.prompt_cache_key
  ^ " prompt_cache_retention=" ^ Rrlog.opt_s o.prompt_cache_retention
  ^ " parallel_tool_calls=" ^ Rrlog.bool_opt_s o.parallel_tool_calls
  ^ " max_completion_tokens=" ^ Rrlog.int_opt_s o.max_completion_tokens
  ^ " max_tokens=" ^ Rrlog.int_opt_s o.max_tokens ^ " min_p="
  ^ Rrlog.float_opt_s o.min_p ^ " repetition_penalty="
  ^ Rrlog.float_opt_s o.repetition_penalty ^ " stop_token_ids="
  ^ (match o.stop_token_ids with
     | None -> "-"
     | Some ids -> String.concat "," (List.map string_of_int ids))
  ^ " logprobs=" ^ Rrlog.bool_opt_s o.logprobs ^ " top_logprobs="
  ^ Rrlog.int_opt_s o.top_logprobs ^ " max_temp="
  ^ Rrlog.float_opt_s o.max_temp ^ " min_temp="
  ^ Rrlog.float_opt_s o.min_temp ^ " response_format="
  ^ Rrlog.json_opt_s o.response_format ^ " user=" ^ Rrlog.opt_s o.user

type venice_assistant = {
  text : string;
  reasoning : string option;
  encrypted_reasoning : string option;
  reasoning_details : Message.json option;
  message_signature : string option;
  tool_calls : (Provider_openai.tool_call * string option) list;
}

type venice_message =
  | Chat_message of Provider_openai.message
  | Assistant of venice_assistant

let show_message = function
  | Chat_message message ->
      "chat:" ^ Provider_openai.show_message message
  | Assistant a ->
      "assistant:" ^ Rrlog.esc a.text ^ ":" ^ Rrlog.opt_s a.reasoning ^ ":"
      ^ Rrlog.opt_s a.encrypted_reasoning ^ ":"
      ^ Rrlog.json_opt_s a.reasoning_details ^ ":"
      ^ Rrlog.opt_s a.message_signature ^ ":["
      ^ String.concat ","
          (List.map
             (fun (call, signature) ->
               Provider_openai.show_tool_call call ^ ":"
               ^ Rrlog.opt_s signature)
             a.tool_calls)
      ^ "]"

let messages_s messages =
  String.concat "," (List.map show_message messages)

let venice_body ?options ~affinity ~cache_none ?top_k request messages =
  Rrlog.logf
    "call.body.venice options={%s} affinity=%s cache_none=%s top_k=%s \
     request={%s} messages=[%s]"
    (match options with None -> "-" | Some o -> show_options o)
    (Rrlog.esc affinity) (Rrlog.bool_s cache_none)
    (Rrlog.int_opt_s top_k)
    (Provider_openai.show_request request)
    (messages_s messages);
  Rrlog.scripted_body "body.venice"
    (Rrlog.default_body "venice" request.model)

type parser = { include_raw : bool; mutable finished : bool }

let create_venice_parser ?(include_raw = false) () =
  Rrlog.logf "call.parser.venice.create include_raw=%s"
    (Rrlog.bool_s include_raw);
  { include_raw; finished = false }

let venice_step parser payload =
  Rrlog.logf "call.parser.venice.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.venice" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

let venice_finish_events parser =
  Rrlog.logf "call.parser.venice.finish finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, error, fin = Turn.scripted_step "finish.venice" [] in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events
