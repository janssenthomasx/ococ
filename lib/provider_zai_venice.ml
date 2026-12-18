(* ZAI (chat/messages) and Venice chat protocol adapters, aligned with
   opencode packages/ai/src/protocols/zai-chat.ts, zai-messages.ts and
   venice-chat.ts, plus providers/zai.ts, zai-coding-plan.ts, venice.ts.
   Both are dialects over the shared OpenAI Chat / Anthropic Messages
   adapters; this module owns only the dialect differences. *)

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field

let set_field name value = function
  | Message.Object fields ->
      Message.Object
        ((name, value) :: List.filter (fun (k, _) -> k <> name) fields)
  | other -> other

let remove_field name = function
  | Message.Object fields ->
      Message.Object (List.filter (fun (k, _) -> k <> name) fields)
  | other -> other

let opt_set name value body =
  match value with None -> body | Some v -> set_field name v body

let bearer_headers api_key = [ ("authorization", "Bearer " ^ api_key) ]

(* ---------- ZAI identity ---------- *)

let zai_adapter = "zai-chat"
let zai_messages_adapter = "zai-messages"
let zai_provider = "zai"
let zai_coding_provider = "zai-coding-plan"
let zai_metadata_key = "zai"
let zai_env = "ZAI_API_KEY"
let zai_base_url = "https://api.z.ai/api/paas/v4"
let zai_coding_base_url = "https://api.z.ai/api/coding/paas/v4"
let zai_messages_base_url = "https://api.z.ai/api/anthropic/v1"
let zai_responses_base_url = "https://api.z.ai/api/v1"
let zai_chat_path = "/chat/completions"
let zai_messages_path = "/messages"
let zai_responses_path = "/responses"

(* compatibility: maxTokensField=max_tokens, reasoningField=
   reasoning_content, zaiToolStream=false; capabilities tools.strict=false *)
let zai_max_tokens_field = "max_tokens"
let zai_reasoning_field = "reasoning_content"

(* Tool streaming was introduced in GLM-4.6; later versions inherit.
   /(?:^|\/)glm-(\d+)(?:\.(\d+))?(?:-|$)/i *)
let supports_tool_streaming model_id =
  let s = String.lowercase_ascii model_id in
  let n = String.length s in
  let is_digit c = c >= '0' && c <= '9' in
  let rec find i =
    if i + 4 > n then None
    else if
      String.sub s i 4 = "glm-" && (i = 0 || s.[i - 1] = '/')
    then Some (i + 4)
    else find (i + 1)
  in
  match find 0 with
  | None -> false
  | Some start ->
      let rec digits i acc =
        if i < n && is_digit s.[i] then
          digits (i + 1) (acc * 10 + (Char.code s.[i] - Char.code '0'))
        else (i, acc)
      in
      let after_major, major = digits start 0 in
      if after_major = start then false
      else
        let after_minor, minor =
          if after_major < n && s.[after_major] = '.' then
            let j, m = digits (after_major + 1) 0 in
            if j = after_major + 1 then (after_major, None)
            else (j, Some m)
          else (after_major, None)
        in
        if after_minor < n && s.[after_minor] <> '-' then false
        else major > 4 || (major = 4 && Option.value minor ~default:0 >= 6)

type zai_thinking = { type_ : string option; clear_thinking : bool option }

type zai_chat_options = {
  reasoning_effort : string option;
  thinking : zai_thinking option;
  tool_stream : bool option;
  do_sample : bool option;
  response_format : string option;
  request_id : string option;
  user_id : string option;
}

let empty_zai_chat_options =
  {
    reasoning_effort = None;
    thinking = None;
    tool_stream = None;
    do_sample = None;
    response_format = None;
    request_id = None;
    user_id = None;
  }

let zai_native_keys =
  [
    "reasoningEffort";
    "thinking";
    "toolStream";
    "doSample";
    "responseFormat";
    "requestID";
    "userID";
  ]

let invalid message : ('a, Provider_openai.error) result =
  Error
    {
      Provider_openai.message;
      problem = "invalid-request";
      status = None;
      code = None; retry_after_ms = None; body = None; http = None; cause = None;
    }

let bool_opt name json =
  match field name json with
  | None -> Ok None
  | Some (Message.Bool b) -> Ok (Some b)
  | Some _ -> invalid (name ^ ": expected boolean")

let string_opt name json =
  match field name json with
  | None -> Ok None
  | Some (Message.String s) -> Ok (Some s)
  | Some _ -> invalid (name ^ ": expected string")

let ( let* ) = Result.bind

(* Validate native options like the original Schema decode: wrong-typed
   fields are InvalidRequest before execution. *)
let decode_zai_chat_options native =
  let native = Option.value native ~default:(Message.Object []) in
  let* reasoning_effort = string_opt "reasoningEffort" native in
  let* tool_stream = bool_opt "toolStream" native in
  let* do_sample = bool_opt "doSample" native in
  let* request_id = string_opt "requestID" native in
  let* user_id = string_opt "userID" native in
  let* thinking =
    match field "thinking" native with
    | None -> Ok None
    | Some t ->
        let* type_ = string_opt "type" t in
        let* clear_thinking = bool_opt "clear_thinking" t in
        Ok (Some { type_; clear_thinking })
  in
  let* response_format =
    match field "responseFormat" native with
    | None -> Ok None
    | Some rf -> string_opt "type" rf
  in
  Ok
    {
      reasoning_effort;
      thinking;
      tool_stream;
      do_sample;
      response_format;
      request_id;
      user_id;
    }

let merge_zai_chat_options base over =
  let pick a b = match b with Some _ -> b | None -> a in
  {
    reasoning_effort = pick base.reasoning_effort over.reasoning_effort;
    thinking =
      (match (base.thinking, over.thinking) with
       | Some b, Some o ->
           Some
             {
               type_ = pick b.type_ o.type_;
               clear_thinking = pick b.clear_thinking o.clear_thinking;
             }
       | b, o -> pick b o);
    tool_stream = pick base.tool_stream over.tool_stream;
    do_sample = pick base.do_sample over.do_sample;
    response_format = pick base.response_format over.response_format;
    request_id = pick base.request_id over.request_id;
    user_id = pick base.user_id over.user_id;
  }

type zai_message =
  | Chat_message of Provider_openai.message
  | Tool_file_result of {
      id : string;
      name : string;
      filename : string;
      mime : string;
      uri : string;
    }

let lower_zai_message = function
  | Chat_message m -> Provider_openai.lower_message m
  | Tool_file_result { filename; uri; _ } ->
      (* PDFs from tool results go as file parts on a user turn. *)
      obj
        [
          ("role", str "user");
          ( "content",
            Message.Array
              [
                obj
                  [
                    ("type", str "file");
                    ( "file",
                      obj
                        [
                          ("filename", str filename);
                          ("file_data", str uri);
                        ] );
                  ];
              ] );
        ]

let thinking_json t =
  let fields =
    Provider_openai.opt_field "type" (Option.map str t.type_) []
  in
  let fields =
    Provider_openai.opt_field "clear_thinking"
      (Option.map (fun b -> Message.Bool b) t.clear_thinking)
      fields
  in
  obj fields

let zai_chat_body ?(options = empty_zai_chat_options)
    (request : Provider_openai.request) messages =
  let base = Provider_openai.body request in
  let base =
    set_field "messages"
      (Message.Array (List.map lower_zai_message messages))
      base
  in
  (* maxTokensField = max_tokens; no store field. *)
  let base =
    match field "max_completion_tokens" base with
    | Some v -> set_field "max_tokens" v (remove_field "max_completion_tokens" base)
    | None -> base
  in
  let base = remove_field "store" base in
  let base =
    opt_set "reasoning_effort"
      (Option.map str options.reasoning_effort)
      base
  in
  let base =
    opt_set "thinking" (Option.map thinking_json options.thinking) base
  in
  let tool_stream =
    match options.tool_stream with
    | Some _ as v -> v
    | None ->
        if request.tools <> [] && supports_tool_streaming request.model then
          Some true
        else None
  in
  let base =
    opt_set "tool_stream"
      (Option.map (fun b -> Message.Bool b) tool_stream)
      base
  in
  let base =
    opt_set "do_sample"
      (Option.map (fun b -> Message.Bool b) options.do_sample)
      base
  in
  let base =
    opt_set "response_format"
      (Option.map (fun t -> obj [ ("type", str t) ]) options.response_format)
      base
  in
  let base = opt_set "request_id" (Option.map str options.request_id) base in
  opt_set "user_id" (Option.map str options.user_id) base

(* ---------- ZAI messages ---------- *)

type zai_messages_options = {
  effort : string option;
  thinking_type : string option;
}

let empty_zai_messages_options = { effort = None; thinking_type = None }
let zai_messages_native_keys = [ "effort"; "thinking" ]

let decode_zai_messages_options native =
  let native = Option.value native ~default:(Message.Object []) in
  let* effort = string_opt "effort" native in
  let* thinking_type =
    match field "thinking" native with
    | None -> Ok None
    | Some t -> string_opt "type" t
  in
  Ok { effort; thinking_type }

let zai_messages_headers api_key =
  bearer_headers api_key @ [ ("anthropic-version", "2023-06-01") ]

let zai_messages_body ?(options = empty_zai_messages_options)
    (request : Provider_anthropic.request) =
  (* Z.AI accepts enabled thinking without Anthropic's mandatory token
     budget: strip base thinking, re-add type only. Unsigned reasoning
     keeps signature "" (requireSignature=false). *)
  let base =
    Provider_anthropic.body { request with thinking = None }
  in
  let base =
    opt_set "thinking"
      (Option.map (fun t -> obj [ ("type", str t) ]) options.thinking_type)
      base
  in
  opt_set "output_config"
    (Option.map (fun e -> obj [ ("effort", str e) ]) options.effort)
    base

(* ---------- Venice identity ---------- *)

let venice_adapter = "venice-chat"
let venice_api_name = "chat-completions"
let venice_provider = "venice"
let venice_metadata_key = "venice"
let venice_env = "VENICE_API_KEY"
let venice_base_url = "https://api.venice.ai/api/v1"
let venice_path = "/chat/completions"
let venice_max_tokens_field = "max_completion_tokens"
(* capabilities: cache.affinity = true *)

let venice_url ?(base_url = venice_base_url) ?(query = []) () =
  let qs =
    match query with
    | [] -> ""
    | pairs ->
        "?"
        ^ String.concat "&"
            (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)
  in
  base_url ^ venice_path ^ qs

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

let empty_venice_options =
  {
    reasoning_effort = None;
    reasoning = None;
    parameters = empty_venice_parameters;
    prompt_cache_key = None;
    prompt_cache_retention = None;
    parallel_tool_calls = None;
    max_completion_tokens = None;
    max_tokens = None;
    min_p = None;
    repetition_penalty = None;
    stop_token_ids = None;
    logprobs = None;
    top_logprobs = None;
    max_temp = None;
    min_temp = None;
    response_format = None;
    user = None;
  }

let venice_native_keys =
  [
    "reasoningEffort";
    "reasoning";
    "veniceParameters";
    "promptCacheKey";
    "promptCacheRetention";
    "parallelToolCalls";
    "maxCompletionTokens";
    "maxTokens";
    "minP";
    "repetitionPenalty";
    "stopTokenIds";
    "logprobs";
    "topLogprobs";
    "maxTemp";
    "minTemp";
    "responseFormat";
    "user";
  ]

type venice_message =
  | Chat_message of Provider_openai.message
  | Assistant of {
      text : string;
      reasoning : string option;
      encrypted_reasoning : string option;
      reasoning_details : Message.json option;
      message_signature : string option;
      tool_calls : (Provider_openai.tool_call * string option) list;
    }

let lower_venice_message = function
  | Chat_message m -> Some (Provider_openai.lower_message m)
  | Assistant a ->
      if a.text = "" && a.tool_calls = [] && a.reasoning = None
         && a.encrypted_reasoning = None && a.reasoning_details = None
      then None (* empty intervening assistant messages are dropped *)
      else
        let fields =
          [
            ("role", str "assistant");
            ( "content",
              if a.text = "" && a.tool_calls <> [] then Message.Null
              else str a.text );
          ]
        in
        let fields =
          Provider_openai.opt_field "reasoning_content"
            (Option.map str
               (match a.encrypted_reasoning with
                | Some _ as v -> v
                | None -> a.reasoning))
            fields
        in
        let fields =
          Provider_openai.opt_field "reasoning_details" a.reasoning_details
            fields
        in
        let fields =
          Provider_openai.opt_field "thought_signature"
            (Option.map str a.message_signature)
            fields
        in
        let fields =
          if a.tool_calls = [] then fields
          else
            fields
            @ [
                ( "tool_calls",
                  Message.Array
                    (List.map
                       (fun ((call : Provider_openai.tool_call), signature) ->
                         let call_fields =
                           [
                             ("id", str call.id);
                             ("type", str "function");
                             ( "function",
                               obj
                                 [
                                   ("name", str call.name);
                                   ( "arguments",
                                     str
                                       (Provider_openai.json_to_string
                                          call.input) );
                                 ] );
                           ]
                         in
                         obj
                           (Provider_openai.opt_field "thought_signature"
                              (Option.map str signature)
                              call_fields))
                       a.tool_calls) );
              ]
        in
        Some (obj fields)

let venice_parameters_json p =
  let fields = [] in
  let add name value fields =
    Provider_openai.opt_field name value fields
  in
  let fields = add "enable_web_search" (Option.map str p.enable_web_search) fields in
  let fields =
    add "enable_web_scraping"
      (Option.map (fun b -> Message.Bool b) p.enable_web_scraping)
      fields
  in
  let fields =
    add "enable_web_citations"
      (Option.map (fun b -> Message.Bool b) p.enable_web_citations)
      fields
  in
  let fields =
    add "enable_x_search"
      (Option.map (fun b -> Message.Bool b) p.enable_x_search)
      fields
  in
  let fields =
    add "strip_thinking_response"
      (Option.map (fun b -> Message.Bool b) p.strip_thinking_response)
      fields
  in
  let fields =
    add "disable_thinking"
      (Option.map (fun b -> Message.Bool b) p.disable_thinking)
      fields
  in
  (* Match the previous Venice SDK default, not the gateway's prompt. *)
  let fields =
    add "include_venice_system_prompt"
      (Some
         (Message.Bool
            (Option.value p.include_venice_system_prompt ~default:false)))
      fields
  in
  let fields = add "character_slug" (Option.map str p.character_slug) fields in
  let fields =
    add "include_search_results_in_stream"
      (Option.map (fun b -> Message.Bool b) p.include_search_results_in_stream)
      fields
  in
  let fields =
    add "return_search_results_as_documents"
      (Option.map
         (fun b -> Message.Bool b)
         p.return_search_results_as_documents)
      fields
  in
  obj fields

let venice_body ?(options = empty_venice_options) ?affinity
    ?(cache_none = false) ?top_k ?disable_parallel_tool_use
    (request : Provider_openai.request) messages =
  let base = Provider_openai.body request in
  let base =
    set_field "messages"
      (Message.Array (List.filter_map lower_venice_message messages))
      base
  in
  let base = remove_field "store" base in
  let base = remove_field "reasoning_effort" base in
  let max_completion =
    match options.max_completion_tokens with
    | Some _ as v -> v
    | None -> (
        match options.max_tokens with
        | Some _ as v -> v
        | None -> request.max_tokens)
  in
  let base =
    opt_set "max_completion_tokens"
      (Option.map (fun i -> Message.Int i) max_completion)
      base
  in
  let reasoning =
    match (options.reasoning, options.reasoning_effort) with
    | r, None -> r
    | None, Some effort ->
        Some { effort = Some effort; enabled = None; summary = None }
    | Some r, Some effort -> Some { r with effort = Some effort }
  in
  let base =
    opt_set "reasoning"
      (Option.map
         (fun r ->
           let fields =
             Provider_openai.opt_field "effort" (Option.map str r.effort) []
           in
           let fields =
             Provider_openai.opt_field "enabled"
               (Option.map (fun b -> Message.Bool b) r.enabled)
               fields
           in
           obj
             (Provider_openai.opt_field "summary"
                (Option.map str r.summary)
                fields))
         reasoning)
      base
  in
  let base =
    set_field "venice_parameters" (venice_parameters_json options.parameters)
      base
  in
  let base =
    if cache_none then remove_field "prompt_cache_key" base
    else
      opt_set "prompt_cache_key"
        (Option.map str
           (match options.prompt_cache_key with
            | Some _ as v -> v
            | None -> affinity))
        base
  in
  let base =
    opt_set "prompt_cache_retention"
      (Option.map str options.prompt_cache_retention)
      base
  in
  let parallel =
    match options.parallel_tool_calls with
    | Some _ as v -> v
    | None -> Option.map not disable_parallel_tool_use
  in
  let base =
    opt_set "parallel_tool_calls"
      (Option.map (fun b -> Message.Bool b) parallel)
      base
  in
  let float_set name value body =
    opt_set name (Option.map (fun f -> Message.Float f) value) body
  in
  let base = float_set "min_p" options.min_p base in
  let base =
    opt_set "top_k" (Option.map (fun i -> Message.Int i) top_k) base
  in
  let base = float_set "repetition_penalty" options.repetition_penalty base in
  let base =
    opt_set "stop_token_ids"
      (Option.map
         (fun ids -> Message.Array (List.map (fun i -> Message.Int i) ids))
         options.stop_token_ids)
      base
  in
  let base =
    opt_set "logprobs"
      (Option.map (fun b -> Message.Bool b) options.logprobs)
      base
  in
  let base =
    opt_set "top_logprobs"
      (Option.map (fun i -> Message.Int i) options.top_logprobs)
      base
  in
  let base = float_set "max_temp" options.max_temp base in
  let base = float_set "min_temp" options.min_temp base in
  let base = opt_set "response_format" options.response_format base in
  opt_set "user" (Option.map str options.user) base

(* ---------- Venice stream parser ---------- *)

let encrypted_marker = "__ENCRYPTED_REASONING__"

type venice_parser = {
  shared : Provider_openai.parser;
  include_raw : bool;
  mutable pending : string;
  mutable reasoning_raw : string;
  mutable encrypted : bool;
  mutable signature : string option;
  tool_signatures : (string, string) Hashtbl.t;
  mutable detail_text : string;
  mutable detail_signature : string option;
  mutable detail_format : string option;
  mutable detail_index : int option;
  mutable detail_seen : bool;
  mutable usage_native : Message.json option;
}

let create_venice_parser ?(include_raw = false) () =
  {
    shared = Provider_openai.create_parser ~metadata_key:"venice" ();
    include_raw;
    pending = "";
    reasoning_raw = "";
    encrypted = false;
    signature = None;
    tool_signatures = Hashtbl.create 4;
    detail_text = "";
    detail_signature = None;
    detail_format = None;
    detail_index = None;
    detail_seen = false;
    usage_native = None;
  }

let find_sub haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    if i + ln > lh then None
    else if String.sub haystack i ln = needle then Some i
    else go (i + 1)
  in
  if ln = 0 then Some 0 else go 0

let ends_with s suffix =
  let ls = String.length s and lf = String.length suffix in
  ls >= lf && String.sub s (ls - lf) lf = suffix

let venice_native parser ?tool_id ?(reasoning_end = false) existing =
  let venice_fields = [] in
  let venice_fields =
    Provider_openai.opt_field "messageThoughtSignature"
      (Option.map str parser.signature)
      venice_fields
  in
  let venice_fields =
    match tool_id with
    | Some id -> (
        match Hashtbl.find_opt parser.tool_signatures id with
        | Some signature ->
            Provider_openai.opt_field "thoughtSignature" (Some (str signature))
              venice_fields
        | None -> venice_fields)
    | None -> venice_fields
  in
  let venice_fields =
    if reasoning_end && parser.encrypted then
      Provider_openai.opt_field "encryptedReasoningContent"
        (Some (str parser.reasoning_raw))
        venice_fields
    else venice_fields
  in
  let venice_fields =
    if reasoning_end && parser.detail_seen && not parser.encrypted then
      let detail =
        let fields =
          [
            ("type", str "reasoning.text");
            ("text", str parser.detail_text);
          ]
        in
        let fields =
          Provider_openai.opt_field "signature"
            (Option.map str parser.detail_signature)
            fields
        in
        let fields =
          Provider_openai.opt_field "format"
            (Option.map str parser.detail_format)
            fields
        in
        obj
          (Provider_openai.opt_field "index"
             (Option.map (fun i -> Message.Int i) parser.detail_index)
             fields)
      in
      Provider_openai.opt_field "reasoningDetails"
        (Some (Message.Array [ detail ]))
        venice_fields
    else venice_fields
  in
  if venice_fields = [] then existing
  else
    let existing = Option.value existing ~default:[] in
    Some
      (("venice", obj venice_fields)
       :: List.filter (fun (k, _) -> k <> "venice") existing)

let decorate_finish parser events =
  List.concat_map
    (fun event ->
      match event with
      | Turn.Reasoning_end r ->
          let delta =
            if parser.pending <> "" then
              [
                Turn.Reasoning_delta
                  { id = r.id; text = parser.pending; native = None };
              ]
            else []
          in
          parser.pending <- "";
          delta
          @ [
              Turn.Reasoning_end
                {
                  r with
                  native =
                    venice_native parser ~reasoning_end:true r.native;
                };
            ]
      | Turn.Text_end t ->
          [ Turn.Text_end { t with native = venice_native parser t.native } ]
      | Turn.Tool_call c ->
          [
            Turn.Tool_call
              {
                c with
                native = venice_native parser ~tool_id:c.id c.native;
              };
          ]
      | Turn.Tool_input_end t ->
          [
            Turn.Tool_input_end
              {
                t with
                native = venice_native parser ~tool_id:t.id t.native;
              };
          ]
      | Turn.Finish f ->
          let native =
            match parser.usage_native with
            | Some usage ->
                let existing = Option.value f.native ~default:[] in
                Some
                  (("venice", usage)
                   :: List.filter (fun (k, _) -> k <> "venice") existing)
            | None -> f.native
          in
          [ Turn.Finish { f with native } ]
      | other -> [ other ])
    events

let venice_finish_events parser =
  (* Opaque-only scalar reasoning still needs a canonical part. *)
  let prefix =
    if parser.encrypted && not parser.shared.reasoning_open then begin
      parser.shared.reasoning_open <- true;
      [ Turn.Reasoning_start { id = "reasoning-0"; native = None } ]
    end
    else []
  in
  match Provider_openai.finish_events parser.shared with
  | Ok events -> Ok (prefix @ decorate_finish parser events)
  | Error e -> Error e

let capture_details parser delta =
  match field "reasoning_details" delta with
  | Some (Message.Array items) ->
      List.iter
        (fun item ->
          if string_field "type" item = Some "reasoning.text" then begin
            parser.detail_seen <- true;
            parser.detail_text <-
              parser.detail_text
              ^ Option.value (string_field "text" item) ~default:"";
            (match string_field "signature" item with
             | Some _ as v -> parser.detail_signature <- v
             | None -> ());
            (match string_field "format" item with
             | Some _ as v -> parser.detail_format <- v
             | None -> ());
            match Provider_openai.int_field "index" item with
            | Some _ as v -> parser.detail_index <- v
            | None -> ()
          end)
        items
  | _ -> ()

let venice_step_inner parser payload =
  if payload = "[DONE]" then venice_finish_events parser
  else
    match Stream.Json.parse_opt payload with
    | None ->
        Error
          {
            Provider_openai.message = "Invalid venice-chat stream event";
            problem = "unknown";
            status = None;
            code = None; retry_after_ms = None; body = None; http = None; cause = None;
          }
    | Some json -> (
        match field "error" json with
        | Some (Message.String message) ->
            let issues =
              match field "issues" json with
              | Some (Message.Array items) ->
                  List.map
                    (fun item ->
                      let path =
                        match field "path" item with
                        | Some (Message.Array parts) ->
                            String.concat "."
                              (List.map
                                 (function
                                   | Message.String s -> s
                                   | Message.Int i -> string_of_int i
                                   | _ -> "")
                                 parts)
                        | _ -> ""
                      in
                      let msg =
                        Option.value (string_field "message" item) ~default:""
                      in
                      if path = "" then msg else path ^ ": " ^ msg)
                    items
              | _ -> []
            in
            Error
              (Provider_openai.classify
                 ~message:(String.concat "; " (message :: issues))
                 ~raw_body:payload ())
        | _ ->
            let choice =
              match field "choices" json with
              | Some (Message.Array (first :: _)) -> Some first
              | _ -> None
            in
            let delta =
              Option.bind choice (fun c -> field "delta" c)
              |> Option.value ~default:(Message.Object [])
            in
            capture_details parser delta;
            (match string_field "thought_signature" delta with
             | Some _ as v -> parser.signature <- v
             | None -> ());
            (match field "usage" json with
             | Some usage -> parser.usage_native <- Some usage
             | None -> ());
            let scalar =
              Option.value (string_field "reasoning_content" delta)
                ~default:""
            in
            let text = parser.pending ^ scalar in
            let marker = find_sub text encrypted_marker in
            let pending_len =
              if marker <> None || parser.encrypted then 0
              else
                let max_len =
                  min (String.length text)
                    (String.length encrypted_marker - 1)
                in
                let rec go len =
                  if len = 0 then 0
                  else if
                    ends_with text (String.sub encrypted_marker 0 len)
                  then len
                  else go (len - 1)
                in
                go max_len
            in
            let visible =
              if parser.encrypted then ""
              else
                match marker with
                | Some i -> String.sub text 0 i
                | None ->
                    String.sub text 0 (String.length text - pending_len)
            in
            (* Rewrite delta reasoning_content to the visible part and
               map cache_creation_input_tokens to cache_write_tokens. *)
            let delta' =
              if visible = "" then remove_field "reasoning_content" delta
              else set_field "reasoning_content" (str visible) delta
            in
            let json =
              match choice with
              | Some c ->
                  let choices =
                    match field "choices" json with
                    | Some (Message.Array (_ :: rest)) ->
                        Message.Array (set_field "delta" delta' c :: rest)
                    | other -> Option.value other ~default:(Message.Array [])
                  in
                  set_field "choices" choices json
              | None -> json
            in
            let json =
              match field "usage" json with
              | Some usage -> (
                  match field "prompt_tokens_details" usage with
                  | Some details
                    when field "cache_write_tokens" details = None -> (
                      match field "cache_creation_input_tokens" details with
                      | Some v ->
                          set_field "usage"
                            (set_field "prompt_tokens_details"
                               (set_field "cache_write_tokens" v details)
                               usage)
                            json
                      | None -> json)
                  | _ -> json)
              | None -> json
            in
            let payload' = Provider_openai.json_to_string json in
            (match Provider_openai.step parser.shared payload' with
             | Error e -> Error e
             | Ok events ->
                 (* Capture tool signatures after the shared step so
                    index-only deltas resolve to known tool ids. *)
                 (match field "tool_calls" delta with
                  | Some (Message.Array calls) ->
                      List.iter
                        (fun call ->
                          match string_field "thought_signature" call with
                          | Some signature ->
                              let id =
                                match string_field "id" call with
                                | Some _ as v -> v
                                | None -> (
                                    match
                                      Provider_openai.int_field "index" call
                                    with
                                    | Some index -> (
                                        match
                                          Hashtbl.find_opt
                                            parser.shared.tools index
                                        with
                                        | Some tool -> tool.id
                                        | None -> None)
                                    | None -> None)
                              in
                              (match id with
                               | Some id ->
                                   Hashtbl.replace parser.tool_signatures id
                                     signature
                               | None -> ())
                          | None -> ())
                        calls
                  | _ -> ());
                 parser.pending <-
                   (if pending_len = 0 then ""
                    else
                      String.sub text
                        (String.length text - pending_len)
                        pending_len);
                 parser.reasoning_raw <- parser.reasoning_raw ^ scalar;
                 parser.encrypted <- parser.encrypted || marker <> None;
                 Ok events))

let venice_step parser payload =
  Turn.with_raw parser.include_raw payload
    (venice_step_inner parser payload)

let venice_parse_sse ?include_raw body =
  let parser = create_venice_parser ?include_raw () in
  let payloads = Stream.parse_all ~include_done:true body in
  let rec go acc = function
    | [] ->
        if parser.shared.finished then Ok (List.rev acc)
        else
          (match venice_finish_events parser with
           | Ok events -> Ok (List.rev acc @ events)
           | Error e -> Error e)
    | payload :: rest -> (
        match venice_step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads

(* ZAI streams reuse the base parsers with the zai metadata key. *)
let zai_chat_parse_sse ?include_raw body =
  Provider_openai.parse_sse ~metadata_key:zai_metadata_key ?include_raw body

let zai_messages_parse_sse ?include_raw body =
  Provider_anthropic.parse_sse ~metadata_key:zai_metadata_key ?include_raw body
