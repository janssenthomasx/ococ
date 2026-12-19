(* Alibaba Model Studio protocol family, aligned with opencode
   packages/ai/src/protocols/alibaba-chat.ts (adapter "alibaba-chat",
   OpenAI Chat dialect), alibaba-messages.ts ("alibaba-messages",
   Anthropic Messages dialect) and alibaba-responses.ts
   ("alibaba-responses", Open Responses dialect), plus
   packages/ai/src/providers/alibaba.ts (regions, workspace hosts,
   base URL placement, DASHSCOPE_API_KEY / ALIBABA_API_KEY auth,
   hosted web_search / web_extractor / code_interpreter tools).
   Unit cases ported from packages/ai/test/provider/alibaba.test.ts. *)

let provider_id = "alibaba"
let chat_adapter = "alibaba-chat"
let messages_adapter = "alibaba-messages"
let responses_adapter = "alibaba-responses"
let responses_name = "Alibaba Responses"
let chat_api_name = "chat-completions"
let messages_api_name = "messages"
let responses_api_name = "responses"
let chat_path = Provider_openai.path
let messages_path = Provider_anthropic.path
let responses_path = Provider_responses.path
let env_keys = [ "DASHSCOPE_API_KEY"; "ALIBABA_API_KEY" ]

(* AlibabaChat.compatibility / capabilities *)
let max_tokens_field = "max_completion_tokens"
let reasoning_field = "reasoning_content"
let zai_tool_stream = false
let tools_strict = false

(* Qwen models cache explicitly on system + messages breakpoints
   (cache-policy QWEN); other models take the plain capabilities. *)
let cache_targets model_id =
  let id = String.lowercase_ascii model_id in
  if String.length id >= 4 && String.sub id 0 4 = "qwen" then
    Some [ "system"; "messages" ]
  else None

type error = Provider_openai.error

let configuration_error message : error =
  { message; problem = "configuration"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let invalid_request message : error =
  { message; problem = "invalid-request"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

(* --- placement (providers/alibaba.ts) --- *)

type placement = {
  chat_base_url : string;
  messages_base_url : string;
  responses_base_url : string;
  image_base_url : string;
}

let region_hosts =
  [
    ("ap-southeast-1", "dashscope-intl.aliyuncs.com");
    ("cn-beijing", "dashscope.aliyuncs.com");
    ("cn-hongkong", "cn-hongkong.dashscope.aliyuncs.com");
    ("us-east-1", "dashscope-us.aliyuncs.com");
  ]

(* baseURL replaces every API's complete base URL and skips the
   region checks; a workspaceID selects the dedicated workspace host
   for any region; shared hosts exist only for the mapped regions. *)
let resolve_placement ?region ?workspace_id ?base_url () =
  match base_url with
  | Some base ->
      Ok
        {
          chat_base_url = base;
          messages_base_url = base;
          responses_base_url = base;
          image_base_url = base;
        }
  | None -> (
      match region with
      | None -> Error (configuration_error "Alibaba requires region or baseURL")
      | Some region -> (
          let host =
            match workspace_id with
            | Some workspace ->
                Some (workspace ^ "." ^ region ^ ".maas.aliyuncs.com")
            | None -> List.assoc_opt region region_hosts
          in
          match host with
          | None ->
              Error
                (configuration_error
                   ("Alibaba region " ^ region
                  ^ " requires workspaceID or baseURL"))
          | Some host ->
              let at path = "https://" ^ host ^ path in
              Ok
                {
                  chat_base_url = at "/compatible-mode/v1";
                  messages_base_url = at "/apps/anthropic/v1";
                  responses_base_url = at "/compatible-mode/v1";
                  image_base_url = at "/api/v1";
                }))

let base_url_of placement = function
  | "messages" -> placement.messages_base_url
  | "responses" -> placement.responses_base_url
  | _ -> placement.chat_base_url

(* Provider.apiKey([DASHSCOPE_API_KEY, ALIBABA_API_KEY]): explicit
   key wins, then env in order; a custom auth header replaces both. *)
let auth_headers ?api_key ?custom_header ~getenv () =
  match custom_header with
  | Some (name, value) -> [ (name, value) ]
  | None -> (
      let key =
        match api_key with
        | Some key -> Some key
        | None ->
            List.find_map
              (fun name ->
                match getenv name with
                | Some value when value <> "" -> Some value
                | _ -> None)
              env_keys
      in
      match key with
      | Some key -> [ ("authorization", "Bearer " ^ key) ]
      | None -> [])

let messages_headers ?api_key ?custom_header ~getenv () =
  auth_headers ?api_key ?custom_header ~getenv ()
  @ [ ("anthropic-version", "2023-06-01") ]

(* --- hosted tools (providers/alibaba.ts) --- *)

type hosted_tool = Web_search | Web_extractor | Code_interpreter

let hosted_tool_type = function
  | Web_search -> "web_search"
  | Web_extractor -> "web_extractor"
  | Code_interpreter -> "code_interpreter"

let hosted_tool_description = function
  | Web_search -> "Search the web with Alibaba's hosted search tool."
  | Web_extractor -> "Extract web page content with Alibaba's hosted tool."
  | Code_interpreter ->
      "Execute code with Alibaba's hosted interpreter."

(* ToolDefinition shape: name = type, empty object input schema,
   native { alibaba: { type } }. *)
let hosted_tool_definition tool =
  Provider_openai.obj
    [
      ("name", Provider_openai.str (hosted_tool_type tool));
      ("description", Provider_openai.str (hosted_tool_description tool));
      ( "inputSchema",
        Provider_openai.obj
          [ ("type", Provider_openai.str "object"); ("properties", Provider_openai.obj []) ] );
      ( "native",
        Provider_openai.obj
          [
            ( "alibaba",
              Provider_openai.obj
                [ ("type", Provider_openai.str (hosted_tool_type tool)) ] );
          ] );
    ]

(* --- native options validation (Schema.Struct decode) --- *)

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field

let opt_bool native name =
  match field name native with
  | None -> Ok None
  | Some (Message.Bool value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ("Invalid option: " ^ name))

let opt_int native name =
  match field name native with
  | None -> Ok None
  | Some (Message.Int value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ("Invalid option: " ^ name))

let opt_float native name =
  match field name native with
  | None -> Ok None
  | Some (Message.Int value) -> Ok (Some (float_of_int value))
  | Some (Message.Float value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ("Invalid option: " ^ name))

let opt_string native name =
  match field name native with
  | None -> Ok None
  | Some (Message.String value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ("Invalid option: " ^ name))

let opt_object native name =
  match field name native with
  | None -> Ok None
  | Some (Message.Object _ as value) -> Ok (Some value)
  | Some _ -> Error (invalid_request ("Invalid option: " ^ name))

let ( let* ) = Result.bind

(* ProviderShared.fitThinkingBudget: budget at or below half the
   output limit passes through, otherwise half (minimum 1). *)
let fit_thinking_budget budget max_tokens =
  match max_tokens with
  | None -> budget
  | Some max_tokens ->
      if float_of_int budget <= float_of_int max_tokens /. 2. then budget
      else max 1 (max_tokens / 2)

let set_field name value fields =
  match value with
  | None -> fields
  | Some value -> (name, value) :: List.remove_assoc name fields

let body_fields = function Message.Object fields -> fields | _ -> []

(* --- Chat (alibaba-chat.ts) --- *)

type chat_message =
  | Chat_system of string
  | Chat_system_update of string
  | Chat_user of string
  | Chat_user_audio of { media_type : string; data : string }
  (* Canonical parts: Alibaba Chat extends OpenAI Chat lowering
     (audioData data-url), media included. *)
  | Chat_user_content of Ai_core.Content_part.t list
  | Chat_assistant of {
      text : string;
      reasoning : string option;
      tool_calls : Provider_openai.tool_call list;
    }
  | Chat_assistant_content of Ai_core.Content_part.t list
  | Chat_assistant_compaction of {
      provider : string;
      id : string option;
      encrypted : string option;
      text : string option;
    }
  | Chat_tool_result of { id : string; content : string }
  | Chat_tool_result_content of {
      id : string;
      content : Ai_core.Content_part.t list;
    }

type chat_request = {
  model : string;
  messages : chat_message list;
  tools : Provider_openai.tool list;
  tool_choice : Provider_openai.tool_choice option;
  disable_parallel_tool_use : bool option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  native : Message.json;
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
  freeform_formats : string list;
}

let default_chat_request ~model messages =
  {
    model;
    messages;
    tools = [];
    tool_choice = None;
    disable_parallel_tool_use = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    native = Message.Object [];
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
    freeform_formats = [];
  }

let audio_format media_type =
  match String.split_on_char '/' media_type with
  | [ _; format ] -> format
  | _ -> media_type

let lower_chat_message ?(custom = []) = function
  | Chat_system text -> Provider_openai.lower_message (System text)
  | Chat_system_update text ->
      Provider_openai.lower_message (System_update text)
  | Chat_user text -> Provider_openai.lower_message (User text)
  | Chat_user_audio { media_type; data } ->
      (* audioData: "data-url" *)
      obj
        [
          ("role", str "user");
          ( "content",
            Message.Array
              [
                obj
                  [
                    ("type", str "input_audio");
                    ( "input_audio",
                      obj
                        [
                          ( "data",
                            str ("data:" ^ media_type ^ ";base64," ^ data) );
                          ("format", str (audio_format media_type));
                        ] );
                  ];
              ] );
        ]
  | Chat_user_content parts ->
      Provider_openai.lower_message (User_content parts)
  | Chat_assistant { text; reasoning; tool_calls } ->
      Provider_openai.lower_message ~custom (Assistant { text; reasoning; reasoning_parts = []; tool_calls })
  | Chat_assistant_content parts ->
      Provider_openai.lower_message (Assistant_content parts)
  | Chat_assistant_compaction { provider; id; encrypted; text } ->
      Provider_openai.lower_message
        (Assistant_compaction { provider; id; encrypted; text })
  | Chat_tool_result { id; content } ->
      Provider_openai.lower_message (Tool_result { id; content })
  | Chat_tool_result_content { id; content } ->
      Provider_openai.lower_message (Tool_result_content { id; content })

let lower_chat_message_cached ?(custom = []) marker = function
  | Chat_system text ->
      Provider_openai.lower_message_cached marker (System text)
  | Chat_system_update text ->
      Provider_openai.lower_message_cached marker (System_update text)
  | Chat_user text -> Provider_openai.lower_message_cached marker (User text)
  | Chat_user_audio _ as message -> lower_chat_message ~custom message
  | Chat_user_content parts ->
      Provider_openai.lower_message_cached marker (User_content parts)
  | Chat_assistant { text; reasoning; tool_calls } ->
      Provider_openai.lower_message_cached ~custom marker
        (Assistant { text; reasoning; reasoning_parts = []; tool_calls })
  | Chat_assistant_content parts ->
      Provider_openai.lower_message_cached marker (Assistant_content parts)
  | Chat_assistant_compaction { provider; id; encrypted; text } ->
      Provider_openai.lower_message_cached marker
        (Assistant_compaction { provider; id; encrypted; text })
  | Chat_tool_result { id; content } ->
      Provider_openai.lower_message_cached marker (Tool_result { id; content })
  | Chat_tool_result_content { id; content } ->
      Provider_openai.lower_message_cached marker
        (Tool_result_content { id; content })

(* Tool media hoists into a following user message, as OpenAI Chat. *)
let lower_chat_messages_cached ?(custom = []) marker = function
  | Chat_tool_result_content { id; content } ->
      Provider_openai.lower_messages_cached ~custom marker
        (Tool_result_content { id; content })
  | message -> [ lower_chat_message_cached ~custom marker message ]

let chat_body request =
  let native = request.native in
  let* reasoning_effort = opt_string native "reasoningEffort" in
  let* enable_thinking = opt_bool native "enableThinking" in
  let* thinking_budget = opt_int native "thinkingBudget" in
  let* preserve_thinking = opt_bool native "preserveThinking" in
  let* clear_thinking = opt_bool native "clearThinking" in
  let* thinking = opt_object native "thinking" in
  let* () =
    match thinking with
    | None -> Ok ()
    | Some thinking -> (
        match opt_string thinking "type" with
        | Ok _ -> Ok ()
        | Error e -> Error e)
  in
  let* tool_stream = opt_bool native "toolStream" in
  let* parallel_tool_calls = opt_bool native "parallelToolCalls" in
  let* repetition_penalty = opt_float native "repetitionPenalty" in
  let* response_format = opt_object native "responseFormat" in
  let* enable_search = opt_bool native "enableSearch" in
  let* search_options = opt_object native "searchOptions" in
  (* AlibabaChat always passes cacheControl(); Qwen models place
     system+messages breakpoints, manual hints lower on any model. *)
  let placeholder = function
    | Chat_system text -> Provider_openai.System text
    | Chat_system_update text -> Provider_openai.System_update text
    | Chat_user text -> Provider_openai.User text
    | Chat_user_audio _ ->
        Provider_openai.Assistant
          { text = ""; reasoning = Some ""; reasoning_parts = []; tool_calls = [] }
    | Chat_user_content parts -> Provider_openai.User_content parts
    | Chat_assistant { text; reasoning; tool_calls } ->
        Provider_openai.Assistant { text; reasoning; reasoning_parts = []; tool_calls }
    | Chat_assistant_content parts -> Provider_openai.Assistant_content parts
    | Chat_assistant_compaction { provider; id; encrypted; text } ->
        Provider_openai.Assistant_compaction
          { provider; id; encrypted; text }
    | Chat_tool_result { id; content } ->
        Provider_openai.Tool_result { id; content }
    | Chat_tool_result_content { id; content } ->
        Provider_openai.Tool_result_content { id; content }
  in
  let openai_request =
    {
      (Provider_openai.default_request ~provider:provider_id
         ~model:request.model (List.map placeholder request.messages))
      with
      tools = request.tools;
      tool_choice = request.tool_choice;
      max_tokens = request.max_tokens;
      temperature = request.temperature;
      top_p = request.top_p;
      reasoning_effort;
      cache = request.cache;
      cache_explicit = request.cache_explicit;
      cache_manual = request.cache_manual;
      cache_marker_writer = Some true;
      freeform_formats = request.freeform_formats;
    }
  in
  let base = Provider_openai.body openai_request in
  let message_markers, _tool_markers =
    Provider_openai.cache_markers openai_request
  in
  let fields = body_fields base in
  let fields =
    set_field "messages"
      (Some
         (Message.Array
            (List.concat
               (List.mapi
                  (fun index message ->
                    lower_chat_messages_cached
                      ~custom:
                        (Provider_openai.custom_tools request.tools
                           request.freeform_formats)
                      (Option.join (List.assoc_opt index message_markers))
                      message)
                  request.messages))))
      fields
  in
  let bool_field name value fields =
    set_field name (Option.map (fun v -> Message.Bool v) value) fields
  in
  let fields = bool_field "enable_thinking" enable_thinking fields in
  let fields =
    set_field "thinking_budget"
      (Option.map
         (fun budget ->
           Message.Int (fit_thinking_budget budget request.max_tokens))
         thinking_budget)
      fields
  in
  let fields = bool_field "preserve_thinking" preserve_thinking fields in
  let fields = bool_field "clear_thinking" clear_thinking fields in
  let fields = set_field "thinking" thinking fields in
  let fields = bool_field "tool_stream" tool_stream fields in
  let parallel =
    match parallel_tool_calls with
    | Some _ as value -> value
    | None -> Option.map not request.disable_parallel_tool_use
  in
  let fields = bool_field "parallel_tool_calls" parallel fields in
  let fields =
    set_field "repetition_penalty"
      (Option.map (fun v -> Message.Float v) repetition_penalty)
      fields
  in
  let fields =
    set_field "top_k"
      (Option.map (fun v -> Message.Int v) request.top_k)
      fields
  in
  let fields = set_field "response_format" response_format fields in
  let fields = bool_field "enable_search" enable_search fields in
  let fields = set_field "search_options" search_options fields in
  Ok (obj (List.rev fields))

(* --- Messages (alibaba-messages.ts) --- *)

type reasoning_part = { text : string; signature : string option }

type messages_message =
  | Messages_system_update of string
  | Messages_user of string
  | Messages_user_content of Ai_core.Content_part.t list
  | Messages_assistant of {
      text : string;
      reasoning : reasoning_part list;
      tool_calls : Provider_openai.tool_call list;
    }
  | Messages_assistant_content of Ai_core.Content_part.t list
  | Messages_assistant_compaction of {
      provider : string;
      text : string option;
    }
  | Messages_tool_result of { id : string; content : string; is_error : bool }
  | Messages_tool_result_content of {
      id : string;
      content : Ai_core.Content_part.t list;
      is_error : bool;
    }

type messages_request = {
  model : string;
  system : string list;
  messages : messages_message list;
  tools : Provider_openai.tool list;
  tool_choice : Provider_anthropic.tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  native : Message.json;
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
}

let default_messages_request ~model messages =
  {
    model;
    system = [];
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    native = Message.Object [];
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
  }

let _lower_messages_message = function
  | Messages_system_update text ->
      Provider_anthropic.lower_message (System_update text)
  | Messages_user text -> Provider_anthropic.lower_message (User text)
  | Messages_user_content parts ->
      Provider_anthropic.lower_message (User_content parts)
  | Messages_assistant_content parts ->
      Provider_anthropic.lower_message (Assistant_content parts)
  | Messages_assistant_compaction { provider; text } ->
      Provider_anthropic.lower_message ~provider
        (Assistant_compaction { provider; text })
  | Messages_tool_result_content { id; content; is_error } ->
      Provider_anthropic.lower_message
        (Tool_result_content { id; content; is_error })
  | Messages_assistant { text; reasoning; tool_calls } ->
      (* requireSignature: false — unsigned thinking serializes with
         an empty signature, signed keeps its opaque signature. *)
      let blocks =
        List.map
          (fun part ->
            obj
              [
                ("type", str "thinking");
                ("thinking", str part.text);
                ("signature", str (Option.value part.signature ~default:""));
              ])
          reasoning
      in
      let blocks =
        if text = "" then blocks
        else blocks @ [ Provider_anthropic.text_block text ]
      in
      let blocks =
        blocks
        @ List.map
            (fun (call : Provider_openai.tool_call) ->
              obj
                [
                  ("type", str "tool_use");
                  ("id", str call.id);
                  ("name", str call.name);
                  ("input", call.input);
                ])
            tool_calls
      in
      obj [ ("role", str "assistant"); ("content", Message.Array blocks) ]
  | Messages_tool_result { id; content; is_error } ->
      Provider_anthropic.lower_message (Tool_result { id; content; is_error })

let messages_body request =
  let native = request.native in
  let* effort = opt_string native "effort" in
  let* thinking = opt_object native "thinking" in
  let* thinking_type, budget =
    match thinking with
    | None -> Ok (None, None)
    | Some thinking ->
        let* type_ = opt_string thinking "type" in
        let* budget_tokens = opt_int thinking "budgetTokens" in
        let* budget_tokens_snake = opt_int thinking "budget_tokens" in
        let budget =
          match budget_tokens with
          | Some _ as value -> value
          | None -> budget_tokens_snake
        in
        Ok (type_, budget)
  in
  let placeholder = function
    | Messages_system_update text -> Provider_anthropic.System_update text
    | Messages_user text -> Provider_anthropic.User text
    | Messages_user_content parts -> Provider_anthropic.User_content parts
    | Messages_assistant_content parts ->
        Provider_anthropic.Assistant_content parts
    | Messages_assistant_compaction { provider; text } ->
        Provider_anthropic.Assistant_compaction { provider; text }
    | Messages_tool_result_content { id; content; is_error } ->
        Provider_anthropic.Tool_result_content { id; content; is_error }
    | Messages_assistant { text; reasoning; tool_calls } ->
        Provider_anthropic.Assistant
          {
            text;
            thinking =
              (match reasoning with
               | part :: _ -> Some part.text
               | [] -> None);
            signature =
              (match reasoning with
               | part :: _ -> part.signature
               | [] -> None);
            tool_calls;
          }
    | Messages_tool_result { id; content; is_error } ->
        Provider_anthropic.Tool_result { id; content; is_error }
  in
  let anthropic_request =
    {
      (Provider_anthropic.default_request ~model:request.model
         (List.map placeholder request.messages))
      with
      system = request.system;
      tools = request.tools;
      tool_choice = request.tool_choice;
      max_tokens = request.max_tokens;
      temperature = request.temperature;
      top_p = request.top_p;
      top_k = request.top_k;
      cache = request.cache;
      cache_explicit = request.cache_explicit;
      cache_manual = request.cache_manual;
    }
  in
  let base = Provider_anthropic.body anthropic_request in
  let _tool_markers, _system_markers, message_markers =
    Provider_anthropic.cache_markers anthropic_request
  in
  let marker_of index part =
    match List.nth_opt message_markers index with
    | Some markers -> Option.join (List.nth_opt markers part)
    | None -> None
  in
  let lower_cached index = function
    | Messages_assistant { text; reasoning; tool_calls } ->
        let blocks =
          List.map
            (fun part ->
              obj
                [
                  ("type", str "thinking");
                  ("thinking", str part.text);
                  ("signature", str (Option.value part.signature ~default:""));
                ])
            reasoning
        in
        let text_part = if reasoning = [] then 0 else 1 in
        let blocks =
          if text = "" then blocks
          else
            let block = Provider_anthropic.text_block text in
            let block =
              match marker_of index text_part with
              | Some marker -> (
                  match block with
                  | Message.Object fields ->
                      Message.Object (fields @ [ ("cache_control", marker) ])
                  | other -> other)
              | None -> block
            in
            blocks @ [ block ]
        in
        let call_start = text_part + if text = "" then 0 else 1 in
        let blocks =
          blocks
          @ List.mapi
              (fun call_index (call : Provider_openai.tool_call) ->
                let fields =
                  [
                    ("type", str "tool_use");
                    ("id", str call.id);
                    ("name", str call.name);
                    ("input", call.input);
                  ]
                in
                let fields =
                  match marker_of index (call_start + call_index) with
                  | Some marker -> fields @ [ ("cache_control", marker) ]
                  | None -> fields
                in
                obj fields)
              tool_calls
        in
        obj [ ("role", str "assistant"); ("content", Message.Array blocks) ]
    | message ->
        Provider_anthropic.lower_message_cached (marker_of index)
          (placeholder message)
  in
  let max_tokens =
    Option.value request.max_tokens
      ~default:Provider_anthropic.default_max_tokens
  in
  let fields = body_fields base in
  let fields =
    set_field "messages"
      (Some
         (Message.Array (List.mapi lower_cached request.messages)))
      fields
  in
  (* Model Studio accepts enabled thinking without Anthropic's
     mandatory token budget; an explicit budget is fitted to half
     the output limit. *)
  let fields =
    match thinking_type with
    | None -> fields
    | Some type_ ->
        let thinking_fields = [ ("type", str type_) ] in
        let thinking_fields =
          match budget with
          | None -> thinking_fields
          | Some budget ->
              thinking_fields
              @ [
                  ( "budget_tokens",
                    Message.Int
                      (fit_thinking_budget budget (Some max_tokens)) );
                ]
        in
        set_field "thinking" (Some (obj thinking_fields)) fields
  in
  let fields =
    match effort with
    | None -> fields
    | Some effort ->
        set_field "output_config"
          (Some (obj [ ("effort", str effort) ]))
          fields
  in
  Ok (obj (List.rev fields))

(* --- Responses (alibaba-responses.ts) --- *)

type responses_request = {
  base : Provider_responses.request;
  hosted_tools : hosted_tool list;
  (* Restored hosted items (e.g. web_extractor_call) replayed
     verbatim into input. *)
  hosted_items : Message.json list;
  native : Message.json;
}

let default_responses_request ~model messages =
  {
    base =
      Provider_responses.default_request ~provider:provider_id ~model messages;
    hosted_tools = [];
    hosted_items = [];
    native = Message.Object [];
  }

let responses_body request =
  let native = request.native in
  let* reasoning_effort = opt_string native "reasoningEffort" in
  let* enable_thinking = opt_bool native "enableThinking" in
  let* store = opt_bool native "store" in
  let* previous_response_id = opt_string native "previousResponseId" in
  let* conversation = opt_string native "conversation" in
  let base_request =
    {
      request.base with
      options =
        {
          request.base.options with
          reasoning_effort =
            (match reasoning_effort with
            | Some _ as value -> value
            | None -> request.base.options.reasoning_effort);
          store =
            (match store with
            | Some _ as value -> value
            | None -> request.base.options.store);
        };
    }
  in
  let fields = body_fields (Provider_responses.body base_request) in
  let fields =
    match request.hosted_items with
    | [] -> fields
    | items -> (
        match List.assoc_opt "input" fields with
        | Some (Message.Array input) ->
            set_field "input" (Some (Message.Array (input @ items))) fields
        | _ -> set_field "input" (Some (Message.Array items)) fields)
  in
  let fields =
    match request.hosted_tools with
    | [] -> fields
    | hosted ->
        let hosted_json =
          List.map
            (fun tool -> obj [ ("type", str (hosted_tool_type tool)) ])
            hosted
        in
        let existing =
          match List.assoc_opt "tools" fields with
          | Some (Message.Array tools) -> tools
          | _ -> []
        in
        set_field "tools" (Some (Message.Array (hosted_json @ existing))) fields
  in
  (* Model Studio expresses named selection through allowed_tools. *)
  let fields =
    match List.assoc_opt "tool_choice" fields with
    | Some (Message.Object choice)
      when Provider_openai.string_field "type" (obj choice) = Some "function" ->
        set_field "tool_choice"
          (Some
             (obj
                [
                  ("type", str "allowed_tools");
                  ("mode", str "required");
                  ("tools", Message.Array [ obj choice ]);
                ]))
          fields
    | _ -> fields
  in
  let fields =
    set_field "enable_thinking"
      (Option.map (fun v -> Message.Bool v) enable_thinking)
      fields
  in
  let fields =
    set_field "previous_response_id"
      (Option.map str previous_response_id)
      fields
  in
  let fields = set_field "conversation" (Option.map str conversation) fields in
  Ok (obj (List.rev fields))

(* --- stream parsers --- *)

(* Chat framing stops at [DONE]; the shared parser handles the
   reasoning_content dialect. *)
let parse_chat_sse ?include_raw body =
  try (
  let parser =
    Provider_openai.create_parser ~metadata_key:"alibaba" ?include_raw ()
  in
  let payloads = Stream.parse_all ~include_done:true body in
  let rec go acc = function
    | [] ->
        if parser.finished then Ok (List.rev acc)
        else
          (match Provider_openai.finish_events parser with
          | Ok events -> Ok (List.rev acc @ events)
          | Error e -> Error e)
    | "[DONE]" :: _ ->
        (* includeRaw: the [DONE] sentinel is a provider frame. *)
        if parser.include_raw then
          go (Turn.raw_of_payload "[DONE]" :: acc) []
        else go acc []
    | payload :: rest -> (
        match Provider_openai.step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)

(* Messages framing ignores unknown SSE event names. *)
let messages_step parser ~event payload =
  match event with
  | Some
      ( "message_start" | "content_block_start" | "content_block_delta"
      | "content_block_stop" | "message_delta" | "message_stop" | "ping"
      | "error" ) ->
      Provider_anthropic.step parser payload
  | Some _ -> Ok []
  | None -> Provider_anthropic.step parser payload

let parse_sse_frames body =
  let frames = ref [] in
  let event = ref None in
  let data = ref [] in
  let flush () =
    if !data <> [] then
      frames := (!event, String.concat "\n" (List.rev !data)) :: !frames;
    event := None;
    data := []
  in
  List.iter
    (fun line ->
      let line =
        if String.length line > 0 && line.[String.length line - 1] = '\r'
        then String.sub line 0 (String.length line - 1)
        else line
      in
      if line = "" then flush ()
      else if String.length line >= 6 && String.sub line 0 6 = "event:" then
        event := Some (String.trim (String.sub line 6 (String.length line - 6)))
      else if String.length line >= 5 && String.sub line 0 5 = "data:" then
        data := String.trim (String.sub line 5 (String.length line - 5)) :: !data)
    (String.split_on_char '\n' body);
  flush ();
  List.rev !frames

let parse_messages_sse ?include_raw body =
  let parser =
    Provider_anthropic.create_parser ~metadata_key:"alibaba" ?include_raw ()
  in
  let frames = parse_sse_frames body in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | (event, payload) :: rest -> (
        match messages_step parser ~event payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] frames

(* Responses hosted tools: completed hosted items become a
   provider-executed tool call + result (ResponsesHostedTools.onDone);
   web_extractor_call is Alibaba's override with urls/goal input. *)
let hosted_item_events item =
  let type_ = Provider_openai.string_field "type" item in
  let id =
    Option.value (Provider_openai.string_field "id" item) ~default:""
  in
  let definition =
    match type_ with
    | Some "web_search_call" ->
        let input =
          Option.value (field "action" item) ~default:(obj [])
        in
        Some ("web_search", input)
    | Some "code_interpreter_call" ->
        Some
          ( "code_interpreter",
            obj
              (Provider_openai.opt_field "container_id"
                 (field "container_id" item)
                 (Provider_openai.opt_field "code" (field "code" item) [])) )
    | Some "web_extractor_call" ->
        let input_fields =
          Provider_openai.opt_field "urls" (field "urls" item) []
        in
        let input_fields =
          Provider_openai.opt_field "goal" (field "goal" item) input_fields
        in
        Some ("web_extractor", obj input_fields)
    | _ -> None
  in
  match definition with
  | None -> None
  | Some (name, input) ->
      let native = Some [ ("alibaba", obj [ ("itemId", str id) ]) ] in
      let result =
        match field "error" item with
        | Some (Message.Null) | None ->
            obj [ ("type", str "json"); ("value", item) ]
        | Some error -> obj [ ("type", str "error"); ("value", error) ]
      in
      Some
        [
          Turn.Tool_call
            {
              id;
              name;
              namespace = None;
              input;
              providerExecuted = Some true;
              native;
            };
          Turn.Tool_result
            {
              id;
              name;
              namespace = None;
              result;
              providerExecuted = Some true;
              native;
              metadata = None;
            };
        ]

type responses_parser = {
  inner : Provider_responses.parser;
  include_raw : bool;
}

let create_responses_parser ?(include_raw = false) ?(custom_tools = []) () =
  {
    inner =
      Provider_responses.create_parser ~metadata_key:"alibaba" ~custom_tools
        ();
    include_raw;
  }

let responses_step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | Some json
    when Provider_openai.string_field "type" json
         = Some "response.output_item.done" -> (
      match field "item" json with
      | Some item -> (
          match hosted_item_events item with
          | Some events -> Ok events
          | None -> Provider_responses.step parser.inner payload)
      | None -> Provider_responses.step parser.inner payload)
  | _ -> Provider_responses.step parser.inner payload

let responses_step parser payload =
  Turn.with_raw parser.include_raw payload
    (responses_step_inner parser payload)

let parse_responses_sse ?include_raw ?custom_tools body =
  try (
  let parser = create_responses_parser ?include_raw ?custom_tools () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | payload :: rest -> (
        match responses_step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)
