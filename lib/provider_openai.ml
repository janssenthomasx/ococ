(* OpenAI Chat protocol adapter, aligned with opencode
   packages/ai/src/protocols/openai-chat.ts (adapter id
   "openai-chat", DEFAULT_BASE_URL, PATH, request lowering, stream
   parser state machine, finish/usage mapping) and
   packages/ai/src/provider-error.ts classification. *)

let adapter = "openai-chat"
let default_base_url = "https://api.openai.com/v1"
let path = "/chat/completions"

(* ToolDefinition (ai schema/tools.ts): async marks a tool that may
   answer after the model moves on (running result first, final in a
   later message; honored only on async-capable Responses routes);
   native present makes it a provider-hosted tool whose wire
   declaration is native.<provider key>. *)
type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  async_ : bool option;
  native : Message.json option;
  (* ToolDefinition.freeform (ai schema/tools.ts): declared input
     format; goes out as a custom tool only when the model's
     capabilities.tools.freeform accepts the format. *)
  freeform : Ai_freeform.format option;
}

let make_tool ~name ~description ~input_schema ?async_ ?native ?freeform () =
  { name; description; input_schema; async_; native; freeform }

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  (* ToolCallPart.native: provider metadata (itemId/custom/header
     under the route metadata key) for replay. *)
  native : (string * Message.json) list option;
}


type part = Ai_core.Content_part.t

type message =
  | System of string
  (* Chronological system update (history System message):
     Chat wraps it as user text, Responses lowers developer,
     Anthropic native/wrapped. Leading request.system stays
     System. *)
  | System_update of string
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      reasoning : string option;
      (* Per-part reasoning with native metadata for Responses
         encrypted/id replay; empty falls back to [reasoning]. *)
      reasoning_parts : (string * (string * Message.json) list option) list;
      tool_calls : tool_call list;
    }
  | Tool_result of { id : string; content : string }
  | Tool_result_content of { id : string; content : part list }
  (* Canonical assistant parts (text/media): Chat rejects media
     (unsupportedContent), Responses replays it as user input. *)
  | Assistant_content of part list
  (* Canonical compaction part replayed from a native window:
     encrypted checkpoints belong to Responses, summary text to
     Anthropic; every other protocol rejects it. *)
  | Assistant_compaction of {
      provider : string;
      id : string option;
      encrypted : string option;
      text : string option;
    }
  (* Effort-update marker (Message.effort): Responses lowers it to
     configuration_update; other protocols strip it before lowering
     (effort-updates.ts applyEffortUpdates). *)
  | Effort_update of string option

type tool_choice = Auto | None_choice | Required | Function of string

type request = {
  provider : string;
  base_url : string;
  model : string;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
  reasoning_effort : string option;
  stream_usage : bool;
  store : bool option;
  prompt_cache_key : string option;
  service_tier : string option;
  parallel_tool_calls : bool option;
  metadata : (string * string) list option;
  safety_identifier : string option;
  verbosity : string option;
  (* LLMRequest.cache + model capabilities.cache.explicit +
     manual CacheHints (cache-policy.ts). [cache_explicit = None]
     derives the route default: DigitalOcean explicit, OpenRouter
     gatewayCache(model), Alibaba Qwen targets, otherwise none.
     [cache_marker_writer] forces the inline marker writer on
     (Alibaba chat always passes cacheControl()) or off. *)
  cache : Ai_core.Cache_policy.policy option;
  cache_explicit : Ai_core.Cache_policy.explicit option;
  cache_manual : Ai_core.Cache_policy.manual;
  cache_marker_writer : bool option;
  (* capabilities.tools.freeform formats the model accepts
     (openai-freeform.ts tools(request)); empty: freeform tools
     go out as JSON tools. *)
  freeform_formats : string list;
  (* Groq (providers/groq.ts): parsed reasoning by default except
     the GPT-OSS family, include_reasoning/user typed options,
     reasoning replay under [reasoning], no strict on tools. *)
  groq : bool;
  reasoning_format : string option;
  include_reasoning : bool option;
  user : string option;
}

let default_request ~provider ~model messages =
  {
    provider;
    base_url = "";
    model;
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    reasoning_effort = None;
    stream_usage = true;
    store = None;
    prompt_cache_key = None;
    service_tier = None;
    parallel_tool_calls = None;
    metadata = None;
    safety_identifier = None;
    verbosity = None;
    cache = None;
    cache_explicit = None;
    cache_manual = Ai_core.Cache_policy.empty_manual;
    cache_marker_writer = None;
    freeform_formats = [];
    groq = false;
    reasoning_format = None;
    include_reasoning = None;
    user = None;
  }

(* --- JSON helpers over Message.json --- *)

let obj fields = Message.Object fields
let str s = Message.String s
let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let rec json_to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f ->
      if Float.is_integer f then Printf.sprintf "%.1f" f
      else Printf.sprintf "%g" f
  | Message.String s -> Json.to_string (Json.String s)
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> Json.to_string (Json.String k) ^ ":" ^ json_to_string v)
             fields)
      ^ "}"

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let float_field name json =
  match field name json with
  | Some (Message.Int i) -> Some (float_of_int i)
  | Some (Message.Float f) -> Some f
  | _ -> None

let int_field name json =
  match field name json with
  | Some (Message.Int i) -> Some i
  | Some (Message.Float f) -> Some (int_of_float f)
  | _ -> None

(* Message.json <-> Json.t for Ai_freeform (same shape). *)
let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

let rec message_of_json = function
  | Json.Null -> Message.Null
  | Json.Bool b -> Message.Bool b
  | Json.Number n -> (
      match int_of_string_opt n with
      | Some i -> Message.Int i
      | None -> Message.Float (Option.value (float_of_string_opt n) ~default:0.))
  | Json.String s -> Message.String s
  | Json.Array items -> Message.Array (List.map message_of_json items)
  | Json.Object fields ->
      Message.Object (List.map (fun (k, v) -> (k, message_of_json v)) fields)

let native_header native =
  match native with
  | None -> None
  | Some entries ->
      List.find_map
        (fun (_, value) ->
          match field "header" value with
          | Some (Message.String _ as header) -> Some (json_of_message header)
          | _ -> None)
        entries

(* OpenAIFreeform.tools(request): custom tools in this request by
   name (openai-chat.ts fromRequest / parser initial). *)
let custom_tools tools formats =
  List.filter_map
    (fun (tool : tool) ->
      Option.map
        (fun custom -> (tool.name, custom))
        (Ai_freeform.resolve
           {
             Ai_freeform.name = tool.name;
             description = tool.description;
             input_schema = json_of_message tool.input_schema;
             freeform = tool.freeform;
             native = tool.native <> None;
           }
           formats))
    tools

(* --- request body (fromRequest) --- *)


(* lowerMedia (openai-chat.ts). Invalid media raises Failure with
   the original invalidRequest wording; the runner maps it to
   provider.invalid-request. *)
let audio_format media_type =
  let subtype =
    match String.split_on_char '/' media_type with
    | [ _; format ] -> format
    | _ -> media_type
  in
  let subtype =
    if String.length subtype >= 2 && String.sub subtype 0 2 = "x-" then
      String.sub subtype 2 (String.length subtype - 2)
    else subtype
  in
  match subtype with
  | "mpeg" -> "mp3"
  | "wave" | "vnd.wave" -> "wav"
  | other -> other

let lower_media_part (asset : Ai_core.Media.asset) filename =
  let media_type = Mime.essence asset.media_type in
  let starts prefix =
    String.length media_type >= String.length prefix
    && String.sub media_type 0 (String.length prefix) = prefix
  in
  if starts "audio/" then
    match Ai_core.Media.inline asset with
    | Some (_, data, _) ->
        obj
          [
            ("type", str "input_audio");
            ( "input_audio",
              obj
                [
                  ("data", str data);
                  ("format", str (audio_format media_type));
                ] );
          ]
    | None ->
        failwith
          "OpenAI Chat requires inline media (bytes or base64); url sources            must be materialized first"
  else if media_type = "application/pdf" then
    match Ai_core.Media.inline asset with
    | Some (_, _, data_url) ->
        obj
          [
            ("type", str "file");
            ( "file",
              obj
                [
                  ( "filename",
                    str (Option.value filename ~default:"document.pdf") );
                  ("file_data", str data_url);
                ] );
          ]
    | None ->
        failwith
          "OpenAI Chat requires inline media (bytes or base64); url sources            must be materialized first"
  else if starts "video/" then
    let url =
      match asset.source with
      | Ai_core.Media.Url { url; _ } -> url
      | _ -> (
          match Ai_core.Media.inline asset with
          | Some (_, _, data_url) -> data_url
          | None ->
              failwith
                "OpenAI Chat requires inline media (bytes or base64); ref                  sources must be materialized first")
    in
    obj
      [
        ("type", str "video_url");
        ("video_url", obj [ ("url", str url) ]);
      ]
  else if starts "image/" then
    let url =
      match asset.source with
      | Ai_core.Media.Url { url; _ } -> url
      | _ -> (
          match Ai_core.Media.inline asset with
          | Some (_, _, data_url) -> data_url
          | None ->
              failwith
                "OpenAI Chat requires inline media (bytes or base64); ref                  sources must be materialized first")
    in
    obj
      [
        ("type", str "image_url");
        ("image_url", obj [ ("url", str url) ]);
      ]
  else
    failwith ("OpenAI Chat does not support media type " ^ media_type)

(* lowerUser: all-text content collapses to one string unless a
   cache marker forces text parts. *)
let lower_user_content marker parts =
  let text_only =
    List.for_all (function Ai_core.Content_part.Text _ -> true | _ -> false) parts
  in
  if text_only && marker = None then
    str
      (String.concat ""
         (List.map
            (function Ai_core.Content_part.Text text -> text | _ -> "")
            parts))
  else
    let marked = ref false in
    Message.Array
      (List.map
         (function
           | Ai_core.Content_part.Text text ->
               let fields =
                 [ ("type", str "text"); ("text", str text) ]
               in
               let fields =
                 match marker with
                 | Some cache_control when not !marked ->
                     marked := true;
                     fields @ [ ("cache_control", cache_control) ]
                 | _ -> fields
               in
               obj fields
           | Ai_core.Content_part.Media { asset; filename; _ } ->
               lower_media_part asset filename)
         parts)

(* shared.ts wrapSystemUpdate: XML-escaped wrapper. *)
let wrap_system_update text =
  let escape =
    String.concat ""
      (List.map
         (function
           | '&' -> "&amp;"
           | '<' -> "&lt;"
           | '>' -> "&gt;"
           | c -> String.make 1 c)
         (List.of_seq (String.to_seq text)))
  in
  "<system-update>\n" ^ escape ^ "\n</system-update>"

let lower_message ?(custom = []) ?(groq = false) = function
  | System text -> obj [ ("role", str "system"); ("content", str text) ]
  | System_update text ->
      obj [ ("role", str "user"); ("content", str (wrap_system_update text)) ]
  | User text -> obj [ ("role", str "user"); ("content", str text) ]
  | Assistant { text; reasoning; tool_calls; _ } ->
      let fields =
        [
          ("role", str "assistant");
          ( "content",
            if text = "" && tool_calls <> [] then Message.Null else str text );
        ]
      in
      let fields =
        opt_field
          (if groq then "reasoning" else "reasoning_content")
          (Option.map str reasoning)
          fields
      in
      let fields =
        if tool_calls = [] then fields
        else
          fields
          @ [
              ( "tool_calls",
                Message.Array
                  (List.map
                     (fun call ->
                       (* lowerToolCall: a call replays as the type
                          its tool is declared with now; custom
                          calls carry raw text (the saved @options
                          header is not in this layer, so toRaw
                          writes a fresh line when needed). *)
                       match List.assoc_opt call.name custom with
                       | Some custom ->
                           obj
                             [
                               ("id", str call.id);
                               ("type", str "custom");
                               ( "custom",
                                 obj
                                   [
                                     ("name", str call.name);
                                     ( "input",
                                       str
                                         (Ai_freeform.to_raw custom
                                            (json_of_message call.input)
                                            (native_header call.native)) );
                                   ] );
                             ]
                       | None ->
                           obj
                             [
                               ("id", str call.id);
                               ("type", str "function");
                               ( "function",
                                 obj
                                   [
                                     ("name", str call.name);
                                     ( "arguments",
                                       str (json_to_string call.input) );
                                   ] );
                             ])
                     tool_calls) );
            ]
      in
      obj fields
  | User_content parts ->
      obj [ ("role", str "user"); ("content", lower_user_content None parts) ]
  | Assistant_content parts ->
      if
        List.exists
          (function Ai_core.Content_part.Media _ -> true | _ -> false)
          parts
      then
        failwith
          "OpenAI Chat assistant messages only support text, reasoning, \
           and tool-call content for now"
      else
        obj
          [
            ("role", str "assistant");
            ( "content",
              str
                (String.concat ""
                   (List.filter_map
                      (function
                        | Ai_core.Content_part.Text text -> Some text
                        | _ -> None)
                      parts)) );
          ]
  | Assistant_compaction _ ->
      failwith
        "OpenAI Chat assistant messages only support text, reasoning, \
         and tool-call content for now"
  | Effort_update _ ->
      failwith "OpenAI Chat does not support effort updates"
  | Tool_result { id; content } ->
      obj
        [
          ("role", str "tool");
          ("tool_call_id", str id);
          ("content", str content);
        ]
  | Tool_result_content { id; content } ->
      (* lowerToolMessages: text joined with newlines in the tool
         message; media hoists into a following user message
         (lower_messages_cached), so the singular lowering is the
         tool message alone. *)
      let texts =
        List.filter_map
          (function Ai_core.Content_part.Text text -> Some text | _ -> None)
          content
      in
      obj
        [
          ("role", str "tool");
          ("tool_call_id", str id);
          ("content", str (String.concat "\n" texts));
        ]

(* Chat cache breakpoints belong on text content parts: a marked
   message's content becomes [{type:"text", text, cache_control}]. *)
let text_content text marker =
  match marker with
  | None -> str text
  | Some cache_control ->
      Message.Array
        [
          obj
            [
              ("type", str "text");
              ("text", str text);
              ("cache_control", cache_control);
            ];
        ]

let lower_message_cached ?(custom = []) ?(groq = false) marker = function
  | System text -> obj [ ("role", str "system"); ("content", text_content text marker) ]
  | System_update text ->
      obj
        [
          ("role", str "user");
          ("content", text_content (wrap_system_update text) marker);
        ]
  | User text -> obj [ ("role", str "user"); ("content", text_content text marker) ]
  | Assistant { text; reasoning; tool_calls; _ } ->
      let fields =
        [
          ("role", str "assistant");
          ( "content",
            if text = "" && tool_calls <> [] && marker = None then Message.Null
            else text_content text marker );
        ]
      in
      let fields =
        opt_field (if groq then "reasoning" else "reasoning_content")
          (Option.map str reasoning) fields
      in
      let fields =
        if tool_calls = [] then fields
        else
          fields
          @ [
              ( "tool_calls",
                Message.Array
                  (List.map
                     (fun call ->
                       (* lowerToolCall: a call replays as the type
                          its tool is declared with now; custom
                          calls carry raw text (the saved @options
                          header is not in this layer, so toRaw
                          writes a fresh line when needed). *)
                       match List.assoc_opt call.name custom with
                       | Some custom ->
                           obj
                             [
                               ("id", str call.id);
                               ("type", str "custom");
                               ( "custom",
                                 obj
                                   [
                                     ("name", str call.name);
                                     ( "input",
                                       str
                                         (Ai_freeform.to_raw custom
                                            (json_of_message call.input)
                                            (native_header call.native)) );
                                   ] );
                             ]
                       | None ->
                           obj
                             [
                               ("id", str call.id);
                               ("type", str "function");
                               ( "function",
                                 obj
                                   [
                                     ("name", str call.name);
                                     ( "arguments",
                                       str (json_to_string call.input) );
                                   ] );
                             ])
                     tool_calls) );
            ]
      in
      obj fields
  | User_content parts ->
      obj
        [ ("role", str "user"); ("content", lower_user_content marker parts) ]
  | Assistant_content _ as message -> lower_message ~custom message
  | Assistant_compaction _ as message -> lower_message ~custom message
  | Effort_update _ as message -> lower_message ~custom message
  | Tool_result { id; content } ->
      obj
        [
          ("role", str "tool");
          ("tool_call_id", str id);
          ("content", text_content content marker);
        ]
  | Tool_result_content _ as message ->
      (* The cache marker belongs to the tool-result part; with
         hoisted media it stays on the tool message text. *)
      let base = lower_message ~custom message in
      (match (marker, base) with
       | Some _, Message.Object fields ->
           obj
             (List.map
                (fun (key, value) ->
                  if key = "content" then
                    match value with
                    | Message.String content ->
                        (key, text_content content marker)
                    | other -> (key, other)
                  else (key, value))
                fields)
       | _ -> base)

(* lowerMessages: a tool result with media emits the tool message
   then a user message carrying the media parts. *)
let lower_messages_cached ?(custom = []) ?(groq = false) marker = function
  | Tool_result_content { content; _ } as message ->
      let media =
        List.filter
          (function Ai_core.Content_part.Media _ -> true | _ -> false)
          content
      in
      lower_message_cached ~custom ~groq marker message
      :: (if media = [] then []
          else
            [
              obj
                [
                  ("role", str "user");
                  ("content", lower_user_content None media);
                ];
            ])
  | message -> [ lower_message_cached ~custom ~groq marker message ]

let has_tool_history messages =
  List.exists
    (function
      | Tool_result _ | Tool_result_content _ -> true
      | Assistant { tool_calls; _ } -> tool_calls <> []
      | _ -> false)
    messages

let contains_sub haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

(* detectMaxTokensField / detectSupportsStore / detectSupportsStrictMode
   from openai-chat.ts: provider id or baseURL decides. *)
let max_tokens_field request =
  let p = String.lowercase_ascii request.provider in
  let url = String.lowercase_ascii request.base_url in
  let hit providers urls =
    List.mem p providers || List.exists (contains_sub url) urls
  in
  if
    hit
      [ "deepseek"; "moonshotai"; "togetherai"; "zai"; "zai-coding-plan";
        "zhipuai"; "zhipuai-coding-plan"; "nvidia"; "cerebras"; "chutes";
        "cloudflare-ai-gateway"; "cloudflare-workers-ai"; "cohere" ]
      [ "deepseek.com"; "api.moonshot.ai"; "api.together."; "api.z.ai";
        "api.cohere.ai";
        "open.bigmodel.cn"; "integrate.api.nvidia.com"; "cerebras.ai";
        "llm.chutes.ai"; "gateway.ai.cloudflare.com"; "api.cloudflare.com" ]
  then "max_tokens"
  else "max_completion_tokens"

let supports_store request =
  let p = String.lowercase_ascii request.provider in
  let url = String.lowercase_ascii request.base_url in
  p = "openai" || p = "azure"
  || List.exists (contains_sub url)
       [ "api.openai.com"; ".openai.azure.com"; ".cognitiveservices.azure.com";
         ".services.ai.azure.com" ]

let supports_strict_mode request =
  let p = String.lowercase_ascii request.provider in
  let url = String.lowercase_ascii request.base_url in
  not
    (List.mem p
       [ "moonshotai"; "moonshotai-cn"; "togetherai"; "together";
         "cloudflare-ai-gateway"; "nvidia"; "zai"; "zai-coding-plan"; "alibaba";
         "cohere" ]
    || List.exists (contains_sub url)
         [ "api.moonshot."; "api.together."; "gateway.ai.cloudflare.com";
           "integrate.api.nvidia.com"; "api.z.ai"; "maas.aliyuncs.com"; "dashscope.aliyuncs.com";
           "api.cohere.ai" ])

module Cache = Ai_core.Cache_policy

let explicit_of_request request =
  match request.cache_explicit with
  | Some explicit -> explicit
  | None ->
      let provider = String.lowercase_ascii request.provider in
      let url = String.lowercase_ascii request.base_url in
      if provider = "digitalocean" || contains_sub url "inference.do-ai.run"
      then Cache.Explicit_all
      else if provider = "openrouter" || contains_sub url "openrouter.ai"
      then Cache.gateway_cache request.model
      else if
        provider = "alibaba"
        && String.length request.model >= 4
        && String.lowercase_ascii (String.sub request.model 0 4) = "qwen"
      then Cache.qwen
      else Cache.No_explicit

(* Leading System messages are the request system parts; the rest
   are conversation messages (later System = wrapped update). *)
let split_system messages =
  let rec go index system = function
    | System text :: rest -> go (index + 1) (text :: system) rest
    | rest -> (List.rev system, index, rest)
  in
  go 0 [] messages

let abstract_part kind : Cache.part = { kind; cache = None }

let abstract_message = function
  | System _ -> { Cache.role = "system"; content = [ abstract_part "text" ]; marker = false }
  | System_update _ -> { Cache.role = "user"; content = [ abstract_part "text" ]; marker = false }
  | User _ -> { Cache.role = "user"; content = [ abstract_part "text" ]; marker = false }
  | User_content parts ->
      {
        Cache.role = "user";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Assistant { text; reasoning; tool_calls; _ } ->
      {
        Cache.role = "assistant";
        content =
          (match reasoning with
           | Some _ -> [ abstract_part "reasoning" ]
           | None -> [])
          @ (if text <> "" then [ abstract_part "text" ] else [])
          @ List.map (fun _ -> abstract_part "tool-call") tool_calls;
        marker = false;
      }
  | Assistant_content parts ->
      {
        Cache.role = "assistant";
        content =
          List.map
            (function
              | Ai_core.Content_part.Text _ -> abstract_part "text"
              | Ai_core.Content_part.Media _ -> abstract_part "media")
            parts;
        marker = false;
      }
  | Assistant_compaction _ ->
      { Cache.role = "assistant"; content = [ abstract_part "compaction" ]; marker = false }
  | Effort_update _ ->
      { Cache.role = "system"; content = [ abstract_part "effort" ]; marker = false }
  | Tool_result _ | Tool_result_content _ ->
      { Cache.role = "tool"; content = [ abstract_part "tool-result" ]; marker = false }

(* applyCachePolicy over the simplified request; returned manual
   hints are addressed by original message index. *)
let cache_placement request : Cache.manual =
  let system, offset, rest = split_system request.messages in
  let manual =
    {
      request.cache_manual with
      message_hints =
        List.filter_map
          (fun ((index, part), hint) ->
            if index >= offset then Some ((index - offset, part), hint)
            else None)
          request.cache_manual.message_hints;
    }
  in
  let applied =
    Cache.apply
      (Cache.with_manual
         {
           Cache.tools =
             List.map
               (fun (tool : tool) -> Cache.Tool { name = tool.name; cache = None })
               request.tools;
           system = List.map (fun _ -> abstract_part "text") system;
           messages = List.map abstract_message rest;
           cache = request.cache;
           explicit = explicit_of_request request;
         }
         manual)
  in
  let placed = Cache.manual_of_applied applied in
  {
    placed with
    message_hints =
      List.map
        (fun ((index, part), hint) -> ((index + offset, part), hint))
        placed.message_hints;
  }

(* Marker decisions in lowering order: system + messages first
   (lowerMessages), then tools (fromRequest object order), sharing
   one 4-breakpoint budget. Returns (message markers by original
   index, tool markers). A marker is only spent on parts the
   lowering writes cache_control for (text / tool-result). *)
let cache_markers request =
  let explicit = explicit_of_request request in
  let writer =
    match request.cache_marker_writer with
    | Some writer -> writer
    | None -> explicit <> Cache.No_explicit
  in
  if not writer then ([], List.map (fun _ -> None) request.tools)
  else
    let placed = cache_placement request in
    let breakpoints = Cache.new_breakpoints () in
    let system, offset, _ = split_system request.messages in
    let message_markers =
      List.mapi
        (fun index message ->
          let hint =
            if index < offset then List.assoc_opt index placed.system_hints
            else
              (* text part index within the abstract message *)
              let part_index =
                match message with
                | Assistant { text; reasoning; _ } ->
                    if text = "" then None
                    else Some (if reasoning = None then 0 else 1)
                | System _ | System_update _ | User _ | Tool_result _
                | Tool_result_content _ ->
                    Some 0
                | Assistant_compaction _ | Effort_update _ -> None
                | Assistant_content parts | User_content parts ->
                    let rec first_text index = function
                      | [] -> None
                      | Ai_core.Content_part.Text _ :: _ -> Some index
                      | _ :: rest -> first_text (index + 1) rest
                    in
                    first_text 0 parts
              in
              Option.bind part_index (fun part ->
                  List.assoc_opt (index, part) placed.message_hints)
          in
          ignore system;
          (index, Cache.cache_control breakpoints hint))
        request.messages
    in
    let tool_markers =
      List.mapi
        (fun index _ ->
          Cache.cache_control breakpoints (List.assoc_opt index placed.tool_hints))
        request.tools
    in
    (message_markers, tool_markers)

let body request =
  let custom = custom_tools request.tools request.freeform_formats in
  let message_markers, tool_markers = cache_markers request in
  let fields =
    [
      ("model", str request.model);
      ( "messages",
        Message.Array
          (let lowered =
             List.mapi
               (fun index message ->
                 ( message,
                   lower_messages_cached ~custom ~groq:request.groq
                     (Option.join (List.assoc_opt index message_markers))
                     message ))
               request.messages
           in
           (* openai-chat.ts lowerMessages: a system update merges
              into the previous user turn (string concat or array
              append); otherwise it stands as its own user turn. *)
           List.fold_left
             (fun acc (message, items) ->
               match (message, items, List.rev acc) with
               | System_update _, [ item ], previous :: rest
                 when string_field "role" previous = Some "user" -> (
                   let update_text =
                     match field "content" item with
                     | Some (Message.String text) -> Some text
                     | Some (Message.Array [ part ]) ->
                         string_field "text" part
                     | _ -> None
                   in
                   match (update_text, field "content" previous) with
                   | Some text, Some (Message.String content) ->
                       let has_marker =
                         match field "content" item with
                         | Some (Message.Array _) -> true
                         | _ -> false
                       in
                       let merged =
                         if has_marker then
                           obj
                             [
                               ("role", str "user");
                               ( "content",
                                 Message.Array
                                   [
                                     obj
                                       [
                                         ("type", str "text");
                                         ("text", str content);
                                       ];
                                     (match field "content" item with
                                      | Some (Message.Array [ part ]) ->
                                          part
                                      | _ ->
                                          obj
                                            [
                                              ("type", str "text");
                                              ("text", str text);
                                            ]);
                                   ] );
                             ]
                         else
                           obj
                             [
                               ("role", str "user");
                               ("content", str (content ^ "\n" ^ text));
                             ]
                       in
                       List.rev rest @ [ merged ]
                   | Some text, Some (Message.Array parts) ->
                       let part =
                         match field "content" item with
                         | Some (Message.Array [ part ]) -> part
                         | _ ->
                             obj
                               [ ("type", str "text"); ("text", str text) ]
                       in
                       List.rev rest
                       @ [
                           obj
                             [
                               ("role", str "user");
                               ("content", Message.Array (parts @ [ part ]));
                             ];
                         ]
                   | _ -> acc @ items)
               | _ -> acc @ items)
             [] lowered) );
    ]
  in
  let fields =
    if request.tools = [] then
      if has_tool_history request.messages then
        fields @ [ ("tools", Message.Array []) ]
      else fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              (List.mapi
                 (fun index (tool : tool) ->
                   (* lowerTool: custom when freeform resolves,
                      else the JSON function tool. *)
                   let lowered =
                     match List.assoc_opt tool.name custom with
                     | Some custom ->
                         [
                           ("type", str "custom");
                           ( "custom",
                             obj
                               [
                                 ("name", str tool.name);
                                 ( "description",
                                   str
                                     (Ai_freeform.description
                                        {
                                          Ai_freeform.name = tool.name;
                                          description = tool.description;
                                          input_schema =
                                            json_of_message tool.input_schema;
                                          freeform = tool.freeform;
                                          native = tool.native <> None;
                                        }
                                        custom) );
                                 ( "format",
                                   match Ai_freeform.grammar custom with
                                   | Some (syntax, definition) ->
                                       obj
                                         [
                                           ("type", str "grammar");
                                           ( "grammar",
                                             obj
                                               [
                                                 ("syntax", str syntax);
                                                 ( "definition",
                                                   str definition );
                                               ] );
                                         ]
                                   | None ->
                                       obj [ ("type", str "text") ] );
                               ] );
                         ]
                     | None ->
                         [
                           ("type", str "function");
                           ( "function",
                             obj
                               ([
                                  ("name", str tool.name);
                                  ("description", str tool.description);
                                  ("parameters", tool.input_schema);
                                ]
                               @
                               if supports_strict_mode request && not request.groq then
                                 [ ("strict", Message.Bool false) ]
                               else []) );
                         ]
                   in
                   obj
                     (lowered
                     @
                     match List.nth_opt tool_markers index with
                     | Some (Some marker) -> [ ("cache_control", marker) ]
                     | _ -> []))
                 request.tools) );
        ]
  in
  (* A forced name must be one of the request's tools
     (empty-tool-choice.test.ts); auto/none/required without
     active tools are omitted below. *)
  (match request.tool_choice with
   | Some (Function name)
     when not
            (List.exists (fun (tool : tool) -> tool.name = name) request.tools)
     ->
       failwith
         (Printf.sprintf
            "Tool choice names %S, which is not one of the request's tools"
            name)
   | _ -> ());
  let fields =
    match (request.tools, request.tool_choice) with
    | [], _ | _, None -> fields
    | _, Some choice ->
        let value =
          match choice with
          | Auto -> str "auto"
          | None_choice -> str "none"
          | Required -> str "required"
          | Function name ->
              (* lowerToolChoice: custom when the tool goes out
                 custom. *)
              if List.mem_assoc name custom then
                obj
                  [
                    ("type", str "custom");
                    ("custom", obj [ ("name", str name) ]);
                  ]
              else
                obj
                  [
                    ("type", str "function");
                    ("function", obj [ ("name", str name) ]);
                  ]
        in
        fields @ [ ("tool_choice", value) ]
  in
  let fields = fields @ [ ("stream", Message.Bool true) ] in
  let fields =
    if request.stream_usage then
      fields
      @ [ ("stream_options", obj [ ("include_usage", Message.Bool true) ]) ]
    else fields
  in
  let fields =
    opt_field (max_tokens_field request)
      (Option.map (fun i -> Message.Int i) request.max_tokens)
      fields
  in
  let float_opt name value fields =
    opt_field name (Option.map (fun f -> Message.Float f) value) fields
  in
  let fields = float_opt "temperature" request.temperature fields in
  let fields = float_opt "top_p" request.top_p fields in
  let fields = float_opt "frequency_penalty" request.frequency_penalty fields in
  let fields = float_opt "presence_penalty" request.presence_penalty fields in
  let fields =
    opt_field "seed" (Option.map (fun i -> Message.Int i) request.seed) fields
  in
  let fields =
    opt_field "stop"
      (Option.map
         (fun stops -> Message.Array (List.map str stops))
         request.stop)
      fields
  in
  let fields =
    opt_field "reasoning_effort" (Option.map str request.reasoning_effort) fields
  in
  (* lowerOptions: store explicit false only where supported;
     prompt_cache_key only when caller proved affinity support;
     parallel_tool_calls only with active tools. *)
  let fields =
    if supports_store request then
      fields @ [ ("store", Message.Bool (Option.value request.store ~default:false)) ]
    else fields
  in
  let fields =
    opt_field "prompt_cache_key" (Option.map str request.prompt_cache_key) fields
  in
  let fields =
    fields
    @ Cache.openai_ttl_fields (explicit_of_request request) request.cache
  in
  let fields =
    opt_field "verbosity" (Option.map str request.verbosity) fields
  in
  let fields =
    opt_field "service_tier" (Option.map str request.service_tier) fields
  in
  let fields =
    if request.tools = [] then fields
    else
      opt_field "parallel_tool_calls"
        (Option.map (fun b -> Message.Bool b) request.parallel_tool_calls)
        fields
  in
  let fields =
    if not request.groq then fields
    else
      let gpt_oss = contains_sub (String.lowercase_ascii request.model) "gpt-oss" in
      let format =
        match request.reasoning_format with
        | Some _ as value -> value
        | None ->
            if request.include_reasoning <> None || gpt_oss then None
            else Some "parsed"
      in
      fields
      |> opt_field "reasoning_format" (Option.map str format)
      |> opt_field "include_reasoning"
           (Option.map (fun b -> Message.Bool b) request.include_reasoning)
      |> opt_field "user" (Option.map str request.user)
  in
  let fields =
    opt_field "metadata"
      (Option.map
         (fun pairs -> obj (List.map (fun (k, v) -> (k, str v)) pairs))
         request.metadata)
      fields
  in
  let fields =
    opt_field "safety_identifier" (Option.map str request.safety_identifier)
      fields
  in
  obj fields

(* --- error classification (provider-error.ts, full port in
   Provider_error; this keeps the flat error shape) --- *)

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  (* AIError.retryAfterMs: only QuotaExceeded / RateLimit /
     Provider-internal reasons carry it (provider-error.ts). *)
  retry_after_ms : int option;
  (* AIError.reason retention (error-retention.test.ts): the complete
     provider event/response body verbatim, the HTTP context it
     arrived on, and the decode cause for malformed frames. *)
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

(* framing.ts decoder failure on a whole SSE body: InvalidOutput,
   the same settlement send_sse gives the streaming path. *)
let framing_error message =
  {
    message;
    problem = "invalid-output";
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let lh = String.length h and ln = String.length n in
  let rec go i =
    if i + ln > lh then false
    else if String.sub h i ln = n then true
    else go (i + 1)
  in
  ln = 0 || go 0

(* classifyProviderFailure with the full executor context: the raw
   response body, http status/headers (x-amzn-errortype,
   x-should-retry) and the parsed retry-after all feed the
   decision, as in executor.ts. Callers that only have a streamed
   error frame pass it as [raw_body]. *)
let classify ~message ?status ?code ?raw_body ?url ?headers ?retry_after_ms
    ?cause () =
  (* provider-codes.ts: reportedCode comes from the raw body alone;
     a caller-supplied code is display fallback, never a
     classification signal. *)
  let data = None in
  let http =
    match (status, headers) with
    | Some status, Some headers ->
        Some
          {
            Provider_error.url = Option.value url ~default:"";
            status;
            headers =
              List.map
                (fun (k, v) -> (String.lowercase_ascii k, v))
                headers;
          }
    | _ -> None
  in
  let reason =
    Provider_error.classify_provider_failure ~message ?status ?raw_body ?data
      ?http ?retry_after_ms ()
  in
  {
    message;
    problem = Provider_error.problem_of_reason reason;
    status;
    code = (match reason.code with Some _ -> reason.code | None -> code);
    retry_after_ms = reason.retry_after_ms;
    body = raw_body;
    http;
    cause;
  }

(* Attach the HTTP context a streamed error frame arrived on
   (executor withContext): status/headers/url join the retained
   body; a status the frame itself reported wins. *)
let with_http (e : error) ~url ~status ~headers =
  {
    e with
    http =
      Some
        {
          Provider_error.url;
          status;
          headers =
            List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers;
        };
    status = (match e.status with Some _ -> e.status | None -> Some status);
  }

(* --- stream parser --- *)

type tool_state = {
  mutable id : string option;
  mutable name : string option;
  input : Buffer.t;
  mutable started : bool;
  (* A custom call: input holds the JSON fragment re-encoded
     from the raw stream; it closes at finish. *)
  mutable custom : bool;
}

type parser = {
  metadata_key : string;
  (* OpenAIFreeform.tools(request) for this stream. *)
  custom_tools : (string * Ai_freeform.custom) list;
  require_finish_reason : bool;
  include_raw : bool;
  mutable text_open : bool;
  mutable reasoning_open : bool;
  mutable reasoning_text_observed : bool;
  mutable refused : bool;
  tools : (int, tool_state) Hashtbl.t;
  mutable latest_tool_index : int option;
  mutable next_tool_index : int;
  mutable usage : Turn.usage option;
  mutable finish : Turn.finish_details option;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "openai") ?(require_finish_reason = true)
    ?(include_raw = false) ?(custom_tools = []) () =
  {
    metadata_key;
    custom_tools;
    require_finish_reason;
    include_raw;
    text_open = false;
    reasoning_open = false;
    reasoning_text_observed = false;
    refused = false;
    tools = Hashtbl.create 4;
    latest_tool_index = None;
    next_tool_index = 0;
    usage = None;
    finish = None;
    finished = false;
  }

let map_finish_reason = function
  | "stop" | "end" -> Ok Turn.Stop
  | "length" | "model_context_window_exceeded" -> Ok Turn.Length
  | "content_filter" | "sensitive" -> Ok Turn.Content_filter
  | "function_call" | "tool_calls" -> Ok Turn.Tool_calls
  | "error" ->
      Error
        {
          message = "Provider reported an error (finish_reason: error)";
          problem = "unknown";
          status = None;
          code = None; retry_after_ms = None; body = None; http = None; cause = None;
        }
  | "network_error" ->
      Error
        {
          message =
            "Provider reported a network error (finish_reason: network_error)";
          problem = "internal";
          status = None;
          code = None; retry_after_ms = None; body = None; http = None; cause = None;
        }
  | _ -> Ok Turn.Unknown

let sum_tokens values =
  let present = List.filter_map (fun v -> v) values in
  match present with
  | [] -> None
  | _ -> Some (List.fold_left ( +. ) 0. present)

let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let input = float_field "prompt_tokens" usage in
      let completion = float_field "completion_tokens" usage in
      let details name = field name usage in
      let cached =
        match details "prompt_tokens_details" with
        | Some d -> (
            match float_field "cached_tokens" d with
            | Some _ as v -> v
            | None -> float_field "prompt_cache_hit_tokens" usage)
        | None -> float_field "prompt_cache_hit_tokens" usage
      in
      let cached =
        match cached with
        | Some _ -> cached
        | None -> (
            match float_field "cached_tokens" usage with
            | Some _ as v -> v
            | None -> float_field "cache_read_input_tokens" usage)
      in
      let cache_write =
        match details "prompt_tokens_details" with
        | Some d -> (
            match float_field "cache_write_tokens" d with
            | Some _ as v -> v
            | None -> float_field "cache_created_input_tokens" usage)
        | None -> float_field "cache_created_input_tokens" usage
      in
      let reasoning =
        match details "completion_tokens_details" with
        | Some d -> (
            match float_field "reasoning_tokens" d with
            | Some _ as v -> v
            | None -> float_field "reasoning_tokens" usage)
        | None -> float_field "reasoning_tokens" usage
      in
      let total = float_field "total_tokens" usage in
      let output =
        match (completion, reasoning, total) with
        | Some c, Some r, Some t
          when Some t = sum_tokens [ input; completion; reasoning ] ->
            Some (c +. r)
        | _ -> completion
      in
      let non_cached =
        match input with
        | None -> None
        | Some i ->
            Some
              (max 0.
                 (i
                  -. Option.value (sum_tokens [ cached; cache_write ])
                       ~default:0.))
      in
      let cost_usd, cost_source =
        Turn.reported_billing ~cost:(float_field "cost" usage)
          ~copilot_nano_aiu:
            (Option.bind (field "copilot_usage" usage)
               (float_field "total_nano_aiu"))
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cached;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = reasoning;
          totalTokens =
            (match total with
             | Some _ -> total
             | None -> sum_tokens [ input; output ]);
          cost_usd;
          cost_source;
        }

let reasoning_delta delta =
  let pick name =
    match string_field name delta with
    | Some text when text <> "" -> Some (name, text)
    | _ -> None
  in
  match pick "reasoning_content" with
  | Some _ as v -> v
  | None -> (
      match pick "reasoning" with
      | Some _ as v -> v
      | None -> pick "reasoning_text")

(* openai-chat.ts detailText: reasoning_details text/summary win
   over the scalar field; Kimi bare summary is hidden when scalar
   reasoning text was observed (it duplicates reasoning_content). *)
let reasoning_detail_text delta ~hide_summary =
  match field "reasoning_details" delta with
  | Some (Message.Array items) ->
      let texts =
        List.filter_map
          (fun item ->
            match string_field "type" item with
            | Some "reasoning.text" -> string_field "text" item
            | Some "reasoning.summary" -> string_field "summary" item
            | Some "summary" when not hide_summary ->
                string_field "summary" item
            | _ -> None)
          items
        |> List.filter (fun text -> text <> "")
      in
      if texts = [] then None else Some (String.concat "" texts)
  | _ -> None

let finish_tool_events parser tool =
  let id = Option.value tool.id ~default:"" in
  let name = Option.value tool.name ~default:"" in
  (* OpenAIFreeform.close: a custom call's JSON fragment closes
     (stream_end delta), then settle parses the raw text; the
     @options header lands in native metadata. A line that isn't
     a JSON object stays raw and fails as malformed input. *)
  let close_events, raw, native =
    if not tool.custom then ([], Buffer.contents tool.input, None)
    else
      let custom = List.assoc_opt name parser.custom_tools in
      let field =
        match custom with
        | Some custom -> custom.Ai_freeform.field
        | None -> "input"
      in
      let streamed =
        match Json.parse (Buffer.contents tool.input ^ Ai_freeform.stream_end) with
        | Ok value -> (
            match Json.find field value with
            | Some (Json.String text) -> Some text
            | _ -> None)
        | Error _ -> None
      in
      let parsed =
        Ai_freeform.parse custom (Option.value streamed ~default:"")
      in
      let native =
        Option.map
          (fun header ->
            [ (parser.metadata_key, obj [ ("header", str header) ]) ])
          parsed.Ai_freeform.header
      in
      ( [
          Turn.Tool_input_delta
            {
              id;
              name;
              namespace = None;
              text = Ai_freeform.stream_end;
            };
        ],
        parsed.Ai_freeform.input,
        native )
  in
  (* ToolStream.finish: strict final parse, malformed local input
     is a tool-input-error event. *)
  let state =
    Ai_tool_stream.start Ai_tool_stream.empty "0" ~id ~name ~input:raw ()
  in
  match Ai_tool_stream.finish ~adapter:"openai-chat" state "0" () with
  | Error _ ->
      close_events
      @ [
          Turn.Tool_input_end { id; name; namespace = None; native };
          Turn.Tool_input_error { id; name; namespace = None; raw };
        ]
  | Ok (_, events) ->
      close_events
      @ List.map
        (function
          | Ai_tool_stream.Input_end { id; name } ->
              Turn.Tool_input_end { id; name; namespace = None; native }
          | Ai_tool_stream.Input_error { id; name; raw } ->
              Turn.Tool_input_error { id; name; namespace = None; raw }
          | Ai_tool_stream.Call { id; name; input; provider_executed } ->
              Turn.Tool_call
                {
                  id;
                  name;
                  namespace = None;
                  input =
                    (let rec convert = function
                       | Json.Null -> Message.Null
                       | Json.Bool value -> Message.Bool value
                       | Json.Number text -> (
                           match int_of_string_opt text with
                           | Some value -> Message.Int value
                           | None -> (
                               match float_of_string_opt text with
                               | Some value -> Message.Float value
                               | None -> Message.String text))
                       | Json.String value -> Message.String value
                       | Json.Array values ->
                           Message.Array (List.map convert values)
                       | Json.Object fields ->
                           Message.Object
                             (List.map
                                (fun (k, v) -> (k, convert v))
                                fields)
                     in
                     convert input);
                  providerExecuted =
                    (if provider_executed then Some true else None);
                  native;
                }
          | Ai_tool_stream.Input_start { id; name } ->
              Turn.Tool_input_start
                {
                  id;
                  name;
                  namespace = None;
                  providerExecuted = None;
                  native = None;
                }
          | Ai_tool_stream.Input_delta { id; name; text; _ } ->
              Turn.Tool_input_delta { id; name; namespace = None; text })
        events

let sorted_tools parser =
  Hashtbl.fold (fun index tool acc -> (index, tool) :: acc) parser.tools []
  |> List.sort (fun (a, _) (b, _) -> compare a b)
  |> List.map snd

let finish_events parser =
  if parser.finish = None && parser.require_finish_reason then
    Error
      {
        message = "OpenAI Chat stream ended without finish_reason";
        problem = "incomplete-stream";
        status = None;
        code = None; retry_after_ms = None; body = None; http = None; cause = None;
      }
  else if
    (* openai-chat.ts: pending tools (missing id/name) are an error
       at finish, except length/content-filter truncation, which
       drops every tool call unconfirmed. *)
    (match parser.finish with
     | Some { Turn.reason = Turn.Length | Turn.Content_filter; _ } -> false
     | _ -> true)
    && List.exists
         (fun tool -> tool.id = None || tool.name = None)
         (sorted_tools parser)
  then
    Error
      {
        message = "OpenAI Chat tool call delta is missing id or name";
        problem = "invalid-output";
        status = None;
        code = None; retry_after_ms = None; body = None; http = None; cause = None;
      }
  else begin
    let events = ref [] in
    let push e = events := e :: !events in
    let incomplete_tools =
      match parser.finish with
      | Some { Turn.reason = Turn.Length | Turn.Content_filter; _ } -> true
      | _ -> false
    in
    let tools = if incomplete_tools then [] else sorted_tools parser in
    let has_tool_calls = tools <> [] in
    if parser.reasoning_open then begin
      push
        (Turn.Reasoning_end
           { id = "reasoning-0"; text = None; native = None });
      parser.reasoning_open <- false
    end;
    List.iter (fun tool -> List.iter push (finish_tool_events parser tool)) tools;
    Hashtbl.clear parser.tools;
    if parser.text_open then begin
      push (Turn.Text_end { id = "text-0"; text = None; native = None });
      parser.text_open <- false
    end;
    let finish =
      match parser.finish with
      | Some f ->
          if f.reason = Turn.Stop && has_tool_calls then
            { f with reason = Turn.Tool_calls }
          else f
      | None ->
          {
            Turn.reason =
              (if has_tool_calls then Turn.Tool_calls else Turn.Stop);
            detail = None;
            raw = None;
          }
    in
    let finish =
      if parser.refused && finish.reason = Turn.Stop then
        { finish with reason = Turn.Content_filter; raw = Some "refusal" }
      else finish
    in
    push
      (Turn.Finish { finish; usage = parser.usage; native = None });
    parser.finished <- true;
    Ok (List.rev !events)
  end

let step_inner parser payload =
  if payload = "[DONE]" then finish_events parser
  else
    match Stream.Json.parse_opt payload with
    | None ->
        Error
          {
            message = "Invalid openai-chat stream event";
            problem = "unknown";
            status = None;
            code = None; retry_after_ms = None; body = None; http = None; cause = None;
          }
    | Some json -> (
        match field "error" json with
        | Some (Message.Object _ as error_json) ->
            let message =
              Option.value (string_field "message" error_json) ~default:""
            in
            let code, status =
              match field "code" error_json with
              | Some (Message.String c) -> (Some c, None)
              | Some (Message.Int i) -> (None, Some i)
              | Some (Message.Float f) -> (None, Some (int_of_float f))
              | _ -> (None, None)
            in
            Error (classify ~message ?status ?code ~raw_body:payload ())
        | Some Message.Null | None -> (
            let choice =
              match field "choices" json with
              | Some (Message.Array (first :: _)) -> Some first
              | _ -> None
            in
            let usage =
              match map_usage (field "usage" json) with
              | Some _ as u -> u
              | None -> (
                  match choice with
                  | Some c -> map_usage (field "usage" c)
                  | None -> None)
            in
            (match usage with
             | Some _ -> parser.usage <- usage
             | None -> ());
            let had_finish = parser.finish <> None in
            let raw_finish =
              Option.bind choice (fun c -> string_field "finish_reason" c)
            in
            let finish_result =
              match raw_finish with
              | None -> Ok ()
              | Some raw -> (
                  match map_finish_reason raw with
                  | Error e -> Error e
                  | Ok reason ->
                      if parser.finish = None then
                        parser.finish <-
                          Some
                            {
                              Turn.reason;
                              detail = None;
                              raw =
                                Some
                                  (Option.value
                                     (Option.bind choice (fun c ->
                                          string_field "native_finish_reason" c))
                                     ~default:raw);
                            };
                      Ok ())
            in
            match finish_result with
            | Error e -> Error e
            | Ok () ->
                let events = ref [] in
                let push e = events := e :: !events in
                let delta =
                  Option.bind choice (fun c -> field "delta" c)
                  |> Option.value ~default:(Message.Object [])
                in
                (match
                   let scalar = reasoning_delta delta in
                   let observed =
                     parser.reasoning_text_observed || scalar <> None
                   in
                   parser.reasoning_text_observed <- observed;
                   match
                     reasoning_detail_text delta ~hide_summary:observed
                   with
                   | Some _ as detail -> detail
                   | None -> Option.map snd scalar
                 with
                 | Some text ->
                     if not parser.reasoning_open then begin
                       push
                         (Turn.Reasoning_start
                            { id = "reasoning-0"; native = None });
                       parser.reasoning_open <- true
                     end;
                     push
                       (Turn.Reasoning_delta
                          { id = "reasoning-0"; text; native = None })
                 | None -> ());
                (match string_field "content" delta with
                 | Some text when text <> "" ->
                     if not parser.text_open then begin
                       push
                         (Turn.Text_start { id = "text-0"; native = None });
                       parser.text_open <- true
                     end;
                     push
                       (Turn.Text_delta
                          { id = "text-0"; text; native = None })
                 | _ -> ());
                (match string_field "refusal" delta with
                 | Some text when text <> "" ->
                     if not parser.text_open then begin
                       push
                         (Turn.Text_start { id = "text-0"; native = None });
                       parser.text_open <- true
                     end;
                     push
                       (Turn.Text_delta
                          { id = "text-0"; text; native = None });
                     parser.refused <- true
                 | _ -> ());
                let tool_deltas =
                  match field "tool_calls" delta with
                  | Some (Message.Array items) -> items
                  | _ -> []
                in
                if
                  had_finish
                  && List.exists
                       (fun tool_json ->
                         (match string_field "id" tool_json with
                          | Some id -> id <> ""
                          | None -> false)
                         || (match
                               Option.bind (field "function" tool_json)
                                 (string_field "name")
                             with
                             | Some name -> name <> ""
                             | None -> false)
                         || (match
                               Option.bind (field "function" tool_json)
                                 (string_field "arguments")
                             with
                             | Some args -> args <> ""
                             | None -> false)
                         || (match
                               Option.bind (field "custom" tool_json)
                                 (string_field "input")
                             with
                             | Some input -> input <> ""
                             | None -> false))
                       tool_deltas
                then
                  Error
                    {
                      message =
                        "OpenAI Chat received content after the finish reason";
                      problem = "invalid-output";
                      status = None;
                      code = None;
                      retry_after_ms = None;
                      body = Some payload;
                      http = None;
                      cause = None;
                    }
                else begin
                List.iteri
                  (fun position tool_json ->
                    let index =
                      match int_field "index" tool_json with
                      | Some i -> i
                      | None ->
                          (* toolIndexByID: durable identity first,
                             then batch position / latest; a new id
                             landing on a different call's slot opens
                             a fresh index. *)
                          let incoming_id =
                            match string_field "id" tool_json with
                            | Some id when id <> "" -> Some id
                            | _ -> None
                          in
                          let matched =
                            Option.bind incoming_id (fun id ->
                                Hashtbl.fold
                                  (fun idx tool acc ->
                                    match acc with
                                    | Some _ -> acc
                                    | None ->
                                        if tool.id = Some id then Some idx
                                        else None)
                                  parser.tools None)
                          in
                          (match matched with
                           | Some idx -> idx
                           | None ->
                               let fallback =
                                 if List.length tool_deltas > 1 then position
                                 else
                                   Option.value parser.latest_tool_index
                                     ~default:position
                               in
                               (match
                                  ( incoming_id,
                                    Hashtbl.find_opt parser.tools fallback )
                                with
                                | Some id, Some existing
                                  when existing.id <> None
                                       && existing.id <> Some id ->
                                    parser.next_tool_index
                                | _ -> fallback))
                    in
                    parser.latest_tool_index <- Some index;
                    parser.next_tool_index <-
                      max parser.next_tool_index (index + 1);
                    let tool =
                      match Hashtbl.find_opt parser.tools index with
                      | Some t -> t
                      | None ->
                          let t =
                            {
                              id = None;
                              name = None;
                              input = Buffer.create 64;
                              started = false;
                              custom = false;
                            }
                          in
                          Hashtbl.replace parser.tools index t;
                          t
                    in
                    (match string_field "id" tool_json with
                     | Some id when id <> "" ->
                         if tool.id = None then tool.id <- Some id
                     | _ -> ());
                    let function_json =
                      Option.value (field "function" tool_json)
                        ~default:(Message.Object [])
                    in
                    let custom_json = field "custom" tool_json in
                    (match
                       (match string_field "name" function_json with
                        | Some _ as name -> name
                        | None ->
                            Option.bind custom_json (string_field "name"))
                     with
                     | Some name when name <> "" ->
                         if tool.name = None then tool.name <- Some name
                     | _ -> ());
                    (* Custom calls stream raw text; re-encode it
                       as JSON arguments for the call's field
                       (streamStart on opening, streamDelta
                       after). *)
                    let fragment =
                      match custom_json with
                      | Some custom_json ->
                          let raw =
                            Option.value
                              (string_field "input" custom_json)
                              ~default:""
                          in
                          if tool.custom then Ai_freeform.stream_delta raw
                          else begin
                            tool.custom <- true;
                            Ai_freeform.stream_start
                              (Option.bind tool.name (fun name ->
                                   List.assoc_opt name parser.custom_tools))
                              raw
                          end
                      | None ->
                          Option.value
                            (string_field "arguments" function_json)
                            ~default:""
                    in
                    (match (tool.id, tool.name) with
                     | Some id, Some name ->
                         if not tool.started then begin
                           tool.started <- true;
                           push
                             (Turn.Tool_input_start
                                {
                                  id;
                                  name;
                                  namespace = None;
                                  providerExecuted = None;
                                  native = None;
                                })
                         end;
                         if fragment <> "" then begin
                           Buffer.add_string tool.input fragment;
                           push
                             (Turn.Tool_input_delta
                                {
                                  id;
                                  name;
                                  namespace = None;
                                  text = fragment;
                                })
                         end
                     | _ -> Buffer.add_string tool.input fragment))
                  tool_deltas;
                Ok (List.rev !events)
                end)
        | Some _ ->
            Error
              {
                message = "Invalid openai-chat stream event";
                problem = "invalid-output";
                status = None;
                code = None; retry_after_ms = None; body = Some payload; http = None; cause = None;
              })

(* Parse a whole SSE body (framing.sseWithDone) into neutral events. *)
let step parser payload =
  Turn.with_raw parser.include_raw payload (step_inner parser payload)

let parse_sse ?metadata_key ?require_finish_reason ?include_raw
    ?custom_tools body =
  try (
  let parser =
    create_parser ?metadata_key ?require_finish_reason ?include_raw
      ?custom_tools ()
  in
  let payloads = Stream.parse_all ~include_done:true body in
  let rec go acc = function
    | [] ->
        if parser.finished then Ok (List.rev acc)
        else
          (match finish_events parser with
           | Ok events -> Ok (List.rev acc @ events)
           | Error e -> Error e)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (framing_error message)
