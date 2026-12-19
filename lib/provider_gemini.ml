(* Gemini (generate-content) protocol adapter, aligned with opencode
   packages/ai/src/protocols/gemini.ts (adapter id "gemini", api name
   "generate-content", DEFAULT_BASE_URL, model-embedding SSE path,
   request lowering, thought signatures, stream parser state machine,
   finish/usage mapping, prompt-feedback blocking, error finish
   reasons) and protocols/utils/gemini-generate-content.ts
   (content-filter finish reasons). Error classification reuses the
   provider-error.ts core cases in Provider_openai.classify. *)

let adapter = "gemini"
let api_name = "generate-content"
let default_base_url = "https://generativelanguage.googleapis.com/v1beta"

(* Gemini's path embeds the model id and pins SSE framing at the URL. *)
let path model = "/models/" ^ model ^ ":streamGenerateContent?alt=sse"

(* Google documents this sentinel for replaying function calls after
   their original signature was lost. *)
let skip_thought_signature_validator = "skip_thought_signature_validator"

(* Gemini 2.5 rejects a budget under the model's minimum: 512 on
   Flash-Lite, the highest, and 128 on Pro. *)
let min_thinking_budget = 512

let native_keys =
  [ "cachedContent"; "safetySettings"; "serviceTier"; "thinkingConfig" ]

let lower = String.lowercase_ascii

let starts_with prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

(* Gemini 3 accepts media nested inside function responses; matched
   Gemini 2.5 variants reject it, so their tool-result attachments
   lower as a separate user turn instead. Original regex:
   /gemini-2[.-]5(?:[.-]|$)/i *)
let routes_legacy_tool_media model_id =
  let s = lower model_id in
  let n = String.length s in
  let rec find i =
    if i + 10 > n then false
    else if
      String.sub s i 8 = "gemini-2"
      && (s.[i + 8] = '.' || s.[i + 8] = '-')
      && s.[i + 9] = '5'
      && (i + 10 = n || s.[i + 10] = '.' || s.[i + 10] = '-')
    then true
    else find (i + 1)
  in
  find 0

(* Blacklist: Gemini 1.x/2.x ignore or reject explicit function call
   ids. Every other model id (Gemini 3+, gemma, anything
   unrecognized) gets them. Original regex: /^gemini(?:-live)?-(\d+)/i *)
let omits_function_call_ids model_id =
  let s = lower model_id in
  let rest =
    if starts_with "gemini-live-" s then
      Some (String.sub s 12 (String.length s - 12))
    else if starts_with "gemini-" s then
      Some (String.sub s 7 (String.length s - 7))
    else None
  in
  match rest with
  | None -> false
  | Some rest ->
      let rec digits i acc =
        if i < String.length rest && rest.[i] >= '0' && rest.[i] <= '9'
        then digits (i + 1) ((acc * 10) + Char.code rest.[i] - Char.code '0')
        else (i, acc)
      in
      let count, major = digits 0 0 in
      count > 0 && major < 3

type tool = Provider_openai.tool

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  signature : string option;
}

type part = Ai_core.Content_part.t

type message =
  | System of string
      (* chronological system update, wrapped as user text *)
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      text_signature : string option;
      reasoning : string option;
      reasoning_signature : string option;
      tool_calls : tool_call list;
    }
  | Tool_result of { id : string; name : string; content : string }
  | Tool_result_content of { id : string; name : string; content : part list }
  (* Generated media replays as model-role inline data. *)
  | Assistant_content of part list

type tool_choice = Auto | None_choice | Required | Function of string

type thinking_config = {
  thinking_budget : int option;
  include_thoughts : bool option;
  thinking_level : string option; (* minimal|low|medium|high *)
}

type options = {
  cached_content : string option;
  safety_settings : Message.json option;
  service_tier : string option; (* standard|flex|priority *)
  thinking_config : thinking_config option;
  labels : (string * string) list;
  continuation_token : string option;
}

let default_options =
  {
    cached_content = None;
    safety_settings = None;
    service_tier = None;
    thinking_config = None;
    labels = [];
    continuation_token = None;
  }

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
  options : options;
}

let default_request ~provider ~model messages =
  {
    provider;
    model;
    system = [];
    messages;
    tools = [];
    tool_choice = None;
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    options = default_options;
  }

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let escape_system_update_text text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (function
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | c -> Buffer.add_char buf c)
    text;
  Buffer.contents buf

let wrap_system_update text =
  "<system-update>\n" ^ escape_system_update_text text ^ "\n</system-update>"

(* ProviderShared.fitThinkingBudget *)
let fit_thinking_budget budget max_tokens =
  match max_tokens with
  | None -> budget
  | Some max_tokens ->
      if float_of_int budget <= float_of_int max_tokens /. 2. then budget
      else max min_thinking_budget (max_tokens / 2)

let text_part ?signature text =
  obj (opt_field "thoughtSignature" (Option.map str signature) [ ("text", str text) ])

let lower_tool (tool : tool) =
  obj
    [
      ("name", str tool.name);
      ("description", str tool.description);
      ("parametersJsonSchema", tool.input_schema);
    ]

let lower_tool_config = function
  | Auto -> obj [ ("functionCallingConfig", obj [ ("mode", str "AUTO") ]) ]
  | None_choice ->
      obj [ ("functionCallingConfig", obj [ ("mode", str "NONE") ]) ]
  | Required -> obj [ ("functionCallingConfig", obj [ ("mode", str "ANY") ]) ]
  | Function name ->
      obj
        [
          ( "functionCallingConfig",
            obj
              [
                ("mode", str "ANY");
                ("allowedFunctionNames", Message.Array [ str name ]);
              ] );
        ]


(* GeminiGenerateContent.mediaPart: video http(s) urls and google
   refs lower as fileData, everything else must be inline. *)
let media_part (asset : Ai_core.Media.asset) =
  let media_type = asset.media_type in
  let starts prefix =
    String.length media_type >= String.length prefix
    && String.sub media_type 0 (String.length prefix) = prefix
  in
  let file_uri =
    match asset.source with
    | Ai_core.Media.Url { url; _ }
      when starts "video/"
           && (starts_with "http://" (lower url)
               || starts_with "https://" (lower url)
               || starts_with "gs://" (lower url)) ->
        Some url
    | Ai_core.Media.Ref { provider; id; _ } when provider = "google" ->
        Some id
    | _ -> None
  in
  match file_uri with
  | Some file_uri ->
      obj
        [
          ( "fileData",
            obj [ ("mimeType", str media_type); ("fileUri", str file_uri) ] );
        ]
  | None -> (
      match Ai_core.Media.inline asset with
      | Some (inline_type, data, _) ->
          obj
            [
              ( "inlineData",
                obj [ ("mimeType", str inline_type); ("data", str data) ] );
            ]
      | None ->
          let source =
            match asset.source with
            | Ai_core.Media.Url _ -> "url"
            | Ai_core.Media.Ref _ -> "ref"
            | _ -> "url"
          in
          failwith
            (Printf.sprintf
               "Gemini requires inline media (bytes or base64); %s sources                 must be materialized first"
               source))

let lower_content_part = function
  | Ai_core.Content_part.Text text -> text_part text
  | Ai_core.Content_part.Media { asset; _ } -> media_part asset

(* Contents lowering. A content is (role, parts); consecutive tool
   results join the open function-response user turn, and a system
   update merges into the previous user turn unless that turn carries
   function responses. *)
let lower_contents request =
  let omit_ids = omits_function_call_ids request.model in
  let contents = ref [] in
  let push role parts = contents := (role, parts) :: !contents in
  let has_function_response parts =
    List.exists (fun part -> field "functionResponse" part <> None) parts
  in
  let legacy_tool_media = routes_legacy_tool_media request.model in
  let pending_media = ref [] in
  let flush_media () =
    if !pending_media <> [] then begin
      push "user"
        (text_part "Attached media from tool result:"
         :: List.rev !pending_media);
      pending_media := []
    end
  in
  let merge_or_push parts =
    match !contents with
    | ("user", previous) :: rest when has_function_response previous ->
        contents := ("user", previous @ parts) :: rest
    | _ -> push "user" parts
  in
  List.iter
    (function
      | (System _ | User _ | User_content _ | Assistant _ | Assistant_content _)
        as message ->
          flush_media ();
          (match message with
           | System text -> (
          let part = text_part (wrap_system_update text) in
          match !contents with
          | ("user", previous) :: rest
            when not (has_function_response previous) ->
              contents := ("user", previous @ [ part ]) :: rest
          | _ -> push "user" [ part ])
           | User text -> push "user" [ text_part text ]
           | User_content parts ->
               push "user" (List.map lower_content_part parts)
           | Assistant_content parts ->
               push "model" (List.map lower_content_part parts)
           | Assistant { text; text_signature; reasoning; reasoning_signature; tool_calls } ->
          let parts = ref [] in
          (match reasoning with
           | Some reasoning_text ->
               parts :=
                 obj
                   (opt_field "thoughtSignature"
                      (Option.map str reasoning_signature)
                      [ ("text", str reasoning_text); ("thought", Message.Bool true) ])
                 :: !parts
           | None -> ());
          if text <> "" then
            parts := text_part ?signature:text_signature text :: !parts;
          (* Parallel Gemini 3 calls may carry one signature on the
             first call; unsigned sibling calls are valid. The first
             unsigned call before any signed one gets the skip
             sentinel. *)
          let has_signed = ref false in
          List.iter
            (fun (call : tool_call) ->
              let signature =
                match call.signature with
                | Some _ as signature -> signature
                | None ->
                    if !has_signed then None
                    else Some skip_thought_signature_validator
              in
              if call.signature <> None then has_signed := true;
              let function_call =
                obj
                  ((if omit_ids then [] else [ ("id", str call.id) ])
                  @ [ ("name", str call.name); ("args", call.input) ])
              in
              parts :=
                obj
                  (opt_field "thoughtSignature" (Option.map str signature)
                     [ ("functionCall", function_call) ])
                :: !parts)
            tool_calls;
               push "model" (List.rev !parts)
           | Tool_result _ | Tool_result_content _ -> assert false)
      | Tool_result { id; name; content } ->
          let function_response =
            obj
              ((if omit_ids then [] else [ ("id", str id) ])
              @ [
                  ("name", str name);
                  ( "response",
                    obj [ ("name", str name); ("content", str content) ] );
                ])
          in
          merge_or_push [ obj [ ("functionResponse", function_response) ] ]
      | Tool_result_content { id; name; content } ->
          let texts =
            List.filter_map
              (function Ai_core.Content_part.Text text -> Some text | _ -> None)
              content
          in
          let media = ref [] in
          List.iter
            (function
              | Ai_core.Content_part.Text _ -> ()
              | Ai_core.Content_part.Media { asset; _ } ->
                  let value = media_part asset in
                  if legacy_tool_media || field "fileData" value <> None then
                    pending_media := value :: !pending_media
                  else media := value :: !media)
            content;
          let function_response =
            obj
              ((if omit_ids then [] else [ ("id", str id) ])
              @ [
                  ("name", str name);
                  ( "response",
                    obj
                      [
                        ("name", str name);
                        ("content", str (String.concat "\n" texts));
                      ] );
                ]
              @
              if !media = [] then []
              else [ ("parts", Message.Array (List.rev !media)) ])
          in
          merge_or_push [ obj [ ("functionResponse", function_response) ] ])
    request.messages;
  flush_media ();
  List.rev !contents
  |> List.map (fun (role, parts) ->
         obj [ ("role", str role); ("parts", Message.Array parts) ])

let generation_config request =
  let thinking =
    match request.options.thinking_config with
    | None -> None
    | Some config ->
        (* A thinkingConfig object that omits includeThoughts asks
           for thoughts. Gemini accepts a budget above maxOutputTokens,
           but thinking then leaves the answer empty, so fit it. *)
        let fields =
          opt_field "thinkingBudget"
            (Option.map
               (fun budget ->
                 Message.Int (fit_thinking_budget budget request.max_tokens))
               config.thinking_budget)
            []
        in
        let fields =
          fields
          @ [
              ( "includeThoughts",
                Message.Bool (Option.value config.include_thoughts ~default:true) );
            ]
        in
        let fields =
          opt_field "thinkingLevel" (Option.map str config.thinking_level) fields
        in
        Some (obj fields)
  in
  let fields =
    []
    |> opt_field "maxOutputTokens" (Option.map (fun v -> Message.Int v) request.max_tokens)
    |> opt_field "temperature" (Option.map (fun v -> Message.Float v) request.temperature)
    |> opt_field "topP" (Option.map (fun v -> Message.Float v) request.top_p)
    |> opt_field "topK" (Option.map (fun v -> Message.Int v) request.top_k)
    |> opt_field "frequencyPenalty"
         (Option.map (fun v -> Message.Float v) request.frequency_penalty)
    |> opt_field "presencePenalty"
         (Option.map (fun v -> Message.Float v) request.presence_penalty)
    |> opt_field "seed" (Option.map (fun v -> Message.Int v) request.seed)
    |> opt_field "stopSequences"
         (Option.map
            (fun stops -> Message.Array (List.map str stops))
            request.stop)
    |> opt_field "thinkingConfig" thinking
  in
  match fields with [] -> None | _ -> Some (obj fields)

let body request =
  let has_tools = request.tools <> [] in
  let fields =
    []
    |> opt_field "cachedContent"
         (Option.map str request.options.cached_content)
  in
  let fields = fields @ [ ("contents", Message.Array (lower_contents request)) ] in
  let fields =
    if request.options.labels = [] then fields
    else
      fields
      @ [
          ( "labels",
            obj (List.map (fun (k, v) -> (k, str v)) request.options.labels) );
        ]
  in
  let fields =
    fields
    |> opt_field "safetySettings" request.options.safety_settings
    |> opt_field "serviceTier" (Option.map str request.options.service_tier)
  in
  let fields =
    if request.system = [] then fields
    else
      fields
      @ [
          ( "systemInstruction",
            obj
              [
                ( "parts",
                  Message.Array
                    (List.map (fun text -> obj [ ("text", str text) ]) request.system) );
              ] );
        ]
  in
  let fields =
    if not has_tools then fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              [
                obj
                  [
                    ( "functionDeclarations",
                      Message.Array (List.map lower_tool request.tools) );
                  ];
              ] );
        ]
  in
  let fields =
    match (has_tools, request.tool_choice) with
    | true, Some choice -> fields @ [ ("toolConfig", lower_tool_config choice) ]
    | _ -> fields
  in
  let fields = opt_field "generationConfig" (generation_config request) fields in
  let fields =
    opt_field "continuationToken"
      (Option.map str request.options.continuation_token)
      fields
  in
  obj fields

(* --- error classification --- *)

type error = Provider_openai.error

let classify = Provider_openai.classify

let error_of_event ?raw json =
  let error_json =
    Option.value (field "error" json) ~default:(Message.Object [])
  in
  let message =
    match string_field "message" error_json with
    | Some message when message <> "" -> message
    | _ -> (
        match string_field "status" error_json with
        | Some status when status <> "" -> status
        | _ -> "Gemini provider error")
  in
  classify ~message ?status:(int_field "code" error_json)
    ?code:(string_field "status" error_json)
    ~raw_body:(Option.value raw ~default:(Provider_openai.json_to_string json)) ()

(* --- finish / usage mapping --- *)

let content_filter_reasons =
  [
    "IMAGE_SAFETY";
    "RECITATION";
    "SAFETY";
    "BLOCKLIST";
    "PROHIBITED_CONTENT";
    "SPII";
    "MODEL_ARMOR";
    "IMAGE_PROHIBITED_CONTENT";
    "IMAGE_RECITATION";
    "LANGUAGE";
  ]

let content_filtered = function
  | Some reason -> List.mem reason content_filter_reasons
  | None -> false

let recoverable_finish_reasons =
  [ "MALFORMED_RESPONSE"; "MALFORMED_FUNCTION_CALL"; "UNEXPECTED_TOOL_CALL" ]

let error_finish_reasons =
  recoverable_finish_reasons
  @ [ "NO_IMAGE"; "TOO_MANY_TOOL_CALLS"; "MISSING_THOUGHT_SIGNATURE" ]

let map_finish_reason finish_reason has_tool_calls =
  match finish_reason with
  | None -> if has_tool_calls then Turn.Tool_calls else Turn.Unknown
  | Some "STOP" -> if has_tool_calls then Turn.Tool_calls else Turn.Stop
  | Some "MAX_TOKENS" -> Turn.Length
  | Some reason when content_filtered (Some reason) -> Turn.Content_filter
  | Some reason when List.mem reason error_finish_reasons -> Turn.Error
  | Some _ -> Turn.Unknown

let terminal_finish_reason = function
  | Some "FINISH_REASON_UNSPECIFIED" | None -> None
  | Some _ as reason -> reason

let sum_tokens = Provider_openai.sum_tokens

(* Gemini reports promptTokenCount with a cachedContentTokenCount
   subset; toolUsePromptTokenCount is additional billed input.
   candidatesTokenCount is exclusive of thoughtsTokenCount, so sum
   the two for the inclusive outputTokens. *)
let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let prompt =
        sum_tokens
          [
            float_field "promptTokenCount" usage;
            float_field "toolUsePromptTokenCount" usage;
          ]
      in
      let cached = float_field "cachedContentTokenCount" usage in
      let thoughts = float_field "thoughtsTokenCount" usage in
      let visible = float_field "candidatesTokenCount" usage in
      let non_cached =
        match (prompt, cached) with
        | Some prompt, Some cached -> Some (max 0. (prompt -. cached))
        | Some prompt, None -> Some prompt
        | None, _ -> None
      in
      let output =
        match visible with
        | Some visible -> Some (visible +. Option.value thoughts ~default:0.)
        | None -> None
      in
      let total =
        match float_field "totalTokenCount" usage with
        | Some _ as total -> total
        | None -> sum_tokens [ prompt; output ]
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = prompt;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cached;
          reasoningTokens = thoughts;
          totalTokens = total;
          cost_usd =
            (match float_field "cost" usage with
             | Some cost when Float.is_finite cost && cost >= 0. -> Some cost
             | _ -> None);
          cost_source =
            (match float_field "cost" usage with
             | Some cost when Float.is_finite cost && cost >= 0. ->
                 Some "provider"
             | _ -> None);
        }

(* Continued requests retain the first request's input instead of
   summing re-billed prompts; output and cost sum across requests. *)
let map_continued_usage usages =
  match usages with
  | [] -> None
  | first :: _ ->
      let sum name = sum_tokens (List.map (float_field name) usages) in
      let merged =
        obj
          (List.filter_map
             (fun (name, value) ->
               Option.map (fun v -> (name, Message.Float v)) value)
             [
               ("promptTokenCount", float_field "promptTokenCount" first);
               ( "toolUsePromptTokenCount",
                 float_field "toolUsePromptTokenCount" first );
               ( "cachedContentTokenCount",
                 float_field "cachedContentTokenCount" first );
               ("candidatesTokenCount", sum "candidatesTokenCount");
               ("thoughtsTokenCount", sum "thoughtsTokenCount");
               ("cost", sum "cost");
             ])
      in
      map_usage (Some merged)

(* --- stream parser --- *)

type parser = {
  route : string;
  metadata_key : string;
  include_raw : bool;
  mutable finish_reason : string option;
  mutable has_tool_calls : bool;
  mutable prompt_feedback : Message.json option;
  mutable usage : Message.json option;
  mutable continued_usage : Message.json list;
  mutable reasoning_id : string option;
  mutable reasoning_signature : string option;
  mutable text_id : string option;
  mutable text_signature : string option;
  mutable next_reasoning_id : int;
  mutable next_text_id : int;
  seen_call_ids : (string, unit) Hashtbl.t;
  mutable generated_ids : int;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "google") ?(route = "google/generate-content")
    ?(include_raw = false) () =
  {
    route;
    metadata_key;
    include_raw;
    finish_reason = None;
    has_tool_calls = false;
    prompt_feedback = None;
    usage = None;
    continued_usage = [];
    reasoning_id = None;
    reasoning_signature = None;
    text_id = None;
    text_signature = None;
    next_reasoning_id = 0;
    next_text_id = 0;
    seen_call_ids = Hashtbl.create 4;
    generated_ids = 0;
    finished = false;
  }

let native_signature parser = function
  | None -> None
  | Some signature ->
      Some
        [
          ( parser.metadata_key,
            obj [ ("thoughtSignature", str signature) ] );
        ]

(* Marks where the transport starts another request for the same
   response (continuationToken checkpoint). Usage is cumulative
   within one request, so the next request counts from zero. *)
let next_request parser =
  parser.finish_reason <- None;
  parser.prompt_feedback <- None;
  parser.continued_usage <-
    parser.continued_usage
    @ [ Option.value parser.usage ~default:(Message.Object []) ];
  parser.usage <- None;
  []

let finish_events parser =
  let prompt_block_reason =
    match parser.finish_reason with
    | Some _ -> None
    | None -> (
        match parser.prompt_feedback with
        | Some feedback -> string_field "blockReason" feedback
        | None -> None)
  in
  let finish_reason =
    match parser.finish_reason with
    | Some _ as reason -> reason
    | None -> prompt_block_reason
  in
  if
    finish_reason = None && parser.usage = None
    && parser.continued_usage = []
  then []
  else begin
    let events = ref [] in
    (match parser.reasoning_id with
     | Some id ->
         events :=
           Turn.Reasoning_end
             {
               id;
               text = None;
               native = native_signature parser parser.reasoning_signature;
             }
           :: !events;
         parser.reasoning_id <- None;
         parser.reasoning_signature <- None
     | None -> ());
    (match parser.text_id with
     | Some id ->
         events :=
           Turn.Text_end
             {
               id;
               text = None;
               native = native_signature parser parser.text_signature;
             }
           :: !events;
         parser.text_id <- None;
         parser.text_signature <- None
     | None -> ());
    let reason =
      match prompt_block_reason with
      | Some _ -> Turn.Content_filter
      | None -> map_finish_reason finish_reason parser.has_tool_calls
    in
    let usage =
      match parser.continued_usage with
      | [] -> map_usage parser.usage
      | continued ->
          map_continued_usage
            (continued
            @ [ Option.value parser.usage ~default:(Message.Object []) ])
    in
    let native =
      match parser.prompt_feedback with
      | None -> None
      | Some feedback ->
          Some [ (parser.metadata_key, obj [ ("promptFeedback", feedback) ]) ]
    in
    parser.finished <- true;
    List.rev !events
    @ [
        Turn.Finish
          {
            finish = { Turn.reason; detail = None; raw = finish_reason };
            usage;
            native;
          };
      ]
  end

let step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | None ->
      Error
        {
          Provider_openai.message =
            Printf.sprintf "Invalid %s stream event" parser.route;
          problem = "unknown";
          status = None;
          code = None; retry_after_ms = None; body = None; http = None; cause = None;
        }
  | Some json -> (
      if field "error" json <> None then
        (* error-retention.test.ts: a non-record error (string or
           explicit null) is a malformed frame, InvalidOutput with
           the raw body retained, not a provider error. *)
        match field "error" json with
        | Some (Message.Object _) -> Error (error_of_event ~raw:payload json)
        | _ ->
            Error
              {
                Provider_openai.message =
                  Printf.sprintf "Invalid %s stream event" parser.route;
                problem = "invalid-output";
                status = None;
                code = None;
                retry_after_ms = None;
                body = Some payload;
                http = None;
                cause = Some "error: expected record";
              }
      else
        let candidate =
          match field "candidates" json with
          | Some (Message.Array (first :: _)) -> Some first
          | _ -> None
        in
        let finish_reason =
          match candidate with
          | Some candidate ->
              terminal_finish_reason (string_field "finishReason" candidate)
          | None -> None
        in
        (* optionalNull: explicit null keeps the previous value. *)
        (match field "promptFeedback" json with
         | Some (Message.Object _ as feedback) ->
             parser.prompt_feedback <- Some feedback
         | _ -> ());
        (match field "usageMetadata" json with
         | Some (Message.Object _ as usage) -> parser.usage <- Some usage
         | _ -> ());
        (match finish_reason with
         | Some _ -> parser.finish_reason <- finish_reason
         | None -> ());
        match finish_reason with
        | Some reason
          when map_finish_reason (Some reason) parser.has_tool_calls
               = Turn.Error ->
            Error
              {
                Provider_openai.message =
                  Printf.sprintf "Gemini stopped with %s" reason;
                problem =
                  (if List.mem reason recoverable_finish_reasons then
                     "incomplete-stream"
                   else "invalid-output");
                status = None;
                code = Some reason; retry_after_ms = None; body = None; http = None; cause = None;
              }
        | _ -> (
            let content =
              match candidate with
              | Some candidate -> field "content" candidate
              | None -> None
            in
            match content with
            | None -> Ok []
            | Some content ->
                (* Response content role is intentionally strict in the
                   original: only "user" | "model". *)
                let role = string_field "role" content in
                if role <> None && role <> Some "user" && role <> Some "model"
                then
                  Error
                    {
                      Provider_openai.message =
                        Printf.sprintf "Invalid %s stream event" parser.route;
                      problem = "unknown";
                      status = None;
                      code = None; retry_after_ms = None; body = None; http = None; cause = None;
                    }
                else
                  let parts =
                    match field "parts" content with
                    | Some (Message.Array parts) -> parts
                    | _ -> []
                  in
                  let events = ref [] in
                  let emit event = events := event :: !events in
                  let end_reasoning () =
                    match parser.reasoning_id with
                    | Some id ->
                        emit
                          (Turn.Reasoning_end
                             {
                               id;
                               text = None;
                               native =
                                 native_signature parser
                                   parser.reasoning_signature;
                             });
                        parser.reasoning_id <- None;
                        parser.reasoning_signature <- None
                    | None -> ()
                  in
                  let end_text () =
                    match parser.text_id with
                    | Some id ->
                        emit
                          (Turn.Text_end
                             {
                               id;
                               text = None;
                               native =
                                 native_signature parser parser.text_signature;
                             });
                        parser.text_id <- None;
                        parser.text_signature <- None
                    | None -> ()
                  in
                  let invalid = ref false in
                  List.iter
                    (fun part ->
                      let known =
                        field "text" part <> None
                        || field "inlineData" part <> None
                        || field "functionCall" part <> None
                        || field "functionResponse" part <> None
                      in
                      if known then begin
                        let signature = string_field "thoughtSignature" part in
                        let thought =
                          field "thought" part = Some (Message.Bool true)
                        in
                        (* Each block kind retains the signature attached
                           to its own parts. *)
                        (match signature with
                         | Some _ when thought ->
                             parser.reasoning_signature <- signature
                         | Some _ when field "text" part <> None ->
                             parser.text_signature <- signature
                         | _ -> ());
                        match field "inlineData" part with
                        | Some _ ->
                            (* Generated media surfaces as first-class
                               output in the original; the neutral event
                               set here has no media event, so keep the
                               raw part. *)
                            emit (Turn.Raw part)
                        | None -> (
                            match
                              ( string_field "text" part,
                                field "functionCall" part )
                            with
                            | Some text, _ when text <> "" ->
                                if thought then begin
                                  end_text ();
                                  let id =
                                    match parser.reasoning_id with
                                    | Some id -> id
                                    | None ->
                                        let id =
                                          Printf.sprintf "reasoning-%d"
                                            parser.next_reasoning_id
                                        in
                                        parser.next_reasoning_id <-
                                          parser.next_reasoning_id + 1;
                                        parser.reasoning_id <- Some id;
                                        emit
                                          (Turn.Reasoning_start
                                             { id; native = None });
                                        id
                                  in
                                  emit
                                    (Turn.Reasoning_delta
                                       {
                                         id;
                                         text;
                                         native =
                                           native_signature parser signature;
                                       })
                                end
                                else begin
                                  end_reasoning ();
                                  let id =
                                    match parser.text_id with
                                    | Some id -> id
                                    | None ->
                                        let id =
                                          Printf.sprintf "text-%d"
                                            parser.next_text_id
                                        in
                                        parser.next_text_id <-
                                          parser.next_text_id + 1;
                                        parser.text_id <- Some id;
                                        emit
                                          (Turn.Text_start
                                             { id; native = None });
                                        id
                                  in
                                  emit
                                    (Turn.Text_delta
                                       {
                                         id;
                                         text;
                                         native =
                                           native_signature parser
                                             parser.text_signature;
                                       });
                                  parser.text_signature <- None
                                end
                            | _, Some call ->
                                let name =
                                  Option.value (string_field "name" call)
                                    ~default:""
                                in
                                if name = "" then invalid := true
                                else begin
                                  let input =
                                    Option.value (field "args" call)
                                      ~default:(Message.Object [])
                                  in
                                  (* A repeated supplier id would replay
                                     as two identical calls, so only the
                                     first occurrence keeps it; omitted
                                     ids get a generated unique id. *)
                                  let supplied = string_field "id" call in
                                  let duplicate =
                                    match supplied with
                                    | Some id ->
                                        Hashtbl.mem parser.seen_call_ids id
                                    | None -> false
                                  in
                                  (match supplied with
                                   | Some id ->
                                       Hashtbl.replace parser.seen_call_ids id
                                         ()
                                   | None -> ());
                                  let id =
                                    match supplied with
                                    | Some id when not duplicate -> id
                                    | _ ->
                                        parser.generated_ids <-
                                          parser.generated_ids + 1;
                                        Printf.sprintf "tool_%d_%d"
                                          (int_of_float
                                             (Unix.gettimeofday () *. 1e6))
                                          parser.generated_ids
                                  in
                                  end_reasoning ();
                                  end_text ();
                                  emit
                                    (Turn.Tool_call
                                       {
                                         id;
                                         name;
                                         namespace = None;
                                         input;
                                         providerExecuted = None;
                                         native =
                                           native_signature parser signature;
                                       });
                                  parser.has_tool_calls <- true
                                end
                            | _ -> ())
                      end)
                    parts;
                  if !invalid then
                    Error
                      {
                        Provider_openai.message =
                          Printf.sprintf "Invalid %s stream event" parser.route;
                        problem = "unknown";
                        status = None;
                        code = None; retry_after_ms = None; body = None; http = None; cause = None;
                      }
                  else Ok (List.rev !events)))

(* Parse a whole SSE body; finish events flush at halt, as the
   original onHalt does. *)
let step parser payload =
  Turn.with_raw parser.include_raw payload (step_inner parser payload)

let parse_sse ?metadata_key ?route ?include_raw body =
  try (
  let parser = create_parser ?metadata_key ?route ?include_raw () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] -> Ok (List.rev acc @ finish_events parser)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)
