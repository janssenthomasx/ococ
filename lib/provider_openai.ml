(* OpenAI Chat protocol adapter, aligned with opencode
   packages/ai/src/protocols/openai-chat.ts (adapter id
   "openai-chat", DEFAULT_BASE_URL, PATH, request lowering, stream
   parser state machine, finish/usage mapping) and
   packages/ai/src/provider-error.ts classification. *)

let adapter = "openai-chat"
let default_base_url = "https://api.openai.com/v1"
let path = "/chat/completions"

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
}

type tool_call = { id : string; name : string; input : Message.json }

type message =
  | System of string
  | User of string
  | Assistant of {
      text : string;
      reasoning : string option;
      tool_calls : tool_call list;
    }
  | Tool_result of { id : string; content : string }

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

(* --- request body (fromRequest) --- *)

let lower_message = function
  | System text -> obj [ ("role", str "system"); ("content", str text) ]
  | User text -> obj [ ("role", str "user"); ("content", str text) ]
  | Assistant { text; reasoning; tool_calls } ->
      let fields =
        [
          ("role", str "assistant");
          ( "content",
            if text = "" && tool_calls <> [] then Message.Null else str text );
        ]
      in
      let fields =
        opt_field "reasoning_content"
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
                       obj
                         [
                           ("id", str call.id);
                           ("type", str "function");
                           ( "function",
                             obj
                               [
                                 ("name", str call.name);
                                 ("arguments", str (json_to_string call.input));
                               ] );
                         ])
                     tool_calls) );
            ]
      in
      obj fields
  | Tool_result { id; content } ->
      obj
        [
          ("role", str "tool");
          ("tool_call_id", str id);
          ("content", str content);
        ]

let has_tool_history messages =
  List.exists
    (function
      | Tool_result _ -> true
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
        "cloudflare-ai-gateway"; "cloudflare-workers-ai" ]
      [ "deepseek.com"; "api.moonshot.ai"; "api.together."; "api.z.ai";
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
         "cloudflare-ai-gateway"; "nvidia"; "zai"; "zai-coding-plan"; "alibaba" ]
    || List.exists (contains_sub url)
         [ "api.moonshot."; "api.together."; "gateway.ai.cloudflare.com";
           "integrate.api.nvidia.com"; "api.z.ai"; "maas.aliyuncs.com"; "dashscope.aliyuncs.com" ])

let body request =
  let fields =
    [
      ("model", str request.model);
      ("messages", Message.Array (List.map lower_message request.messages));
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
              (List.map
                 (fun (tool : tool) ->
                   obj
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
                           if supports_strict_mode request then
                             [ ("strict", Message.Bool false) ]
                           else []) );
                     ])
                 request.tools) );
        ]
  in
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

(* --- error classification (provider-error.ts, core cases) --- *)

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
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

let classify ~message ?status ?code () =
  let code_l = Option.map String.lowercase_ascii code in
  let has_code names =
    match code_l with Some c -> List.mem c names | None -> false
  in
  let problem =
    if
      has_code [ "context_length_exceeded"; "model_context_window_exceeded" ]
      || contains_ci message "context length"
      || contains_ci message "prompt is too long"
    then "context-overflow"
    else if status = Some 413 || contains_ci message "payload too large" then
      "payload-too-large"
    else if
      status = Some 402
      || has_code [ "insufficient_quota"; "billing_error" ]
    then "quota"
    else if
      status = Some 401 || status = Some 403
      || has_code
           [ "authentication_error"; "permission_error"; "api_key_invalid" ]
      || contains_ci message "incorrect api key"
    then "auth"
    else if
      status = Some 429
      || contains_ci message "rate limit"
      || contains_ci message "too many requests"
      || (match code_l with
          | Some c -> contains_ci c "rate_limit"
          | None -> false)
    then "rate-limit"
    else if
      has_code [ "content_filter"; "moderation_blocked"; "refusal" ]
      || contains_ci message "content policy"
    then "content-policy"
    else if
      (match status with Some s -> s >= 500 || s = 408 || s = 409 | None -> false)
      || has_code [ "overloaded_error"; "api_error"; "internal_error" ]
      || contains_ci message "overloaded"
      || contains_ci message "try again"
    then "internal"
    else if
      has_code
        [ "invalid_request"; "invalid_request_error"; "model_not_found" ]
      || (match status with Some s -> s >= 400 && s < 500 | None -> false)
    then "invalid-request"
    else "unknown"
  in
  { message; problem; status; code }

(* --- stream parser --- *)

type tool_state = {
  mutable id : string option;
  mutable name : string option;
  input : Buffer.t;
  mutable started : bool;
}

type parser = {
  metadata_key : string;
  require_finish_reason : bool;
  mutable text_open : bool;
  mutable reasoning_open : bool;
  mutable refused : bool;
  tools : (int, tool_state) Hashtbl.t;
  mutable latest_tool_index : int option;
  mutable next_tool_index : int;
  mutable usage : Turn.usage option;
  mutable finish : Turn.finish_details option;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "openai") ?(require_finish_reason = true) () =
  {
    metadata_key;
    require_finish_reason;
    text_open = false;
    reasoning_open = false;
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
          code = None;
        }
  | "network_error" ->
      Error
        {
          message =
            "Provider reported a network error (finish_reason: network_error)";
          problem = "internal";
          status = None;
          code = None;
        }
  | _ -> Ok Turn.Unknown

let sum_tokens values =
  let present = List.filter_map (fun v -> v) values in
  match present with
  | [] -> None
  | _ -> Some (List.fold_left ( +. ) 0. present)

let map_usage usage_json =
  match usage_json with
  | None -> None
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

let finish_tool_events tool =
  let id = Option.value tool.id ~default:"" in
  let name = Option.value tool.name ~default:"" in
  let raw = Buffer.contents tool.input in
  let call =
    let parsed =
      if String.trim raw = "" then Some (Message.Object [])
      else Stream.Json.parse_opt raw
    in
    match parsed with
    | Some input ->
        Turn.Tool_call
          {
            id;
            name;
            namespace = None;
            input;
            providerExecuted = None;
            native = None;
          }
    | None ->
        Turn.Tool_input_error { id; name; namespace = None; raw }
  in
  [
    Turn.Tool_input_end { id; name; namespace = None; native = None };
    call;
  ]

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
        code = None;
      }
  else begin
    let events = ref [] in
    let push e = events := e :: !events in
    let tools = sorted_tools parser in
    let has_tool_calls = tools <> [] in
    if parser.reasoning_open then begin
      push
        (Turn.Reasoning_end
           { id = "reasoning-0"; text = None; native = None });
      parser.reasoning_open <- false
    end;
    List.iter (fun tool -> List.iter push (finish_tool_events tool)) tools;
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

let step parser payload =
  if payload = "[DONE]" then finish_events parser
  else
    match Stream.Json.parse_opt payload with
    | None ->
        Error
          {
            message = "Invalid openai-chat stream event";
            problem = "unknown";
            status = None;
            code = None;
          }
    | Some json -> (
        match field "error" json with
        | Some error_json ->
            let message =
              Option.value (string_field "message" error_json) ~default:""
            in
            let code, status =
              match field "code" error_json with
              | Some (Message.String c) -> (Some c, None)
              | Some (Message.Int i) -> (None, Some i)
              | _ -> (None, None)
            in
            Error (classify ~message ?status ?code ())
        | None -> (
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
                (match reasoning_delta delta with
                 | Some (_field_name, text) ->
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
                List.iteri
                  (fun position tool_json ->
                    let index =
                      match int_field "index" tool_json with
                      | Some i -> i
                      | None ->
                          if List.length tool_deltas > 1 then position
                          else
                            Option.value parser.latest_tool_index
                              ~default:position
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
                    (match string_field "name" function_json with
                     | Some name when name <> "" ->
                         if tool.name = None then tool.name <- Some name
                     | _ -> ());
                    let fragment =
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
                Ok (List.rev !events)))

(* Parse a whole SSE body (framing.sseWithDone) into neutral events. *)
let parse_sse ?metadata_key ?require_finish_reason body =
  let parser = create_parser ?metadata_key ?require_finish_reason () in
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
