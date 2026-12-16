(* Anthropic Messages protocol adapter, aligned with opencode
   packages/ai/src/protocols/anthropic-messages.ts (adapter id
   "anthropic-messages", DEFAULT_BASE_URL, PATH, DEFAULT_MAX_TOKENS,
   request lowering, SSE event state machine, finish/usage mapping,
   anthropic-version and interleaved-thinking beta headers). *)

let adapter = "anthropic-messages"
let default_base_url = "https://api.anthropic.com/v1"
let path = "/messages"
let default_max_tokens = 32_000
let min_thinking_budget = 1_024

let headers =
  [
    ("anthropic-version", "2023-06-01");
    ("anthropic-beta", "interleaved-thinking-2025-05-14");
  ]

type tool = Provider_openai.tool

type message =
  | User of string
  | Assistant of {
      text : string;
      thinking : string option;
      signature : string option;
      tool_calls : Provider_openai.tool_call list;
    }
  | Tool_result of { id : string; content : string; is_error : bool }

type tool_choice = Auto | Any | None_choice | Tool of string

type thinking =
  | Adaptive
  | Enabled of int (* budget_tokens *)
  | Disabled

type request = {
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  stop_sequences : string list option;
  thinking : thinking option;
  metadata : Message.json option;
  service_tier : string option;
  output_effort : string option;
  cache_auto : bool;
}

let default_request ~model messages =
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
    stop_sequences = None;
    thinking = None;
    metadata = None;
    service_tier = None;
    output_effort = None;
    cache_auto = true;
  }

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field

let text_block text = obj [ ("type", str "text"); ("text", str text) ]

let lower_message = function
  | User text ->
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ text_block text ]);
        ]
  | Assistant { text; thinking; signature; tool_calls } ->
      let blocks = ref [] in
      (match thinking with
       | Some thinking_text ->
           blocks :=
             obj
               [
                 ("type", str "thinking");
                 ("thinking", str thinking_text);
                 ("signature", str (Option.value signature ~default:""));
               ]
             :: !blocks
       | None -> ());
      if text <> "" then blocks := text_block text :: !blocks;
      List.iter
        (fun (call : Provider_openai.tool_call) ->
          blocks :=
            obj
              [
                ("type", str "tool_use");
                ("id", str call.id);
                ("name", str call.name);
                ("input", call.input);
              ]
            :: !blocks)
        tool_calls;
      obj
        [
          ("role", str "assistant");
          ("content", Message.Array (List.rev !blocks));
        ]
  | Tool_result { id; content; is_error } ->
      let block =
        [
          ("type", str "tool_result");
          ("tool_use_id", str id);
          ("content", str content);
        ]
      in
      let block =
        if is_error then block @ [ ("is_error", Message.Bool true) ]
        else block
      in
      obj
        [
          ("role", str "user");
          ("content", Message.Array [ obj block ]);
        ]

let fit_thinking_budget budget max_tokens =
  (* fitThinking: explicit budget below max_tokens, at or above the
     Anthropic minimum. *)
  max min_thinking_budget (min budget (max min_thinking_budget (max_tokens - 1)))

let cache_marker = ("cache_control", obj [ ("type", str "ephemeral") ])

let with_cache_marker = function
  | Message.Object fields -> Message.Object (fields @ [ cache_marker ])
  | other -> other

(* Cache policy "auto" (cache-policy.ts): breakpoints at last tool,
   first and last distinct system parts, conversation tail; cap 4. *)
let body request =
  let max_tokens = Option.value request.max_tokens ~default:default_max_tokens in
  let fields = [ ("model", str request.model) ] in
  let system_parts = List.filter (fun s -> s <> "") request.system in
  let fields =
    if system_parts = [] then fields
    else
      let n = List.length system_parts in
      fields
      @ [
          ( "system",
            Message.Array
              (List.mapi
                 (fun i text ->
                   let block = text_block text in
                   if request.cache_auto && (i = 0 || i = n - 1) then
                     with_cache_marker block
                   else block)
                 system_parts) );
        ]
  in
  let messages = List.map lower_message request.messages in
  let messages =
    if not request.cache_auto then messages
    else
      match List.rev messages with
      | [] -> messages
      | last :: rest ->
          let last =
            match last with
            | Message.Object fields -> (
                match List.assoc_opt "content" fields with
                | Some (Message.Array blocks) ->
                    let blocks =
                      match List.rev blocks with
                      | [] -> blocks
                      | tail :: head ->
                          List.rev (with_cache_marker tail :: head)
                    in
                    Message.Object
                      (List.map
                         (fun (k, v) ->
                           if k = "content" then (k, Message.Array blocks)
                           else (k, v))
                         fields)
                | _ -> last)
            | other -> other
          in
          List.rev (last :: rest)
  in
  let fields = fields @ [ ("messages", Message.Array messages) ] in
  let fields =
    if request.tools = [] then fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              (let n = List.length request.tools in
               List.mapi
                 (fun i (tool : tool) ->
                   let tool_obj =
                     obj
                       [
                         ("name", str tool.name);
                         ("description", str tool.description);
                         ("input_schema", tool.input_schema);
                       ]
                   in
                   if request.cache_auto && i = n - 1 then
                     with_cache_marker tool_obj
                   else tool_obj)
                 request.tools) );
        ]
  in
  let fields =
    match (request.tools, request.tool_choice) with
    | [], _ | _, None -> fields
    | _, Some choice ->
        let value =
          match choice with
          | Auto -> obj [ ("type", str "auto") ]
          | Any -> obj [ ("type", str "any") ]
          | None_choice -> obj [ ("type", str "none") ]
          | Tool name -> obj [ ("type", str "tool"); ("name", str name) ]
        in
        fields @ [ ("tool_choice", value) ]
  in
  let fields =
    fields
    @ [
        ("stream", Message.Bool true);
        ("max_tokens", Message.Int max_tokens);
      ]
  in
  let opt name value fields =
    Provider_openai.opt_field name value fields
  in
  let fields =
    opt "temperature"
      (Option.map (fun f -> Message.Float f) request.temperature)
      fields
  in
  let fields =
    opt "top_p" (Option.map (fun f -> Message.Float f) request.top_p) fields
  in
  let fields =
    opt "top_k" (Option.map (fun i -> Message.Int i) request.top_k) fields
  in
  let fields =
    opt "stop_sequences"
      (Option.map
         (fun stops -> Message.Array (List.map str stops))
         request.stop_sequences)
      fields
  in
  let fields =
    match request.thinking with
    | None -> fields
    | Some Adaptive ->
        fields @ [ ("thinking", obj [ ("type", str "adaptive") ]) ]
    | Some Disabled ->
        fields @ [ ("thinking", obj [ ("type", str "disabled") ]) ]
    | Some (Enabled budget) ->
        fields
        @ [
            ( "thinking",
              obj
                [
                  ("type", str "enabled");
                  ( "budget_tokens",
                    Message.Int (fit_thinking_budget budget max_tokens) );
                ] );
          ]
  in
  let fields =
    opt "output_config"
      (Option.map
         (fun effort -> obj [ ("effort", str effort) ])
         request.output_effort)
      fields
  in
  let fields = opt "metadata" request.metadata fields in
  let fields =
    opt "service_tier" (Option.map str request.service_tier) fields
  in
  obj fields

(* --- finish / usage mapping --- *)

let map_finish_reason = function
  | Some ("end_turn" | "stop_sequence" | "pause_turn") -> Turn.Stop
  | Some ("max_tokens" | "model_context_window_exceeded") -> Turn.Length
  | Some "tool_use" -> Turn.Tool_calls
  | Some "refusal" -> Turn.Content_filter
  | _ -> Turn.Unknown

let sum_tokens = Provider_openai.sum_tokens

let map_usage usage_json =
  match usage_json with
  | None -> None
  | Some usage ->
      let iterations =
        match field "iterations" usage with
        | Some (Message.Array (_ :: _ as items)) -> items
        | _ -> [ usage ]
      in
      let sum name =
        sum_tokens (List.map (float_field name) iterations)
      in
      let non_cached = sum "input_tokens" in
      let cache_read = sum "cache_read_input_tokens" in
      let cache_write = sum "cache_creation_input_tokens" in
      let input = sum_tokens [ non_cached; cache_read; cache_write ] in
      let output = sum "output_tokens" in
      let reasoning =
        sum_tokens
          (List.map
             (fun item ->
               match field "output_tokens_details" item with
               | Some details -> float_field "thinking_tokens" details
               | None -> None)
             iterations)
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cache_read;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = reasoning;
          totalTokens = sum_tokens [ input; output ];
        }

let merge_usage (left : Turn.usage option) (right : Turn.usage option) =
  match (left, right) with
  | None, r -> r
  | l, None -> l
  | Some l, Some r ->
      let pick a b = match b with Some _ -> b | None -> a in
      let non_cached = pick l.nonCachedInputTokens r.nonCachedInputTokens in
      let cache_read = pick l.cacheReadInputTokens r.cacheReadInputTokens in
      let cache_write =
        pick l.cacheWriteInputTokens r.cacheWriteInputTokens
      in
      let input = sum_tokens [ non_cached; cache_read; cache_write ] in
      let output = pick l.outputTokens r.outputTokens in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          contextTokens = pick l.contextTokens r.contextTokens;
          nonCachedInputTokens = non_cached;
          cacheReadInputTokens = cache_read;
          cacheWriteInputTokens = cache_write;
          reasoningTokens = pick l.reasoningTokens r.reasoningTokens;
          totalTokens = sum_tokens [ input; output ];
        }

(* --- stream parser --- *)

type block_kind = Text_block | Thinking_block | Tool_block | Other_block

type tool_state = {
  id : string;
  name : string;
  provider_executed : bool;
  input : Buffer.t;
}

type parser = {
  metadata_key : string;
  blocks : (int, block_kind) Hashtbl.t;
  tools : (int, tool_state) Hashtbl.t;
  signatures : (int, string * bool) Hashtbl.t;
  mutable usage : Turn.usage option;
  mutable pending_finish : Turn.finish_details option;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "anthropic") () =
  {
    metadata_key;
    blocks = Hashtbl.create 4;
    tools = Hashtbl.create 4;
    signatures = Hashtbl.create 4;
    usage = None;
    pending_finish = None;
    finished = false;
  }

let native_signature parser signature =
  Some
    [
      ( parser.metadata_key,
        obj [ ("signature", str signature) ] );
    ]

let native_redacted parser data =
  Some [ (parser.metadata_key, obj [ ("redactedData", str data) ]) ]

let error_of_event json =
  let error_json =
    Option.value (field "error" json) ~default:(Message.Object [])
  in
  let type_ = string_field "type" error_json in
  let message = string_field "message" error_json in
  let text =
    match (type_, message) with
    | Some t, Some m -> t ^ ": " ^ m
    | None, Some m -> m
    | Some t, None -> t
    | None, None -> "Anthropic Messages stream error"
  in
  Provider_openai.classify ~message:text ?code:type_ ()

let finish_tool_events tool =
  let raw = Buffer.contents tool.input in
  let parsed =
    if String.trim raw = "" then Some (Message.Object [])
    else Stream.Json.parse_opt raw
  in
  let call =
    match parsed with
    | Some input ->
        Turn.Tool_call
          {
            id = tool.id;
            name = tool.name;
            namespace = None;
            input;
            providerExecuted =
              (if tool.provider_executed then Some true else None);
            native = None;
          }
    | None ->
        Turn.Tool_input_error
          { id = tool.id; name = tool.name; namespace = None; raw }
  in
  [
    Turn.Tool_input_end
      {
        id = tool.id;
        name = tool.name;
        namespace = None;
        native = None;
      };
    call;
  ]

let sse_events =
  [
    "message";
    "message_start";
    "message_delta";
    "message_stop";
    "content_block_start";
    "content_block_delta";
    "content_block_stop";
    "ping";
    "error";
  ]

let step parser payload =
  match Stream.Json.parse_opt payload with
  | None ->
      Error
        {
          Provider_openai.message =
            "Invalid anthropic/messages stream event";
          problem = "unknown";
          status = None;
          code = None;
        }
  | Some json -> (
      let type_ = Option.value (string_field "type" json) ~default:"" in
      if not (List.mem type_ sse_events) then Ok []
      else
        match type_ with
        | "ping" | "message" -> Ok []
        | "error" -> Error (error_of_event json)
        | "message_start" ->
            let usage =
              match field "message" json with
              | Some message -> map_usage (field "usage" message)
              | None -> None
            in
            parser.usage <- merge_usage parser.usage usage;
            Ok []
        | "content_block_start" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            let block =
              Option.value (field "content_block" json)
                ~default:(Message.Object [])
            in
            match string_field "type" block with
            | Some ("tool_use" | "server_tool_use" as block_type) -> (
                match string_field "id" block with
                | None ->
                    Error
                      {
                        Provider_openai.message =
                          Printf.sprintf
                            "Anthropic tool_use missing id at index %d"
                            index;
                        problem = "unknown";
                        status = None;
                        code = None;
                      }
                | Some id ->
                    let name =
                      Option.value (string_field "name" block) ~default:""
                    in
                    let provider_executed = block_type = "server_tool_use" in
                    let tool =
                      {
                        id;
                        name;
                        provider_executed;
                        input = Buffer.create 64;
                      }
                    in
                    (match field "input" block with
                     | Some (Message.Object (_ :: _) as input) ->
                         Buffer.add_string tool.input
                           (Provider_openai.json_to_string input)
                     | Some (Message.Object []) | None -> ()
                     | Some input ->
                         Buffer.add_string tool.input
                           (Provider_openai.json_to_string input));
                    Hashtbl.replace parser.tools index tool;
                    Hashtbl.replace parser.blocks index Tool_block;
                    Ok
                      [
                        Turn.Tool_input_start
                          {
                            id;
                            name;
                            namespace = None;
                            providerExecuted =
                              (if provider_executed then Some true
                               else None);
                            native = None;
                          };
                      ])
            | Some "text" ->
                Hashtbl.replace parser.blocks index Text_block;
                let id = Printf.sprintf "text-%d" index in
                let text =
                  Option.value (string_field "text" block) ~default:""
                in
                let events =
                  [ Turn.Text_start { id; native = None } ]
                in
                let events =
                  if text <> "" then
                    events
                    @ [ Turn.Text_delta { id; text; native = None } ]
                  else events
                in
                Ok events
            | Some "thinking" ->
                Hashtbl.replace parser.blocks index Thinking_block;
                let id = Printf.sprintf "reasoning-%d" index in
                let signature = string_field "signature" block in
                (match signature with
                 | Some s -> Hashtbl.replace parser.signatures index (s, false)
                 | None -> ());
                let native =
                  Option.bind signature (native_signature parser)
                in
                let thinking =
                  Option.value (string_field "thinking" block) ~default:""
                in
                let events =
                  [ Turn.Reasoning_start { id; native } ]
                in
                let events =
                  if thinking <> "" then
                    events
                    @ [
                        Turn.Reasoning_delta
                          { id; text = thinking; native };
                      ]
                  else events
                in
                Ok events
            | Some "redacted_thinking" ->
                Hashtbl.replace parser.blocks index Thinking_block;
                let data =
                  Option.value (string_field "data" block) ~default:""
                in
                Ok
                  [
                    Turn.Reasoning_start
                      {
                        id = Printf.sprintf "reasoning-%d" index;
                        native = native_redacted parser data;
                      };
                  ]
            | Some
                ( "web_search_tool_result" | "code_execution_tool_result"
                | "web_fetch_tool_result" as result_type ) ->
                let name =
                  match result_type with
                  | "web_search_tool_result" -> "web_search"
                  | "code_execution_tool_result" -> "code_execution"
                  | _ -> "web_fetch"
                in
                let content =
                  Option.value (field "content" block) ~default:Message.Null
                in
                let is_error =
                  match field "type" content with
                  | Some (Message.String t) ->
                      Provider_openai.contains_ci t "_tool_result_error"
                  | _ -> false
                in
                Ok
                  [
                    Turn.Tool_result
                      {
                        id =
                          Option.value
                            (string_field "tool_use_id" block)
                            ~default:"";
                        name;
                        namespace = None;
                        result =
                          obj
                            [
                              ( "type",
                                str (if is_error then "error" else "json") );
                              ("value", content);
                            ];
                        providerExecuted = Some true;
                        native =
                          Some
                            [
                              ( parser.metadata_key,
                                obj
                                  [
                                    ("blockType", str result_type);
                                    ("result", content);
                                  ] );
                            ];
                      };
                  ]
            | _ -> Ok [])
        | "content_block_delta" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            let delta =
              Option.value (field "delta" json)
                ~default:(Message.Object [])
            in
            match string_field "type" delta with
            | Some "text_delta" -> (
                match string_field "text" delta with
                | Some text when text <> "" ->
                    if Hashtbl.mem parser.blocks index then
                      Ok
                        [
                          Turn.Text_delta
                            {
                              id = Printf.sprintf "text-%d" index;
                              text;
                              native = None;
                            };
                        ]
                    else Ok []
                | _ -> Ok [])
            | Some "thinking_delta" -> (
                match string_field "thinking" delta with
                | Some text when text <> "" ->
                    if Hashtbl.mem parser.blocks index then
                      Ok
                        [
                          Turn.Reasoning_delta
                            {
                              id = Printf.sprintf "reasoning-%d" index;
                              text;
                              native = None;
                            };
                        ]
                    else Ok []
                | _ -> Ok [])
            | Some "signature_delta" -> (
                match string_field "signature" delta with
                | Some signature ->
                    let next =
                      match Hashtbl.find_opt parser.signatures index with
                      | Some (existing, true) -> existing ^ signature
                      | _ -> signature
                    in
                    Hashtbl.replace parser.signatures index (next, true);
                    Ok []
                | None -> Ok [])
            | Some "input_json_delta" -> (
                match
                  ( string_field "partial_json" delta,
                    Hashtbl.find_opt parser.tools index )
                with
                | Some fragment, Some tool when fragment <> "" ->
                    Buffer.add_string tool.input fragment;
                    Ok
                      [
                        Turn.Tool_input_delta
                          {
                            id = tool.id;
                            name = tool.name;
                            namespace = None;
                            text = fragment;
                          };
                      ]
                | _ -> Ok [])
            | _ -> Ok [])
        | "content_block_stop" -> (
            let index = Option.value (int_field "index" json) ~default:0 in
            match Hashtbl.find_opt parser.tools index with
            | Some tool ->
                Hashtbl.remove parser.tools index;
                Hashtbl.remove parser.blocks index;
                Ok (finish_tool_events tool)
            | None -> (
                match Hashtbl.find_opt parser.blocks index with
                | Some Text_block ->
                    Hashtbl.remove parser.blocks index;
                    Ok
                      [
                        Turn.Text_end
                          {
                            id = Printf.sprintf "text-%d" index;
                            text = None;
                            native = None;
                          };
                      ]
                | Some Thinking_block ->
                    Hashtbl.remove parser.blocks index;
                    let native =
                      match Hashtbl.find_opt parser.signatures index with
                      | Some (signature, _) ->
                          Hashtbl.remove parser.signatures index;
                          native_signature parser signature
                      | None -> None
                    in
                    Ok
                      [
                        Turn.Reasoning_end
                          {
                            id = Printf.sprintf "reasoning-%d" index;
                            text = None;
                            native;
                          };
                      ]
                | _ -> Ok []))
        | "message_delta" ->
            parser.usage <-
              merge_usage parser.usage (map_usage (field "usage" json));
            let delta =
              Option.value (field "delta" json)
                ~default:(Message.Object [])
            in
            (match string_field "stop_reason" delta with
             | Some stop_reason ->
                 let detail =
                   match field "stop_details" delta with
                   | Some details -> (
                       let category = string_field "category" details in
                       let explanation =
                         string_field "explanation" details
                       in
                       match (explanation, category) with
                       | Some e, Some c -> Some (e ^ " (" ^ c ^ ")")
                       | Some e, None -> Some e
                       | None, c -> c)
                   | None -> None
                 in
                 parser.pending_finish <-
                   Some
                     {
                       Turn.reason = map_finish_reason (Some stop_reason);
                       detail;
                       raw = Some stop_reason;
                     }
             | None -> ());
            Ok []
        | "message_stop" ->
            let events = ref [] in
            let tools =
              Hashtbl.fold
                (fun index tool acc -> (index, tool) :: acc)
                parser.tools []
              |> List.sort (fun (a, _) (b, _) -> compare a b)
            in
            List.iter
              (fun (_, tool) ->
                events := !events @ finish_tool_events tool)
              tools;
            Hashtbl.clear parser.tools;
            Hashtbl.iter
              (fun index (signature, _) ->
                events :=
                  !events
                  @ [
                      Turn.Reasoning_end
                        {
                          id = Printf.sprintf "reasoning-%d" index;
                          text = None;
                          native = native_signature parser signature;
                        };
                    ])
              parser.signatures;
            Hashtbl.clear parser.signatures;
            let finish =
              Option.value parser.pending_finish
                ~default:
                  { Turn.reason = Turn.Unknown; detail = None; raw = None }
            in
            events :=
              !events
              @ [
                  Turn.Finish
                    { finish; usage = parser.usage; native = None };
                ];
            parser.finished <- true;
            Ok !events
        | _ -> Ok [])

(* Parse a whole SSE body. Anthropic framing is sseEvents with the
   named event set above; payloads carry their own type field. *)
let parse_sse ?metadata_key body =
  let parser = create_parser ?metadata_key () in
  let payloads = Stream.parse_all ~events:sse_events body in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
