(* Cohere native v2 Chat protocol adapter, aligned with opencode
   packages/ai/src/protocols/cohere-chat.ts (adapter id
   "cohere-chat", api name "cohere-chat", DEFAULT_BASE_URL, /chat
   path, request lowering, thinking options, tool plans, stream
   parser state machine, finish/usage mapping) and
   packages/ai/src/providers/cohere.ts (provider id, COHERE_API_KEY
   auth, OpenAI-compatible chat/embeddings endpoints). Error
   classification reuses the provider-error.ts core cases in
   Provider_openai.classify plus Cohere's too-many-tokens split. *)

let adapter = "cohere-chat"
let api_name = "cohere-chat"
let provider_id = "cohere"
let default_base_url = "https://api.cohere.com/v2"
let compatibility_base_url = "https://api.cohere.ai/compatibility/v1"
let path = "/chat"
let compatibility_path = "/chat/completions"
let auth_env = "COHERE_API_KEY"

(* The compatible endpoint speaks OpenAI Chat with max_tokens (not
   max_completion_tokens) and reasoning_content; embeddings ride the
   same compatibility base; the native /v2/embed API below is the
   embed surface (the original provider binds embeddings through
   the compatibility endpoint, providers/cohere.ts). *)
let compatibility_max_tokens_field = "max_tokens"
let compatibility_reasoning_field = "reasoning_content"

let native_keys = [ "thinking" ]

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  native : Message.json option;
}

let tool ?native ~name ~description input_schema =
  { name; description; input_schema; native }

type media = {
  media_type : string;
  url : string option;
  data_url : string option;
}

type part =
  | Text of string
  | Thinking of string
  | Tool_plan of string
  | Tool_call of { id : string; name : string; input : Message.json }
  | Media of media

type tool_content =
  | Tool_text of string
  | Tool_file of { mime : string; uri : string }

type tool_result =
  | Text_result of string
  | Json_result of Message.json
  | Content_result of tool_content list

type message =
  | System_update of string
  | User of part list
  | Assistant of part list
  | Tool_result of { id : string; name : string; result : tool_result }

type tool_choice = Auto | None_choice | Required | Function of string

type thinking = {
  thinking_type : string option; (* enabled|disabled *)
  token_budget : int option;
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
  thinking : thinking option;
  native : (string * Message.json) list;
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
    thinking = None;
    native = [];
  }

let obj = Provider_openai.obj
let str = Provider_openai.str
let field = Provider_openai.field
let string_field = Provider_openai.string_field
let float_field = Provider_openai.float_field
let int_field = Provider_openai.int_field

let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

type error = Provider_openai.error

let invalid_request message =
  { Provider_openai.message; problem = "invalid-request"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

(* ProviderShared.unsupportedContent wording. *)
let unsupported_content role allowed =
  let format = function
    | [] -> ""
    | [ only ] -> only
    | [ first; second ] -> first ^ " and " ^ second
    | many ->
        let rec go = function
          | [ last ] -> "and " ^ last
          | item :: rest -> item ^ ", " ^ go rest
          | [] -> ""
        in
        go many
  in
  invalid_request
    (Printf.sprintf
       "Cohere Chat %s messages only support %s content for now" role
       (format allowed))

(* ProviderShared.fitThinkingBudget with the default minimum of 1:
   Cohere rejects budgets above max_tokens, and fitting also leaves
   room for the answer. *)
let fit_thinking_budget budget max_tokens =
  match max_tokens with
  | None -> budget
  | Some max_tokens ->
      if float_of_int budget <= float_of_int max_tokens /. 2. then budget
      else max 1 (max_tokens / 2)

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

let starts_with prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let media_kind media_type =
  match String.index_opt media_type '/' with
  | Some i -> String.sub media_type 0 i
  | None -> media_type

(* lowerImage: only images; a remote URL wins, otherwise inline data
   is required. *)
let lower_media (media : media) =
  if media_kind media.media_type <> "image" then
    Error
      (invalid_request
         (Printf.sprintf "Cohere Chat does not support media type %s"
            media.media_type))
  else
    match (media.url, media.data_url) with
    | Some url, _ | None, Some url ->
        Ok (obj [ ("type", str "image_url"); ("image_url", obj [ ("url", str url) ]) ])
    | None, None ->
        Error
          (invalid_request
             "Cohere Chat requires inline media (bytes or base64); ref \
              sources must be materialized first")

(* Media.fromToolFile: a data URL keeps its payload under the
   declared mime, a URI with a scheme is a remote URL, anything else
   is raw base64. *)
let media_of_tool_file ~mime ~uri =
  if starts_with "data:" uri then
    { media_type = mime; url = None; data_url = Some uri }
  else if Provider_openai.contains_ci uri "://" then
    { media_type = mime; url = Some uri; data_url = None }
  else
    {
      media_type = mime;
      url = None;
      data_url = Some ("data:" ^ mime ^ ";base64," ^ uri);
    }

(* Canonical Content_part -> Cohere parts: a remote URL wins,
   inline assets become data URLs, refs stay unmaterialized and
   lower_media reports them with the original wording. *)
let media_of_asset (asset : Ai_core.Media.asset) =
  match asset.source with
  | Ai_core.Media.Url { url; _ } ->
      { media_type = asset.media_type; url = Some url; data_url = None }
  | Ai_core.Media.Ref _ ->
      { media_type = asset.media_type; url = None; data_url = None }
  | Ai_core.Media.Bytes _ | Ai_core.Media.Base64 _ -> (
      match Ai_core.Media.inline asset with
      | Some (_, _, data_url) ->
          { media_type = asset.media_type; url = None; data_url = Some data_url }
      | None ->
          { media_type = asset.media_type; url = None; data_url = None })

let part_of_canonical = function
  | Ai_core.Content_part.Text text -> Text text
  | Ai_core.Content_part.Media { asset; _ } -> Media (media_of_asset asset)

let user_of_canonical parts = User (List.map part_of_canonical parts)

let assistant_of_canonical parts = Assistant (List.map part_of_canonical parts)

let lower_tool_content = function
  | Tool_text text -> Ok (obj [ ("type", str "text"); ("text", str text) ])
  | Tool_file { mime; uri } -> lower_media (media_of_tool_file ~mime ~uri)

let rec lower_tool_contents acc = function
  | [] -> Ok (List.rev acc)
  | item :: rest -> (
      match lower_tool_content item with
      | Ok content -> lower_tool_contents (content :: acc) rest
      | Error e -> Error e)

(* ProviderShared.toolResultText for the text/json result shapes. *)
let tool_result_text = function
  | Text_result text -> text
  | Json_result json -> Provider_openai.json_to_string json
  | Content_result _ -> assert false

let lower_message = function
  | System_update text ->
      Ok
        (obj
           [ ("role", str "user"); ("content", str (wrap_system_update text)) ])
  | Tool_result { id; result; _ } -> (
      match result with
      | Content_result items
        when List.exists
               (function Tool_file _ -> true | Tool_text _ -> false)
               items -> (
          (* Command A+ accepts image_url in tool messages, even
             though the v2 schema only lists text and documents. *)
          match lower_tool_contents [] items with
          | Ok content ->
              Ok
                (obj
                   [
                     ("role", str "tool");
                     ("content", Message.Array content);
                     ("tool_call_id", str id);
                   ])
          | Error e -> Error e)
      | Content_result items ->
          let text =
            String.concat ""
              (List.map
                 (function Tool_text text -> text | Tool_file _ -> "")
                 items)
          in
          Ok
            (obj
               [
                 ("role", str "tool");
                 ("content", str text);
                 ("tool_call_id", str id);
               ])
      | (Text_result _ | Json_result _) as result ->
          Ok
            (obj
               [
                 ("role", str "tool");
                 ("content", str (tool_result_text result));
                 ("tool_call_id", str id);
               ]))
  | (User parts | Assistant parts) as message ->
      let role = match message with User _ -> "user" | _ -> "assistant" in
      let content = ref [] in
      let calls = ref [] in
      let plans = ref [] in
      let failure = ref None in
      let fail e = if !failure = None then failure := Some e in
      List.iter
        (fun part ->
          if !failure = None then
            match (role, part) with
            | _, Text text ->
                content :=
                  obj [ ("type", str "text"); ("text", str text) ] :: !content
            | "assistant", Thinking text ->
                content :=
                  obj [ ("type", str "thinking"); ("thinking", str text) ]
                  :: !content
            | "assistant", Tool_plan text -> plans := text :: !plans
            | "assistant", Tool_call { id; name; input } ->
                calls :=
                  obj
                    [
                      ("id", str id);
                      ("type", str "function");
                      ( "function",
                        obj
                          [
                            ("name", str name);
                            ( "arguments",
                              str (Provider_openai.json_to_string input) );
                          ] );
                    ]
                  :: !calls
            | "user", Media media -> (
                match lower_media media with
                | Ok lowered -> content := lowered :: !content
                | Error e -> fail e)
            | _ ->
                fail
                  (unsupported_content role
                     (if role = "user" then [ "text"; "media" ]
                      else [ "text"; "reasoning"; "tool-call" ])))
        parts;
      (match !failure with
       | Some e -> Error e
       | None ->
           let fields = [ ("role", str role) ] in
           let fields =
             if !content = [] then fields
             else fields @ [ ("content", Message.Array (List.rev !content)) ]
           in
           let fields =
             if !calls = [] then fields
             else fields @ [ ("tool_calls", Message.Array (List.rev !calls)) ]
           in
           let fields =
             if !plans = [] then fields
             else
               fields
               @ [ ("tool_plan", str (String.concat "" (List.rev !plans))) ]
           in
           Ok (obj fields))

let rec lower_messages acc = function
  | [] -> Ok (List.rev acc)
  | message :: rest -> (
      match lower_message message with
      | Ok lowered -> lower_messages (lowered :: acc) rest
      | Error e -> Error e)

let lower_thinking request =
  match request.thinking with
  | None -> Ok None
  | Some thinking -> (
      match thinking.thinking_type with
      | Some ("enabled" | "disabled") | None -> (
          match thinking.token_budget with
          | Some budget when budget <= 0 ->
              Error
                (invalid_request
                   "Cohere Chat thinking tokenBudget must be a positive \
                    integer")
          | _ ->
              let fields =
                [ ("type", str (Option.value thinking.thinking_type ~default:"enabled")) ]
              in
              let fields =
                opt_field "token_budget"
                  (Option.map
                     (fun budget ->
                       Message.Int
                         (fit_thinking_budget budget request.max_tokens))
                     thinking.token_budget)
                  fields
              in
              Ok (Some (obj fields)))
      | Some other ->
          Error
            (invalid_request
               (Printf.sprintf
                  "Cohere Chat thinking type must be enabled or disabled, \
                   got %s"
                  other)))

let body request =
  let selected =
    match request.tool_choice with
    | Some (Function name) -> Some name
    | _ -> None
  in
  let tools =
    match selected with
    | None -> request.tools
    | Some name -> List.filter (fun (t : tool) -> t.name = name) request.tools
  in
  if selected <> None && tools = [] then
    Error
      (invalid_request "Cohere Chat tool choice must name an available tool")
  else if List.exists (fun (t : tool) -> t.native <> None) tools then
    Error (invalid_request "Cohere Chat does not support provider-defined tools")
  else
    match lower_thinking request with
    | Error e -> Error e
    | Ok thinking -> (
        match lower_messages [] request.messages with
        | Error e -> Error e
        | Ok lowered ->
            let system_message =
              match request.system with
              | [] -> []
              | [ single ] ->
                  [ obj [ ("role", str "system"); ("content", str single) ] ]
              | parts ->
                  [
                    obj
                      [
                        ("role", str "system");
                        ( "content",
                          Message.Array
                            (List.map
                               (fun text ->
                                 obj [ ("type", str "text"); ("text", str text) ])
                               parts) );
                      ];
                  ]
            in
            let tool_choice =
              match request.tool_choice with
              | None | Some Auto -> None
              | Some None_choice -> Some (str "NONE")
              | Some Required | Some (Function _) -> Some (str "REQUIRED")
            in
            let fields =
              [
                ("model", str request.model);
                ("messages", Message.Array (system_message @ lowered));
                ("stream", Message.Bool true);
              ]
            in
            let fields =
              if tools = [] then fields
              else
                fields
                @ [
                    ( "tools",
                      Message.Array
                        (List.map
                           (fun (t : tool) ->
                             obj
                               [
                                 ("type", str "function");
                                 ( "function",
                                   obj
                                     [
                                       ("name", str t.name);
                                       ("description", str t.description);
                                       ("parameters", t.input_schema);
                                     ] );
                               ])
                           tools) );
                  ]
            in
            let fields = opt_field "tool_choice" tool_choice fields in
            let fields = opt_field "thinking" thinking fields in
            let fields =
              fields
              |> opt_field "max_tokens"
                   (Option.map (fun v -> Message.Int v) request.max_tokens)
              |> opt_field "temperature"
                   (Option.map (fun v -> Message.Float v) request.temperature)
              |> opt_field "p"
                   (Option.map (fun v -> Message.Float v) request.top_p)
              |> opt_field "k"
                   (Option.map (fun v -> Message.Int v) request.top_k)
              |> opt_field "seed"
                   (Option.map (fun v -> Message.Int v) request.seed)
              |> opt_field "stop_sequences"
                   (Option.map
                      (fun stops -> Message.Array (List.map str stops))
                      request.stop)
              |> opt_field "frequency_penalty"
                   (Option.map
                      (fun v -> Message.Float v)
                      request.frequency_penalty)
              |> opt_field "presence_penalty"
                   (Option.map
                      (fun v -> Message.Float v)
                      request.presence_penalty)
            in
            (* Unknown native keys pass through under the built body;
               typed keys (thinking) are already consumed above. *)
            let passthrough =
              List.filter
                (fun (name, _) ->
                  (not (List.mem name native_keys))
                  && List.assoc_opt name fields = None)
                request.native
            in
            Ok (obj (fields @ passthrough)))

(* Compatibility endpoint: OpenAI Chat body with Cohere's
   max_tokens field name and none of the unsupported OpenAI fields
   (store, parallel_tool_calls, prompt_cache_key). *)
let compatibility_body (request : Provider_openai.request) =
  match Provider_openai.body request with
  | Message.Object fields ->
      obj
        (List.filter_map
           (fun (name, value) ->
             match name with
             | "max_completion_tokens" -> Some ("max_tokens", value)
             | "store" | "parallel_tool_calls" | "prompt_cache_key" -> None
             | _ -> Some (name, value))
           fields)
  | other -> other

(* --- error classification --- *)

(* Cohere's TOO_MANY_TOKENS split from provider-error.ts: a size
   limit overflow is context-overflow, but an output limit above the
   model maximum ("max tokens must be less than ...") is a plain
   invalid request that compaction cannot fix. *)
let classify ~message ?status ?code () =
  let contains = Provider_openai.contains_ci message in
  if
    contains "too many tokens"
    && not (contains "max tokens must be less than")
    && not (contains "max_tokens must be less than")
    && status <> Some 429
  then { Provider_openai.message; problem = "context-overflow"; status; code; retry_after_ms = None; body = None; http = None; cause = None }
  else Provider_openai.classify ~message ?status ?code ()

let retryable problem =
  List.mem problem [ "rate-limit"; "internal"; "incomplete-stream"; "unknown" ]

(* HTTP error envelope: { id, error_type, message } (also the common
   { error: { message } } shape). *)
let error_of_http ~status body =
  let json = Stream.Json.parse_opt body in
  let message =
    match json with
    | Some json -> (
        match string_field "message" json with
        | Some message when message <> "" -> Some message
        | _ -> (
            match field "error" json with
            | Some error_json -> string_field "message" error_json
            | None -> None))
    | None -> None
  in
  let code =
    match json with
    | Some json -> (
        match string_field "error_type" json with
        | Some _ as code -> code
        | None -> (
            match field "error" json with
            | Some error_json -> string_field "error_type" error_json
            | None -> None))
    | None -> None
  in
  classify
    ~message:(Option.value message ~default:body)
    ~status ?code ()

(* --- finish / usage mapping --- *)

let map_finish_reason = function
  | "COMPLETE" | "STOP_SEQUENCE" -> Turn.Stop
  | "MAX_TOKENS" -> Turn.Length
  | "TOOL_CALL" -> Turn.Tool_calls
  | "ERROR" | "TIMEOUT" -> Turn.Error
  | _ -> Turn.Unknown

let subtract_tokens total subtrahend =
  match (total, subtrahend) with
  | None, _ -> None
  | Some total, None -> Some total
  | Some total, Some subtrahend -> Some (max 0. (total -. subtrahend))

(* Inclusive usage: tokens.input/output already include cached and
   reasoning; billed_units stay distinct in the native payload. *)
let map_usage usage_json =
  match usage_json with
  | None | Some Message.Null -> None
  | Some usage ->
      let tokens = Option.value (field "tokens" usage) ~default:(obj []) in
      let input = float_field "input_tokens" tokens in
      let output = float_field "output_tokens" tokens in
      let cached = float_field "cached_tokens" usage in
      let total =
        match (input, output) with
        | None, None -> None
        | _ ->
            Some
              (Option.value input ~default:0. +. Option.value output ~default:0.)
      in
      Some
        {
          Turn.empty_usage with
          inputTokens = input;
          outputTokens = output;
          nonCachedInputTokens = subtract_tokens input cached;
          cacheReadInputTokens = cached;
          reasoningTokens = float_field "reasoning_tokens" tokens;
          totalTokens = total;
        }

(* --- stream parser --- *)

type tool_state = { id : string; name : string; input : Buffer.t }

type parser = {
  include_raw : bool;
  mutable started : bool;
  mutable text_open : string list;
  mutable reasoning_open : string list;
  tools : (int, tool_state) Hashtbl.t;
  mutable tool_order : int list;
  mutable finished : bool;
}

let create_parser ?(include_raw = false) () =
  {
    include_raw;
    started = false;
    text_open = [];
    reasoning_open = [];
    tools = Hashtbl.create 4;
    tool_order = [];
    finished = false;
  }

let invalid_output message =
  { Provider_openai.message; problem = "invalid-output"; status = None; code = None; retry_after_ms = None; body = None; http = None; cause = None }

let tool_plan_native = Some [ ("cohere", obj [ ("toolPlan", Message.Bool true) ]) ]

(* Lifecycle: deltas open blocks on demand, ends are no-ops for
   closed blocks, finish closes reasoning blocks then text blocks. *)
let open_text parser events id =
  if not (List.mem id parser.text_open) then begin
    parser.started <- true;
    parser.text_open <- parser.text_open @ [ id ];
    events := Turn.Text_start { id; native = None } :: !events
  end

let open_reasoning parser events id native =
  if not (List.mem id parser.reasoning_open) then begin
    parser.started <- true;
    parser.reasoning_open <- parser.reasoning_open @ [ id ];
    events := Turn.Reasoning_start { id; native } :: !events
  end

let close_text parser events id =
  if List.mem id parser.text_open then begin
    parser.text_open <- List.filter (fun open_id -> open_id <> id) parser.text_open;
    events := Turn.Text_end { id; text = None; native = None } :: !events
  end

let close_reasoning parser events id =
  if List.mem id parser.reasoning_open then begin
    parser.reasoning_open <-
      List.filter (fun open_id -> open_id <> id) parser.reasoning_open;
    events := Turn.Reasoning_end { id; text = None; native = None } :: !events
  end

let finish_tool parser events index =
  match Hashtbl.find_opt parser.tools index with
  | None -> ()
  | Some tool ->
      Hashtbl.remove parser.tools index;
      parser.tool_order <-
        List.filter (fun i -> i <> index) parser.tool_order;
      let raw = Buffer.contents tool.input in
      events :=
        Turn.Tool_input_end
          { id = tool.id; name = tool.name; namespace = None; native = None }
        :: !events;
      let parsed =
        Stream.Json.parse_opt (if raw = "" then "{}" else raw)
      in
      (match parsed with
       | Some input ->
           events :=
             Turn.Tool_call
               {
                 id = tool.id;
                 name = tool.name;
                 namespace = None;
                 input;
                 providerExecuted = None;
                 native = None;
               }
             :: !events
       | None ->
           events :=
             Turn.Tool_input_error
               { id = tool.id; name = tool.name; namespace = None; raw }
             :: !events)

let delta_message json =
  match field "delta" json with
  | Some delta -> field "message" delta
  | None -> None

let step_inner parser payload =
  match Stream.Json.parse_opt payload with
  | None -> Error (invalid_output "Invalid cohere-chat stream event")
  | Some json -> (
      let events = ref [] in
      match string_field "type" json with
      | Some "message-start" ->
          parser.started <- true;
          Ok []
      | Some ("content-start" | "content-delta") -> (
          match (int_field "index" json, delta_message json) with
          | Some index, Some message -> (
              match field "content" message with
              | Some content ->
                  let text = string_field "text" content in
                  let thinking = string_field "thinking" content in
                  if
                    (field "text" content <> None && text = None)
                    || (field "thinking" content <> None && thinking = None)
                  then Error (invalid_output "Invalid cohere-chat stream event")
                  else if string_field "type" json = Some "content-start" then
                    (* content-start needs no handling; deltas open
                       blocks on demand. *)
                    Ok []
                  else begin
                    let id = string_of_int index in
                    (match thinking with
                     | Some thinking ->
                         open_reasoning parser events id None;
                         events :=
                           Turn.Reasoning_delta
                             { id; text = thinking; native = None }
                           :: !events
                     | None ->
                         open_text parser events id;
                         events :=
                           Turn.Text_delta
                             {
                               id;
                               text = Option.value text ~default:"";
                               native = None;
                             }
                           :: !events);
                    Ok (List.rev !events)
                  end
              | None -> Error (invalid_output "Invalid cohere-chat stream event"))
          | _ -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some "content-end" -> (
          match int_field "index" json with
          | Some index ->
              let id = string_of_int index in
              close_reasoning parser events id;
              close_text parser events id;
              Ok (List.rev !events)
          | None -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some "tool-plan-delta" -> (
          match delta_message json with
          | Some message -> (
              match string_field "tool_plan" message with
              | Some plan ->
                  open_reasoning parser events "tool-plan" tool_plan_native;
                  events :=
                    Turn.Reasoning_delta
                      { id = "tool-plan"; text = plan; native = tool_plan_native }
                    :: !events;
                  Ok (List.rev !events)
              | None -> Error (invalid_output "Invalid cohere-chat stream event"))
          | None -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some ("tool-call-start" | "tool-call-delta") -> (
          match (int_field "index" json, delta_message json) with
          | Some index, Some message -> (
              match field "tool_calls" message with
              | Some call -> (
                  let function_json =
                    Option.value (field "function" call) ~default:(obj [])
                  in
                  let current = Hashtbl.find_opt parser.tools index in
                  let id =
                    match current with
                    | Some tool -> Some tool.id
                    | None -> string_field "id" call
                  in
                  let name =
                    match current with
                    | Some tool -> Some tool.name
                    | None -> string_field "name" function_json
                  in
                  match (id, name) with
                  | Some id, Some name ->
                      let arguments =
                        Option.value
                          (string_field "arguments" function_json)
                          ~default:""
                      in
                      let tool =
                        match current with
                        | Some tool -> tool
                        | None ->
                            let tool =
                              { id; name; input = Buffer.create 64 }
                            in
                            Hashtbl.replace parser.tools index tool;
                            parser.tool_order <-
                              parser.tool_order @ [ index ];
                            events :=
                              Turn.Tool_input_start
                                {
                                  id;
                                  name;
                                  namespace = None;
                                  providerExecuted = None;
                                  native = None;
                                }
                              :: !events;
                            tool
                      in
                      Buffer.add_string tool.input arguments;
                      if arguments <> "" then
                        events :=
                          Turn.Tool_input_delta
                            { id; name; namespace = None; text = arguments }
                          :: !events;
                      Ok (List.rev !events)
                  | _ ->
                      Error
                        (invalid_output "Cohere tool call is missing id or name"))
              | None -> Error (invalid_output "Invalid cohere-chat stream event"))
          | _ -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some "tool-call-end" -> (
          match int_field "index" json with
          | Some index ->
              finish_tool parser events index;
              Ok (List.rev !events)
          | None -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some "message-end" -> (
          match field "delta" json with
          | Some delta -> (
              match string_field "finish_reason" delta with
              | Some raw ->
                  let reason = map_finish_reason raw in
                  if reason = Turn.Error then
                    Error
                      {
                        Provider_openai.message =
                          Printf.sprintf "Cohere Chat stopped with %s" raw;
                        problem =
                          (if raw = "TIMEOUT" then "internal" else "unknown");
                        status = None;
                        code = None; retry_after_ms = None; body = None; http = None; cause = None;
                      }
                  else begin
                    List.iter (finish_tool parser events) parser.tool_order;
                    List.iter
                      (close_reasoning parser events)
                      parser.reasoning_open;
                    List.iter (close_text parser events) parser.text_open;
                    let usage_json = field "usage" delta in
                    events :=
                      Turn.Finish
                        {
                          finish =
                            { Turn.reason; detail = None; raw = Some raw };
                          usage = map_usage usage_json;
                          native =
                            Option.map
                              (fun usage -> [ ("cohere", usage) ])
                              usage_json;
                        }
                      :: !events;
                    parser.finished <- true;
                    parser.started <- false;
                    Ok (List.rev !events)
                  end
              | None -> Error (invalid_output "Invalid cohere-chat stream event"))
          | None -> Error (invalid_output "Invalid cohere-chat stream event"))
      | Some ("citation-start" | "citation-end") -> Ok []
      | Some _ ->
          (* Cohere may add stream event types; unknown types are
             ignored, malformed known ones fail above. *)
          Ok []
      | None -> Error (invalid_output "Invalid cohere-chat stream event"))

(* EOF without message-end is the route's incomplete-stream error. *)
let finish_events parser =
  if parser.finished then Ok []
  else
    Error
      {
        Provider_openai.message = "The provider response ended unexpectedly.";
        problem = "incomplete-stream";
        status = None;
        code = None; retry_after_ms = None; body = None; http = None; cause = None;
      }

let step parser payload =
  Turn.with_raw parser.include_raw payload (step_inner parser payload)

let parse_sse ?include_raw body =
  try (
  let parser = create_parser ?include_raw () in
  let payloads = Stream.parse_all body in
  let rec go acc = function
    | [] -> (
        match finish_events parser with
        | Ok events -> Ok (List.rev acc @ events)
        | Error e -> Error e)
    | payload :: rest -> (
        match step parser payload with
        | Ok events -> go (List.rev_append events acc) rest
        | Error e -> Error e)
  in
  go [] payloads
  ) with Stream.Framing_error message -> Error (Provider_openai.framing_error message)

(* --- native /v2/embed (Cohere Embed API) --- *)

let embed_path = "/embed"
let embed_adapter = "cohere-embed"

type embed_request = {
  embed_model : string;
  texts : string list;
  images : string list; (* data URLs *)
  input_type : string option;
  embedding_types : string list;
  truncate : string option; (* NONE|START|END *)
  output_dimension : int option;
  embed_native : (string * Message.json) list;
}

let embed_request ~model ?(texts = []) ?(images = []) ?input_type
    ?(embedding_types = [ "float" ]) ?truncate ?output_dimension
    ?(native = []) () =
  {
    embed_model = model;
    texts;
    images;
    input_type;
    embedding_types;
    truncate;
    output_dimension;
    embed_native = native;
  }

(* The shared embedding inputType (query|document, ai embedding.ts)
   lowers to Cohere's search_query/search_document; native values
   (classification, clustering, image) pass through. *)
let embed_input_type = function
  | Some "query" -> Some "search_query"
  | Some "document" -> Some "search_document"
  | other -> other

let embed_body request =
  if request.texts = [] && request.images = [] then
    Error (invalid_request "Cohere Embed requires texts or images")
  else if
    match request.truncate with
    | None | Some ("NONE" | "START" | "END") -> false
    | Some _ -> true
  then
    Error
      (invalid_request "Cohere Embed truncate must be NONE, START or END")
  else
    let fields = [ ("model", str request.embed_model) ] in
    let fields =
      if request.texts = [] then fields
      else
        fields
        @ [ ("texts", Message.Array (List.map str request.texts)) ]
    in
    let fields =
      if request.images = [] then fields
      else
        fields
        @ [ ("images", Message.Array (List.map str request.images)) ]
    in
    let fields =
      fields
      |> opt_field "input_type"
           (Option.map str (embed_input_type request.input_type))
      |> opt_field "embedding_types"
           (Some (Message.Array (List.map str request.embedding_types)))
      |> opt_field "truncate" (Option.map str request.truncate)
      |> opt_field "output_dimension"
           (Option.map (fun v -> Message.Int v) request.output_dimension)
    in
    let passthrough =
      List.filter
        (fun (name, _) -> List.assoc_opt name fields = None)
        request.embed_native
    in
    Ok (obj (fields @ passthrough))

type embed_result = {
  id : string option;
  embeddings : float list list;
  input_tokens : float option;
}

(* { id, embeddings: { float: [[...]] }, texts, meta: { billed_units:
   { input_tokens } } }; a bare embeddings array is the v1 shape. *)
let decode_embed body =
  let floats = function
    | Message.Array items ->
        List.filter_map
          (function
            | Message.Int i -> Some (float_of_int i)
            | Message.Float f -> Some f
            | _ -> None)
          items
    | _ -> []
  in
  let vectors =
    match field "embeddings" body with
    | Some embeddings -> (
        match field "float" embeddings with
        | Some (Message.Array items) -> Some (List.map floats items)
        | _ -> (
            match embeddings with
            | Message.Array items -> Some (List.map floats items)
            | _ -> None))
    | None -> None
  in
  match vectors with
  | None ->
      Error
        (invalid_output "Cohere Embed returned no embeddings")
  | Some embeddings ->
      let input_tokens =
        match field "meta" body with
        | Some meta -> (
            match field "billed_units" meta with
            | Some billed -> float_field "input_tokens" billed
            | None -> None)
        | None -> None
      in
      Ok { id = string_field "id" body; embeddings; input_tokens }
