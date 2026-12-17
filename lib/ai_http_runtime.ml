(* Pure runtime layers of the ai package, ported from opencode
   packages/ai/src/schema/options.ts (parseTimeouts / mergeTransport),
   route/executor.ts + executor-service.ts (timeout scopes, middleware
   composition, clientError), route/client.ts (stream diagnostics:
   frameError body retention, http attachment), route/framing.ts
   (sse keepalive/[DONE] filtering), tool.ts + tool-runtime.ts
   (project / dispatch), and schema/tools.ts (ToolResultValue.make).
   Read as text only; the Effect/Promise machinery becomes plain
   values and functions with the same observable semantics. *)

(* --- Duration.Input parsing (Effect Duration.fromInput subset) --- *)

let unit_ms = function
  | "week" | "weeks" | "w" -> Some (7. *. 24. *. 3600. *. 1000.)
  | "day" | "days" | "d" -> Some (24. *. 3600. *. 1000.)
  | "hour" | "hours" | "hr" | "hrs" | "h" -> Some (3600. *. 1000.)
  | "minute" | "minutes" | "min" | "mins" | "m" -> Some (60. *. 1000.)
  | "second" | "seconds" | "sec" | "secs" | "s" -> Some 1000.
  | "millisecond" | "milliseconds" | "millis" | "milli" | "ms" -> Some 1.
  | "microsecond" | "microseconds" | "micros" | "micro" | "us" | "µs" ->
      Some 0.001
  | "nanosecond" | "nanoseconds" | "nanos" | "nano" | "ns" -> Some 0.000001
  | _ -> None

let duration_field_ms = function
  | "weeks" -> Some (7. *. 24. *. 3600. *. 1000.)
  | "days" -> Some (24. *. 3600. *. 1000.)
  | "hours" -> Some (3600. *. 1000.)
  | "minutes" -> Some (60. *. 1000.)
  | "seconds" -> Some 1000.
  | "milliseconds" -> Some 1.
  | "microseconds" -> Some 0.001
  | "nanoseconds" -> Some 0.000001
  | _ -> None

(* Effect string durations: "Infinity", "-Infinity", or one or more
   "<number> <unit>" terms ("30 seconds", "1.5 hours", "20 millis").
   A bare number string is not a duration. *)
let parse_duration_string text =
  let text = String.trim text in
  if text = "Infinity" then Some Float.infinity
  else if text = "-Infinity" then Some Float.neg_infinity
  else if text = "" then None
  else
    let len = String.length text in
    let rec skip_spaces i =
      if i < len && (text.[i] = ' ' || text.[i] = '\t') then skip_spaces (i + 1)
      else i
    in
    let is_digit c = c >= '0' && c <= '9' in
    let rec term i total =
      let i = skip_spaces i in
      if i >= len then Some total
      else
        let start = i in
        let i = if text.[i] = '-' || text.[i] = '+' then i + 1 else i in
        let rec digits i seen_dot =
          if i < len && is_digit text.[i] then digits (i + 1) seen_dot
          else if i < len && text.[i] = '.' && not seen_dot then
            digits (i + 1) true
          else i
        in
        let i = digits i false in
        if i = start || (i = start + 1 && not (is_digit text.[start])) then None
        else
          match float_of_string_opt (String.sub text start (i - start)) with
          | None -> None
          | Some amount ->
              let i = skip_spaces i in
              let ustart = i in
              let rec letters i =
                if
                  i < len
                  && ((text.[i] >= 'a' && text.[i] <= 'z')
                     || (text.[i] >= 'A' && text.[i] <= 'Z')
                     || Char.code text.[i] >= 0x80)
                then letters (i + 1)
                else i
              in
              let i = letters i in
              if i = ustart then None
              else
                let unit =
                  String.lowercase_ascii (String.sub text ustart (i - ustart))
                in
                (match unit_ms unit with
                 | None -> None
                 | Some factor -> term i (total +. (amount *. factor)))
    in
    term 0 0.

(* --- parseTimeouts (schema/options.ts) --- *)

type timeouts = { total_ms : float; headers_ms : float; chunk_ms : float }
(* A disabled phase is [Float.infinity], as in the original. *)

let default_timeouts =
  {
    total_ms = Float.infinity;
    headers_ms = float_of_int Provider_transport.default_headers_timeout_ms;
    chunk_ms = float_of_int Provider_transport.default_chunk_timeout_ms;
  }

let is_finite_non_negative value = Float.is_finite value && value >= 0.

let parse_duration_object fields =
  if fields = [] then None
  else
    let rec go total = function
      | [] -> Some total
      | (key, value) :: rest -> (
          match (duration_field_ms key, value) with
          | Some factor, Json.Number _ -> (
              match Json.as_float value with
              | Some amount when is_finite_non_negative amount ->
                  go (total +. (amount *. factor)) rest
              | _ -> None)
          | _ -> None)
    in
    go 0. fields

(* [None] input is [undefined] and takes the fallback; [false]
   disables the phase. *)
let parse_timeout_value value ~fallback =
  match value with
  | None -> Some fallback
  | Some (Json.Bool false) -> Some Float.infinity
  | Some (Json.Number _) -> (
      match Json.as_float (Option.get value) with
      | Some ms when is_finite_non_negative ms -> Some ms
      | _ -> None)
  | Some (Json.String text) -> (
      match parse_duration_string text with
      | Some ms when ms >= 0. -> Some ms
      | _ -> None)
  | Some (Json.Array [ seconds; nanos ]) -> (
      (* [seconds, nanos] tuple *)
      match (Json.as_float seconds, Json.as_float nanos) with
      | Some s, Some n when is_finite_non_negative s && is_finite_non_negative n
        ->
          Some ((s *. 1000.) +. (n /. 1_000_000.))
      | _ -> None)
  | Some (Json.Object fields) -> parse_duration_object fields
  | Some _ -> None

let timeout_config_fields = [ "total"; "headers"; "chunk" ]

(* isTimeoutConfig: a record whose keys are all phase names. A
   duration object ({seconds: 30}) is not a config. *)
let is_timeout_config = function
  | Json.Object fields ->
      List.for_all (fun (key, _) -> List.mem key timeout_config_fields) fields
  | _ -> false

let timeout_config timeout =
  match timeout with
  | Some (Json.Object fields) when is_timeout_config (Json.Object fields) ->
      ( List.assoc_opt "total" fields,
        List.assoc_opt "headers" fields,
        List.assoc_opt "chunk" fields )
  | other -> (other, None, None)

(* [None] timeout is [undefined] (defaults); malformed, negative or
   non-finite values are rejected ([None] result), which the executor
   reports as InvalidRequest "http.timeout is not a valid timeout".
   A zero total means no whole-request limit. *)
let parse_timeouts timeout =
  match timeout with
  | None -> Some default_timeouts
  | Some _ -> (
      let total_in, headers_in, chunk_in = timeout_config timeout in
      match
        ( parse_timeout_value total_in ~fallback:Float.infinity,
          parse_timeout_value headers_in ~fallback:default_timeouts.headers_ms,
          parse_timeout_value chunk_in ~fallback:default_timeouts.chunk_ms )
      with
      | Some total, Some headers, Some chunk ->
          Some
            {
              total_ms = (if total = 0. then Float.infinity else total);
              headers_ms = headers;
              chunk_ms = chunk;
            }
      | _ -> None)

let invalid_timeout_error =
  Provider_error.make_reason "InvalidRequest" "http.timeout is not a valid timeout"

(* decodeTimeout: fallback when unset, infinity when false, throw
   "Invalid timeout: <value>" otherwise. *)
let decode_timeout value ~fallback =
  match parse_timeout_value value ~fallback with
  | Some ms -> Ok ms
  | None ->
      Error
        (Printf.sprintf "Invalid timeout: %s"
           (match value with
            | None -> "undefined"
            | Some (Json.String text) -> text
            | Some other -> Json.to_string other))

(* toTimeoutMs: ceil, clamped to [0, MAX_SAFE_INTEGER]. *)
let to_timeout_ms ms =
  if Float.is_infinite ms then 9_007_199_254_740_991
  else
    let ceiled = ceil ms in
    if ceiled <= 0. then 0
    else if ceiled >= 9_007_199_254_740_991. then 9_007_199_254_740_991
    else int_of_float ceiled

(* Hand the parsed limits to the transport: infinity disables. *)
let transport_timeouts (timeouts : timeouts) : Provider_transport.timeouts =
  let phase ms = if Float.is_infinite ms then None else Some (to_timeout_ms ms) in
  {
    Provider_transport.total_ms = phase timeouts.total_ms;
    headers_ms = phase timeouts.headers_ms;
    chunk_ms = phase timeouts.chunk_ms;
  }

(* --- timeout scope decisions (route/executor.ts) --- *)

(* The header wait is bounded by min(headers, total); when the total
   budget is the shorter one it is the scope that elapses. *)
let headers_limit timeouts =
  let limit = min timeouts.headers_ms timeouts.total_ms in
  let scope = if timeouts.total_ms < timeouts.headers_ms then "total" else "headers" in
  (limit, scope)

let timeout_reason ~url ~operation ~scope ~timeout_ms ?http () =
  let message =
    match (operation, scope) with
    | "request", _ -> "Timed out waiting for response headers"
    | _ -> "Timed out waiting for response data"
  in
  {
    (Provider_error.make_reason "Timeout" message) with
    Provider_error.operation = Some operation;
    scope = Some scope;
    timeout_ms = Some timeout_ms;
    http;
    route = Some url;
  }

(* Which limit fires first for a call whose headers arrive after
   [headers_after_ms] and whose body then stalls: the executor races
   the header limit, then the chunk limit against the total deadline
   (started + total). [None] = completes within every limit. *)
let first_timeout timeouts ~headers_after_ms ~body_stall_ms =
  let limit, scope = headers_limit timeouts in
  if headers_after_ms > limit then
    Some ("request", scope, to_timeout_ms limit)
  else
    let chunk_deadline = headers_after_ms +. timeouts.chunk_ms in
    if body_stall_ms > timeouts.chunk_ms && chunk_deadline <= timeouts.total_ms
    then Some ("read", "chunk", to_timeout_ms timeouts.chunk_ms)
    else if headers_after_ms +. body_stall_ms > timeouts.total_ms then
      Some ("read", "total", to_timeout_ms timeouts.total_ms)
    else None

(* Statuses with no body to re-wrap behind the chunk/total limits. *)
let no_body_status status = List.mem status [ 101; 204; 205; 304 ]

let body_timeouts_apply timeouts ~status =
  (not (no_body_status status))
  && (Float.is_finite timeouts.chunk_ms || Float.is_finite timeouts.total_ms)

(* --- mergeTransport (schema/options.ts) --- *)

let merge_json_records items =
  let defined = List.filter_map (fun item -> item) items in
  match defined with
  | [] -> None
  | _ ->
      let rec merge_into acc fields =
        List.fold_left
          (fun acc (key, value) ->
            let value =
              match (List.assoc_opt key acc, value) with
              | Some (Json.Object old), Json.Object next ->
                  Json.Object (merge_into old next)
              | _ -> value
            in
            (key, value) :: List.remove_assoc key acc)
          acc fields
      in
      let merged =
        List.fold_left
          (fun acc item ->
            match item with Json.Object fields -> merge_into acc fields | _ -> acc)
          [] defined
      in
      if merged = [] then None else Some (Json.Object (List.rev merged))

let merge_string_records items =
  let defined = List.filter_map (fun item -> item) items in
  match defined with
  | [] -> None
  | [ single ] -> Some single
  | _ ->
      let merged =
        List.fold_left
          (fun acc item ->
            match item with
            | Json.Object fields ->
                List.fold_left
                  (fun acc (key, value) ->
                    (key, value) :: List.remove_assoc key acc)
                  acc fields
            | _ -> acc)
          [] defined
      in
      if merged = [] then None else Some (Json.Object (List.rev merged))

let last_defined values =
  List.fold_left (fun acc value -> match value with Some _ -> value | None -> acc) None values

(* Merge http option records; later items win, headers/query/body
   merge by key, timeout merges per phase (a scalar timeout is the
   total). [None] items are skipped; an all-undefined result is
   [None] (the original omits [http]). *)
let merge_transport items =
  let http_of item =
    match item with
    | Some json -> Json.find "http" json
    | None -> None
  in
  let https = List.map http_of items in
  let field name =
    List.map (fun http -> Option.bind http (Json.find name)) https
  in
  let configs = List.map (fun http -> timeout_config (Option.bind http (Json.find "timeout"))) https in
  let pick index =
    last_defined
      (List.map
         (fun (total, headers, chunk) ->
           match index with 0 -> total | 1 -> headers | _ -> chunk)
         configs)
  in
  let timeout_fields =
    List.filter_map
      (fun (name, index) ->
        Option.map (fun value -> (name, value)) (pick index))
      [ ("total", 0); ("headers", 1); ("chunk", 2) ]
  in
  let fields =
    List.filter_map
      (fun entry -> entry)
      [
        Option.map
          (fun value -> ("headers", value))
          (merge_string_records (field "headers"));
        (if timeout_fields = [] then None
         else Some ("timeout", Json.Object timeout_fields));
        Option.map
          (fun value -> ("query", value))
          (merge_string_records (field "query"));
        Option.map
          (fun value -> ("body", value))
          (merge_json_records (field "body"));
        Option.map (fun value -> ("encoding", value)) (last_defined (field "encoding"));
        Option.map (fun value -> ("tls", value)) (last_defined (field "tls"));
      ]
  in
  if fields = [] then None else Some (Json.Object [ ("http", Json.Object fields) ])

(* --- middleware composition (executor-service.ts) --- *)

type http_request = {
  url : string;
  method_ : string;
  headers : (string * string) list;
  body : string;
}

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
  body_used : bool;
}

(* A fetch middleware: may rewrite the request, inspect the response,
   or answer without calling [next]. *)
type middleware =
  http_request -> (http_request -> (http_response, string) result) ->
  (http_response, string) result

let compose_middleware outer inner =
  match (outer, inner) with
  | None, inner -> inner
  | outer, None -> outer
  | Some outer, Some inner ->
      Some (fun request handler -> outer request (fun forwarded -> inner forwarded handler))

(* Client middleware wraps scoped (call) middleware, which wraps the
   per-request middleware: compose(client, compose(scoped, next)). *)
let effective_middleware ~client ~scoped ~next =
  compose_middleware client (compose_middleware scoped next)

(* Every Promise method that talks to a provider (http-hooks.test.ts
   providerCalls) and the local helpers with no provider request of
   their own. A new client method must land in one list or the other. *)
let provider_call_methods =
  [
    "generate";
    "text";
    "stream";
    "loop";
    "compact";
    "image.generate";
    "image.stream";
    "image.start";
    "image.status";
    "image.result";
    "image.cancel";
    "decision.generate";
    "embedding.generate";
    "video.generate";
    "video.stream";
    "video.start";
    "video.status";
    "video.result";
    "video.cancel";
    "speech.generate";
    "speech.stream";
    "transcription.generate";
    "transcription.stream";
    "transcription.start";
    "transcription.status";
    "transcription.result";
    "transcription.cancel";
  ]

let local_methods =
  [
    "bytes";
    "base64";
    "dataUrl";
    "chunks";
    "materialize";
    "file";
    "write";
    "request";
    "collect";
    "canCompact";
    "image.request";
    "decision.request";
    "embedding.request";
    "video.request";
    "speech.request";
    "transcription.request";
    "dispose";
  ]

(* The Effect surface lists the same provider calls; its local list
   has no [dispose] (http-timeout.test.ts). *)
let effect_local_methods = List.filter (fun name -> name <> "dispose") local_methods

let methods_complete methods ~local =
  List.sort String.compare methods
  = List.sort String.compare (provider_call_methods @ local)

(* --- stream diagnostics (route/client.ts frameError + http attach) --- *)

(* Preserve assembled inputs; replace only serialized event fallbacks
   with their original wire data. A semantic parser body (anything
   that is not the JSON serialization of the decoded event) is kept;
   [execution_body] is the framing's original wire representation
   when it transforms the payload. *)
let frame_error_body ~reason_body ~event_json ~frame ~execution_body =
  match reason_body with
  | Some body when body <> event_json -> Some body
  | _ -> (
      match execution_body with
      | Some _ as body -> body
      | None -> Some frame)

(* Successful HTTP metadata is attached without replacing a http
   context the failure already carries (precise upstream metadata
   wins over the transport's). *)
let attach_http (reason : Provider_error.reason) http =
  match (reason.http, http) with
  | Some _, _ | _, None -> reason
  | None, Some http -> Provider_error.with_context reason ~http ()

(* requireTerminalEvent: a stream that ends without its terminal
   event is Provider incomplete-stream, body undefined, http kept. *)
let incomplete_stream_reason ~route http =
  attach_http
    {
      (Provider_error.make_reason "Provider"
         (Printf.sprintf "The %s stream ended without a terminal event" route))
      with
      Provider_error.problem = Some "incomplete-stream";
      route = Some route;
    }
    http

(* A read failure after successful headers: Network/read, cause and
   http retained, body undefined. *)
let network_read_reason ~message http =
  attach_http
    {
      (Provider_error.make_reason "Network" message) with
      Provider_error.operation = Some "read";
    }
    http

(* Invalid stream event (ProviderShared.eventError): the entire
   original frame is the body, the validation failure is the cause. *)
let invalid_event_reason ~route ~frame =
  {
    (Provider_error.make_reason "InvalidOutput"
       (Printf.sprintf "Invalid %s stream event" route))
    with
    Provider_error.body = Some frame;
    route = Some route;
  }

(* Anthropic hosted-tool arguments assembled from input_json_delta
   fragments: malformed JSON is InvalidOutput carrying the assembled
   body verbatim. *)
let hosted_tool_arguments ~protocol ~name assembled =
  match Json.parse assembled with
  | Ok json -> Ok json
  | Error _ ->
      Error
        {
          (Provider_error.make_reason "InvalidOutput"
             (Printf.sprintf "Invalid JSON input for %s tool call %s" protocol name))
          with
          Provider_error.body = Some assembled;
        }

(* clientError: Network/Timeout (and failures without http) surface
   as transport errors; a classified HTTP failure rebuilds the
   response from the retained body/status/headers. *)
type client_error =
  | Transport_error of { description : string }
  | Status_code_error of { status : int; headers : (string * string) list; body : string option }

let client_error (reason : Provider_error.reason) =
  let http =
    if reason.tag = "Network" || reason.tag = "Timeout" then None else reason.http
  in
  match http with
  | None -> Transport_error { description = reason.message }
  | Some http ->
      Status_code_error { status = http.status; headers = http.headers; body = reason.body }

(* --- SSE framing filter (route/framing.ts sseFraming) --- *)

(* Whether an SSE event's data reaches the protocol: named-event
   filter, empty data, proxy keepalives ([data: null],
   [data: : keepalive]) and the [DONE] sentinel (dropped unless
   retained, or carried on a named event) are dropped. *)
let sse_data_kept ?events ?(include_done = false) ~event ~data () =
  (match events with None -> true | Some names -> List.mem event names)
  && data <> ""
  && data <> "null"
  && data <> ": keepalive"
  && (data <> "[DONE]" || include_done
     || (events <> None && event <> "message"))

(* lines framing: non-blank lines only. *)
let lines_kept line = String.trim line <> ""

(* --- tool result values (schema/tools.ts, utils/tool-result.ts) --- *)

let is_content = function
  | Json.Object fields -> (
      match List.assoc_opt "type" fields with
      | Some (Json.String "text") -> (
          match List.assoc_opt "text" fields with
          | Some (Json.String _) -> true
          | _ -> false)
      | Some (Json.String "file") -> (
          match (List.assoc_opt "uri" fields, List.assoc_opt "mime" fields) with
          | Some (Json.String _), Some (Json.String _) -> true
          | _ -> false)
      | _ -> false)
  | _ -> false

(* Schema.is(ToolResultValue): tagged json/text/error/content, with
   content an array of canonical Content. Extra fields are tolerated
   (caller-owned fields ride along). *)
let is_tool_result_value = function
  | Json.Object fields -> (
      match (List.assoc_opt "type" fields, List.assoc_opt "value" fields) with
      | Some (Json.String ("json" | "text" | "error")), Some _ -> true
      | Some (Json.String "content"), Some (Json.Array items) ->
          List.for_all is_content items
      | _ -> false)
  | _ -> false

let default_tool_result_value value =
  match value with
  | Json.String _ -> Json.Object [ ("type", Json.String "text"); ("value", value) ]
  | _ -> Json.Object [ ("type", Json.String "json"); ("value", value) ]

(* ToolResultValue.make *)
let tool_result_value_make ?type_ value =
  if is_tool_result_value value then value
  else
    match type_ with
    | None -> default_tool_result_value value
    | Some "content" ->
        let items = match value with Json.Array _ -> value | _ -> Json.Array [] in
        Json.Object [ ("type", Json.String "content"); ("value", items) ]
    | Some kind -> Json.Object [ ("type", Json.String kind); ("value", value) ]

(* project (tool.ts): toModelOutput content; a single text item
   unwraps to a text result, an empty array stays empty content
   (raw output never leaks), no projection is the default value. *)
let project ~to_model_output ~id ~input ~output =
  match to_model_output with
  | None -> default_tool_result_value output
  | Some project ->
      let content = project ~id ~input ~output in
      (match content with
       | [ Json.Object fields ] when List.assoc_opt "type" fields = Some (Json.String "text") -> (
           match List.assoc_opt "text" fields with
           | Some (Json.String text) ->
               Json.Object [ ("type", Json.String "text"); ("value", Json.String text) ]
           | _ -> Json.Object [ ("type", Json.String "content"); ("value", Json.Array content) ])
       | _ -> Json.Object [ ("type", Json.String "content"); ("value", Json.Array content) ])

(* --- tool dispatch (tool-runtime.ts) --- *)

type tool_call = {
  id : string;
  name : string;
  namespace : string option;
  input : Json.t;
  native : Json.t option;
  provider_executed : bool;
}

let tool_call ?namespace ?native ?(provider_executed = false) ~id ~name input =
  { id; name; namespace; input; native; provider_executed }

type execute_context = {
  id : string;
  name : string;
  namespace : string option;
  signal_aborted : bool ref;
}

(* A tool as dispatch sees it: codecs are the compiled decode/encode
   (typed tools validate, dynamic tools pass through), [legacy_result]
   marks a dynamic tool without toModelOutput whose tagged result is
   taken as-is. Execute may raise [Tool_failure] (the ToolFailure
   channel) or any other exception (a replaced execute function's
   sync throw / async reject, mapped by toToolFailure). *)
exception Tool_failure of string

type runtime_tool = {
  name : string;
  description : string;
  input_schema : Json.t;
  output_schema : Json.t option;
  decode : Json.t -> (Json.t, string) result;
  encode : Json.t -> (Json.t, string) result;
  legacy_result : bool;
  to_model_output :
    (id:string -> input:Json.t -> output:Json.t -> Json.t list) option;
  execute : (Json.t -> execute_context -> Json.t) option;
}

let runtime_tool ?output_schema ?(decode = fun input -> Ok input)
    ?(encode = fun value -> Ok value) ?(legacy_result = false)
    ?to_model_output ?execute ~name ~description ~input_schema () =
  {
    name;
    description;
    input_schema;
    output_schema;
    decode;
    encode;
    legacy_result;
    to_model_output;
    execute;
  }

(* toDefinitions: the wire definition of each tool, in order. *)
let to_definitions tools =
  List.map
    (fun tool ->
      let fields =
        [
          ("name", Json.String tool.name);
          ("description", Json.String tool.description);
          ("inputSchema", tool.input_schema);
        ]
      in
      let fields =
        match tool.output_schema with
        | Some schema -> fields @ [ ("outputSchema", schema) ]
        | None -> fields
      in
      Json.Object fields)
    tools

type dispatch_result = { result : Json.t; events : Json.t list }

let result_event (call : tool_call) value =
  let fields =
    [
      ("type", Json.String "tool-result");
      ("id", Json.String call.id);
      ("name", Json.String call.name);
    ]
  in
  let fields =
    match call.namespace with
    | Some namespace -> fields @ [ ("namespace", Json.String namespace) ]
    | None -> fields
  in
  let fields = fields @ [ ("result", value) ] in
  let fields =
    match call.native with
    | Some native -> fields @ [ ("native", native) ]
    | None -> fields
  in
  { result = value; events = [ Json.Object fields ] }

let error_result (call : tool_call) message =
  result_event call
    (Json.Object [ ("type", Json.String "error"); ("value", Json.String message) ])

(* dispatch: qualified identity (namespace.name) selects the tool;
   unknown tools and missing handlers are error results the model can
   self-correct from; input schema failures are "Invalid tool input";
   ToolFailure and thrown errors are error results; a value breaking
   the output schema is an InvalidOutput AIError (a tool bug), not a
   result. The execute context carries id/name/namespace and an abort
   signal flipped by [interrupt]. *)
let dispatch ?(signal_aborted = ref false) tools (call : tool_call) =
  let qualified =
    match call.namespace with
    | Some namespace -> namespace ^ "." ^ call.name
    | None -> call.name
  in
  match List.find_opt (fun tool -> tool.name = qualified) tools with
  | None ->
      Ok
        (error_result call
           (Printf.sprintf
              "No tool named \"%s\" is currently available. Please use a tool from the available tool list."
              qualified))
  | Some tool -> (
      match tool.execute with
      | None ->
          Ok (error_result call (Printf.sprintf "Tool has no execute handler: %s" qualified))
      | Some execute -> (
          match tool.decode call.input with
          | Error message ->
              Ok (error_result call (Printf.sprintf "Invalid tool input: %s" message))
          | Ok decoded -> (
              let context =
                {
                  id = call.id;
                  name = call.name;
                  namespace = call.namespace;
                  signal_aborted;
                }
              in
              match
                (try Ok (execute decoded context)
                 with
                 | Tool_failure message -> Error (`Failure message)
                 | Failure message -> Error (`Failure message)
                 | exn -> Error (`Failure (Printexc.to_string exn)))
              with
              | Error (`Failure message) -> Ok (error_result call message)
              | Ok value -> (
                  match tool.encode value with
                  | Error message ->
                      Error
                        (Provider_error.make_reason "InvalidOutput"
                           (Printf.sprintf
                              "Tool %s returned a value that doesn't match its output schema: %s"
                              tool.name message))
                  | Ok encoded ->
                      let value =
                        if tool.legacy_result && is_tool_result_value encoded then encoded
                        else
                          project ~to_model_output:tool.to_model_output ~id:call.id
                            ~input:decoded ~output:encoded
                      in
                      Ok (result_event call value)))))

(* runTools: a step's calls run concurrently with results in call
   order; a pending call with an error is not run and the model gets
   that error back. Provider-executed calls are never dispatched
   (the loop filters them; see Ai_loop.pending_calls). *)
let run_tools tools calls =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | (call, error) :: rest -> (
        match error with
        | Some message -> go (error_result call message :: acc) rest
        | None -> (
            match dispatch tools call with
            | Ok result -> go (result :: acc) rest
            | Error _ as failure -> failure))
  in
  go [] calls
