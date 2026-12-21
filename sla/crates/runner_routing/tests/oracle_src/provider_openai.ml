(* Scripted-face Provider_openai: pure helpers real, body and
   parser scripted over Rrlog queues. *)

let adapter = "openai-chat"
let default_base_url = "https://api.openai.com/v1"
let path = "/chat/completions"

type tool = {
  name : string;
  description : string;
  input_schema : Message.json;
  async_ : bool option;
  native : Message.json option;
}

let show_tool tool =
  "tool:" ^ Rrlog.esc tool.name ^ ":" ^ Rrlog.esc tool.description ^ ":"
  ^ Rrlog.json_s tool.input_schema ^ ":" ^ Rrlog.bool_opt_s tool.async_
  ^ ":" ^ Rrlog.json_opt_s tool.native

let tools_s tools = String.concat "," (List.map show_tool tools)

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  native : (string * Message.json) list option;
}

let show_tool_call call =
  "call:" ^ Rrlog.esc call.id ^ ":" ^ Rrlog.esc call.name ^ ":"
  ^ Rrlog.json_s call.input

type part = Ai_core.Content_part.t

type message =
  | System of string
  | System_update of string
  | User of string
  | User_content of part list
  | Assistant of {
      text : string;
      reasoning : string option;
      tool_calls : tool_call list;
    }
  | Tool_result of { id : string; content : string }
  | Tool_result_content of { id : string; content : part list }

let show_message = function
  | System text -> "system:" ^ Rrlog.esc text
  | System_update text -> "system_update:" ^ Rrlog.esc text
  | User text -> "user:" ^ Rrlog.esc text
  | User_content parts ->
      "user_content:[" ^ Ai_core.Content_part.list_s parts ^ "]"
  | Assistant { text; reasoning; tool_calls } ->
      "assistant:" ^ Rrlog.esc text ^ ":" ^ Rrlog.opt_s reasoning ^ ":["
      ^ String.concat "," (List.map show_tool_call tool_calls)
      ^ "]"
  | Tool_result { id; content } ->
      "tool_result:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc content
  | Tool_result_content { id; content } ->
      "tool_result_content:" ^ Rrlog.esc id ^ ":["
      ^ Ai_core.Content_part.list_s content ^ "]"

let messages_s messages =
  String.concat "," (List.map show_message messages)

type request = {
  provider : string;
  base_url : string;
  model : string;
  messages : message list;
  tools : tool list;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
  reasoning_effort : string option;
  prompt_cache_key : string option;
  service_tier : string option;
  parallel_tool_calls : bool option;
  metadata : (string * string) list option;
  safety_identifier : string option;
  verbosity : string option;
  freeform_formats : string list;
}

let default_request ~provider ~model messages =
  {
    provider;
    base_url = default_base_url;
    model;
    messages;
    tools = [];
    max_tokens = None;
    temperature = None;
    top_p = None;
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
    reasoning_effort = None;
    prompt_cache_key = None;
    service_tier = None;
    parallel_tool_calls = None;
    metadata = None;
    safety_identifier = None;
    verbosity = None;
    freeform_formats = [];
  }

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " base_url=" ^ Rrlog.esc r.base_url
  ^ " model=" ^ Rrlog.esc r.model ^ " messages=[" ^ messages_s r.messages
  ^ "] tools=[" ^ tools_s r.tools ^ "] max_tokens="
  ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " frequency_penalty=" ^ Rrlog.float_opt_s r.frequency_penalty
  ^ " presence_penalty=" ^ Rrlog.float_opt_s r.presence_penalty ^ " seed="
  ^ Rrlog.int_opt_s r.seed ^ " stop="
  ^ (match r.stop with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " reasoning_effort=" ^ Rrlog.opt_s r.reasoning_effort
  ^ " prompt_cache_key=" ^ Rrlog.opt_s r.prompt_cache_key
  ^ " service_tier=" ^ Rrlog.opt_s r.service_tier
  ^ " parallel_tool_calls=" ^ Rrlog.bool_opt_s r.parallel_tool_calls
  ^ " metadata="
  ^ (match r.metadata with None -> "-" | Some p -> Rrlog.pairs_s p)
  ^ " safety_identifier=" ^ Rrlog.opt_s r.safety_identifier
  ^ " verbosity=" ^ Rrlog.opt_s r.verbosity ^ " freeform_formats=["
  ^ Rrlog.list_s r.freeform_formats ^ "]"

let body request =
  Rrlog.logf "call.body.openai %s" (show_request request);
  Rrlog.scripted_body "body.openai"
    (Rrlog.default_body "openai" request.model)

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

let int_field name json =
  match field name json with
  | Some (Message.Int i) -> Some i
  | Some (Message.Float f) -> Some (int_of_float f)
  | _ -> None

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

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms ?body ?http
    ?cause () =
  { message; problem; status; code; retry_after_ms; body; http; cause }

let show_error e =
  "msg=" ^ Rrlog.esc e.message ^ " problem=" ^ Rrlog.esc e.problem
  ^ " status=" ^ Rrlog.int_opt_s e.status ^ " code=" ^ Rrlog.opt_s e.code
  ^ " retry_after_ms=" ^ Rrlog.int_opt_s e.retry_after_ms ^ " body="
  ^ Rrlog.opt_s e.body ^ " http=" ^ Provider_error.show_http e.http
  ^ " cause=" ^ Rrlog.opt_s e.cause

(* Scripted classify: queue "classify" item
   "<problem>|<status>|<code>|<retry_after_ms>", default
   invalid-request with no status/code. *)
let classify ~message ?status ?code ?raw_body ?url ?headers ?retry_after_ms
    ?cause () =
  Rrlog.logf
    "call.classify message=%s status=%s code=%s raw_body=%s url=%s \
     headers=%s retry_after_ms=%s cause=%s"
    (Rrlog.esc message) (Rrlog.int_opt_s status) (Rrlog.opt_s code)
    (Rrlog.opt_s raw_body) (Rrlog.opt_s url)
    (match headers with None -> "-" | Some h -> Rrlog.pairs_s h)
    (Rrlog.int_opt_s retry_after_ms) (Rrlog.opt_s cause);
  let item = Rrlog.pop_or "classify" "invalid-request" in
  {
    message;
    problem = Rrlog.field item 0;
    status =
      (match int_of_string_opt (Rrlog.field item 1) with
       | Some _ as s -> s
       | None -> status);
    code =
      (let c = Rrlog.field item 2 in
       if c = "" then code else Some c);
    retry_after_ms =
      (match int_of_string_opt (Rrlog.field item 3) with
       | Some _ as s -> s
       | None -> retry_after_ms);
    body = raw_body;
    http =
      (match (status, headers) with
       | Some status, Some headers ->
           Some
             {
               Provider_error.url = Option.value url ~default:"";
               status;
               headers;
             }
       | _ -> None);
    cause;
  }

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

type parser = {
  metadata_key : string;
  include_raw : bool;
  custom_tools : string list;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "openai") ?(include_raw = false)
    ?(custom_tools = []) () =
  Rrlog.logf "call.parser.openai.create metadata_key=%s include_raw=%s \
             custom_tools=[%s]"
    (Rrlog.esc metadata_key) (Rrlog.bool_s include_raw)
    (Rrlog.list_s custom_tools);
  { metadata_key; include_raw; custom_tools; finished = false }

let step parser payload =
  Rrlog.logf "call.parser.openai.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.openai" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (make_error ~message ~problem ?status ())
  | None -> Ok events

let finish_events parser =
  Rrlog.logf "call.parser.openai.finish finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, error, fin = Turn.scripted_step "finish.openai" [] in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (make_error ~message ~problem ?status ())
  | None -> Ok events
