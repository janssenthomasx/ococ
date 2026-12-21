(* Scripted-face Provider_gemini. *)
let adapter = "gemini"
let default_base_url = "https://generativelanguage.googleapis.com/v1beta"
let path model = "/models/" ^ model ^ ":streamGenerateContent?alt=sse"

type tool_call = {
  id : string;
  name : string;
  input : Message.json;
  signature : string option;
}

type assistant = {
  text : string;
  text_signature : string option;
  reasoning : string option;
  reasoning_signature : string option;
  tool_calls : tool_call list;
}

type message =
  | System of string
  | User of string
  | User_content of Ai_core.Content_part.t list
  | Assistant of assistant
  | Tool_result of { id : string; name : string; content : string }
  | Tool_result_content of {
      id : string;
      name : string;
      content : Ai_core.Content_part.t list;
    }

let show_message = function
  | System text -> "system:" ^ Rrlog.esc text
  | User text -> "user:" ^ Rrlog.esc text
  | User_content parts ->
      "user_content:[" ^ Ai_core.Content_part.list_s parts ^ "]"
  | Assistant a ->
      "assistant:" ^ Rrlog.esc a.text ^ ":" ^ Rrlog.opt_s a.text_signature
      ^ ":" ^ Rrlog.opt_s a.reasoning ^ ":"
      ^ Rrlog.opt_s a.reasoning_signature ^ ":["
      ^ String.concat ","
          (List.map
             (fun (c : tool_call) ->
               Rrlog.esc c.id ^ ":" ^ Rrlog.esc c.name ^ ":"
               ^ Rrlog.json_s c.input ^ ":" ^ Rrlog.opt_s c.signature)
             a.tool_calls)
      ^ "]"
  | Tool_result { id; name; content } ->
      "tool_result:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc name ^ ":"
      ^ Rrlog.esc content
  | Tool_result_content { id; name; content } ->
      "tool_result_content:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc name ^ ":["
      ^ Ai_core.Content_part.list_s content ^ "]"

let messages_s messages =
  String.concat "," (List.map show_message messages)

type thinking_config = {
  thinking_budget : int option;
  include_thoughts : bool option;
  thinking_level : string option;
}

type options = {
  cached_content : string option;
  service_tier : string option;
  thinking_config : thinking_config option;
}

let default_options =
  { cached_content = None; service_tier = None; thinking_config = None }

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : Provider_openai.tool list;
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

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " model=" ^ Rrlog.esc r.model
  ^ " system=[" ^ Rrlog.list_s r.system ^ "] messages=["
  ^ messages_s r.messages ^ "] tools=[" ^ Provider_openai.tools_s r.tools
  ^ "] max_tokens=" ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " top_k=" ^ Rrlog.int_opt_s r.top_k ^ " frequency_penalty="
  ^ Rrlog.float_opt_s r.frequency_penalty ^ " presence_penalty="
  ^ Rrlog.float_opt_s r.presence_penalty ^ " seed="
  ^ Rrlog.int_opt_s r.seed ^ " stop="
  ^ (match r.stop with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " options={cached_content=" ^ Rrlog.opt_s r.options.cached_content
  ^ " service_tier=" ^ Rrlog.opt_s r.options.service_tier
  ^ " thinking_config="
  ^ (match r.options.thinking_config with
     | None -> "-"
     | Some t ->
         Rrlog.int_opt_s t.thinking_budget ^ "/"
         ^ Rrlog.bool_opt_s t.include_thoughts ^ "/"
         ^ Rrlog.opt_s t.thinking_level)
  ^ "}"

let body request =
  Rrlog.logf "call.body.gemini %s" (show_request request);
  Rrlog.scripted_body "body.gemini" (Rrlog.default_body "gemini" request.model)

type parser = {
  metadata_key : string;
  route : string option;
  include_raw : bool;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "google") ?route ?(include_raw = false) () =
  Rrlog.logf "call.parser.gemini.create metadata_key=%s route=%s \
             include_raw=%s"
    (Rrlog.esc metadata_key) (Rrlog.opt_s route) (Rrlog.bool_s include_raw);
  { metadata_key; route; include_raw; finished = false }

let step parser payload =
  Rrlog.logf "call.parser.gemini.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.gemini" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

let finish_events parser =
  Rrlog.logf "call.parser.gemini.finish finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, _error, fin = Turn.scripted_step "finish.gemini" [] in
  if fin then parser.finished <- true;
  events

let next_request parser =
  Rrlog.logf "call.parser.gemini.next_request finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, _error, _fin = Turn.scripted_step "next.gemini" [] in
  events
