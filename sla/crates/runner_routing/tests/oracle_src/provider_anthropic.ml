(* Scripted-face Provider_anthropic. *)
let adapter = "anthropic-messages"
let default_base_url = "https://api.anthropic.com/v1"
let path = "/messages"

let headers =
  [
    ("anthropic-version", "2023-06-01");
    ("anthropic-beta", "interleaved-thinking-2025-05-14");
  ]

let sse_events =
  [
    "message"; "message_start"; "message_delta"; "message_stop";
    "content_block_start"; "content_block_delta"; "content_block_stop";
  ]

type message = { role : string; text : string }

let show_message m = Rrlog.esc m.role ^ ":" ^ Rrlog.esc m.text
let messages_s messages = String.concat "," (List.map show_message messages)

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
  stop_sequences : string list option;
  output_effort : string option;
  block_binding_capability : bool option;
  cache : Ai_core.Cache_policy.t option;
  cache_explicit : Ai_core.Cache_policy.t option;
}

let default_request ?(provider = "anthropic") ~model messages =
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
    stop_sequences = None;
    output_effort = None;
    block_binding_capability = None;
    cache = None;
    cache_explicit = None;
  }

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " model=" ^ Rrlog.esc r.model
  ^ " system=[" ^ Rrlog.list_s r.system ^ "] messages=["
  ^ messages_s r.messages ^ "] tools=[" ^ Provider_openai.tools_s r.tools
  ^ "] max_tokens=" ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " top_k=" ^ Rrlog.int_opt_s r.top_k ^ " stop_sequences="
  ^ (match r.stop_sequences with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " output_effort=" ^ Rrlog.opt_s r.output_effort
  ^ " block_binding_capability="
  ^ Rrlog.bool_opt_s r.block_binding_capability ^ " cache="
  ^ Ai_core.Cache_policy.opt_s r.cache ^ " cache_explicit="
  ^ Ai_core.Cache_policy.opt_s r.cache_explicit

let body request =
  Rrlog.logf "call.body.anthropic %s" (show_request request);
  Rrlog.scripted_body "body.anthropic"
    (Rrlog.default_body "anthropic" request.model)

type parser = {
  metadata_key : string;
  include_raw : bool;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "anthropic") ?(include_raw = false) () =
  Rrlog.logf "call.parser.anthropic.create metadata_key=%s include_raw=%s"
    (Rrlog.esc metadata_key) (Rrlog.bool_s include_raw);
  { metadata_key; include_raw; finished = false }

let step parser payload =
  Rrlog.logf "call.parser.anthropic.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.anthropic" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events
