(* Scripted-face Provider_mistral. *)
let adapter = "mistral-chat"
let provider_id = "mistral"
let metadata_key = "mistral"
let default_base_url = "https://api.mistral.ai/v1"
let path = "/chat/completions"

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
  frequency_penalty : float option;
  presence_penalty : float option;
  seed : int option;
  stop : string list option;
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
    frequency_penalty = None;
    presence_penalty = None;
    seed = None;
    stop = None;
  }

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " model=" ^ Rrlog.esc r.model
  ^ " system=[" ^ Rrlog.list_s r.system ^ "] messages=["
  ^ messages_s r.messages ^ "] tools=[" ^ Provider_openai.tools_s r.tools
  ^ "] max_tokens=" ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " frequency_penalty=" ^ Rrlog.float_opt_s r.frequency_penalty
  ^ " presence_penalty=" ^ Rrlog.float_opt_s r.presence_penalty ^ " seed="
  ^ Rrlog.int_opt_s r.seed ^ " stop="
  ^ (match r.stop with None -> "-" | Some s -> Rrlog.list_s s)

type parser = { include_raw : bool; mutable finished : bool }

let create_parser ?(include_raw = false) () =
  Rrlog.logf "call.parser.mistral.create include_raw=%s"
    (Rrlog.bool_s include_raw);
  { include_raw; finished = false }

let step parser payload =
  Rrlog.logf "call.parser.mistral.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.mistral" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

let finish_events parser =
  Rrlog.logf "call.parser.mistral.finish finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, error, fin = Turn.scripted_step "finish.mistral" [] in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events
