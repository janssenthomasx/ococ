(* Scripted-face Provider_responses. *)
let adapter = "openai-responses"
let default_base_url = "https://api.openai.com/v1"
let path = "/responses"

type options = {
  store : bool option;
  metadata : (string * string) list option;
  safety_identifier : string option;
  include_obfuscation : bool option;
  top_logprobs : int option;
  reasoning_effort : string option;
  reasoning_summary : string option;
  include_ : string list option;
  text_verbosity : string option;
  service_tier : string option;
  truncation : string option;
  max_tool_calls : int option;
  parallel_tool_calls : bool option;
}

let default_options =
  {
    store = None;
    metadata = None;
    safety_identifier = None;
    include_obfuscation = None;
    top_logprobs = None;
    reasoning_effort = None;
    reasoning_summary = None;
    include_ = None;
    text_verbosity = None;
    service_tier = None;
    truncation = None;
    max_tool_calls = None;
    parallel_tool_calls = None;
  }

let show_options o =
  "store=" ^ Rrlog.bool_opt_s o.store ^ " metadata="
  ^ (match o.metadata with None -> "-" | Some p -> Rrlog.pairs_s p)
  ^ " safety_identifier=" ^ Rrlog.opt_s o.safety_identifier
  ^ " include_obfuscation=" ^ Rrlog.bool_opt_s o.include_obfuscation
  ^ " top_logprobs=" ^ Rrlog.int_opt_s o.top_logprobs
  ^ " reasoning_effort=" ^ Rrlog.opt_s o.reasoning_effort
  ^ " reasoning_summary=" ^ Rrlog.opt_s o.reasoning_summary ^ " include="
  ^ (match o.include_ with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " text_verbosity=" ^ Rrlog.opt_s o.text_verbosity ^ " service_tier="
  ^ Rrlog.opt_s o.service_tier ^ " truncation=" ^ Rrlog.opt_s o.truncation
  ^ " max_tool_calls=" ^ Rrlog.int_opt_s o.max_tool_calls
  ^ " parallel_tool_calls=" ^ Rrlog.bool_opt_s o.parallel_tool_calls

type request = {
  provider : string;
  model : string;
  messages : Provider_openai.message list;
  tools : Provider_openai.tool list;
  max_output_tokens : int option;
  temperature : float option;
  top_p : float option;
  presence_penalty : float option;
  frequency_penalty : float option;
  prompt_cache_key : string option;
  reasoning_mode : string option;
  reasoning_context : string option;
  context_management : int option list;
  persistent_deadline : string option;
  hosted_tools : Message.json list;
  hosted_items : Message.json list;
  native_tool_key : string option;
  freeform_formats : string list;
  tool_updates : string list;
  tool_update_extension : bool;
  options : options;
}

let default_request ~provider ~model messages =
  {
    provider;
    model;
    messages;
    tools = [];
    max_output_tokens = None;
    temperature = None;
    top_p = None;
    presence_penalty = None;
    frequency_penalty = None;
    prompt_cache_key = None;
    reasoning_mode = None;
    reasoning_context = None;
    context_management = [];
    persistent_deadline = None;
    hosted_tools = [];
    hosted_items = [];
    native_tool_key = None;
    freeform_formats = [];
    tool_updates = [];
    tool_update_extension = false;
    options = default_options;
  }

let show_request r =
  "provider=" ^ Rrlog.esc r.provider ^ " model=" ^ Rrlog.esc r.model
  ^ " messages=[" ^ Provider_openai.messages_s r.messages ^ "] tools=["
  ^ Provider_openai.tools_s r.tools ^ "] max_output_tokens="
  ^ Rrlog.int_opt_s r.max_output_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " presence_penalty=" ^ Rrlog.float_opt_s r.presence_penalty
  ^ " frequency_penalty=" ^ Rrlog.float_opt_s r.frequency_penalty
  ^ " prompt_cache_key=" ^ Rrlog.opt_s r.prompt_cache_key
  ^ " reasoning_mode=" ^ Rrlog.opt_s r.reasoning_mode
  ^ " reasoning_context=" ^ Rrlog.opt_s r.reasoning_context
  ^ " context_management=["
  ^ String.concat "," (List.map Rrlog.int_opt_s r.context_management)
  ^ "] persistent_deadline=" ^ Rrlog.opt_s r.persistent_deadline
  ^ " hosted_tools=["
  ^ String.concat "," (List.map Rrlog.json_s r.hosted_tools)
  ^ "] hosted_items=["
  ^ String.concat "," (List.map Rrlog.json_s r.hosted_items)
  ^ "] native_tool_key=" ^ Rrlog.opt_s r.native_tool_key
  ^ " freeform_formats=[" ^ Rrlog.list_s r.freeform_formats
  ^ "] tool_updates=[" ^ Rrlog.list_s r.tool_updates
  ^ "] tool_update_extension=" ^ Rrlog.bool_s r.tool_update_extension
  ^ " options={" ^ show_options r.options ^ "}"

let body request =
  Rrlog.logf "call.body.responses %s" (show_request request);
  Rrlog.scripted_body "body.responses"
    (Rrlog.default_body "responses" request.model)

let opt_int_field name value fields =
  match value with
  | Some i -> (name, Message.Int i) :: fields
  | None -> fields

(* Scripted custom_tools: names of tools whose name is in
   formats, else queue "custom_tools" comma list override. *)
let custom_tools tools formats =
  Rrlog.logf "call.custom_tools tools=[%s] formats=[%s]"
    (Provider_openai.tools_s tools) (Rrlog.list_s formats);
  match Rrlog.pop "custom_tools" with
  | Some item ->
      if item = "" then [] else String.split_on_char ',' item
  | None ->
      List.filter_map
        (fun (tool : Provider_openai.tool) ->
          if List.mem tool.name formats then Some tool.name else None)
        tools

type parser = {
  metadata_key : string;
  include_raw : bool;
  custom_tools : string list;
  mutable finished : bool;
}

let create_parser ?(metadata_key = "openresponses") ?(include_raw = false)
    ?(custom_tools = []) () =
  Rrlog.logf
    "call.parser.responses.create metadata_key=%s include_raw=%s \
     custom_tools=[%s]"
    (Rrlog.esc metadata_key) (Rrlog.bool_s include_raw)
    (Rrlog.list_s custom_tools);
  { metadata_key; include_raw; custom_tools; finished = false }

let step parser payload =
  Rrlog.logf "call.parser.responses.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.responses" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events
