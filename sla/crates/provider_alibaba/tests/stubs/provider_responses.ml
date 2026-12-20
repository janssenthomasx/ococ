(* Mirror stub for lib/provider_responses.ml (2219 lines, not
   ported): request/options shapes provider_alibaba reaches
   (provider/model/system/messages/tools/tool_choice/
   max_output_tokens/temperature + options.reasoning_effort/
   store), path verbatim. body is a deterministic encoding
   mirror: input omitted when there are no messages and
   tools omitted when empty (so Alibaba's hosted_items /
   hosted_tools insertion arms are both reachable),
   tool_choice present only when set (Function encodes as
   {type:function,name}, the shape Alibaba rewrites to
   allowed_tools), reasoning_effort/store present only when
   set. The SLA side mirrors it (pr_ helpers). *)

let path = "/responses"

type tool = Provider_openai.tool
type tool_call = Provider_openai.tool_call
type message = Provider_openai.message
type tool_choice = Provider_openai.tool_choice
type error = Provider_openai.error

type options = {
  store : bool option;
  reasoning_effort : string option;
  service_tier : string option;
}

type request = {
  provider : string;
  model : string;
  system : string list;
  messages : message list;
  tools : tool list;
  tool_choice : tool_choice option;
  max_output_tokens : int option;
  temperature : float option;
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
    max_output_tokens = None;
    temperature = None;
    options = { store = None; reasoning_effort = None; service_tier = None };
  }

let obj = Provider_openai.obj
let str = Provider_openai.str

let body request =
  let fields =
    [
      ("model", str request.model);
      ("provider", str request.provider);
      ("system", Provider_openai.strs request.system);
    ]
  in
  let fields =
    if request.messages = [] then fields
    else
      fields
      @ [
          ( "input",
            Message.Array
              (List.map Provider_openai.lower_message request.messages) );
        ]
  in
  let fields =
    if request.tools = [] then fields
    else
      fields
      @ [
          ( "tools",
            Message.Array
              (List.map Provider_openai.encode_tool request.tools) );
        ]
  in
  let fields =
    match request.tool_choice with
    | None -> fields
    | Some choice ->
        fields
        @ [ ("tool_choice", Provider_openai.encode_tool_choice (Some choice)) ]
  in
  let fields =
    Provider_openai.opt_field "max_output_tokens"
      (Option.map (fun i -> Message.Int i) request.max_output_tokens)
      fields
  in
  let fields =
    Provider_openai.opt_field "temperature"
      (Option.map (fun f -> Message.Float f) request.temperature)
      fields
  in
  let fields =
    Provider_openai.opt_field "reasoning_effort"
      (Option.map str request.options.reasoning_effort)
      fields
  in
  let fields =
    Provider_openai.opt_field "store"
      (Option.map (fun b -> Message.Bool b) request.options.store)
      fields
  in
  let fields =
    Provider_openai.opt_field "service_tier"
      (Option.map str request.options.service_tier)
      fields
  in
  obj (fields @ [ ("enable_thinking", Message.Bool false) ])

type parser = {
  metadata_key : string;
  custom_tools : string list;
  mutable count : int;
}

let create_parser ?(metadata_key = "openresponses") ?(custom_tools = []) () =
  { metadata_key; custom_tools; count = 0 }

let step parser payload =
  parser.count <- parser.count + 1;
  if payload = "ERR" then
    Error (Provider_openai.stub_error "stub responses step error" "stub")
  else
    Ok
      [
        Turn.Raw
          (obj
             [
               ("stub", str "responses-step");
               ("payload", str payload);
               ("key", str parser.metadata_key);
               ("custom_tools", Provider_openai.strs parser.custom_tools);
               ("count", Message.Int parser.count);
             ]);
      ]
