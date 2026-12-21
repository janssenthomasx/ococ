(* Scripted-face Provider_meta. *)
let provider_id = "meta"
let default_base_url = "https://api.meta.ai/v1"
let env_var = "META_API_KEY"
let metadata_key = "meta"
let responses_adapter = "meta-responses"
let responses_path = "/responses"
let messages_adapter = "meta-messages"
let messages_path = "/messages"

type function_tool = { name : string; description : string; schema : Message.json }

let function_tool (tool : Provider_openai.tool) =
  Rrlog.logf "call.meta.function_tool tool=%s"
    (Provider_openai.show_tool tool);
  { name = tool.name; description = tool.description; schema = tool.input_schema }

let show_function_tool t =
  "fn:" ^ Rrlog.esc t.name ^ ":" ^ Rrlog.esc t.description ^ ":"
  ^ Rrlog.json_s t.schema

let responses_body request tools =
  Rrlog.logf "call.body.meta_responses request={%s} tools=[%s]"
    (Provider_responses.show_request request)
    (String.concat "," (List.map show_function_tool tools));
  match Rrlog.pop "body.meta_responses" with
  | Some item when Rrlog.starts_with "error:" item ->
      let rest = Rrlog.drop_prefix "error:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0) ())
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some body -> Ok body
      | None -> Ok (Rrlog.default_body "meta_responses" request.model))
  | None -> Ok (Rrlog.default_body "meta_responses" request.model)

let messages_body ?effort request tools =
  Rrlog.logf "call.body.meta_messages effort=%s request={%s} tools=[%s]"
    (Rrlog.opt_s effort)
    (Provider_anthropic.show_request request)
    (String.concat "," (List.map show_function_tool tools));
  match Rrlog.pop "body.meta_messages" with
  | Some item when Rrlog.starts_with "error:" item ->
      let rest = Rrlog.drop_prefix "error:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0) ())
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some body -> Ok body
      | None -> Ok (Rrlog.default_body "meta_messages" request.model))
  | None -> Ok (Rrlog.default_body "meta_messages" request.model)

type parser = { inner : Provider_responses.parser }

let create_parser ?(include_raw = false) ?(custom_tools = []) () =
  Rrlog.logf "call.parser.meta.create include_raw=%s custom_tools=[%s]"
    (Rrlog.bool_s include_raw) (Rrlog.list_s custom_tools);
  {
    inner =
      {
        Provider_responses.metadata_key = "meta";
        include_raw;
        custom_tools;
        finished = false;
      };
  }

let step parser payload =
  Rrlog.logf "call.parser.meta.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.meta" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.inner.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

type messages_parser = { mutable finished : bool; include_raw : bool }

let create_messages_parser ?(include_raw = false) () =
  Rrlog.logf "call.parser.meta_messages.create include_raw=%s"
    (Rrlog.bool_s include_raw);
  { finished = false; include_raw }

let messages_step parser payload =
  Rrlog.logf "call.parser.meta_messages.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.meta_messages"
      [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

let messages_finished parser =
  Rrlog.logf "call.parser.meta_messages.finished=%s"
    (Rrlog.bool_s parser.finished);
  parser.finished
