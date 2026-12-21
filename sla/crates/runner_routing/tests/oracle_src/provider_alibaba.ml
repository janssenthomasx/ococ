(* Scripted-face Provider_alibaba: placement real, body and
   parser scripted. *)
let provider_id = "alibaba"
let responses_adapter = "alibaba-responses"
let env_keys = [ "DASHSCOPE_API_KEY"; "ALIBABA_API_KEY" ]

type placement = {
  chat_base_url : string;
  messages_base_url : string;
  responses_base_url : string;
  image_base_url : string;
}

let configuration_error message : Provider_openai.error =
  {
    message;
    problem = "configuration";
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

let region_hosts =
  [
    ("ap-southeast-1", "dashscope-intl.aliyuncs.com");
    ("cn-beijing", "dashscope.aliyuncs.com");
    ("cn-hongkong", "cn-hongkong.dashscope.aliyuncs.com");
    ("us-east-1", "dashscope-us.aliyuncs.com");
  ]

let resolve_placement ?region ?workspace_id ?base_url () =
  Rrlog.logf "call.alibaba.resolve_placement region=%s workspace_id=%s \
             base_url=%s"
    (Rrlog.opt_s region) (Rrlog.opt_s workspace_id) (Rrlog.opt_s base_url);
  match base_url with
  | Some base ->
      Ok
        {
          chat_base_url = base;
          messages_base_url = base;
          responses_base_url = base;
          image_base_url = base;
        }
  | None -> (
      match region with
      | None -> Error (configuration_error "Alibaba requires region or baseURL")
      | Some region -> (
          let host =
            match workspace_id with
            | Some workspace ->
                Some (workspace ^ "." ^ region ^ ".maas.aliyuncs.com")
            | None -> List.assoc_opt region region_hosts
          in
          match host with
          | None ->
              Error
                (configuration_error
                   ("Alibaba region " ^ region
                  ^ " requires workspaceID or baseURL"))
          | Some host ->
              let at path = "https://" ^ host ^ path in
              Ok
                {
                  chat_base_url = at "/compatible-mode/v1";
                  messages_base_url = at "/apps/anthropic/v1";
                  responses_base_url = at "/compatible-mode/v1";
                  image_base_url = at "/api/v1";
                }))

type hosted_tool = Web_search | Web_extractor | Code_interpreter

let show_hosted = function
  | Web_search -> "web_search"
  | Web_extractor -> "web_extractor"
  | Code_interpreter -> "code_interpreter"

type responses_request = {
  base : Provider_responses.request;
  hosted_tools : hosted_tool list;
  hosted_items : Message.json list;
  native : Message.json;
}

let responses_body request =
  Rrlog.logf "call.body.alibaba_responses base={%s} hosted_tools=[%s] \
             hosted_items=[%s] native=%s"
    (Provider_responses.show_request request.base)
    (String.concat "," (List.map show_hosted request.hosted_tools))
    (String.concat "," (List.map Rrlog.json_s request.hosted_items))
    (Rrlog.json_s request.native);
  match Rrlog.pop "body.alibaba" with
  | Some item when Rrlog.starts_with "error:" item ->
      let rest = Rrlog.drop_prefix "error:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0) ())
  | Some item -> (
      match Rrlog.parse_message_json item with
      | Some body -> Ok body
      | None -> Ok (Rrlog.default_body "alibaba" request.base.model))
  | None -> Ok (Rrlog.default_body "alibaba" request.base.model)

type parser = { inner : Provider_responses.parser }

let create_responses_parser ?(include_raw = false) ?(custom_tools = []) () =
  Rrlog.logf "call.parser.alibaba.create include_raw=%s custom_tools=[%s]"
    (Rrlog.bool_s include_raw) (Rrlog.list_s custom_tools);
  {
    inner =
      {
        Provider_responses.metadata_key = "alibaba";
        include_raw;
        custom_tools;
        finished = false;
      };
  }

let responses_step parser payload =
  Rrlog.logf "call.parser.alibaba.step payload=%s" (Rrlog.esc payload);
  let events, error, fin =
    Turn.scripted_step "step.alibaba" [ Turn.Named ("chunk:" ^ payload) ]
  in
  if fin then parser.inner.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events
