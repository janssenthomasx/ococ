(* Scripted-face Provider_bedrock + Vertex: auth resolution,
   region and Vertex URL logic are the real lib logic; body,
   signing and parsers are scripted. *)

let adapter = "bedrock-converse"
let provider_id = "amazon-bedrock"
let metadata_key = "bedrock"
let mantle_metadata_key = "mantle"

let base_url region =
  Printf.sprintf "https://bedrock-runtime.%s.amazonaws.com" region

let mantle_base_url region path =
  Printf.sprintf "https://bedrock-mantle.%s.api.aws%s" region path

let encode_uri_component s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' | '!'
      | '\'' | '(' | ')' | '*' ->
          Buffer.add_char buf c
      | _ -> Printf.bprintf buf "%%%02X" (Char.code c))
    s;
  Buffer.contents buf

let path model_id =
  "/model/" ^ encode_uri_component model_id ^ "/converse-stream"

type credentials = {
  region : string;
  access_key_id : string;
  secret_access_key : string;
  session_token : string option;
}

let show_credentials c =
  "region=" ^ Rrlog.esc c.region ^ " access_key_id="
  ^ Rrlog.esc c.access_key_id ^ " secret_access_key="
  ^ Rrlog.esc c.secret_access_key ^ " session_token="
  ^ Rrlog.opt_s c.session_token

type auth_mode = Bearer | Sigv4

let resolve_region ?region ?credentials ~env () =
  match region with
  | Some r -> r
  | None -> (
      match credentials with
      | Some (c : credentials) -> c.region
      | None -> (
          match List.assoc_opt "AWS_REGION" env with
          | Some r -> r
          | None -> (
              match List.assoc_opt "AWS_DEFAULT_REGION" env with
              | Some r -> r
              | None -> "us-east-1")))

type auth_plan =
  | Bearer_auth of string
  | Sigv4_auth of credentials
  | Default_chain of { region : string; profile : string option }

let show_auth_plan = function
  | Bearer_auth token -> "bearer:" ^ Rrlog.esc token
  | Sigv4_auth c -> "sigv4:{" ^ show_credentials c ^ "}"
  | Default_chain { region; profile } ->
      "default_chain:region=" ^ Rrlog.esc region ^ " profile="
      ^ Rrlog.opt_s profile

let resolve_auth ?(name = "Amazon Bedrock") ?api_key ?credentials ?profile
    ?region ?mode ~env () =
  Rrlog.logf
    "call.bedrock.resolve_auth name=%s api_key=%s credentials=%s \
     profile=%s region=%s mode=%s env=[%s]"
    (Rrlog.esc name) (Rrlog.opt_s api_key)
    (match credentials with
     | None -> "-"
     | Some c -> "{" ^ show_credentials c ^ "}")
    (Rrlog.opt_s profile) (Rrlog.opt_s region)
    (match mode with
     | Some Bearer -> "bearer"
     | Some Sigv4 -> "sigv4"
     | None -> "-")
    (Rrlog.pairs_s env);
  match (mode, api_key) with
  | Some Sigv4, Some _ ->
      Error
        (Provider_openai.classify
           ~message:(name ^ " SigV4 auth does not accept apiKey") ())
  | _ -> (
      let bearer =
        match mode with
        | Some Sigv4 -> None
        | _ -> (
            match api_key with
            | Some _ as k -> k
            | None -> List.assoc_opt "AWS_BEARER_TOKEN_BEDROCK" env)
      in
      match bearer with
      | Some token -> Ok (Bearer_auth token)
      | None ->
          if mode = Some Bearer then
            Error
              (Provider_openai.classify
                 ~message:(name ^ " bearer auth requires apiKey") ())
          else
            let resolved = resolve_region ?region ?credentials ~env () in
            (match credentials with
             | Some c -> Ok (Sigv4_auth { c with region = resolved })
             | None -> Ok (Default_chain { region = resolved; profile })))

let sign_request ?(meth = "POST") ~service ~url ~headers ~body ~credentials
    ~datetime () =
  Rrlog.logf
    "call.bedrock.sign_request meth=%s service=%s url=%s headers=[%s] \
     body=%s credentials={%s} datetime=%s"
    (Rrlog.esc meth) (Rrlog.esc service) (Rrlog.esc url)
    (Rrlog.pairs_s headers) (Rrlog.esc body)
    (show_credentials credentials) (Rrlog.esc datetime);
  headers
  @ [
      ("authorization", "sigv4:" ^ service ^ ":" ^ datetime);
      ("x-amz-date", datetime);
    ]

type assistant = {
  text : string;
  reasoning : string option;
  signature : string option;
  redacted : string option;
  tool_calls : Provider_openai.tool_call list;
}

type message =
  | System of string
  | User of string
  | User_content of Ai_core.Content_part.t list
  | Assistant of assistant
  | Tool_result of {
      id : string;
      content : string;
      json : Message.json option;
      is_error : bool;
    }
  | Tool_result_content of {
      id : string;
      content : Ai_core.Content_part.t list;
      is_error : bool;
    }

let show_message = function
  | System text -> "system:" ^ Rrlog.esc text
  | User text -> "user:" ^ Rrlog.esc text
  | User_content parts ->
      "user_content:[" ^ Ai_core.Content_part.list_s parts ^ "]"
  | Assistant a ->
      "assistant:" ^ Rrlog.esc a.text ^ ":" ^ Rrlog.opt_s a.reasoning ^ ":"
      ^ Rrlog.opt_s a.signature ^ ":" ^ Rrlog.opt_s a.redacted ^ ":["
      ^ String.concat ","
          (List.map Provider_openai.show_tool_call a.tool_calls)
      ^ "]"
  | Tool_result { id; content; json; is_error } ->
      "tool_result:" ^ Rrlog.esc id ^ ":" ^ Rrlog.esc content ^ ":"
      ^ Rrlog.json_opt_s json ^ ":" ^ Rrlog.bool_s is_error
  | Tool_result_content { id; content; is_error } ->
      "tool_result_content:" ^ Rrlog.esc id ^ ":["
      ^ Ai_core.Content_part.list_s content ^ "]:"
      ^ Rrlog.bool_s is_error

let messages_s messages =
  String.concat "," (List.map show_message messages)

type thinking = Thinking_enabled of int

type options = {
  thinking : thinking option;
  block_binding_capability : bool option;
  body_thinking_type : string option;
  effort : string option;
  service_tier : string option;
}

let default_options =
  {
    thinking = None;
    block_binding_capability = None;
    body_thinking_type = None;
    effort = None;
    service_tier = None;
  }

type request = {
  model : string;
  system : string list;
  messages : message list;
  tools : Provider_openai.tool list;
  max_tokens : int option;
  temperature : float option;
  top_p : float option;
  top_k : int option;
  stop_sequences : string list option;
  options : options;
  cache : Ai_core.Cache_policy.t option;
  cache_explicit : Ai_core.Cache_policy.t option;
}

let default_request ~model messages =
  {
    model;
    system = [];
    messages;
    tools = [];
    max_tokens = None;
    temperature = None;
    top_p = None;
    top_k = None;
    stop_sequences = None;
    options = default_options;
    cache = None;
    cache_explicit = None;
  }

let show_request r =
  "model=" ^ Rrlog.esc r.model ^ " system=[" ^ Rrlog.list_s r.system
  ^ "] messages=[" ^ messages_s r.messages ^ "] tools=["
  ^ Provider_openai.tools_s r.tools ^ "] max_tokens="
  ^ Rrlog.int_opt_s r.max_tokens ^ " temperature="
  ^ Rrlog.float_opt_s r.temperature ^ " top_p=" ^ Rrlog.float_opt_s r.top_p
  ^ " top_k=" ^ Rrlog.int_opt_s r.top_k ^ " stop_sequences="
  ^ (match r.stop_sequences with None -> "-" | Some s -> Rrlog.list_s s)
  ^ " options={thinking="
  ^ (match r.options.thinking with
     | None -> "-"
     | Some (Thinking_enabled budget) -> string_of_int budget)
  ^ " block_binding_capability="
  ^ Rrlog.bool_opt_s r.options.block_binding_capability
  ^ " body_thinking_type=" ^ Rrlog.opt_s r.options.body_thinking_type
  ^ " effort=" ^ Rrlog.opt_s r.options.effort ^ " service_tier="
  ^ Rrlog.opt_s r.options.service_tier ^ "} cache="
  ^ Ai_core.Cache_policy.opt_s r.cache ^ " cache_explicit="
  ^ Ai_core.Cache_policy.opt_s r.cache_explicit

let body request =
  Rrlog.logf "call.body.bedrock %s" (show_request request);
  Rrlog.scripted_body "body.bedrock"
    (Rrlog.default_body "bedrock" request.model)

type parser = { include_raw : bool; mutable finished : bool }

let create_parser ?(include_raw = false) () =
  Rrlog.logf "call.parser.bedrock.create include_raw=%s"
    (Rrlog.bool_s include_raw);
  { include_raw; finished = false }

let step parser json =
  Rrlog.logf "call.parser.bedrock.step json=%s" (Rrlog.json_s json);
  let events, error, fin =
    Turn.scripted_step "step.bedrock"
      [ Turn.Named ("chunk:" ^ Rrlog.json_s json) ]
  in
  if fin then parser.finished <- true;
  match error with
  | Some (problem, message, status) ->
      Error (Provider_openai.make_error ~message ~problem ?status ())
  | None -> Ok events

let finish_events parser =
  Rrlog.logf "call.parser.bedrock.finish finished=%s"
    (Rrlog.bool_s parser.finished);
  let events, _error, fin = Turn.scripted_step "finish.bedrock" [] in
  if fin then parser.finished <- true;
  events

(* Frame decoder scripted: feed_frames queue "frames" items
   "ok:<frame1>;<frame2>" (frames are JSON texts) or
   "err:<problem>|<message>|<status>"; default: the chunk
   itself is one frame. frame_to_json parses the frame;
   queue "frame_json" item "err:..." / "none" overrides.
   finish_frames queue "finish_frames" similar. *)
type frame_decoder = { mutable chunks : string list }

let create_frame_decoder () =
  Rrlog.logf "call.bedrock.create_frame_decoder";
  { chunks = [] }

let feed_frames decoder chunk =
  Rrlog.logf "call.bedrock.feed_frames chunk=%s" (Rrlog.esc chunk);
  decoder.chunks <- decoder.chunks @ [ chunk ];
  match Rrlog.pop "frames" with
  | None -> Ok [ chunk ]
  | Some item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0)
           ?status:(int_of_string_opt (Rrlog.field rest 2))
           ())
  | Some item when Rrlog.starts_with "ok:" item ->
      let rest = Rrlog.drop_prefix "ok:" item in
      Ok (if rest = "" then [] else String.split_on_char ';' rest)
  | Some _ -> Ok [ chunk ]

let frame_to_json frame =
  Rrlog.logf "call.bedrock.frame_to_json frame=%s" (Rrlog.esc frame);
  match Rrlog.pop "frame_json" with
  | Some "none" -> Ok None
  | Some item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0)
           ?status:(int_of_string_opt (Rrlog.field rest 2))
           ())
  | _ -> Ok (Rrlog.parse_message_json frame)

let finish_frames decoder =
  Rrlog.logf "call.bedrock.finish_frames chunks=%d"
    (List.length decoder.chunks);
  match Rrlog.pop "finish_frames" with
  | Some item when Rrlog.starts_with "err:" item ->
      let rest = Rrlog.drop_prefix "err:" item in
      Error
        (Provider_openai.make_error ~message:(Rrlog.field rest 1)
           ~problem:(Rrlog.field rest 0)
           ?status:(int_of_string_opt (Rrlog.field rest 2))
           ())
  | _ -> Ok ()

module Vertex = struct
  let provider_id = "google-vertex"
  let metadata_key = "vertex"
  let express_base_url = "https://aiplatform.googleapis.com/v1/publishers/google"
  let anthropic_version = "vertex-2023-10-16"

  let host location =
    if location = "global" then "aiplatform.googleapis.com"
    else if location = "eu" || location = "us" then
      Printf.sprintf "aiplatform.%s.rep.googleapis.com" location
    else Printf.sprintf "%s-aiplatform.googleapis.com" location

  let resolve_location ?location ~env () =
    Rrlog.logf "call.vertex.resolve_location location=%s env=[%s]"
      (Rrlog.opt_s location) (Rrlog.pairs_s env);
    match location with
    | Some l -> l
    | None ->
        [ "GOOGLE_VERTEX_LOCATION"; "GOOGLE_CLOUD_LOCATION"; "VERTEX_LOCATION" ]
        |> List.find_map (fun name -> List.assoc_opt name env)
        |> Option.value ~default:"global"

  let resolve_project ?project ~env () =
    Rrlog.logf "call.vertex.resolve_project project=%s env=[%s]"
      (Rrlog.opt_s project) (Rrlog.pairs_s env);
    match project with
    | Some _ as p -> p
    | None ->
        [
          "GOOGLE_VERTEX_PROJECT"; "GOOGLE_CLOUD_PROJECT"; "GCP_PROJECT";
          "GCLOUD_PROJECT";
        ]
        |> List.find_map (fun name -> List.assoc_opt name env)

  let tuned model_id =
    String.length model_id >= 10
    && String.sub model_id 0 10 = "endpoints/"

  let publisher_base_url ?base_url ?api_key ~project ~location ~model_id () =
    Rrlog.logf
      "call.vertex.publisher_base_url base_url=%s api_key=%s project=%s \
       location=%s model_id=%s"
      (Rrlog.opt_s base_url) (Rrlog.opt_s api_key) (Rrlog.opt_s project)
      (Rrlog.esc location) (Rrlog.esc model_id);
    if Option.is_some api_key && tuned model_id then
      Error
        (Provider_openai.classify
           ~message:
             "Google Vertex tuned models do not support Express Mode API keys"
           ())
    else
      match base_url with
      | Some url -> Ok url
      | None -> (
          match api_key with
          | Some key when key <> "" -> Ok express_base_url
          | _ -> (
              match project with
              | None ->
                  Error
                    (Provider_openai.classify
                       ~message:
                         "Google Vertex requires a project when baseURL is \
                          not configured"
                       ())
              | Some project ->
                  Ok
                    (Printf.sprintf
                       "https://%s/v1beta1/projects/%s/locations/%s%s"
                       (host location) project location
                       (if tuned model_id then "" else "/publishers/google"))))

  let gemini_path model_id =
    Printf.sprintf "/%s:streamGenerateContent?alt=sse"
      (if tuned model_id then model_id else "models/" ^ model_id)

  let messages_base_url ?base_url ~project ~location () =
    Rrlog.logf "call.vertex.messages_base_url base_url=%s project=%s \
               location=%s"
      (Rrlog.opt_s base_url) (Rrlog.opt_s project) (Rrlog.esc location);
    match base_url with
    | Some url -> Ok url
    | None -> (
        match project with
        | None ->
            Error
              (Provider_openai.classify
                 ~message:
                   "Google Vertex requires a project when baseURL is not \
                    configured"
                 ())
        | Some project ->
            Ok
              (Printf.sprintf
                 "https://%s/v1/projects/%s/locations/%s/publishers/anthropic/models"
                 (host location) project location))

  let messages_path model_id =
    Printf.sprintf "/%s:streamRawPredict" model_id

  let mistral_base_url ?base_url ~project ~location () =
    Rrlog.logf "call.vertex.mistral_base_url base_url=%s project=%s \
               location=%s"
      (Rrlog.opt_s base_url) (Rrlog.opt_s project) (Rrlog.esc location);
    match base_url with
    | Some url -> Ok url
    | None -> (
        match project with
        | None ->
            Error
              (Provider_openai.classify
                 ~message:
                   "Google Vertex requires a project when baseURL is not \
                    configured"
                 ())
        | Some project ->
            Ok
              (Printf.sprintf
                 "https://%s/v1/projects/%s/locations/%s/publishers/mistralai/models"
                 (host location) project location))

  let mistral_path model_id =
    Printf.sprintf "/%s:streamRawPredict" model_id

  let mistral_body (request : Provider_mistral.request) =
    Rrlog.logf "call.vertex.mistral_body %s"
      (Provider_mistral.show_request request);
    match Rrlog.pop "body.vertex_mistral" with
    | Some item when Rrlog.starts_with "error:" item ->
        let rest = Rrlog.drop_prefix "error:" item in
        Error
          (Provider_openai.make_error ~message:(Rrlog.field rest 1)
             ~problem:(Rrlog.field rest 0) ())
    | Some item -> (
        match Rrlog.parse_message_json item with
        | Some body -> Ok body
        | None -> Ok (Rrlog.default_body "vertex_mistral" request.model))
    | None -> Ok (Rrlog.default_body "vertex_mistral" request.model)

  let openapi_base_url ~project ~location =
    Printf.sprintf
      "https://aiplatform.googleapis.com/v1/projects/%s/locations/%s/endpoints/openapi"
      project location

  let interactions_base_url ?base_url ?api_key ~project ~location () =
    Rrlog.logf
      "call.vertex.interactions_base_url base_url=%s api_key=%s \
       project=%s location=%s"
      (Rrlog.opt_s base_url) (Rrlog.opt_s api_key) (Rrlog.opt_s project)
      (Rrlog.esc location);
    match base_url with
    | Some url -> Ok url
    | None -> (
        match api_key with
        | Some _ ->
            Ok
              (Printf.sprintf "https://%s/v1beta1/locations/%s" (host location)
                 location)
        | None -> (
            match project with
            | None ->
                Error
                  (Provider_openai.classify
                     ~message:
                       "Google Vertex requires a project when baseURL is \
                        not configured"
                     ())
            | Some project ->
                Ok
                  (Printf.sprintf
                     "https://%s/v1beta1/projects/%s/locations/%s"
                     (host location) project location)))

  let messages_body (request : Provider_anthropic.request) =
    Rrlog.logf "call.vertex.messages_body %s"
      (Provider_anthropic.show_request request);
    Rrlog.scripted_body "body.vertex_messages"
      (Rrlog.default_body "vertex_messages" request.model)

  type auth_plan =
    | Express_api_key of string
    | OAuth_bearer of string
    | Application_default_credentials
    | No_auth

  let show_auth_plan = function
    | Express_api_key key -> "express:" ^ Rrlog.esc key
    | OAuth_bearer token -> "oauth:" ^ Rrlog.esc token
    | Application_default_credentials -> "adc"
    | No_auth -> "no_auth"

  let resolve_auth ?access_token ?api_key ?project ?location ~env () =
    Rrlog.logf
      "call.vertex.resolve_auth access_token=%s api_key=%s project=%s \
       location=%s env=[%s]"
      (Rrlog.opt_s access_token) (Rrlog.opt_s api_key)
      (Rrlog.opt_s project) (Rrlog.opt_s location) (Rrlog.pairs_s env);
    match (api_key, access_token) with
    | Some _, Some _ ->
        Error
          (Provider_openai.classify
             ~message:
               "Google Vertex apiKey cannot be combined with accessToken or \
                auth"
             ())
    | _ -> (
        match access_token with
        | Some token -> Ok (OAuth_bearer token)
        | None -> (
            match api_key with
            | Some key -> Ok (Express_api_key key)
            | None ->
                if project <> None || location <> None then
                  Ok Application_default_credentials
                else
                  match List.assoc_opt "GOOGLE_VERTEX_API_KEY" env with
                  | Some key -> Ok (Express_api_key key)
                  | None -> Ok Application_default_credentials))

  let auth_headers = function
    | Express_api_key key -> [ ("x-goog-api-key", key) ]
    | OAuth_bearer token -> [ ("authorization", "Bearer " ^ token) ]
    | Application_default_credentials -> []
    | No_auth -> []

  let oauth_only_error label =
    Provider_openai.classify
      ~message:(Printf.sprintf "Google Vertex %s does not support API keys" label)
      ()
end
