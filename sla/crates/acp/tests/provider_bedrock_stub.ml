let adapter = "amazon-bedrock"
let path model = "/model/" ^ model ^ "/converse-stream"
let mantle_metadata_key = "bedrock-mantle"
type credentials = { region : string; access_key_id : string; secret_access_key : string; session_token : string option }
type auth_mode = Bearer | Sigv4
type auth_plan = Bearer_auth of string | Sigv4_auth of credentials | Default_chain of { region : string; profile : string option }
let resolve_region ?region ?credentials:_ ~env () =
  match region with Some r when r<>"" -> r | _ -> (match List.assoc_opt "AWS_REGION" env with Some r when r<>"" -> r | _ -> (match List.assoc_opt "AWS_DEFAULT_REGION" env with Some r when r<>"" -> r | _ -> "us-east-1"))
let base_url region = "https://bedrock-runtime." ^ region ^ ".amazonaws.com"
let mantle_base_url region path = "https://bedrock-mantle." ^ region ^ ".api.aws" ^ path
let err message : Provider_openai.error = { message; problem="auth"; status=None; code=None; retry_after_ms=None; body=None; http=None; cause=None }
let resolve_auth ?(name="Amazon Bedrock") ?api_key ?credentials ?profile ?region ?mode ~env () =
  match (mode, api_key) with
  | Some Sigv4, Some _ -> Error (err (name ^ " SigV4 auth does not accept apiKey"))
  | _ ->
      let bearer = match api_key with Some k when k<>"" -> Some k | _ -> List.assoc_opt "AWS_BEARER_TOKEN_BEDROCK" env in
      (match bearer with
       | Some token when mode <> Some Sigv4 -> Ok (Bearer_auth token)
       | _ -> if mode = Some Bearer then Error (err (name ^ " bearer auth requires apiKey"))
              else let resolved = resolve_region ?region ?credentials ~env () in
                   (match credentials with Some c -> Ok (Sigv4_auth { c with region = resolved }) | None -> Ok (Default_chain { region = resolved; profile })))
let sign_request ~service:_ ~url:_ ~headers ~body:_ ~credentials:_ ~datetime:_ () = headers @ [ ("authorization", "AWS4-HMAC-SHA256 modeled") ]
type message = System of string | User of string | User_content of Ai_core.Content_part.t list | Assistant of { text : string; reasoning : string option; signature : string option; redacted : string option; tool_calls : Provider_openai.tool_call list } | Tool_result of { id : string; content : string; json : Message.json option; is_error : bool } | Tool_result_content of { id : string; content : Ai_core.Content_part.t list; is_error : bool }
type thinking = Thinking_enabled of int | Thinking_disabled
type options = { thinking : thinking option; block_binding_capability : bool option; body_thinking_type : string option; effort : string option; service_tier : string option }
let default_options = { thinking=None; block_binding_capability=None; body_thinking_type=None; effort=None; service_tier=None }
type request = { model : string; system : string list; messages : message list; cache : Ai_core.Cache_policy.policy option; cache_explicit : Ai_core.Cache_policy.explicit option; tools : Provider_openai.tool list; max_tokens : int option; temperature : float option; top_p : float option; top_k : int option; stop_sequences : string list option; options : options }
let default_request ~model messages = { model; system=[]; messages; cache=None; cache_explicit=None; tools=[]; max_tokens=None; temperature=None; top_p=None; top_k=None; stop_sequences=None; options=default_options }
let msg_kind = function System _->"system"|User _->"user"|User_content _->"user_content"|Assistant _->"assistant"|Tool_result _->"tool_result"|Tool_result_content _->"tool_result_content"
let body (r:request) = Message.Object ([("route",Message.String "bedrock");("model",Message.String r.model);("system",Message.Array (List.map (fun s->Message.String s) r.system));("messages",Message.Array (List.map (fun m->Message.String (msg_kind m)) r.messages));("tools",Message.Array (List.map (fun (t:Provider_openai.tool)->Message.String t.name) r.tools))] @ Provider_openai.opt_int "max_tokens" r.max_tokens)
type parser = { include_raw : bool; mutable finished : bool }
let create_parser ?(include_raw=false) () = { include_raw; finished=false }
let step _p json = Ok [ Turn.Text ("bedrock:" ^ Provider_openai.json_to_string json) ]
let finish_events _p = [ Turn.Text "bedrock:finish" ]
type frame_decoder = { mutable buffer : string }
let create_frame_decoder () = { buffer="" }
let feed_frames d chunk : (string list, Provider_openai.error) result = d.buffer <- d.buffer ^ chunk; Ok []
let finish_frames _d : (string list, Provider_openai.error) result = Ok []
let frame_to_json _frame : (Message.json option, Provider_openai.error) result = Ok (Some (Message.Object []))
module Vertex = struct
  let metadata_key = "google-vertex"
  let anthropic_version = "vertex-2023-10-16"
  type auth_plan = No_auth | Express_api_key of string | OAuth_bearer of string | Application_default_credentials
  let resolve_project ?project ~env () =
    match project with Some p when p<>"" -> Some p | _ ->
      (match List.find_map (fun n -> List.assoc_opt n env) ["GOOGLE_VERTEX_PROJECT";"GOOGLE_CLOUD_PROJECT";"GCP_PROJECT";"GCLOUD_PROJECT"] with Some p when p<>"" -> Some p | _ -> None)
  let resolve_location ?location ~env () =
    match location with Some l when l<>"" -> l | _ ->
      (match List.find_map (fun n -> List.assoc_opt n env) ["GOOGLE_VERTEX_LOCATION";"GOOGLE_CLOUD_LOCATION";"VERTEX_LOCATION"] with Some l when l<>"" -> l | _ -> "us-central1")
  let resolve_auth ?access_token ?api_key ?project:_ ?location:_ ~env () =
    match (api_key, access_token) with
    | Some _, Some _ -> Error (err "Google Vertex apiKey cannot be combined with accessToken or auth")
    | _ -> (match access_token with Some t when t<>"" -> Ok (OAuth_bearer t) | _ ->
            (match api_key with Some k when k<>"" -> Ok (Express_api_key k) | _ ->
             (match List.assoc_opt "GOOGLE_VERTEX_API_KEY" env with Some k when k<>"" -> Ok (Express_api_key k) | _ -> Ok Application_default_credentials)))
  let oauth_only_error label = err (label ^ " requires OAuth")
  let auth_headers = function Express_api_key k -> [ ("x-goog-api-key", k) ] | OAuth_bearer t -> [ ("authorization", "Bearer " ^ t) ] | _ -> []
  let publisher_base_url ?base_url ?api_key:_ ~project ~location ~model_id:_ () =
    match base_url with Some b -> Ok b | None -> (match project with Some project -> Ok ("https://" ^ location ^ "-aiplatform.googleapis.com/v1/projects/" ^ project ^ "/locations/" ^ location ^ "/publishers/google") | None -> Error (err "Google Vertex requires a project when baseURL is not configured"))
  let gemini_path model = "/models/" ^ model ^ ":streamGenerateContent?alt=sse"
  let messages_base_url ?base_url ~project ~location () =
    match base_url with Some b -> Ok b | None -> (match project with Some project -> Ok ("https://" ^ location ^ "-aiplatform.googleapis.com/v1/projects/" ^ project ^ "/locations/" ^ location ^ "/publishers/anthropic") | None -> Error (err "Google Vertex requires a project when baseURL is not configured"))
  let messages_path model = "/models/" ^ model ^ ":streamRawPredict"
  let mistral_base_url ?base_url ~project ~location () =
    match base_url with Some b -> Ok b | None -> (match project with Some project -> Ok ("https://" ^ location ^ "-aiplatform.googleapis.com/v1/projects/" ^ project ^ "/locations/" ^ location ^ "/publishers/mistralai") | None -> Error (err "Google Vertex requires a project when baseURL is not configured"))
  let mistral_path model = "/models/" ^ model ^ ":streamRawPredict"
  let openapi_base_url ~project ~location = "https://" ^ location ^ "-aiplatform.googleapis.com/v1/projects/" ^ project ^ "/locations/" ^ location ^ "/endpoints/openapi"
  let interactions_base_url ?base_url ?api_key:_ ~project ~location () =
    match base_url with Some b -> Ok b | None -> (match project with Some project -> Ok ("https://" ^ location ^ "-aiplatform.googleapis.com/v1beta1/projects/" ^ project ^ "/locations/" ^ location) | None -> Error (err "Google Vertex requires a project when baseURL is not configured"))
  let messages_body (r:Provider_anthropic.request) = Provider_anthropic.body r
  let mistral_body (r:Provider_mistral.request) : (Message.json, Provider_openai.error) result = Provider_mistral.body r
end
let sha256_hex _s = "00"
