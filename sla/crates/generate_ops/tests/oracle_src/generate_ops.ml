(* Real generate / voice ops: 1:1 semantic replica of opencode
   packages/core/src/{generate,voice}.ts over
   packages/ai/src/experimental/realtime.ts and the media protocols
   (lib/provider_media.ml shapes), fed by cli with the runner /
   catalog / credentials. Server_media owns handler validation and
   envelopes; this module is the Generate.Service / Voice.Service
   layer: model resolution by type, credential resolution, provider
   request execution, error mapping (resolutionError / providerError),
   voice offered() and Realtime.connect negotiation.

   Transport is injectable so tests run against a mock and never
   touch the network; the default is Provider_transport.send_collect
   (curl, secret in config pipe, never argv). *)

module SM = Server_media
module MC = Models_catalog
module PM = Provider_media

type http =
  Provider_transport.request ->
  (Provider_transport.response_info * string, Provider_transport.error) result

type env = {
  catalog : MC.catalog;
  credentials : Credential.store;
  getenv : string -> string option;
  connected_ids : string list;
  http : http;
  (* Generate.text: cli feeds Runner_routing with a fresh session id
     for gateway attribution; no Session is stored. *)
  text_generate :
    prompt:string ->
    model:SM.model_ref option ->
    (string, SM.gen_error) result;
  user_agent : string;
  now_ms : unit -> int;
  video_jobs : (string, SM.model_ref * string) Hashtbl.t;
  (* VideoGeneration service wiring: kv + blob store when a
     database is attached; None keeps the in-memory job table
     (tests / unwired contexts). *)
  db : Sqlite_store.t option;
  blob_dir : string option;
  directory : string;
  video_retry_delay_s : float;
  mutable video_service : Video_generation.service option;
}

let make_env ~catalog ~credentials ?(getenv = Sys.getenv_opt)
    ?(connected_ids = []) ?(http = Provider_transport.send_collect)
    ~text_generate ?(user_agent = "opencode/latest/2.5.1/cli")
    ?(now_ms = fun () -> int_of_float (Unix.gettimeofday () *. 1000.))
    ?db ?blob_dir ?(directory = "") ?(video_retry_delay_s = 1.0) () =
  {
    catalog;
    credentials;
    getenv;
    connected_ids;
    http;
    text_generate;
    user_agent;
    now_ms;
    video_jobs = Hashtbl.create 16;
    db;
    blob_dir;
    directory;
    video_retry_delay_s;
    video_service = None;
  }

(* ---------- helpers ---------- *)

let string_field payload name =
  match Json.find name payload with
  | Some (Json.String value) -> Some value
  | _ -> None

let int_field payload name =
  match Json.find name payload with
  | Some value -> Option.map int_of_float (Json.as_float value)
  | None -> None

let float_field payload name =
  match Json.find name payload with
  | Some value -> Json.as_float value
  | None -> None

let trim_slashes url =
  let rec go s =
    if s <> "" && s.[String.length s - 1] = '/' then
      go (String.sub s 0 (String.length s - 1))
    else s
  in
  go url

let join_url base path =
  if path = "" then trim_slashes base
  else if path.[0] = '/' then trim_slashes base ^ path
  else trim_slashes base ^ "/" ^ path

let url_encode value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
          Buffer.add_char buf c
      | c -> Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    value;
  Buffer.contents buf

let base64_encode data =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create (((String.length data + 2) / 3) * 4) in
  let n = String.length data in
  let rec go i =
    if i < n then begin
      let a = Char.code data.[i] in
      let b = if i + 1 < n then Char.code data.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code data.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf (if i + 2 < n then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

(* ---------- credential resolution ---------- *)

type connection = {
  method_name : string; (* key | oauth | external | env *)
  value : Credential.value option;
  env_name : string option;
}

let setting_string settings name =
  match settings with
  | Some json -> string_field json name
  | None -> None

let snapshot_of env provider =
  List.find_opt
    (fun (snapshot : MC.snapshot) -> snapshot.provider.id = provider)
    env.catalog

let env_names env provider =
  match snapshot_of env provider with
  | Some snapshot ->
      Provider_env.credential_env_names provider snapshot.environment
  | None -> (
      match provider with
      | "openai" -> [ "OPENAI_API_KEY" ]
      | "xai" -> [ "XAI_API_KEY" ]
      | "google" ->
          [ "GEMINI_API_KEY"; "GOOGLE_GENERATIVE_AI_API_KEY"; "GOOGLE_API_KEY" ]
      | "opencode" -> [ "OPENCODE_API_KEY" ]
      | _ -> [])

(* Integration connections order: active credential first, then newer
   stored credentials, then non-empty env vars (voice.ts). *)
let connections env provider =
  let stored =
    Credential.list env.credentials provider
    |> List.map (fun (entry : Credential.entry) ->
           {
             method_name = Credential.method_name entry.value;
             value = Some entry.value;
             env_name = None;
           })
  in
  let envs =
    List.filter_map
      (fun name ->
        match env.getenv name with
        | Some value when value <> "" ->
            Some { method_name = "env"; value = None; env_name = Some name }
        | _ -> None)
      (env_names env provider)
  in
  stored @ envs

let find_connection env provider ?(methods = [ "key" ]) () =
  List.find_opt
    (fun connection ->
      connection.method_name = "env"
      || List.mem connection.method_name methods)
    (connections env provider)

let connection_secret env connection =
  match connection.value with
  | Some (Credential.Key { key; _ }) when key <> "" -> Some key
  | Some (Credential.OAuth { access; _ }) when access <> "" -> Some access
  | Some _ -> None
  | None -> (
      match connection.env_name with
      | Some name -> (
          match env.getenv name with
          | Some value when value <> "" -> Some value
          | _ -> None)
      | None -> None)

let connection_org_id connection =
  match connection.value with
  | Some (Credential.Key { metadata = Some metadata; _ })
  | Some (Credential.OAuth { metadata = Some metadata; _ }) -> (
      match List.assoc_opt "orgID" metadata with
      | Some (Json.String org) -> Some org
      | _ -> None)
  | _ -> None

(* ---------- model resolution (ModelResolver + missing()) ---------- *)

type resolved = {
  snapshot : MC.snapshot;
  model : MC.model_info;
  secret : string option;
  connection : connection option;
  (* settings.apiKey: false (keyless-auth.test.ts): send no auth
     header of our own; caller headers stay. *)
  keyless : bool;
}

let missing env (ref : SM.model_ref) type_ =
  let other =
    List.find_map
      (fun (snapshot : MC.snapshot) ->
        if snapshot.provider.id <> ref.provider then None
        else
          List.find_opt
            (fun (model : MC.model_info) ->
              model.id = ref.id
              && List.mem model.type_
                   [ "chat"; "image"; "video"; "decision"; "transcription"; "speech" ])
            snapshot.models)
      env.catalog
  in
  match other with
  | Some model ->
      SM.Unsupported_model
        {
          provider = ref.provider;
          model = ref.id;
          capability = type_;
          message =
            Printf.sprintf "%s/%s is a %s model, not a %s model" ref.provider
              ref.id
              (if model.type_ = "" then "chat" else model.type_)
              type_;
        }
  | None ->
      SM.Model_not_found
        {
          provider = ref.provider;
          model = ref.id;
          message = Printf.sprintf "Model not found: %s/%s" ref.provider ref.id;
        }

let first_some_string values =
  List.find_map
    (function Some value when value <> "" -> Some value | _ -> None)
    values

let resolve env (ref : SM.model_ref) type_ =
  match snapshot_of env ref.provider with
  | None -> Error (missing env ref type_)
  | Some snapshot -> (
      match
        List.find_opt
          (fun (model : MC.model_info) -> model.id = ref.id)
          snapshot.models
      with
      | None -> Error (missing env ref type_)
      | Some model ->
          if model.type_ <> type_ then Error (missing env ref type_)
          else if
            ref.variant <> None
            && not
                 (List.exists
                    (fun (variant : MC.variant) ->
                      Some variant.id = ref.variant)
                    model.variants)
          then
            Error
              (SM.Invalid_request
                 {
                   message =
                     Printf.sprintf "Variant not found: %s"
                       (Option.value ref.variant ~default:"");
                   field = Some "model.variant";
                 })
          else
            let connection = find_connection env ref.provider () in
            let keyless =
              (match model.settings with
               | Some settings ->
                   Json.find "apiKey" settings = Some (Json.Bool false)
               | None -> false)
              || match snapshot.provider.settings with
                 | Some settings ->
                     Json.find "apiKey" settings = Some (Json.Bool false)
                 | None -> false
            in
            let secret =
              if keyless then None
              else
                match
                  first_some_string
                    [
                      setting_string model.settings "apiKey";
                      setting_string model.settings "accessToken";
                      setting_string model.settings "authToken";
                      setting_string snapshot.provider.settings "apiKey";
                      setting_string snapshot.provider.settings "accessToken";
                    ]
                with
                | Some key -> Some key
                | None -> Option.bind connection (connection_secret env)
            in
            Ok { snapshot; model; secret; connection; keyless })

let require_secret resolved =
  match resolved.secret with
  | Some secret -> Ok secret
  | None when resolved.keyless -> Ok ""
  | None ->
      (* Integration.AuthorizationError -> UnavailableError *)
      Error
        (SM.Unavailable
           {
             message = "Generation credentials are unavailable";
             service = None;
           })

(* ---------- provider request execution ---------- *)

let auth_for provider secret =
  match provider with
  | "google" -> Provider_transport.api_key ~header:"x-goog-api-key" secret
  | "azure" -> Provider_transport.api_key ~header:"api-key" secret
  | "elevenlabs" -> Provider_transport.api_key ~header:"xi-api-key" secret
  | "deepgram" ->
      Provider_transport.Api_key
        { header = "authorization"; prefix = "Token "; key = secret }
  | "assemblyai" ->
      Provider_transport.Api_key
        { header = "authorization"; prefix = ""; key = secret }
  | _ -> Provider_transport.api_key secret

(* Resolved auth: apiKey:false sends nothing (caller authorization
   headers survive, keyless-auth.test.ts); Vertex accessToken is a
   Bearer, its Express apiKey is x-goog-api-key. *)
let auth_of resolved secret =
  if resolved.keyless || secret = "" then Provider_transport.No_auth
  else if resolved.model.provider_id = "google-vertex" then
    if
      setting_string resolved.model.settings "accessToken" = Some secret
      || setting_string resolved.snapshot.provider.settings "accessToken"
         = Some secret
    then Provider_transport.Bearer secret
    else Provider_transport.api_key ~header:"x-goog-api-key" secret
  else auth_for resolved.model.provider_id secret

let headers_of_json = function
  | Some (Json.Object fields) ->
      List.filter_map
        (fun (name, value) ->
          match value with
          | Json.String value -> Some (name, value)
          | _ -> None)
        fields
  | _ -> []

(* Settings feeding (media-entrypoints shared headers/body):
   provider then model headers, settings.headers, organization /
   project / gateway identity headers. Later wins by name at the
   transport. *)
let setting_headers resolved =
  let settings name =
    headers_of_json
      (match resolved.model.settings with
       | Some settings -> Json.find name settings
       | None -> None)
    @ headers_of_json
        (match resolved.snapshot.provider.settings with
         | Some settings -> Json.find name settings
         | None -> None)
  in
  let identity =
    List.filter_map
      (fun (setting, header) ->
        Option.map
          (fun value -> (header, value))
          (first_some_string
             [
               setting_string resolved.model.settings setting;
               setting_string resolved.snapshot.provider.settings setting;
             ]))
      [
        ("organization", "OpenAI-Organization");
        ("project", "OpenAI-Project");
        ("gatewayId", "cf-aig-gateway-id");
      ]
  in
  Option.value resolved.snapshot.provider.headers ~default:[]
  @ Option.value resolved.model.headers ~default:[]
  @ settings "headers" @ identity

(* Azure api-key auth replaces a caller authorization header
   (keyless-auth.test.ts); apiKey:false sends no auth and the caller
   authorization survives. *)
let headers_for resolved secret =
  let headers = setting_headers resolved in
  if
    resolved.model.provider_id = "azure" && (not resolved.keyless)
    && secret <> ""
  then
    List.filter
      (fun (name, _) -> String.lowercase_ascii name <> "authorization")
      headers
  else headers

(* settings.body / model.body / provider.body overlay merged into
   JSON request bodies; Cloudflare Run nests it under input. *)
let body_overlay resolved =
  let pick = function Some (Json.Object _ as body) -> Some body | _ -> None in
  match pick resolved.model.body with
  | Some _ as body -> body
  | None -> (
      match pick resolved.snapshot.provider.body with
      | Some _ as body -> body
      | None -> (
          match resolved.model.settings with
          | Some settings -> pick (Json.find "body" settings)
          | None -> (
              match resolved.snapshot.provider.settings with
              | Some settings -> pick (Json.find "body" settings)
              | None -> None)))

(* Model options from settings (models.dev/config) become native
   defaults on every request; connection/auth/routing keys are
   consumed here and never reach native. *)
let settings_native resolved =
  let known =
    [
      "apiKey"; "accessToken"; "authToken"; "gatewayApiKey"; "baseURL";
      "headers"; "body"; "organization"; "project"; "location";
      "accountId"; "gatewayId"; "resourceName"; "region"; "model";
      "prompt"; "queryParams"; "apiVersion"; "useDeploymentBasedUrls";
      "workspaceID";
    ]
  in
  let fields = function
    | Some (Json.Object fields) ->
        List.filter (fun (key, _) -> not (List.mem key known)) fields
    | _ -> []
  in
  match
    fields resolved.snapshot.provider.settings
    @ fields resolved.model.settings
  with
  | [] -> None
  | fields -> Some (Json.Object fields)

let merge_body_overlay resolved route body =
  let overlay =
    match (settings_native resolved, body_overlay resolved) with
    | Some native, Some overlay -> Some (PM.merge native overlay)
    | Some _ as native, None -> native
    | None, overlay -> overlay
  in
  match overlay with
  | None -> body
  | Some overlay -> (
      match Json.parse body with
      | Ok (Json.Object _ as json) ->
          let merged =
            if route.PM.id = "cloudflare-run-decisions" then
              match Json.find "input" json with
              | Some (Json.Object _ as input) ->
                  PM.merge json
                    (Json.Object [ ("input", PM.merge overlay input) ])
              | _ -> PM.merge json overlay
            else PM.merge overlay json
          in
          Json.to_string merged
      | _ -> body)

let setting_of resolved name =
  first_some_string
    [
      setting_string resolved.model.settings name;
      setting_string resolved.snapshot.provider.settings name;
    ]

(* generate.ts providerError: reason from the AIError tag,
   overloaded only for a Provider failure on 503/529, status from
   reason.http, retryAfterMs only on QuotaExceeded / RateLimit /
   Provider-internal. Unsupported / ProviderConfiguration and a
   pre-send InvalidRequest are the caller's mistake. *)
let provider_error provider (error : Provider_transport.error) =
  let reason =
    match error.problem with
    | "invalid-request" | "context-overflow" | "payload-too-large"
    | "media-limit" | "invalid-reasoning" ->
        Some "invalid_request"
    | "auth" | "authentication" -> Some "authentication"
    | "rate-limit" | "quota" -> Some "rate_limit"
    | "content-policy" | "content-filter" -> Some "content_filter"
    | "internal" | "unknown" ->
        Some
          (match error.status with
           | Some (503 | 529) -> "overloaded"
           | _ -> "provider")
    | "unsupported" | "configuration" -> None
    | _ -> Some "provider"
  in
  match reason with
  | None -> SM.Invalid_request { message = error.message; field = None }
  | Some "invalid_request" when error.status = None ->
      SM.Invalid_request { message = error.message; field = None }
  | Some reason ->
      SM.Provider_request
        {
          provider;
          reason;
          message = error.message;
          status = error.status;
          retry_after_ms =
            (match error.problem with
             | "quota" | "rate-limit" | "internal" -> error.retry_after_ms
             | _ -> None);
        }

(* ---------- one-shot retry + media read retry ---------- *)

(* One attempt of a one-shot generation (generate.ts
   retryOneShot / retryBeforeSecondRequest): how many HTTP
   requests it issued, and the transport failure it ended on.
   post/get flatten failures to gen_error for the wire, which
   drops the status/code/headers/body Session_runner.not_run
   judges by, so the attempt keeps the transport error beside
   the gen_error until the retry decision is made. A success
   clears it: a later decode failure is then judged from the
   gen_error alone, not from an earlier read that recovered. *)
type attempt_state = {
  mutable requests : int;
  mutable transport_error : Provider_transport.error option;
}

let fresh_attempt () = { requests = 0; transport_error = None }

let note_request = function
  | Some attempt -> attempt.requests <- attempt.requests + 1
  | None -> ()

let note_transport_error attempt error =
  match attempt with
  | Some attempt -> attempt.transport_error <- Some error
  | None -> ()

let note_transport_ok = function
  | Some attempt -> attempt.transport_error <- None
  | None -> ()

(* Issue one HTTP request inside an attempt: count it before it
   is sent (the original middleware counts at send start, so a
   second request that fails still trips the guard). *)
let http_call env ?attempt request =
  note_request attempt;
  match env.http request with
  | Ok _ as ok ->
      note_transport_ok attempt;
      ok
  | Error error ->
      note_transport_error attempt error;
      Error error

let normalize_headers headers =
  List.map
    (fun (name, value) -> (String.lowercase_ascii name, String.trim value))
    headers

(* Transport failure in Session_runner.provider_error shape for
   not_run / the retry schedule: problem becomes the reason tag
   (Provider's unknown/incomplete-stream read as internal, the
   only Provider spelling not_run accepts), http carries the
   status and x-should-retry hint (synthesized from the flat
   status/headers when no http context was retained), and
   code/body/delivery ride along. retryAfterMs survives only
   on QuotaExceeded / RateLimit / Provider reasons. *)
let provider_error_of_transport (error : Provider_transport.error) =
  let type_ =
    match error.problem with
    | "unknown" | "incomplete-stream" -> "internal"
    | problem -> problem
  in
  let http =
    match (error.http, error.status) with
    | Some http, _ ->
        Some
          {
            http with
            Provider_error.headers =
              normalize_headers http.Provider_error.headers
              @ normalize_headers error.headers;
          }
    | None, Some status ->
        Some
          {
            Provider_error.url = "";
            status;
            headers = normalize_headers error.headers;
          }
    | None, None -> None
  in
  Session_runner.provider_error ?code:error.code
    ~raw_message:error.message ~retryable:error.retryable ?body:error.body
    ?http ?delivery:error.delivery
    {
      Message.type_;
      message = error.message;
      status = error.status;
      retryAfterMs =
        (match error.problem with
         | "quota" | "rate-limit" | "internal" | "unknown"
         | "incomplete-stream" ->
             error.retry_after_ms
         | _ -> None);
    }

(* A failure with no transport error behind it (resolution, body
   build, decode of a settled job): judge it from the gen_error
   reason the same way providerError derived it. *)
let provider_error_of_gen (gen : SM.gen_error) =
  let make type_ message status retry_after_ms =
    Session_runner.provider_error
      {
        Message.type_;
        message;
        status;
        retryAfterMs = retry_after_ms;
      }
  in
  match gen with
  | SM.Provider_request { reason; message; status; retry_after_ms; _ } ->
      let type_ =
        match reason with
        | "rate_limit" -> "rate-limit"
        | "overloaded" | "provider" -> "internal"
        | "authentication" -> "auth"
        | "content_filter" -> "content-policy"
        | "invalid_request" -> "invalid-request"
        | other -> other
      in
      make type_ message status retry_after_ms
  | SM.Invalid_request { message; _ } ->
      make "invalid-request" message None None
  | SM.Unavailable { message; _ } -> make "unavailable" message None None
  | SM.Model_not_found { message; _ } ->
      make "unsupported" message None None
  | SM.Unsupported_model { message; _ } ->
      make "unsupported" message None None
  | SM.Video_not_found { message; _ } ->
      make "unsupported" message None None

(* generate.ts retryOneShot, with retryBeforeSecondRequest when
   [guarded]: once a second HTTP request has started inside an
   attempt, its failure settles as-is and the initial request is
   never resubmitted (a queued job would be double-billed).
   Unguarded (decisions) retries on not_run alone. The final
   failure maps back to the attempt's gen_error unchanged. *)
let one_shot ~guarded run =
  let last_gen = ref None in
  let attempt_run () =
    let attempt = fresh_attempt () in
    match run attempt with
    | Ok _ as ok -> Ok ok
    | Error gen ->
        last_gen := Some gen;
        if guarded && attempt.requests > 1 then Ok (Error gen)
        else
          Error
            (match attempt.transport_error with
             | Some error -> provider_error_of_transport error
             | None -> provider_error_of_gen gen)
  in
  match Session_runner.retry_one_shot attempt_run with
  | Ok result -> result
  | Error _ -> Error (Option.get !last_gen)

(* route/media.ts READ_RETRY: status/result reads of a queued
   job retry transient failures -- exponential from 1s, jittered,
   capped at 30s a gap, at most 8 retries; a RateLimit/Provider
   retryAfterMs raises the gap, still capped at 30s. Only the
   GET exchange retries: decode and terminal-state judgement
   stay with the caller, outside this wrapper. *)
let read_retry_max = 8
let read_retry_max_delay_ms = 30_000

(* AIError.isRetryable (schema/errors.ts) from the retained
   transport fields: the x-should-retry hint on a failed
   response decides outright (except the Go-active quota
   refusal), RateLimit/Provider always retry, Timeout unless
   its scope is the poll deadline, Network unless delivery was
   rejected or accepted outside a read. *)
let read_retryable (error : Provider_transport.error) =
  let hint =
    match error.status with
    | Some status when status >= 400 ->
        let headers =
          (match error.http with
           | Some http -> http.Provider_error.headers
           | None -> [])
          @ error.headers
        in
        Provider_transport.header_value "x-should-retry" headers
    | _ -> None
  in
  if
    error.problem = "quota"
    && (match error.body with
        | Some body -> PM.contains_sub body "FreeLimitGoActiveError"
        | None -> false)
  then false
  else
    match hint with
    | Some "true" -> true
    | Some "false" -> false
    | _ -> (
        match error.problem with
        | "rate-limit" | "internal" | "unknown" | "incomplete-stream" ->
            true
        | "timeout" -> error.scope <> Some "poll"
        | "network" ->
            error.delivery <> Some "rejected"
            && (error.delivery <> Some "accepted"
               || error.operation = Some "read")
        | _ -> false)

let read_retry_delay_ms ~retry_index (error : Provider_transport.error) =
  let base = min read_retry_max_delay_ms (1000 lsl min 5 retry_index) in
  let jittered =
    int_of_float
      (Float.ceil (float_of_int base *. Session_runner.default_jitter ()))
  in
  let raised =
    match (error.problem, error.retry_after_ms) with
    | ( ("rate-limit" | "internal" | "unknown" | "incomplete-stream"),
        Some retry_after ) ->
        max jittered retry_after
    | _ -> jittered
  in
  min read_retry_max_delay_ms raised

let read_retry_http env ?attempt request =
  let rec go retries =
    match http_call env ?attempt request with
    | Ok _ as ok -> ok
    | Error error ->
        if retries < read_retry_max && read_retryable error then begin
          Unix.sleepf
            (float_of_int (read_retry_delay_ms ~retry_index:retries error)
            /. 1000.);
          go (retries + 1)
        end
        else Error error
  in
  go 0

(* A decode failure after the response arrived keeps its http
   status (media-protocol.ts text(): InvalidOutput / ContentFilter
   carry http); a body-build failure before sending has none and
   is the caller's invalid request. *)
let media_error ?status provider (error : PM.error) =
  let mapped_reason =
    match error.operation with
    | "media.quota" | "media.rate_limit" -> Some "rate_limit"
    | "media.authentication" -> Some "authentication"
    | "media.invalid_request" -> Some "invalid_request"
    | _ -> None
  in
  if mapped_reason <> None && status <> None then
    SM.Provider_request
      {
        provider;
        reason = Option.get mapped_reason;
        message = error.message;
        status;
        retry_after_ms = None;
      }
  else if error.operation = "media.content_policy" then
    SM.Provider_request
      {
        provider;
        reason = "content_filter";
        message = error.message;
        status;
        retry_after_ms = None;
      }
  else if status <> None then
    SM.Provider_request
      {
        provider;
        reason = "provider";
        message = error.message;
        status;
        retry_after_ms = None;
      }
  else SM.Invalid_request { message = error.message; field = None }

(* Google media finish outcome (media-outcomes): MAX_TOKENS is a
   typed Incomplete with partial text, SAFETY etc. ContentFilter,
   a missing finishReason a Provider failure -- never silent
   success with empty/partial media. The stream route attaches
   the response http context, so status rides along. *)
let google_outcome_error ?status provider modality json =
  match Ai_media_outcomes.google_media_outcome ~modality json with
  | Ok () -> None
  | Error outcome ->
      let reason =
        match outcome.Ai_media_outcomes.reason with
        | "ContentFilter" -> "content_filter"
        | _ -> "provider"
      in
      let message =
        match outcome.partial with
        | Some partial when partial <> "" ->
            Printf.sprintf "%s: %s" outcome.reason partial
        | _ -> outcome.reason
      in
      Some
        (SM.Provider_request
           {
             provider;
             reason;
             message;
             status;
             retry_after_ms = None;
           })

(* Azure (providers/azure.ts): resourceName builds
   https://<resource>.openai.azure.com/openai, a baseURL is the root
   as given; deployment URLs serve each model under
   /deployments/<model>, a proxy baseURL (non-Azure host) is used
   bare, otherwise /v1 is appended. Query is api-version (default
   v1) under queryParams, except a proxy takes queryParams alone. *)
let trim_trailing_slash url =
  let n = String.length url in
  if n > 1 && url.[n - 1] = '/' then String.sub url 0 (n - 1) else url

let azure_root resolved =
  match setting_of resolved "baseURL" with
  | Some url -> Some (trim_trailing_slash (String.trim url))
  | None ->
      Option.map
        (fun resource ->
          "https://" ^ String.trim resource ^ ".openai.azure.com/openai")
        (setting_of resolved "resourceName")

let azure_proxy resolved =
  match setting_of resolved "baseURL" with
  | None -> false
  | Some url ->
      let host =
        match String.index_opt url ':' with
        | Some colon ->
            let rest =
              String.sub url (colon + 1) (String.length url - colon - 1)
            in
            let rest =
              if String.length rest >= 2 && String.sub rest 0 2 = "//"
              then String.sub rest 2 (String.length rest - 2)
              else rest
            in
            (match String.index_opt rest '/' with
             | Some slash -> String.sub rest 0 slash
             | None -> rest)
        | None -> url
      in
      not (Filename.check_suffix host ".openai.azure.com")

let azure_deployment resolved =
  let flag settings =
    match settings with
    | Some settings ->
        Json.find "useDeploymentBasedUrls" settings = Some (Json.Bool true)
    | None -> false
  in
  flag resolved.model.settings || flag resolved.snapshot.provider.settings

let azure_query resolved =
  let params =
    let pick settings =
      match settings with
      | Some settings -> (
          match Json.find "queryParams" settings with
          | Some (Json.Object fields) ->
              List.filter_map
                (function
                  | name, Json.String value -> Some (name, value)
                  | _ -> None)
                fields
          | _ -> [])
      | None -> []
    in
    pick resolved.snapshot.provider.settings @ pick resolved.model.settings
  in
  let base =
    if azure_proxy resolved && not (azure_deployment resolved) then []
    else
      [
        ( "api-version",
          Option.value (setting_of resolved "apiVersion") ~default:"v1" );
      ]
  in
  List.filter (fun (name, _) -> not (List.mem_assoc name params)) base
  @ params

let base_url_of resolved route =
  if resolved.model.provider_id = "azure" then
    Option.map
      (fun root ->
        if azure_deployment resolved then
          root ^ "/deployments/" ^ resolved.model.model_id
        else if azure_proxy resolved then root
        else root ^ "/v1")
      (azure_root resolved)
  else if resolved.model.provider_id = "deepinfra" then
    (* DeepInfra serves the OpenAI API under /openai; a custom
       baseURL lacking it gets it appended (providers/deepinfra.ts). *)
    match setting_of resolved "baseURL" with
    | Some url ->
        let root = trim_trailing_slash url in
        Some
          (if Filename.check_suffix root "/openai" then root
           else root ^ "/openai")
    | None -> route.PM.base_url
  else
  match setting_of resolved "baseURL" with
  | Some url
    when route.PM.id = "cloudflare-workers-ai-images"
         && Filename.check_suffix url "/ai/v1" ->
      Some (String.sub url 0 (String.length url - 3) ^ "run")
  | Some url -> Some url
  | None -> (
      let provider = resolved.model.provider_id in
      match (provider, route.PM.id) with
      | ("cloudflare-workers-ai" | "cloudflare-ai-gateway"), _ ->
          Option.map
            (fun account ->
              "https://api.cloudflare.com/client/v4/accounts/" ^ account
              ^ "/ai/run")
            (setting_of resolved "accountId")
      | "google-vertex", "interactions-images" -> (
          (* Vertex Interactions: project/location host, Express Mode
             locations/global (google-interactions-images.test.ts). *)
          let location =
            Option.value (setting_of resolved "location") ~default:"global"
          in
          let host =
            if location = "global" then "aiplatform.googleapis.com"
            else "aiplatform." ^ location ^ ".rep.googleapis.com"
          in
          match setting_of resolved "project" with
          | Some project ->
              Some
                ("https://" ^ host ^ "/v1beta1/projects/" ^ project
               ^ "/locations/" ^ location)
          | None ->
              Some ("https://" ^ host ^ "/v1beta1/locations/" ^ location))
      | "alibaba", "alibaba-images" -> (
          match
            ( setting_of resolved "workspaceID",
              setting_of resolved "region" )
          with
          | Some workspace, Some region ->
              Some
                (Printf.sprintf "https://%s.%s.maas.aliyuncs.com/api/v1"
                   workspace region)
          | _, Some "ap-southeast-1" ->
              Some "https://dashscope-intl.aliyuncs.com/api/v1"
          | _, Some "us-east-1" ->
              Some "https://dashscope-us.aliyuncs.com/api/v1"
          | _ -> Some "https://dashscope.aliyuncs.com/api/v1")
      | "alibaba", "openai-embeddings" -> (
          match setting_of resolved "region" with
          | Some "ap-southeast-1" ->
              Some "https://dashscope-intl.aliyuncs.com/compatible-mode/v1"
          | Some "us-east-1" ->
              Some "https://dashscope-us.aliyuncs.com/compatible-mode/v1"
          | _ -> Some "https://dashscope.aliyuncs.com/compatible-mode/v1")
      | _ -> route.PM.base_url)

let is_openai_compatible resolved =
  resolved.model.provider_id = "openai-compatible"
  || match resolved.model.package with
     | Some package ->
         let needle = "openai-compatible" in
         let rec go i =
           i + String.length needle <= String.length package
           && (String.sub package i (String.length needle) = needle
              || go (i + 1))
         in
         go 0
     | None -> false

let post env resolved route ~path ~body ?(content_type = "application/json")
    ?(headers = []) ?(overlay = true) ?attempt secret =
  match base_url_of resolved route with
  | None when is_openai_compatible resolved ->
      (* Config settings may omit the required baseURL: fail before
         sending so the key never reaches a host it wasn't meant for. *)
      Error
        (SM.Invalid_request
           {
             message = "OpenAI-compatible providers require a baseURL";
             field = None;
           })
  | None ->
      Error
        (SM.Unsupported_model
           {
             provider = resolved.model.provider_id;
             model = resolved.model.id;
             capability = PM.kind_name route.PM.kind;
             message =
               Printf.sprintf
                 "%s/%s has no %s API opencode can call (package %s)"
                 resolved.model.provider_id resolved.model.id
                 (PM.kind_name route.PM.kind)
                 (Option.value resolved.model.package
                    ~default:resolved.snapshot.provider.package);
           })
  | Some base ->
      let path =
        if resolved.model.provider_id = "azure" then
          match azure_query resolved with
          | [] -> path
          | params ->
              path
              ^ (if String.contains path '?' then "&" else "?")
              ^ String.concat "&"
                  (List.map
                     (fun (name, value) ->
                       url_encode name ^ "=" ^ url_encode value)
                     params)
        else path
      in
      let body =
        if overlay && content_type = "application/json" then
          merge_body_overlay resolved route body
        else body
      in
      let request =
        Provider_transport.make_request ~url:(join_url base path) ~body
          ~headers:
            (("User-Agent", env.user_agent)
            :: headers_for resolved secret @ headers)
          ~auth:(auth_of resolved secret) ~content_type ()
      in
      (match http_call env ?attempt request with
       | Ok (info, body) -> Ok (info, body)
       | Error error -> Error (provider_error resolved.model.provider_id error))

(* Every get here is a queued job's status/result read
   (interactions polling, AssemblyAI polling, image/transcription
   job read), so the exchange carries READ_RETRY; callers decode
   and judge terminal states after it returns. *)
let get env resolved route ~path ?attempt secret =
  match base_url_of resolved route with
  | None ->
      Error
        (SM.Unavailable
           { message = "Generation credentials are unavailable"; service = None })
  | Some base ->
      let request =
        Provider_transport.make_request ~url:(join_url base path) ~body:""
          ~headers:
            (("User-Agent", env.user_agent) :: headers_for resolved secret)
          ~auth:(auth_of resolved secret) ~method_:"GET" ()
      in
      (match read_retry_http env ?attempt request with
       | Ok (info, body) -> Ok (info, body)
       | Error error -> Error (provider_error resolved.model.provider_id error))

(* Route selection: the model's package names the API
   (provider-packages table), so openrouter/images runs the
   openai-images protocol on OpenRouter's base and
   google/interactions-images the queued Interactions protocol;
   without a package the provider's own route of the kind wins. *)
let route_for resolved kind =
  let api =
    match resolved.model.package with
    | Some package -> (
        match Provider_packages.get package with
        | Some spec -> Some spec.api
        | None -> Some package)
    | None -> None
  in
  let by_api =
    Option.bind api (fun api ->
        match
          List.find_opt
            (fun (route : PM.route) ->
              route.kind = kind && route.id = api
              && route.provider = resolved.model.provider_id)
            PM.routes
        with
        | Some _ as route -> route
        | None ->
            List.find_opt
              (fun (route : PM.route) -> route.kind = kind && route.id = api)
              PM.routes)
  in
  match by_api with
  | Some _ as route -> route
  | None ->
      List.find_opt
        (fun (route : PM.route) ->
          route.kind = kind && route.provider = resolved.model.provider_id)
        PM.routes

let unsupported_route resolved kind =
  SM.Unsupported_model
    {
      provider = resolved.model.provider_id;
      model = resolved.model.id;
      capability = PM.kind_name kind;
      message =
        Printf.sprintf "%s/%s has no %s API opencode can call (package %s)"
          resolved.model.provider_id resolved.model.id (PM.kind_name kind)
          (Option.value resolved.model.package
             ~default:resolved.snapshot.provider.package);
    }

let parse_json_body ?status provider body =
  match Json.parse body with
  | Ok json -> Ok json
  | Error _ ->
      Error
        (SM.Provider_request
           {
             provider;
             reason = "provider";
             message = "Provider returned an invalid response";
             status;
             retry_after_ms = None;
           })

let usage_fields body =
  let usage = Json.find "usage" body in
  let tokens =
    match usage with
    | Some usage -> (
        let input =
          match Json.find "input_tokens" usage with
          | Some v -> Json.as_float v
          | None -> (
              match Json.find "prompt_tokens" usage with
              | Some v -> Json.as_float v
              | None -> None)
        in
        let output =
          match Json.find "output_tokens" usage with
          | Some v -> Json.as_float v
          | None -> (
              match Json.find "completion_tokens" usage with
              | Some v -> Json.as_float v
              | None -> None)
        in
        if input = None && output = None then []
        else
          [
            ( "tokens",
              Json.Object
                ((match input with
                  | Some n -> [ ("input", Json.Number (Printf.sprintf "%g" n)) ]
                  | None -> [])
                @
                match output with
                | Some n -> [ ("output", Json.Number (Printf.sprintf "%g" n)) ]
                | None -> []) );
          ])
    | None -> []
  in
  tokens

let ( let* ) = Result.bind

(* ---------- generate.image ---------- *)

let image_body ~provider ~base_url ~default_response_format route
    (request : PM.image_request) =
  match route.PM.id with
  | "openai-images" ->
      PM.openai_images_body ~provider ?base_url ?default_response_format
        request
  | "meta-images" -> PM.meta_images_body request
  | "xai-images" -> Ok (PM.xai_images_body request)
  | "zai-images" -> PM.zai_images_body request
  | "google-images" -> PM.google_images_body request
  | "minimax-images" -> PM.minimax_images_body request
  | "alibaba-images" -> PM.alibaba_images_body request
  | "cloudflare-workers-ai-images" -> PM.cloudflare_images_body request
  | "interactions-images" -> PM.interactions_images_body request
  | _ ->
      PM.openai_images_body ~provider ?base_url ?default_response_format
        request

(* wait/cancel coverage: image/video generation registers a
   session background job when the payload names a session. *)
let register_media_job payload kind id =
  match string_field payload "sessionID" with
  | Some session_id ->
      ignore
        (Background_jobs.register ~session_id ~kind ~id
           ?path:(string_field payload "path")
           ?model:(string_field payload "model") ())
  | None -> ()

let multipart_body fields file =
  let boundary = "----opencode" ^ string_of_int (Random.int 1_000_000_000) in
  let buf = Buffer.create 1024 in
  List.iter
    (fun (name, value) ->
      Buffer.add_string buf
        (Printf.sprintf
           "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n"
           boundary name value))
    fields;
  (match file with
   | Some (name, filename, mime, bytes) ->
       Buffer.add_string buf
         (Printf.sprintf
            "--%s\r\nContent-Disposition: form-data; name=\"%s\"; \
             filename=\"%s\"\r\nContent-Type: %s\r\n\r\n"
            boundary name filename mime);
       Buffer.add_string buf bytes;
       Buffer.add_string buf "\r\n"
   | None -> ());
  Buffer.add_string buf (Printf.sprintf "--%s--\r\n" boundary);
  (boundary, Buffer.contents buf)

let multipart_files fields files =
  let boundary = "----opencode" ^ string_of_int (Random.int 1_000_000_000) in
  let buf = Buffer.create 1024 in
  List.iter
    (fun (name, value) ->
      Buffer.add_string buf
        (Printf.sprintf
           "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n"
           boundary name value))
    fields;
  List.iter
    (fun (name, filename, mime, bytes) ->
      Buffer.add_string buf
        (Printf.sprintf
           "--%s\r\nContent-Disposition: form-data; name=\"%s\"; \
            filename=\"%s\"\r\nContent-Type: %s\r\n\r\n"
           boundary name filename mime);
      Buffer.add_string buf bytes;
      Buffer.add_string buf "\r\n")
    files;
  Buffer.add_string buf (Printf.sprintf "--%s--\r\n" boundary);
  (boundary, Buffer.contents buf)

let data_uri_parts image =
  if String.length image > 5 && String.sub image 0 5 = "data:" then
    match String.index_opt image ',' with
    | Some comma ->
        let header = String.sub image 5 (comma - 5) in
        let mime =
          match String.split_on_char ';' header with
          | mime :: _ when mime <> "" -> mime
          | _ -> "image/png"
        in
        ( mime,
          PM.base64_decode
            (String.sub image (comma + 1)
               (String.length image - comma - 1)) )
    | None -> ("image/png", image)
  else ("image/png", image)

let generate_image_inner env payload attempt =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "image" in
  let* secret = require_secret resolved in
  match route_for resolved PM.Image with
  | None -> Error (unsupported_route resolved PM.Image)
  | Some route ->
      let images =
        match Json.find "images" payload with
        | Some (Json.Array items) ->
            List.filter_map
              (fun item ->
                match
                  ( string_field item "data",
                    string_field item "mime",
                    string_field item "url" )
                with
                | Some data, Some mime, _ ->
                    Some (Printf.sprintf "data:%s;base64,%s" mime data)
                | _, _, Some url -> Some url
                | _ -> None)
              items
        | _ -> []
      in
      let mask =
        match Json.find "mask" payload with
        | Some (Json.String mask) -> Some mask
        | Some (Json.Object _ as asset) -> (
            match
              ( string_field asset "data",
                string_field asset "mime",
                string_field asset "url" )
            with
            | Some data, Some mime, _ ->
                Some (Printf.sprintf "data:%s;base64,%s" mime data)
            | _, _, Some url -> Some url
            | _ -> None)
        | _ -> None
      in
      let request =
        PM.image_request ~model:resolved.model.model_id
          ~prompt:(Option.value (string_field payload "prompt") ~default:"")
          ?n:(int_field payload "n") ?aspect:(string_field payload "aspect")
          ?resolution:(string_field payload "resolution") ~images ?mask
          ?native:(Json.find "native" payload) ()
      in
      (* The hosting provider picks the OpenAI Images variant
         (openrouter references, ChatGPT json-edits, deepinfra image
         field, vercel sizing); the package names it when the
         catalog provider id differs. *)
      let provider =
        let package = Option.value resolved.model.package ~default:"" in
        let contains needle = PM.contains_sub package needle in
        if contains "/openrouter/" then "openrouter"
        else if contains "/vercel-ai-gateway/" then "vercel-ai-gateway"
        else if contains "/deepinfra/" then "deepinfra"
        else if contains "/openai-compatible/" then "openai-compatible"
        else ref.provider
      in
      let base_url = base_url_of resolved route in
      (* openai-compatible/images entrypoint: compatible hosts
         default to hosted URLs, so response_format defaults to
         b64_json except on GPT Image models, which reject it;
         settings override, native response_format: null drops it. *)
      let default_response_format =
        if
          provider = "openai-compatible"
          && not
               (PM.contains_sub resolved.model.model_id "gpt-image"
               || PM.contains_sub resolved.model.model_id "chatgpt-image")
        then
          Some
            (match settings_native resolved with
             | Some native -> (
                 match Json.find "response_format" native with
                 | Some (Json.String format) -> format
                 | _ -> "b64_json")
             | None -> "b64_json")
        else None
      in
      (match
         image_body ~provider ~base_url ~default_response_format route request
       with
       | Error error -> Error (media_error ref.provider error)
       | Ok body ->
           (* http.headers/body/query overlay (xai-images.test.ts):
              request-level headers join, body fields win over
              native, query appends to the path. *)
           let http = Json.find "http" payload in
           let extra_headers =
             match Option.bind http (fun h -> Json.find "headers" h) with
             | Some (Json.Object fields) ->
                 List.filter_map
                   (function
                     | name, Json.String value -> Some (name, value)
                     | _ -> None)
                   fields
             | _ -> []
           in
           let body =
             match Option.bind http (fun h -> Json.find "body" h) with
             | Some overlay -> (
                 (* Alibaba http.body.parameters merges field by
                    field into the native parameters. *)
                 match
                   (Json.find "parameters" body, Json.find "parameters" overlay)
                 with
                 | Some (Json.Object _ as base), Some (Json.Object _ as over) ->
                     PM.merge (PM.merge body overlay)
                       (Json.Object [ ("parameters", PM.merge base over) ])
                 | _ -> PM.merge body overlay)
             | None -> body
           in
           let query =
             match Option.bind http (fun h -> Json.find "query" h) with
             | Some (Json.Object fields) ->
                 List.filter_map
                   (function
                     | name, Json.String value ->
                         Some (url_encode name ^ "=" ^ url_encode value)
                     | _ -> None)
                   fields
             | _ -> []
           in
           let input =
             PM.openai_image_input ~provider ~base_url
           in
           let path =
             PM.path_of route ~model:resolved.model.model_id ~voice:""
               ~edit:(images <> [] && input <> PM.References)
             ^ if query = [] then "" else "?" ^ String.concat "&" query
           in
           let is_inline image =
             String.length image > 5 && String.sub image 0 5 = "data:"
           in
           (* Multipart text fields (MediaInput.appendFields):
              strings as-is, every other value JSON-encoded;
              reserved route-owned fields cannot be overlaid. *)
           let form_fields reserved body =
             match body with
             | Json.Object fields ->
                 List.filter_map
                   (fun (k, v) ->
                     if List.mem k reserved then None
                     else
                       Some
                         ( k,
                           match v with
                           | Json.String value -> value
                           | other -> Json.to_string other ))
                   fields
             | _ -> []
           in
           let effective_mask = PM.image_mask request in
           let* info, text =
             if
               ref.provider = "cloudflare-workers-ai"
               && PM.cloudflare_flux2 resolved.model.model_id
             then
               (* FLUX.2 only accepts multipart, even prompt alone;
                  prompt is reserved, scalar fields ride along. *)
               let files =
                 List.mapi
                   (fun index image ->
                     let mime, bytes = data_uri_parts image in
                     ( Printf.sprintf "input_image_%d" index,
                       Printf.sprintf "image_%d" index,
                       mime,
                       bytes ))
                   images
               in
               let fields =
                 ("prompt", Option.value (string_field payload "prompt") ~default:"")
                 :: form_fields [ "prompt"; "image_b64" ] body
               in
               let boundary, multipart = multipart_files fields files in
               post env resolved route ~path ~body:multipart
                 ~headers:extra_headers
                 ~content_type:("multipart/form-data; boundary=" ^ boundary)
                 ~attempt secret
             else if
               route.PM.id = "openai-images" && input = PM.Edits
               && images <> [] && List.for_all is_inline images
               && (effective_mask = None
                  || Option.fold ~none:true ~some:is_inline effective_mask)
             then
               (* Owned bytes upload as multipart image[] parts
                  (deepinfra takes the single image field), the mask
                  as a mask part; remote references and the ChatGPT
                  json-edits variant stay on the JSON edits body. *)
               let files =
                 List.mapi
                   (fun index image ->
                     let mime, bytes = data_uri_parts image in
                     ( (if provider = "deepinfra" then "image" else "image[]"),
                       Printf.sprintf "image-%d" index,
                       mime,
                       bytes ))
                   images
                 @
                 match effective_mask with
                 | Some mask ->
                     let mime, bytes = data_uri_parts mask in
                     [ ("mask", "mask", mime, bytes) ]
                 | None -> []
               in
               let fields =
                 [
                   ("model", resolved.model.model_id);
                   ( "prompt",
                     Option.value (string_field payload "prompt") ~default:"" );
                 ]
                 @ form_fields
                     [ "model"; "prompt"; "image"; "image[]"; "images"; "mask" ]
                     body
               in
               let boundary, multipart = multipart_files fields files in
               post env resolved route ~path ~body:multipart
                 ~headers:extra_headers
                 ~content_type:("multipart/form-data; boundary=" ^ boundary)
                 ~attempt secret
             else
               post env resolved route ~path ~body:(Json.to_string body)
                 ~headers:extra_headers ~attempt secret
           in
           (* Streaming image route (native stream): fold the SSE
              events through collectImageResponse; a stream without
              a completed image is incomplete-stream, not empty. *)
           if Ai_media_outcomes.is_sse_body text then
             match
               Ai_media_outcomes.collect_image_events ~route_name:route.PM.name
                 (Ai_media_outcomes.sse_events text)
             with
             | Error error ->
                 Error
                   (SM.Provider_request
                      {
                        provider = ref.provider;
                        reason = "provider";
                        message = error.problem;
                        status = Some info.status;
                        retry_after_ms = None;
                      })
             | Ok collected ->
                 Ok
                   (Json.Object
                      ([
                         ( "images",
                           Json.Array
                             (List.map
                                (fun (b64, format) ->
                                  Json.Object
                                    [
                                      ("type", Json.String "image");
                                      ("data", Json.String b64);
                                      ( "mime",
                                        Json.String ("image/" ^ format) );
                                    ])
                                collected.images) );
                       ]
                      @ usage_fields
                          (Json.Object
                             (match collected.usage with
                              | Some usage -> [ ("usage", usage) ]
                              | None -> []))))
           else if route.PM.id = "interactions-images" then
             (* Queued Interactions job: start returns an id, poll
                GET /interactions/{id} until terminal, then decode
                model_output images (image-job/google-interactions). *)
             let* started =
               parse_json_body ~status:info.status ref.provider text
             in
             let job_id = string_field started "id" in
             let interval_ms =
               Option.value (int_field payload "pollIntervalMs") ~default:2000
             in
             let rec poll json attempts =
               match PM.interactions_status json with
               | "running" when attempts > 0 -> (
                   match job_id with
                   | None -> Ok json
                   | Some id ->
                       if interval_ms > 0 then
                         Unix.sleepf (float_of_int interval_ms /. 1000.);
                       let* info, text =
                         get env resolved route
                           ~path:("/interactions/" ^ url_encode id)
                           ~attempt secret
                       in
                       let* next =
                         parse_json_body ~status:info.status ref.provider
                           text
                       in
                       poll next (attempts - 1))
               | _ -> Ok json
             in
             let* json = poll started 120 in
             let status = PM.interactions_status json in
             let id_text = Option.value job_id ~default:"" in
             if status = "running" then
               Error
                 (SM.Provider_request
                    {
                      provider = ref.provider;
                      reason = "provider";
                      message =
                        Printf.sprintf
                          "%s generation %s has not finished; await it                            before reading the result"
                          route.PM.name id_text;
                      status = Some info.status;
                      retry_after_ms = None;
                    })
             else if status = "cancelled" then
               Error
                 (SM.Provider_request
                    {
                      provider = ref.provider;
                      reason = "provider";
                      message =
                        Printf.sprintf "%s generation %s was cancelled"
                          route.PM.name id_text;
                      status = Some info.status;
                      retry_after_ms = None;
                    })
             else if status = "failed" then
               let errors = PM.interactions_errors json in
               let codes = List.map fst errors in
               let messages =
                 List.filter_map
                   (fun (_, message) ->
                     if message = "" then None else Some message)
                   errors
               in
               let reason =
                 match codes with
                 | code :: _ -> (
                     match code with
                     | "INVALID_ARGUMENT" | "FAILED_PRECONDITION"
                     | "OUT_OF_RANGE" ->
                         "invalid_request"
                     | "PERMISSION_DENIED" | "UNAUTHENTICATED" ->
                         "authentication"
                     | "RESOURCE_EXHAUSTED" -> "rate_limit"
                     | "SAFETY" | "CONTENT_BLOCKED" | "PROHIBITED_CONTENT"
                     | "IMAGE_SAFETY" ->
                         "content_filter"
                     | _ -> "provider")
                 | [] -> "provider"
               in
               Error
                 (SM.Provider_request
                    {
                      provider = ref.provider;
                      reason;
                      message =
                        Printf.sprintf "%s generation failed%s%s"
                          route.PM.name
                          (if codes = [] then ""
                           else " (" ^ String.concat ", " codes ^ ")")
                          (if messages = [] then ""
                           else ": " ^ String.concat "\n" messages);
                      status = Some info.status;
                      retry_after_ms = None;
                    })
             else
               let metadata_key =
                 if ref.provider = "google-vertex" then "vertex"
                 else "google"
               in
               (match
                  PM.decode_interactions_images ~metadata_key route json
                with
                | Error error ->
                    Error (media_error ~status:info.status ref.provider error)
                | Ok result ->
                    let outputs =
                      List.map
                        (fun (kind, value, mime) ->
                          let mime =
                            Option.value mime ~default:"image/png"
                          in
                          if kind = "b64" then
                            Ok
                              (Json.Object
                                 [
                                   ("type", Json.String "image");
                                   ("data", Json.String value);
                                   ("mime", Json.String mime);
                                 ])
                          else if kind = "ref" then
                            Ok
                              (Json.Object
                                 [
                                   ("type", Json.String "image");
                                   ("url", Json.String value);
                                   ("mime", Json.String mime);
                                 ])
                          else
                            (* Files API download carries the provider
                               credential on its own origin. *)
                            let request =
                              Provider_transport.make_request ~url:value
                                ~body:"" ~method_:"GET"
                                ~headers:(headers_for resolved secret)
                                ~auth:(auth_of resolved secret) ()
                            in
                            (match http_call env ~attempt request with
                             | Ok (info, bytes) ->
                                 Ok
                                   (Json.Object
                                      [
                                        ("type", Json.String "image");
                                        ( "data",
                                          Json.String
                                            (base64_encode bytes) );
                                        ( "mime",
                                          Json.String
                                            (Option.value
                                               (Provider_transport.header_value
                                                  "content-type" info.headers)
                                               ~default:mime) );
                                      ])
                             | Error error ->
                                 Error (provider_error ref.provider error)))
                        result.images
                    in
                    (match
                       List.find_map
                         (function Error e -> Some e | Ok _ -> None)
                         outputs
                     with
                     | Some error -> Error error
                     | None ->
                         Ok
                           (Json.Object
                              ([
                                 ( "images",
                                   Json.Array
                                     (List.filter_map
                                        (function
                                          | Ok v -> Some v | Error _ -> None)
                                        outputs) );
                               ]
                              @ (match result.usage with
                                 | Some usage -> [ ("usage", usage) ]
                                 | None -> [])
                              @ [ ("native", result.native) ]))))
           else if
             route.PM.id = "cloudflare-workers-ai-images"
             && (match Json.parse text with Ok _ -> false | Error _ -> true)
           then
             (* Run API JSON models answer raw image bytes. *)
             Ok
               (Json.Object
                  [
                    ( "images",
                      Json.Array
                        [
                          Json.Object
                            [
                              ("type", Json.String "image");
                              ("data", Json.String (base64_encode text));
                              ( "mime",
                                Json.String
                                  (Option.value
                                     (PM.sniff_image_mime
                                        (base64_encode text))
                                     ~default:"image/png") );
                            ];
                        ] );
                  ])
           else
           let* json =
             parse_json_body ~status:info.status ref.provider text
           in
           (match
              PM.decode_images
                ?requested_format:
                  (match Json.find "output_format" body with
                   | Some (Json.String format) -> Some format
                   | _ -> None)
                route json
            with
            | Error error ->
                Error (media_error ~status:info.status ref.provider error)
            | Ok result ->
                (* URL results are downloaded so every image comes
                   back inline. *)
                let outputs =
                  List.map
                    (fun (kind, value, mime) ->
                      if kind = "b64" then
                        Ok
                          (Json.Object
                             [
                               ("type", Json.String "image");
                               ("data", Json.String value);
                               ( "mime",
                                 Json.String
                                   (Option.value mime ~default:"image/png") );
                             ])
                      else
                        let request =
                          Provider_transport.make_request ~url:value ~body:""
                            ~method_:"GET" ()
                        in
                        (match http_call env ~attempt request with
                         | Ok (info, bytes) ->
                             let mime =
                               Option.value
                                 (Provider_transport.header_value
                                    "content-type" info.headers)
                                 ~default:
                                   (Option.value mime ~default:"image/png")
                             in
                             Ok
                               (Json.Object
                                  [
                                    ("type", Json.String "image");
                                    ( "data",
                                      Json.String (base64_encode bytes) );
                                    ("mime", Json.String mime);
                                  ])
                         | Error error ->
                             Error (provider_error ref.provider error)))
                    result.images
                in
                (match
                   List.find_map
                     (function Error e -> Some e | Ok _ -> None)
                     outputs
                 with
                 | Some error -> Error error
                 | None ->
                     Ok
                       (Json.Object
                          ([ ( "images",
                               Json.Array
                                 (List.filter_map
                                    (function Ok v -> Some v | Error _ -> None)
                                    outputs) ) ]
                          @ usage_fields json
                          @ (match result.native with
                             | Some native -> [ ("native", native) ]
                             | None -> (
                                 match Json.find "native" json with
                                 | Some native -> [ ("native", native) ]
                                 | None -> []))
                          @
                          if result.warnings = [] then []
                          else
                            [
                              ( "warnings",
                                Json.Array
                                  (List.map
                                     (fun w -> Json.String w)
                                     result.warnings) );
                            ])))))

let generate_image env payload =
  let id = "img_" ^ Message.Identifier.ascending () in
  register_media_job payload Background_jobs.Image id;
  (* retryBeforeSecondRequest: a queued route's poll (or a result
     download) is the second request; past it, never resubmit. *)
  match one_shot ~guarded:true (generate_image_inner env payload) with
  | Ok _ as result ->
      Background_jobs.settle_by_id id Background_jobs.Completed
        (Option.value (string_field payload "path") ~default:"");
      result
  | Error _ as result ->
      Background_jobs.settle_by_id id Background_jobs.Error_status
        "Image generation failed";
      result

(* ---------- generate.decisions ---------- *)

let questions_of payload =
  match Json.find "questions" payload with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match
            ( string_field item "type",
              string_field item "name",
              string_field item "instructions" )
          with
          | Some "predicate", Some name, Some instructions ->
              let criteria = Json.find "criteria" item in
              Some
                (PM.Predicate
                   {
                     name;
                     instructions;
                     criteria_true =
                       Option.bind criteria (fun c -> string_field c "true");
                     criteria_false =
                       Option.bind criteria (fun c -> string_field c "false");
                   })
          | Some "choice", Some name, Some instructions ->
              let choices =
                match Json.find "choices" item with
                | Some (Json.Array choices) ->
                    List.filter_map
                      (fun choice ->
                        match choice with
                        | Json.String value -> Some (value, None)
                        | Json.Object _ ->
                            Option.map
                              (fun value ->
                                (value, string_field choice "description"))
                              (string_field choice "value")
                        | _ -> None)
                      choices
                | _ -> []
              in
              Some (PM.Choice { name; instructions; choices })
          | Some "score", Some name, Some instructions ->
              let labels =
                match Json.find "labels" item with
                | Some (Json.Array labels) ->
                    List.filter_map
                      (function Json.String s -> Some s | _ -> None)
                      labels
                | _ -> []
              in
              Some (PM.Score { name; instructions; labels })
          | _ -> None)
        items
  | _ -> []

let decision_parts payload =
  match Json.find "input" payload with
  | Some (Json.Array items) ->
      List.map
        (fun item ->
          match string_field item "type" with
          | Some "file" -> (
              match (string_field item "data", string_field item "mime") with
              | Some data, Some mime ->
                  PM.Image_part (Printf.sprintf "data:%s;base64,%s" mime data)
              | _ -> PM.Text_part "")
          | Some "text" ->
              PM.Text_part (Option.value (string_field item "text") ~default:"")
          | _ -> PM.Json_part item)
        items
  | _ -> []

let answer_json = function
  | PM.Predicate_answer { name; probability } ->
      Json.Object
        [
          ("type", Json.String "predicate");
          ("name", Json.String name);
          ("probability", Json.Number (Printf.sprintf "%g" probability));
        ]
  | PM.Choice_answer { name; choice; probabilities; confidence } ->
      Json.Object
        [
          ("type", Json.String "choice");
          ("name", Json.String name);
          ("choice", Json.String choice);
          ( "probabilities",
            Json.Object
              (List.map
                 (fun (k, v) -> (k, Json.Number (Printf.sprintf "%g" v)))
                 probabilities) );
          ("confidence", Json.Number (Printf.sprintf "%g" confidence));
        ]
  | PM.Score_answer { name; score; probabilities; confidence } ->
      Json.Object
        [
          ("type", Json.String "score");
          ("name", Json.String name);
          ("score", Json.Number (Printf.sprintf "%g" score));
          ( "probabilities",
            Json.Array
              (List.map
                 (fun (index, label, p) ->
                   Json.Object
                     [
                       ("index", Json.Number (string_of_int index));
                       ("label", Json.String label);
                       ("probability", Json.Number (Printf.sprintf "%g" p));
                     ])
                 probabilities) );
          ("confidence", Json.Number (Printf.sprintf "%g" confidence));
        ]
  | PM.Refusal_answer { name; message } ->
      Json.Object
        ([ ("type", Json.String "refusal"); ("name", Json.String name) ]
        @
        match message with
        | Some message -> [ ("message", Json.String message) ]
        | None -> [])

(* Decision routing (providers/{typesafe-ai,baseten,openrouter,
   vercel-ai-gateway,google,openai,cloudflare-workers-ai}.ts): the
   route picks the protocol; Decision.generate shapes the body and
   maps answers, transport goes through [post] for auth/baseURL. *)
let decision_api_of_route route =
  match route.PM.id with
  | "system-one" | "baseten-system-one" | "openrouter-system-one" ->
      Some "system-one"
  | "google-decisions" -> Some "google-decisions"
  | "openai-decisions" | "vercel-decisions" -> Some "openai-decisions"
  | "cloudflare-run-decisions" -> Some "cloudflare-run-decisions"
  | _ -> None

let decision_model_parts payload : Decision.part list =
  match Json.find "input" payload with
  | Some (Json.Array items) ->
      List.map
        (fun item ->
          match string_field item "type" with
          | Some "text" ->
              Decision.Text
                (Option.value (string_field item "text") ~default:"")
          | Some ("file" | "image" | "audio" | "video") as kind ->
              let mime =
                Option.value (string_field item "mime")
                  ~default:"application/octet-stream"
              in
              Decision.Media_part
                {
                  media =
                    {
                      Decision.kind =
                        (match kind with
                         | Some "file" -> "file"
                         | Some k -> k
                         | None -> "file");
                      media_type = mime;
                      base64 = string_field item "data";
                      url = string_field item "url";
                      ref_provider = None;
                      ref_id = None;
                    };
                  filename = string_field item "filename";
                }
          | _ -> Decision.Json_part item)
        items
  | _ -> []

let generate_decisions_attempt env payload attempt =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "decision" in
  let* secret = require_secret resolved in
  match route_for resolved PM.Decision with
  | None -> Error (unsupported_route resolved PM.Decision)
  | Some route -> (
      match decision_api_of_route route with
      | None -> Error (unsupported_route resolved PM.Decision)
      | Some api ->
          let base =
            Option.value (base_url_of resolved route) ~default:""
          in
          let model : Decision.model =
            {
              provider = resolved.model.provider_id;
              api;
              model_id = resolved.model.model_id;
              base_url = base;
              metadata_key =
                (if resolved.model.provider_id = "typesafe-ai" then "typesafe"
                 else resolved.model.provider_id);
              media_input = None;
            }
          in
          let headers =
            if
              List.mem resolved.model.provider_id
                [ "typesafe-ai"; "opencode"; "digitalocean" ]
            then [ ("TypeSafe-Danger-Zone-Images", "true") ]
            else []
          in
          (* Decision.error is a bare tag+message; keep the
             structured provider failure beside it so status /
             retryAfterMs survive to the wire (generate.ts
             providerError). *)
          let last_error : SM.gen_error option ref = { contents = None } in
          let send url body =
            (* Decision.generate already joined base+path; post by
               stripping the base back off. *)
            let path =
              let base = trim_slashes base in
              if
                String.length url >= String.length base
                && String.sub url 0 (String.length base) = base
              then
                String.sub url (String.length base)
                  (String.length url - String.length base)
              else url
            in
            (* Cloudflare Run posts to the account run URL itself;
               the model rides in the body. *)
            let path = path in
            match
              post env resolved route ~path ~headers
                ~body:(Json.to_string body) ~attempt secret
            with
            | Error e ->
                last_error := Some e;
                Error
                  {
                    Decision.tag = "Provider";
                    message =
                      (match e with
                       | SM.Provider_request r -> r.message
                       | SM.Invalid_request r -> r.message
                       | SM.Unavailable r -> r.message
                       | SM.Model_not_found r -> r.message
                       | SM.Unsupported_model r -> r.message
                       | SM.Video_not_found r -> r.message);
                  }
            | Ok (info, text) -> (
                match Json.parse text with
                | Ok json -> Ok json
                | Error _ ->
                    last_error :=
                      Some
                        (SM.Provider_request
                           {
                             provider = ref.provider;
                             reason = "provider";
                             message = "Provider returned an invalid response";
                             status = Some info.status;
                             retry_after_ms = None;
                           });
                    Error
                      (Decision.invalid_output
                         "Provider returned an invalid response"))
          in
          let questions =
            match Json.find "questions" payload with
            | Some (Json.Array items) -> items
            | _ -> []
          in
          match
            Decision.generate ~send model
              ~native:(Json.find "native" payload)
              ~http_body:(Json.find "httpBody" payload) ~query:[]
              (decision_model_parts payload) questions
          with
          | Error e -> (
              match !last_error with
              | Some error -> Error error
              | None ->
                  Error
                    (SM.Invalid_request
                       { message = e.message; field = None }))
          | Ok response ->
              Ok
                (Json.Object
                   ([ ("answers", Json.Array response.answers) ]
                   @ (match response.usage with
                      | Some usage -> [ ("usage", usage) ]
                      | None -> [])
                   @
                   match response.native with
                   | Some native -> [ ("native", native) ]
                   | None -> [])))

(* Decisions is a single post: plain retryOneShot, no
   second-request guard. *)
let generate_decisions env payload =
  one_shot ~guarded:false (generate_decisions_attempt env payload)

(* ---------- embedding routing ---------- *)

(* ai.embed route selection (providers/{openai,google,google-vertex,
   cohere,openrouter,vercel-ai-gateway}.ts): provider picks the
   protocol; Embedding.generate splits/joins per maxValues. No
   server endpoint exposes embedding in the original; this is the
   ai-layer entry the catalog model resolves through. *)
let embedding_model_of resolved secret =
  let provider = resolved.model.provider_id in
  let model_id = resolved.model.model_id in
  let base = setting_of resolved "baseURL" in
  let headers = headers_for resolved secret in
  let body_defaults = body_overlay resolved in
  let api_key = if secret = "" then None else Some secret in
  let openai_like default_base =
    Ok
      (Embedding.openai_model ~provider
         ~base_url:(Option.value base ~default:default_base)
         ?api_key ~headers ?body_defaults model_id)
  in
  match provider with
  | "google" ->
      let model =
        Embedding.google_model ?api_key ~headers ?body_defaults model_id
      in
      Ok
        (match base with
         | Some base -> { model with Embedding.base_url = base }
         | None -> model)
  | "google-vertex" ->
      let access_token = setting_of resolved "accessToken" in
      Embedding.vertex_model
        ?api_key:(if access_token = None then api_key else None)
        ?access_token ?base_url:base
        ?project:(setting_of resolved "project")
        ?location:(setting_of resolved "location")
        model_id
      |> Result.map (fun model ->
             { model with Embedding.headers; body_defaults })
      |> Result.map_error (fun (e : Embedding.error) ->
             SM.Invalid_request { message = e.message; field = None })
  | "cohere" -> openai_like "https://api.cohere.ai/compatibility/v1"
  | "openrouter" -> openai_like "https://openrouter.ai/api/v1"
  | "vercel-ai-gateway" -> openai_like "https://ai-gateway.vercel.sh/v1"
  | "digitalocean" -> openai_like "https://inference.do-ai.run/v1"
  | "deepinfra" -> openai_like "https://api.deepinfra.com/v1/openai"
  | "fireworks" -> openai_like "https://api.fireworks.ai/inference/v1"
  | "alibaba" ->
      let route =
        Option.get
          (List.find_opt
             (fun (route : PM.route) ->
               route.kind = PM.Embedding && route.provider = "alibaba")
             PM.routes)
      in
      openai_like
        (Option.value (base_url_of resolved route)
           ~default:"https://dashscope.aliyuncs.com/compatible-mode/v1")
  | "azure" -> (
      match
        match base with
        | Some _ as base -> base
        | None ->
            Option.map
              (fun resource ->
                "https://" ^ resource ^ ".openai.azure.com/openai/v1")
              (setting_of resolved "resourceName")
      with
      | None -> Error (unsupported_route resolved PM.Embedding)
      | Some base ->
          let model =
            Embedding.openai_model ~provider ~base_url:base ?api_key
              ~headers ?body_defaults model_id
          in
          Ok
            {
              model with
              Embedding.path = "/embeddings?api-version=v1";
              auth_header =
                Option.map (fun key -> ("api-key", key)) api_key;
            })
  | "openai" ->
      Ok
        (Embedding.openai_model ?base_url:base ?api_key ~headers
           ?body_defaults model_id)
  | _ when is_openai_compatible resolved -> (
      match base with
      | None ->
          Error
            (SM.Invalid_request
               {
                 message = "OpenAI-compatible providers require a baseURL";
                 field = None;
               })
      | Some base ->
          Ok
            (Embedding.openai_model ~provider ~base_url:base ?api_key
               ~headers ?body_defaults model_id))
  | _ -> Error (unsupported_route resolved PM.Embedding)

let generate_embedding env payload =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "embedding" in
  let* secret = require_secret resolved in
  let* model = embedding_model_of resolved secret in
  let values =
    match Json.find "values" payload with
    | Some (Json.Array items) ->
        List.filter_map
          (function Json.String text -> Some (Embedding.text text) | _ -> None)
          items
    | _ -> (
        match string_field payload "input" with
        | Some text -> [ Embedding.text text ]
        | None -> [])
  in
  let request =
    Embedding.request ~model ~values
      ?dimensions:(int_field payload "dimensions")
      ?input_type:(string_field payload "inputType")
      ?native:(Json.find "native" payload)
      ?http_body:(Json.find "httpBody" payload) ()
  in
  let send url headers body =
    let request =
      Provider_transport.make_request ~url
        ~body:(Json.to_string body)
        ~headers:(("User-Agent", env.user_agent) :: headers)
        ~auth:Provider_transport.No_auth ()
    in
    match env.http request with
    | Error error ->
        Error
          (Embedding.make_error ~tag:"Provider" error.message)
    | Ok (_info, text) -> (
        match Json.parse text with
        | Ok json -> Ok json
        | Error _ ->
            Error
              (Embedding.make_error ~tag:"InvalidOutput"
                 "Provider returned an invalid response"))
  in
  match Embedding.generate ~send request with
  | Error e -> Error (SM.Invalid_request { message = e.message; field = None })
  | Ok response ->
      Ok
        (Json.Object
           ([ ( "embeddings",
                Json.Array
                  (List.map
                     (fun vector ->
                       Json.Array
                         (List.map
                            (fun v ->
                              Json.Number (Printf.sprintf "%g" v))
                            vector))
                     response.embeddings) ) ]
           @ (match response.usage with
              | Some usage ->
                  [
                    ( "usage",
                      Json.Object
                        ((match usage.input_tokens with
                          | Some n ->
                              [ ("inputTokens", Json.Number (Printf.sprintf "%g" n)) ]
                          | None -> [])
                        @
                        match usage.total_tokens with
                        | Some n ->
                            [ ("totalTokens", Json.Number (Printf.sprintf "%g" n)) ]
                        | None -> []) );
                  ]
              | None -> [])
           @
           match response.native with
           | Some native -> [ ("native", native) ]
           | None -> []))

(* ---------- generate.transcription ---------- *)

let generate_transcription_attempt env payload attempt =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "transcription" in
  let* secret = require_secret resolved in
  match route_for resolved PM.Transcription with
  | None -> Error (unsupported_route resolved PM.Transcription)
  | Some route -> (
      match
        Ai_media_jobs.validate_transcription
          (Ai_media_jobs.transcription_options ~route:route.PM.id
             ~model:resolved.model.model_id
             ~diarize:
               (match Json.find "diarize" payload with
                | Some (Json.Bool b) -> b
                | _ -> false)
             ?timestamps:(string_field payload "timestamps")
             ?prompt:(string_field payload "prompt")
             ?speakers:
               (Option.bind (Json.find "speakers" payload) Json.as_int)
             ())
      with
      | Error e ->
          Error (SM.Invalid_request { message = e.message; field = None })
      | Ok () ->
      let audio = Json.find "audio" payload in
      let audio_data =
        Option.bind audio (fun a -> string_field a "data")
        |> Option.value ~default:""
      in
      let audio_mime =
        Option.bind audio (fun a -> string_field a "mime")
        |> Option.value ~default:"audio/mpeg"
      in
      let audio_bytes = PM.base64_decode audio_data in
      let request =
        PM.transcription_request ~model:resolved.model.model_id
          ?language:(string_field payload "language")
          ?prompt:(string_field payload "prompt")
          ?native:(Json.find "native" payload) ()
      in
      let path =
        PM.path_of route ~model:resolved.model.model_id ~voice:"" ~edit:false
      in
      let finish ~status text =
        (* Streaming transcription route: fold SSE through
           collectTranscriptionResponse; no done event is the
           incomplete-stream failure. *)
        if Ai_media_outcomes.is_sse_body text then
          match
            Ai_media_outcomes.collect_transcription_events
              ~route_name:route.PM.name (Ai_media_outcomes.sse_events text)
          with
          | Error error ->
              Error
                (SM.Provider_request
                   {
                     provider = ref.provider;
                     reason = "provider";
                     message = error.problem;
                     status = Some status;
                     retry_after_ms = None;
                   })
          | Ok collected ->
              Ok
                (Json.Object
                   ([ ("text", Json.String collected.text) ]
                   @ (match collected.language with
                      | Some language -> [ ("language", Json.String language) ]
                      | None -> [])
                   @ (match collected.duration with
                      | Some duration ->
                          [
                            ( "duration",
                              Json.Number (Printf.sprintf "%g" duration) );
                          ]
                      | None -> [])
                   @ usage_fields
                       (Json.Object
                          (match collected.usage with
                           | Some usage -> [ ("usage", usage) ]
                           | None -> []))))
        else
        let* json = parse_json_body ~status ref.provider text in
        match
          if route.PM.id = "google-transcription" then
            google_outcome_error ~status ref.provider "transcription" json
          else None
        with
        | Some error -> Error error
        | None -> (
            match PM.decode_transcription route json with
        | Error error -> Error (media_error ~status ref.provider error)
        | Ok result ->
            Ok
              (Json.Object
                 ([ ("text", Json.String result.text) ]
                 @ (match result.language with
                    | Some language -> [ ("language", Json.String language) ]
                    | None -> [])
                 @ (match result.duration with
                    | Some duration ->
                        [ ("duration", Json.Number (Printf.sprintf "%g" duration)) ]
                    | None -> [])
                 @ usage_fields json
                 @
                 match Json.find "native" json with
                 | Some native -> [ ("native", native) ]
                 | None -> [])))
      in
      (match route.PM.id with
       | "openai-transcription" | "elevenlabs-transcription" ->
           let fields =
             if route.PM.id = "openai-transcription" then
               PM.openai_transcription_fields request
             else PM.elevenlabs_transcription_fields request
           in
           let boundary, body =
             multipart_body fields
               (Some ("file", "audio", audio_mime, audio_bytes))
           in
           let* info, text =
             post env resolved route ~path ~body
               ~content_type:("multipart/form-data; boundary=" ^ boundary)
               ~attempt secret
           in
           finish ~status:info.status text
       | "google-transcription" ->
           let body =
             PM.google_transcription_body
               {
                 request with
                 audio_url =
                   Some
                     (Printf.sprintf "data:%s;base64,%s" audio_mime
                        audio_data);
               }
           in
           let* info, text =
             post env resolved route ~path ~body:(Json.to_string body)
               ~attempt secret
           in
           finish ~status:info.status text
       | "deepgram-transcription" ->
           let query = PM.deepgram_transcription_query request in
           let path = if query = "" then path else path ^ "?" ^ query in
           let* info, text =
             post env resolved route ~path ~body:audio_bytes
               ~content_type:audio_mime ~attempt secret
           in
           finish ~status:info.status text
       | "assemblyai-transcription" ->
           (* Queued: upload, submit, poll once per second until the
              job settles (retryBeforeSecondRequest: never resubmit). *)
           let* info, upload_text =
             post env resolved route ~path:"/v2/upload" ~body:audio_bytes
               ~content_type:"application/octet-stream" ~attempt secret
           in
           let* upload_json =
             parse_json_body ~status:info.status ref.provider upload_text
           in
           let audio_url =
             Option.value (string_field upload_json "upload_url") ~default:""
           in
           let body =
             PM.assemblyai_transcription_body
               { request with audio_url = Some audio_url }
           in
           let* info, submit_text =
             post env resolved route ~path ~body:(Json.to_string body)
               ~attempt secret
           in
           let* submit_json =
             parse_json_body ~status:info.status ref.provider submit_text
           in
           let id = Option.value (string_field submit_json "id") ~default:"" in
           let rec poll attempts =
             let* info, text =
               get env resolved route ~path:(path ^ "/" ^ url_encode id)
                 ~attempt secret
             in
             let* json =
               parse_json_body ~status:info.status ref.provider text
             in
             match PM.assemblyai_job_status json with
             | `Completed -> finish ~status:info.status text
             | `Failed | `Unknown ->
                 Error
                   (SM.Provider_request
                      {
                        provider = ref.provider;
                        reason = "provider";
                        message =
                          Option.value (string_field json "error")
                            ~default:"Transcription failed";
                        status = Some info.status;
                        retry_after_ms = None;
                      })
             | `Pending ->
                 if attempts <= 0 then
                   Error
                     (SM.Provider_request
                        {
                          provider = ref.provider;
                          reason = "provider";
                          message = "Transcription timed out";
                          status = None;
                          retry_after_ms = None;
                        })
                 else begin
                   Unix.sleepf 1.0;
                   poll (attempts - 1)
                 end
           in
           poll 600
       | _ ->
           Error (unsupported_route resolved PM.Transcription)))

(* retryBeforeSecondRequest: AssemblyAI's submit is the second
   request after the upload; past it, never resubmit. *)
let generate_transcription env payload =
  one_shot ~guarded:true (generate_transcription_attempt env payload)

(* ---------- generate.speech ---------- *)

(* http overlay (schema/options.ts mergeTransport): headers/query
   records, body deep-merged last by each protocol. *)
let http_headers_of payload =
  match Option.bind (Json.find "http" payload) (Json.find "headers") with
  | Some (Json.Object fields) ->
      List.filter_map
        (function name, Json.String value -> Some (name, value) | _ -> None)
        fields
  | _ -> []

let http_query_of payload =
  match Option.bind (Json.find "http" payload) (Json.find "query") with
  | Some (Json.Object fields) ->
      List.filter_map
        (function
          | name, Json.String value -> Some (name, [ value ])
          | name, Json.Array items ->
              let values =
                List.filter_map
                  (function Json.String value -> Some value | _ -> None)
                  items
              in
              if values = [] then None else Some (name, values)
          | _ -> None)
        fields
  | _ -> []

let http_body_of payload =
  Option.bind (Json.find "http" payload) (Json.find "body")

let query_string fields =
  String.concat "&"
    (List.concat_map
       (fun (name, values) ->
         List.map
           (fun value -> url_encode name ^ "=" ^ url_encode value)
           values)
       fields)

(* Endpoint.applyQuery: later query wins by name (searchParams.set),
   array values append. *)
let apply_query_fields base overlay =
  List.fold_left
    (fun acc (name, values) ->
      List.filter (fun (name', _) -> name' <> name) acc @ [ (name, values) ])
    base overlay

let append_query path fields =
  match fields with
  | [] -> path
  | fields ->
      path
      ^ (if String.contains path '?' then "&" else "?")
      ^ query_string fields

let merge_opt base overlay =
  match (base, overlay) with
  | Some base, Some overlay -> Some (PM.merge base overlay)
  | Some _ as base, None -> base
  | None, overlay -> overlay

let speech_body ?(provider = "") route (request : PM.speech_request) =
  match route.PM.id with
  | "openai-speech" ->
      PM.openai_speech_body ~language_allowed:(provider = "opencode") request
  | "cartesia-speech" -> PM.cartesia_speech_body request
  | "deepgram-speech" -> PM.deepgram_speech_body request
  | "elevenlabs-speech" -> PM.elevenlabs_speech_body request
  | "xai-speech" -> PM.xai_speech_body request
  | "google-speech" -> PM.google_speech_body request
  | _ -> PM.openai_speech_body request

let speech_provider_error provider status message =
  SM.Provider_request
    {
      provider;
      reason = "provider";
      message;
      status = Some status;
      retry_after_ms = None;
    }

(* Core Generate.speech streams (core/generate.ts): mode is stream on
   every route, mime comes from the requested format. *)
let generate_speech env payload =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "speech" in
  let* secret = require_secret resolved in
  match route_for resolved PM.Speech with
  | None -> Error (unsupported_route resolved PM.Speech)
  | Some route ->
      let format = string_field payload "format" in
      let timestamps =
        Json.find "timestamps" payload = Some (Json.Bool true)
      in
      let voice, voice_json =
        match Json.find "voice" payload with
        | Some (Json.String voice) -> (Some voice, None)
        | Some (Json.Object _ as voice) ->
            (string_field voice "id", Some voice)
        | _ -> (None, None)
      in
      let precheck =
        if not (Ai_speech.valid_speed (float_field payload "speed")) then
          Error
            (SM.Invalid_request
               { message = "speech speed must be positive"; field = None })
        else
          match
            Ai_speech.check_unsupported_full ~route:route.PM.id
              ~provider:ref.provider
              ~language_allowed:(ref.provider = "opencode")
              ~speed:(float_field payload "speed")
              ~language:(string_field payload "language")
              ~model:resolved.model.model_id ~format ~timestamps
              ~instructions:(string_field payload "instructions") ~voice
              ~stream:true ()
          with
          | Some u ->
              let field =
                let prefix = "media." in
                if
                  String.length u.operation > String.length prefix
                  && String.sub u.operation 0 (String.length prefix) = prefix
                then
                  String.sub u.operation (String.length prefix)
                    (String.length u.operation - String.length prefix)
                else u.operation
              in
              Error
                (SM.Unsupported_model
                   {
                     provider = u.provider;
                     model = resolved.model.model_id;
                     capability = u.operation;
                     message =
                       Printf.sprintf "%s/%s does not support %s" u.provider
                         u.route field;
                   })
          | None -> Ok ()
      in
      (match precheck with
       | Error error -> Error error
       | Ok () ->
           (* Model native defaults under request native; settings
              body under request http.body (mergeTransport). *)
           let native =
             merge_opt (settings_native resolved)
               (Json.find "native" payload)
           in
           let http_body =
             merge_opt (body_overlay resolved) (http_body_of payload)
           in
           let request =
             PM.speech_request ~model:resolved.model.model_id ~timestamps
               ~stream:true
               ~text:(Option.value (string_field payload "text") ~default:"")
               ?voice ?voice_json
               ?instructions:(string_field payload "instructions") ?format
               ?speed:(float_field payload "speed")
               ?language:(string_field payload "language") ?native ?http_body
               ()
           in
           (match speech_body ~provider:ref.provider route request with
            | Error error -> Error (media_error ref.provider error)
            | Ok body -> (
                let query_result =
                  match route.PM.id with
                  | "deepgram-speech" -> PM.deepgram_speech_query request
                  | "elevenlabs-speech" -> PM.elevenlabs_speech_query request
                  | _ -> Ok []
                in
                match query_result with
                | Error error -> Error (media_error ref.provider error)
                | Ok body_query ->
                    let path =
                      match route.PM.id with
                      | "cartesia-speech" -> PM.cartesia_speech_path request
                      | "elevenlabs-speech" ->
                          PM.elevenlabs_speech_path request
                      | "google-speech" ->
                          PM.google_speech_path
                            ~model:resolved.model.model_id ~stream:true
                      | _ ->
                          PM.path_of route ~model:resolved.model.model_id
                            ~voice:(Option.value request.voice ~default:"")
                            ~edit:false
                    in
                    let path =
                      append_query path
                        (apply_query_fields body_query
                           (http_query_of payload))
                    in
                    let headers =
                      (if route.PM.id = "cartesia-speech" then
                         [ ("Cartesia-Version", PM.cartesia_api_version) ]
                       else [])
                      @ http_headers_of payload
                    in
                    let* info, bytes =
                      post env resolved route ~path
                        ~body:(Json.to_string body) ~headers ~overlay:false
                        secret
                    in
                    let status = info.status in
                    let incomplete message =
                      Error (speech_provider_error ref.provider status message)
                    in
                    let* bytes =
                      try (
                      match route.PM.id with
                      | "openai-speech"
                        when PM.openai_speech_supports_sse
                               resolved.model.model_id
                             && not
                                  (match
                                     Option.bind http_body
                                       (Json.find "stream_format")
                                   with
                                   | Some (Json.String "audio") -> true
                                   | _ -> false) ->
                          (* SSE delta frames; speech.audio.done required. *)
                          let frames = Stream.parse_all bytes in
                          let rec go audio done_ = function
                            | [] ->
                                if done_ then Ok audio
                                else
                                  incomplete
                                    "The speech stream completed without a \
                                     finish event"
                            | frame :: rest -> (
                                match Ai_speech.classify_openai_frame frame with
                                | Some (Ai_speech.Invalid_output _) ->
                                    incomplete
                                      (Printf.sprintf
                                         "OpenAI Speech returned an invalid \
                                          stream frame: %s"
                                         frame)
                                | _ -> (
                                    match Json.parse frame with
                                    | Ok json -> (
                                        match string_field json "type" with
                                        | Some "speech.audio.delta" ->
                                            go
                                              (audio
                                              ^ PM.base64_decode
                                                  (Option.value
                                                     (string_field json
                                                        "audio")
                                                     ~default:""))
                                              done_ rest
                                        | Some "speech.audio.done" ->
                                            go audio true rest
                                        | _ -> go audio done_ rest)
                                    | Error _ -> go audio done_ rest))
                          in
                          go "" false frames
                      | "cartesia-speech" ->
                          let frames = Stream.parse_all bytes in
                          let rec go audio done_ = function
                            | [] ->
                                if done_ then Ok audio
                                else
                                  incomplete
                                    "The speech stream completed without a \
                                     finish event"
                            | frame :: rest -> (
                                match Ai_speech.classify_cartesia_frame frame with
                                | Some (Ai_speech.Invalid_request message) ->
                                    incomplete message
                                | _ -> (
                                    match Json.parse frame with
                                    | Ok json -> (
                                        match string_field json "type" with
                                        | Some "chunk" ->
                                            go
                                              (audio
                                              ^ PM.base64_decode
                                                  (Option.value
                                                     (string_field json "data")
                                                     ~default:""))
                                              done_ rest
                                        | Some "done" -> go audio true rest
                                        | _ -> go audio done_ rest)
                                    | Error _ -> go audio done_ rest))
                          in
                          go "" false frames
                      | "google-speech" ->
                          (* streamGenerateContent?alt=sse chunks; a
                             finishReason is required, blocked fails. *)
                          let frames = Stream.parse_all bytes in
                          let documents =
                            if frames = [] then [ bytes ] else frames
                          in
                          let rec go audio finished = function
                            | [] ->
                                if finished then Ok audio
                                else
                                  incomplete
                                    "The speech stream completed without a \
                                     finish event"
                            | frame :: rest -> (
                                match Json.parse frame with
                                | Error _ -> go audio finished rest
                                | Ok json -> (
                                    match
                                      google_outcome_error ~status
                                        ref.provider "speech" json
                                    with
                                    | Some error
                                      when Ai_speech.classify_google_body
                                             frame
                                           <> None
                                           || Option.bind
                                                (match
                                                   Json.find "candidates" json
                                                 with
                                                 | Some (Json.Array (c :: _)) ->
                                                     Some c
                                                 | _ -> None)
                                                (fun c ->
                                                  string_field c
                                                    "finishReason")
                                              <> None ->
                                        Error error
                                    | _ ->
                                        let parts =
                                          match Json.find "candidates" json with
                                          | Some (Json.Array (first :: _)) -> (
                                              match
                                                Option.bind
                                                  (Json.find "content" first)
                                                  (Json.find "parts")
                                              with
                                              | Some (Json.Array parts) -> parts
                                              | _ -> [])
                                          | _ -> []
                                        in
                                        let audio =
                                          List.fold_left
                                            (fun acc part ->
                                              match
                                                Json.find "inlineData" part
                                              with
                                              | Some inline ->
                                                  acc
                                                  ^ PM.base64_decode
                                                      (Option.value
                                                         (string_field inline
                                                            "data")
                                                         ~default:"")
                                              | None -> acc)
                                            audio parts
                                        in
                                        let finished =
                                          finished
                                          ||
                                          match Json.find "candidates" json with
                                          | Some (Json.Array (first :: _)) ->
                                              string_field first
                                                "finishReason"
                                              <> None
                                          | _ -> false
                                        in
                                        go audio finished rest))
                          in
                          go "" false documents
                      | "elevenlabs-speech" when timestamps ->
                          let records = Ai_speech.records_of_chunks [ bytes ] in
                          if records = [] then
                            incomplete
                              "The speech stream completed without a finish \
                               event"
                          else
                            Ok
                              (String.concat ""
                                 (List.map
                                    (fun (record : Ai_speech.record) ->
                                      PM.base64_decode record.audio_base64)
                                    records))
                      | "xai-speech" when timestamps -> (
                          match Json.parse bytes with
                          | Ok json -> (
                              match string_field json "audio" with
                              | Some audio -> Ok (PM.base64_decode audio)
                              | None ->
                                  incomplete
                                    "xAI Speech returned no audio")
                          | Error _ ->
                              incomplete "xAI Speech returned no audio")
                      | _ -> Ok bytes
                      ) with Stream.Framing_error message ->
                        incomplete message
                    in
                    if bytes = "" then
                      incomplete "The provider returned no audio"
                    else Ok (SM.speech_mime format, bytes))))

(* ---------- generate.video ---------- *)

(* Video protocols (xai/openrouter/minimax/seedance/google
   interactions): start submits a job, get polls it. The public job
   id is ours; the provider job id stays server-side. *)
let video_route provider =
  match provider with
  | "xai" -> Some ("https://api.x.ai/v1", "/videos/generations", "/videos")
  | "openrouter" -> Some ("https://openrouter.ai/api/v1", "/videos", "/videos")
  | "minimax" ->
      Some
        ( "https://api.minimax.io",
          "/v2/video_generation",
          "/v2/query/video_generation" )
  | "byteplus" ->
      Some
        ( "https://ark.ap-southeast.bytepluses.com/api/v3",
          "/contents/generations/tasks",
          "/contents/generations/tasks" )
  | "volcengine" ->
      Some
        ( "https://ark.cn-beijing.volces.com/api/v3",
          "/contents/generations/tasks",
          "/contents/generations/tasks" )
  | "google" ->
      Some
        ( "https://generativelanguage.googleapis.com/v1beta",
          "/interactions",
          "/interactions" )
  | _ -> None

(* URL.origin: scheme/host lowercased, default port dropped,
   userinfo/query/fragment never part of it. *)
let origin_of url =
  match String.index_opt url ':' with
  | None -> url
  | Some colon -> (
      let scheme = String.lowercase_ascii (String.sub url 0 colon) in
      let rest =
        String.sub url (colon + 1) (String.length url - colon - 1)
      in
      if String.length rest >= 2 && String.sub rest 0 2 = "//" then
        let authority = String.sub rest 2 (String.length rest - 2) in
        let authority =
          let stop =
            List.fold_left
              (fun acc c ->
                match String.index_opt authority c with
                | Some i -> min acc i
                | None -> acc)
              (String.length authority) [ '/'; '?'; '#' ]
          in
          String.sub authority 0 stop
        in
        let authority =
          match String.rindex_opt authority '@' with
          | Some at ->
              String.sub authority (at + 1)
                (String.length authority - at - 1)
          | None -> authority
        in
        let host, port =
          if String.length authority > 0 && authority.[0] = '[' then
            match String.index_opt authority ']' with
            | Some close ->
                let host = String.sub authority 0 (close + 1) in
                let port =
                  if
                    close + 1 < String.length authority
                    && authority.[close + 1] = ':'
                  then
                    Some
                      (String.sub authority (close + 2)
                         (String.length authority - close - 2))
                  else None
                in
                (host, port)
            | None -> (authority, None)
          else
            match String.rindex_opt authority ':' with
            | Some i ->
                ( String.sub authority 0 i,
                  Some
                    (String.sub authority (i + 1)
                       (String.length authority - i - 1)) )
            | None -> (authority, None)
        in
        let port =
          match (scheme, port) with
          | "http", Some "80" | "https", Some "443" | _, Some "" -> None
          | _, port -> port
        in
        scheme ^ "://" ^ String.lowercase_ascii host
        ^ match port with Some port -> ":" ^ port | None -> ""
      else scheme ^ ":")

(* URL.parse(location, current): absolute, scheme-relative,
   root-relative, and path-relative locations. *)
let resolve_location current location =
  let has_scheme =
    match String.index_opt location ':' with
    | Some colon ->
        colon > 0
        && String.for_all
             (fun c ->
               (c >= 'A' && c <= 'Z')
               || (c >= 'a' && c <= 'z')
               || (c >= '0' && c <= '9')
               || c = '+' || c = '-' || c = '.')
             (String.sub location 0 colon)
    | None -> false
  in
  if has_scheme then Some location
  else if String.length location >= 2 && String.sub location 0 2 = "//" then
    match String.index_opt current ':' with
    | Some colon -> Some (String.sub current 0 colon ^ ":" ^ location)
    | None -> None
  else if location <> "" && location.[0] = '/' then
    Some (origin_of current ^ location)
  else if location = "" then None
  else
    (* relative to the current path's directory, dot segments folded *)
    let base =
      match String.index_opt current '?' with
      | Some i -> String.sub current 0 i
      | None -> current
    in
    let base =
      match String.index_opt base '#' with
      | Some i -> String.sub base 0 i
      | None -> base
    in
    match String.rindex_opt base '/' with
    | None -> None
    | Some slash ->
        let dir = String.sub base 0 (slash + 1) in
        let joined = dir ^ location in
        let origin = origin_of joined in
        let path =
          String.sub joined (String.length origin)
            (String.length joined - String.length origin)
        in
        let segments =
          List.fold_left
            (fun acc segment ->
              match segment with
              | "" | "." -> acc
              | ".." -> ( match acc with _ :: rest -> rest | [] -> [])
              | segment -> segment :: acc)
            [] (String.split_on_char '/' path)
        in
        Some
          (origin ^ "/"
          ^ String.concat "/" (List.rev segments))

(* media-io.ts download: credentials ride only while every hop stays
   on the origin they were issued for; a cross-origin hop goes out
   bare and never regains them, even back on the provider origin. *)
let download_asset ?provider_origin env resolved secret url =
  let provider_origin =
    match provider_origin with
    | Some origin -> origin_of origin
    | None -> (
        match setting_of resolved "baseURL" with
        | Some base -> origin_of base
        | None -> origin_of url)
  in
  let rec go current redirects credentialed =
    let credentialed =
      credentialed && origin_of current = provider_origin
    in
    let request =
      Provider_transport.make_request ~url:current ~body:"" ~method_:"GET"
        ~headers:
          (if credentialed then headers_for resolved secret else [])
        ~auth:(if credentialed then auth_of resolved secret else No_auth)
        ()
    in
    match env.http request with
    | Error error -> Error (provider_error resolved.model.provider_id error)
    | Ok (info, bytes) -> (
        match
          ( info.status,
            Provider_transport.header_value "location" info.headers )
        with
        | (301 | 302 | 303 | 307 | 308), Some location ->
            if redirects >= 10 then
              Error
                (SM.Invalid_request
                   {
                     message =
                       Printf.sprintf
                         "Media download from %s exceeded 10 redirects" url;
                     field = None;
                   })
            else
              (match resolve_location current location with
               | None ->
                   Error
                     (SM.Invalid_request
                        {
                          message =
                            Printf.sprintf
                              "Media download from %s redirected to invalid                                location %s"
                              url location;
                          field = None;
                        })
               | Some next -> go next (redirects + 1) credentialed)
        | _ -> Ok (info, bytes))
  in
  go url 0 true

(* ---------- VideoGeneration service (kv + blobs + leader) ---------- *)

let video_service_of env =
  match env.video_service with
  | Some _ as service -> service
  | None -> (
      match env.db with
      | None -> None
      | Some db ->
          let blob_dir =
            match env.blob_dir with
            | Some dir -> dir
            | None -> Sqlite_store.blob_dir_of db
          in
          let service = Video_generation.make_service ~db ~blob_dir in
          env.video_service <- Some service;
          Some service)

let video_model_json (ref : SM.model_ref) =
  Json.Object
    ([
       ("providerID", Json.String ref.provider);
       ("id", Json.String ref.id);
     ]
    @
    match ref.variant with
    | Some variant -> [ ("variant", Json.String variant) ]
    | None -> [])

let video_ref_of_record record =
  SM.model_ref_of_json (Video_generation.model_of record)

let video_remote_of_record = function
  | Video_generation.Running r -> Some r.remote
  | _ -> None

let video_progress_fields doc : Video_generation.progress_fields =
  let number names =
    List.find_map (fun name -> float_field doc name) names
  in
  {
    Video_generation.queue_position =
      number [ "queuePosition"; "queue_position" ];
    queue_wait_seconds =
      number [ "queueWaitSeconds"; "queue_wait_seconds" ];
    phase = string_field doc "phase";
    refine_step = number [ "refineStep"; "refine_step" ];
    refine_total = number [ "refineTotal"; "refine_total" ];
    rendered_seconds =
      number [ "renderedSeconds"; "rendered_seconds" ];
    window = number [ "window" ];
    total_windows = number [ "totalWindows"; "total_windows" ];
    step = number [ "step" ];
    total_steps = number [ "totalSteps"; "total_steps" ];
    progress = number [ "progress" ];
    eta_seconds = number [ "etaSeconds"; "eta_seconds"; "eta" ];
    preview_urls =
      (match Json.find "previewUrls" doc with
       | Some (Json.Array items) ->
           List.filter_map Json.as_string items
       | _ -> []);
  }

(* One provider status read: (doc, raw json) or the gen error.
   A transport refusal READ_RETRY cannot cure (not retryable, not
   a timeout) is terminal for the job, as in par66's video_get:
   the status callback settles it failed instead of polling the
   same refusal until the deadline. *)
type video_read_error =
  | Video_read_error of SM.gen_error
  | Video_read_refused of string

let video_provider_doc env (ref : SM.model_ref) provider_id =
  let lift result =
    Result.map_error (fun error -> Video_read_error error) result
  in
  let* resolved = lift (resolve env ref "video") in
  let* secret = lift (require_secret resolved) in
  match video_route ref.provider with
  | None ->
      Error
        (Video_read_error
           (SM.Video_not_found
              {
                id = provider_id;
                message = Printf.sprintf "Video not found: %s" provider_id;
              }))
  | Some (default_base, _start_path, status_path) ->
      let base =
        let base =
          Option.value (setting_of resolved "baseURL") ~default:default_base
        in
        if ref.provider = "minimax" then
          Ai_media_jobs.minimax_video_base base
        else base
      in
      let url = join_url base (status_path ^ "/" ^ url_encode provider_id) in
      let request =
        Provider_transport.make_request ~url ~body:""
          ~headers:
            (("User-Agent", env.user_agent) :: headers_for resolved secret)
          ~auth:(auth_of resolved secret) ~method_:"GET" ()
      in
      (match read_retry_http env request with
       | Error error ->
           if error.problem = "timeout" || read_retryable error then
             Error (Video_read_error (provider_error ref.provider error))
           else Error (Video_read_refused error.message)
       | Ok (info, text) ->
           let* json =
             lift (parse_json_body ~status:info.status ref.provider text)
           in
           let doc =
             if ref.provider = "minimax" then
               match Json.find "task" json with
               | Some (Json.Object _ as task) -> task
               | _ -> json
             else json
           in
           Ok (resolved, secret, doc, json))

let gen_error_reason_message = function
  | SM.Provider_request { reason; message; _ } -> (reason, message)
  | SM.Unavailable { message; _ } -> ("provider", message)
  | SM.Video_not_found { message; _ } -> ("provider", message)
  | SM.Invalid_request { message; _ } -> ("invalid_request", message)
  | SM.Model_not_found { message; _ } -> ("invalid_request", message)
  | SM.Unsupported_model { message; _ } -> ("invalid_request", message)

let video_callbacks env : Video_generation.callbacks =
  {
    status =
      (fun ~id:_ record ->
        match (video_ref_of_record record, video_remote_of_record record) with
        | Some ref, Some remote -> (
            match video_provider_doc env ref remote with
            | Error (Video_read_refused message) ->
                Ok (Video_generation.Status_failed message)
            | Error (Video_read_error error) ->
                Error (snd (gen_error_reason_message error))
            | Ok (_resolved, _secret, doc, json) -> (
                let raw_status =
                  Option.value (string_field doc "status") ~default:""
                in
                match
                  Ai_media_jobs.video_status_of ~provider:ref.provider
                    raw_status
                with
                | Some "completed" -> Ok Video_generation.Status_completed
                | Some "running" ->
                    Ok
                      (Video_generation.Status_running
                         (video_progress_fields doc))
                | Some "failed" ->
                    let message =
                      match
                        Ai_media_jobs.video_result_of ~provider:ref.provider
                          ~id:remote json
                      with
                      | Error e -> e.message
                      | Ok _ -> "Video generation failed"
                    in
                    Ok (Video_generation.Status_failed message)
                | Some other -> Ok (Video_generation.Status_other other)
                | None -> Ok (Video_generation.Status_other raw_status)))
        | _ -> Error "video record has no model");
    download =
      (fun ~id:_ record ->
        match (video_ref_of_record record, video_remote_of_record record) with
        | Some ref, Some remote -> (
            match video_provider_doc env ref remote with
            | Error (Video_read_refused message) -> Error ("failed", message)
            | Error (Video_read_error error) ->
                Error (gen_error_reason_message error)
            | Ok (resolved, secret, _doc, json) -> (
                match
                  Ai_media_jobs.video_result_of ~provider:ref.provider
                    ~id:remote json
                with
                | Error e -> Error ("provider", e.message)
                | Ok result ->
                    let bytes_result =
                      match (result.data, result.url) with
                      | Some data, _ ->
                          Ok (Provider_media.base64_decode data)
                      | None, Some url
                        when String.length url >= 5
                             && String.sub url 0 5 = "data:" -> (
                          match String.index_opt url ',' with
                          | Some comma ->
                              Ok
                                (Provider_media.base64_decode
                                   (String.sub url (comma + 1)
                                      (String.length url - comma - 1)))
                          | None -> Error ("provider", "no video data"))
                      | None, Some url ->
                          let provider_origin =
                            match video_route ref.provider with
                            | Some (default_base, _, _) ->
                                origin_of
                                  (Option.value
                                     (setting_of resolved "baseURL")
                                     ~default:default_base)
                            | None -> origin_of url
                          in
                          (match
                             download_asset ~provider_origin env resolved
                               secret url
                           with
                           | Ok (_info, bytes) -> Ok bytes
                           | Error error ->
                               Error (gen_error_reason_message error))
                      | None, None -> Error ("provider", "no video data")
                    in
                    (match bytes_result with
                     | Error _ as error -> error
                     | Ok bytes ->
                         Ok
                           [
                             {
                               Video_generation.bytes;
                               mime = result.mime;
                               duration_ms =
                                 Option.map
                                   (fun seconds ->
                                     int_of_float (seconds *. 1000.))
                                   result.duration_seconds;
                             };
                           ])))
        | _ -> Error ("provider", "video record has no model"));
    cancel =
      (fun ~id record ->
        match (video_ref_of_record record, video_remote_of_record record) with
        | Some ref, Some remote -> (
            match
              ( Ai_media_jobs.video_cancel_spec ~provider:ref.provider
                  ~id:remote,
                video_route ref.provider )
            with
            | Ok (method_, path), Some (default_base, _start, _status) -> (
                match resolve env ref "video" with
                | Error _ -> ()
                | Ok resolved -> (
                    match require_secret resolved with
                    | Error _ -> ()
                    | Ok secret ->
                        let base =
                          let base =
                            Option.value (setting_of resolved "baseURL")
                              ~default:default_base
                          in
                          if ref.provider = "minimax" then
                            Ai_media_jobs.minimax_video_base base
                          else base
                        in
                        let request =
                          Provider_transport.make_request
                            ~url:(join_url base path)
                            ~body:(if method_ = "POST" then "{}" else "")
                            ~method_
                            ~headers:
                              (("User-Agent", env.user_agent)
                              :: headers_for resolved secret)
                            ~auth:(auth_of resolved secret) ()
                        in
                        ignore (env.http request);
                        Background_jobs.settle_by_id id
                          Background_jobs.Cancelled ""))
            | _ -> ())
        | _ -> ());
    progress =
      (fun ~id:_ _progress ->
        (* Job progress rows are the cli background registry's;
           the record itself carries no progress. *)
        ());
  }

let video_start_polling env =
  match video_service_of env with
  | None -> ()
  | Some service ->
      Video_generation.start_polling service (video_callbacks env)
        ~retry_delay_s:env.video_retry_delay_s ~now_ms:env.now_ms;
      Video_generation.wake service

(* One synchronous poll tick (tests, wait): leader claim, expiry
   sweep, checks spawned per running job. *)
let video_tick env =
  match video_service_of env with
  | None -> ()
  | Some service ->
      Video_generation.tick service (video_callbacks env)
        ~retry_delay_s:env.video_retry_delay_s (env.now_ms ())

let video_wait env id =
  let rec loop () =
    match video_service_of env with
    | None -> None
    | Some service -> (
        match Video_generation.public_job service id (env.now_ms ()) with
        | None -> None
        | Some job -> (
            match string_field job "status" with
            | Some "running" ->
                Thread.delay Video_generation.poll_interval_s;
                loop ()
            | _ -> Some job))
  in
  loop ()

let video_create env payload =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "video" in
  let* secret = require_secret resolved in
  match video_route ref.provider with
  | None -> Error (unsupported_route resolved PM.Image)
  | Some (default_base, start_path, _status_path) ->
      let base =
        let base =
          Option.value (setting_of resolved "baseURL") ~default:default_base
        in
        if ref.provider = "minimax" then Ai_media_jobs.minimax_video_base base
        else base
      in
      let frame_of_json = function
        | Json.String url -> Some (Ai_media_jobs.frame_url url)
        | Json.Object _ as obj ->
            let mime =
              match string_field obj "mediaType" with
              | Some _ as t -> t
              | None -> string_field obj "mime"
            in
            let url =
              match (string_field obj "url", string_field obj "data") with
              | Some _ as url, _ -> url
              | None, Some data ->
                  Some
                    (Printf.sprintf "data:%s;base64,%s"
                       (Option.value mime ~default:"application/octet-stream")
                       data)
              | None, None -> None
            in
            Some
              {
                Ai_media_jobs.url;
                file_id =
                  (match string_field obj "file_id" with
                   | Some _ as id -> id
                   | None -> string_field obj "id");
                media_type = mime;
                provider = string_field obj "provider";
              }
        | _ -> None
      in
      let frame_of name =
        Option.bind (Json.find name payload) frame_of_json
      in
      let references =
        match Json.find "references" payload with
        | Some (Json.Array items) -> List.filter_map frame_of_json items
        | _ -> []
      in
      let native =
        merge_opt (settings_native resolved) (Json.find "native" payload)
      in
      let body_result =
        Ai_media_jobs.video_body
          (Ai_media_jobs.video_options ~provider:ref.provider
             ~model:resolved.model.model_id
             ~prompt:
               (Option.value (string_field payload "prompt") ~default:"")
             ?start_frame:(frame_of "start")
             ?end_frame:(frame_of "end") ~references
             ?duration:(float_field payload "duration")
             ?aspect:(string_field payload "aspect")
             ?resolution:(string_field payload "resolution")
             ?sound:
               (match Json.find "sound" payload with
                | Some (Json.Bool sound) -> Some sound
                | _ -> None)
             ?native ())
      in
      match body_result with
      | Error e ->
          Error (SM.Invalid_request { message = e.message; field = None })
      | Ok body ->
      let body =
        match merge_opt (body_overlay resolved) (http_body_of payload) with
        | Some overlay -> PM.merge body overlay
        | None -> body
      in
      let start_path =
        if ref.provider = "xai" then Ai_media_jobs.xai_video_path native
        else start_path
      in
      let url =
        append_query (join_url base start_path) (http_query_of payload)
      in
      let request =
        Provider_transport.make_request ~url ~body:(Json.to_string body)
          ~headers:
            (("User-Agent", env.user_agent)
            :: headers_for resolved secret @ http_headers_of payload)
          ~auth:(auth_of resolved secret) ()
      in
      (match env.http request with
       | Error error -> Error (provider_error ref.provider error)
       | Ok (info, text) ->
           let* json =
             parse_json_body ~status:info.status ref.provider text
           in
           let provider_id =
             match ref.provider with
             | "xai" -> string_field json "request_id"
             | "minimax" -> string_field json "task_id"
             | _ -> string_field json "id"
           in
           let start_status =
             let doc =
               if ref.provider = "minimax" then
                 match Json.find "task" json with
                 | Some (Json.Object _ as task) -> task
                 | _ -> json
               else json
             in
             Option.bind (string_field doc "status")
               (Ai_media_jobs.video_status_of ~provider:ref.provider)
           in
           (match provider_id with
            | None ->
                Error
                  (SM.Provider_request
                     {
                       provider = ref.provider;
                       reason = "provider";
                       message =
                         Printf.sprintf "%s/%s returned no video job"
                           ref.provider ref.id;
                       status = Some info.status;
                       retry_after_ms = None;
                     })
            | Some provider_id
              when match start_status with
                   | Some ("failed" | "cancelled" | "expired") -> true
                   | _ -> false ->
                let message =
                  match
                    Ai_media_jobs.video_result_of ~provider:ref.provider
                      ~id:provider_id json
                  with
                  | Error e -> e.message
                  | Ok _ -> "Video generation failed"
                in
                Error
                  (SM.Provider_request
                     {
                       provider = ref.provider;
                       reason = "provider";
                       message;
                       status = Some info.status;
                       retry_after_ms = None;
                     })
            | Some provider_id ->
                let id = "video_" ^ Message.Identifier.descending () in
                Hashtbl.replace env.video_jobs id (ref, provider_id);
                (match video_service_of env with
                 | Some service ->
                     (* Written once the provider accepted it, so a
                        restart resumes polling; the poller wakes. *)
                     Video_generation.store service id
                       (Video_generation.Running
                          {
                            remote = provider_id;
                            session_id = string_field payload "sessionID";
                            name =
                              (match string_field payload "name" with
                               | Some _ as name -> name
                               | None -> string_field payload "path");
                            model = video_model_json ref;
                            location =
                              Json.Object
                                [
                                  ( "directory",
                                    Json.String
                                      (Option.value
                                         (string_field payload "directory")
                                         ~default:env.directory) );
                                ];
                            created = env.now_ms ();
                          });
                     video_start_polling env
                 | None -> ());
                register_media_job payload Background_jobs.Video id;
                Ok
                  (Json.Object
                     [
                       ("id", Json.String id);
                       ("status", Json.String "running");
                     ])))

let video_get env id =
  match video_service_of env with
  | Some service -> (
      match Video_generation.public_job service id (env.now_ms ()) with
      | Some job ->
          (match string_field job "status" with
           | Some "completed" ->
               Background_jobs.settle_by_id id Background_jobs.Completed ""
           | Some "error" ->
               Background_jobs.settle_by_id id Background_jobs.Error_status
                 (Option.value (string_field job "error") ~default:"")
           | _ -> ());
          Ok job
      | None ->
          Error
            (SM.Video_not_found
               { id; message = Printf.sprintf "Video not found: %s" id }))
  | None -> (
  match Hashtbl.find_opt env.video_jobs id with
  | None ->
      Error
        (SM.Video_not_found
           { id; message = Printf.sprintf "Video not found: %s" id })
  | Some (ref, provider_id) -> (
      let* resolved = resolve env ref "video" in
      let* secret = require_secret resolved in
      match video_route ref.provider with
      | None ->
          Error
            (SM.Video_not_found
               { id; message = Printf.sprintf "Video not found: %s" id })
      | Some (default_base, _start_path, status_path) ->
          let base =
            let base =
              Option.value (setting_of resolved "baseURL")
                ~default:default_base
            in
            if ref.provider = "minimax" then
              Ai_media_jobs.minimax_video_base base
            else base
          in
          let url =
            join_url base (status_path ^ "/" ^ url_encode provider_id)
          in
          let request =
            Provider_transport.make_request ~url ~body:""
              ~headers:
                (("User-Agent", env.user_agent) :: headers_for resolved secret)
              ~auth:(auth_of resolved secret) ~method_:"GET" ()
          in
          (match read_retry_http env request with
           | Error error ->
               (* generate.ts video.status: a read the provider
                  refuses (not retryable, not a timeout) settles
                  as the job's failed status; a retryable read
                  failure that outlived READ_RETRY, and any
                  timeout, surface as the request error. *)
               if error.problem <> "timeout" && not (read_retryable error)
               then
                 Ok
                   (Json.Object
                      [
                        ("id", Json.String id);
                        ("status", Json.String "error");
                        ("reason", Json.String "failed");
                        ("error", Json.String error.message);
                      ])
               else Error (provider_error ref.provider error)
           | Ok (info, text) ->
               let* json =
                 parse_json_body ~status:info.status ref.provider text
               in
               let doc =
                 if ref.provider = "minimax" then
                   match Json.find "task" json with
                   | Some (Json.Object _ as task) -> task
                   | _ -> json
                 else json
               in
               let raw_status =
                 Option.value (string_field doc "status") ~default:""
               in
               let status =
                 Ai_media_jobs.video_status_of ~provider:ref.provider
                   raw_status
               in
               match status with
               | Some "completed" -> (
                   match
                     Ai_media_jobs.video_result_of ~provider:ref.provider
                       ~id:provider_id json
                   with
                   | Error e ->
                       Ok
                         (Json.Object
                            [
                              ("id", Json.String id);
                              ("status", Json.String "error");
                              ("reason", Json.String "failed");
                              ("error", Json.String e.message);
                            ])
                   | Ok result ->
                       let url =
                         match (result.url, result.data) with
                         | Some url, _ -> url
                         | None, Some data ->
                             "data:" ^ result.mime ^ ";base64," ^ data
                         | None, None -> ""
                       in
                       Background_jobs.settle_by_id id
                         Background_jobs.Completed url;
                       Ok
                         (Json.Object
                            ([
                               ("id", Json.String id);
                               ("status", Json.String "completed");
                               ( "videos",
                                 Json.Array
                                   [
                                     Json.Object
                                       ([
                                          ("url", Json.String url);
                                          ("mime", Json.String result.mime);
                                        ]
                                       @ (match result.expires_at_ms with
                                          | Some expires ->
                                              [
                                                ( "expiresAt",
                                                  Json.Number
                                                    (Printf.sprintf "%g"
                                                       expires) );
                                              ]
                                          | None -> [])
                                       @
                                       match result.duration_seconds with
                                       | Some duration ->
                                           [
                                             ( "durationSeconds",
                                               Json.Number
                                                 (Printf.sprintf "%g"
                                                    duration) );
                                           ]
                                       | None -> []);
                                   ] );
                             ]
                            @ (match result.usage with
                               | Some usage -> [ ("usage", usage) ]
                               | None -> [])
                            @
                            match result.native with
                            | Some native -> [ ("native", native) ]
                            | None -> [])))
               | Some "running" ->
                   Ok
                     (Json.Object
                        [
                          ("id", Json.String id);
                          ("status", Json.String "running");
                        ])
               | _ ->
                   let message =
                     match
                       Ai_media_jobs.video_result_of
                         ~provider:ref.provider ~id:provider_id json
                     with
                     | Error e -> e.message
                     | Ok _ -> "Video generation failed"
                   in
                   let reason =
                     match status with
                     | Some ("cancelled" | "expired" as reason) -> reason
                     | _ -> "failed"
                   in
                   Ok
                     (Json.Object
                        [
                          ("id", Json.String id);
                          ("status", Json.String "error");
                          ("reason", Json.String reason);
                          ("error", Json.String message);
                        ]))))
(* ---------- media job ops + Files API ---------- *)

(* generation.ts Route: start/status/result/cancel by job id.
   Inline image routes fail Unsupported before sending
   (image-job.test.ts); queued Interactions routes submit and
   read /interactions/{id} (+ /cancel). *)
let image_job_route env payload operation =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref "image" in
  let* secret = require_secret resolved in
  match route_for resolved PM.Image with
  | None -> Error (unsupported_route resolved PM.Image)
  | Some route -> (
      match Ai_media_jobs.image_job_check route operation with
      | Error e ->
          Error
            (SM.Unsupported_model
               {
                 provider = ref.provider;
                 model = ref.id;
                 capability = "image";
                 message = e.message;
               })
      | Ok () -> Ok (ref, resolved, secret, route))

let image_job_start env payload =
  let* ref, resolved, secret, route = image_job_route env payload "start" in
  let images =
    match Json.find "images" payload with
    | Some (Json.Array items) ->
        List.filter_map
          (fun item ->
            match
              ( string_field item "data",
                string_field item "mime",
                string_field item "url" )
            with
            | Some data, Some mime, _ ->
                Some (Printf.sprintf "data:%s;base64,%s" mime data)
            | _, _, Some url -> Some url
            | _ -> None)
          items
    | _ -> []
  in
  let request =
    PM.image_request ~model:resolved.model.model_id
      ~prompt:(Option.value (string_field payload "prompt") ~default:"")
      ?n:(int_field payload "n") ?aspect:(string_field payload "aspect")
      ?resolution:(string_field payload "resolution") ~images
      ?native:(Json.find "native" payload) ()
  in
  match
    image_body ~provider:ref.provider
      ~base_url:(base_url_of resolved route) ~default_response_format:None
      route request
  with
  | Error error -> Error (media_error ref.provider error)
  | Ok body ->
      let path =
        PM.path_of route ~model:resolved.model.model_id ~voice:""
          ~edit:(images <> [])
      in
      let* info, text =
        post env resolved route ~path ~body:(Json.to_string body) secret
      in
      let* json = parse_json_body ~status:info.status ref.provider text in
      (match string_field json "id" with
       | None ->
           Error
             (SM.Provider_request
                {
                  provider = ref.provider;
                  reason = "provider";
                  message =
                    Printf.sprintf "%s/%s returned no image job" ref.provider
                      ref.id;
                  status = Some info.status;
                  retry_after_ms = None;
                })
       | Some id ->
           Ok
             (Json.Object
                [
                  ("id", Json.String id);
                  ("status", Json.String (PM.interactions_status json));
                ]))

let image_job_read env payload operation =
  let* ref, resolved, secret, route =
    image_job_route env payload operation
  in
  let id = Option.value (string_field payload "id") ~default:"" in
  let path =
    if operation = "cancel" then Ai_media_jobs.interactions_cancel_path id
    else Ai_media_jobs.interactions_job_path id
  in
  if operation = "cancel" then
    let* _info, _text = post env resolved route ~path ~body:"{}" secret in
    Ok (Json.Object [ ("id", Json.String id); ("status", Json.String "cancelled") ])
  else
    let* info, text = get env resolved route ~path secret in
    let* json = parse_json_body ~status:info.status ref.provider text in
    let status = PM.interactions_status json in
    if operation = "status" then
      Ok
        (Json.Object
           [ ("id", Json.String id); ("status", Json.String status) ])
    else if status = "running" then
      Error
        (SM.Provider_request
           {
             provider = ref.provider;
             reason = "provider";
             message =
               Printf.sprintf
                 "%s generation %s has not finished; await it before \
                  reading the result"
                 route.PM.name id;
             status = Some info.status;
             retry_after_ms = None;
           })
    else if status <> "completed" then
      Error
        (SM.Provider_request
           {
             provider = ref.provider;
             reason = "provider";
             message =
               Printf.sprintf "%s generation %s was %s" route.PM.name id
                 status;
             status = Some info.status;
             retry_after_ms = None;
           })
    else
      let metadata_key =
        if ref.provider = "google-vertex" then "vertex" else "google"
      in
      (match PM.decode_interactions_images ~metadata_key route json with
       | Error error -> Error (media_error ~status:info.status ref.provider error)
       | Ok result ->
           Ok
             (Json.Object
                ([
                   ( "images",
                     Json.Array
                       (List.map
                          (fun (kind, value, mime) ->
                            let mime = Option.value mime ~default:"image/png" in
                            if kind = "b64" then
                              Json.Object
                                [
                                  ("type", Json.String "image");
                                  ("data", Json.String value);
                                  ("mime", Json.String mime);
                                ]
                            else
                              Json.Object
                                [
                                  ("type", Json.String "image");
                                  ("url", Json.String value);
                                  ("mime", Json.String mime);
                                ])
                          result.images) );
                 ]
                @ [ ("native", result.native) ])))

let image_job_status env payload = image_job_read env payload "status"
let image_job_result env payload = image_job_read env payload "result"
let image_job_cancel env payload = image_job_read env payload "cancel"

(* Files API (OpenAI-compatible /files): upload returns the
   file_id a Media.ref carries; download carries the provider
   credential only on the provider origin and follows redirects
   by hand so it never leaks cross-origin (media-io.ts). *)
(* Video cancel per protocol spec: google POST .../cancel,
   seedance/minimax/xai DELETE the job, openrouter has no cancel
   endpoint (ai_media_jobs.video_cancel_spec). Unsupported maps to
   InvalidRequest (core/generate.ts providerError). *)
let video_cancel env id =
  match video_service_of env with
  | Some service ->
      if
        Video_generation.cancel service (video_callbacks env) id
          (env.now_ms ())
      then
        Ok
          (Json.Object
             [
               ("id", Json.String id);
               ("status", Json.String "cancelled");
             ])
      else
        Error
          (SM.Video_not_found
             { id; message = Printf.sprintf "Video not found: %s" id })
  | None -> (
  match Hashtbl.find_opt env.video_jobs id with
  | None ->
      Error
        (SM.Video_not_found
           { id; message = Printf.sprintf "Video not found: %s" id })
  | Some (ref, provider_id) -> (
      let* resolved = resolve env ref "video" in
      let* secret = require_secret resolved in
      match
        ( Ai_media_jobs.video_cancel_spec ~provider:ref.provider
            ~id:provider_id,
          video_route ref.provider )
      with
      | Error e, _ ->
          Error (SM.Invalid_request { message = e.message; field = None })
      | Ok (method_, path), Some (default_base, _start, _status) ->
          let base =
            let base =
              Option.value (setting_of resolved "baseURL")
                ~default:default_base
            in
            if ref.provider = "minimax" then
              Ai_media_jobs.minimax_video_base base
            else base
          in
          let request =
            Provider_transport.make_request ~url:(join_url base path)
              ~body:(if method_ = "POST" then "{}" else "")
              ~method_
              ~headers:
                (("User-Agent", env.user_agent) :: headers_for resolved secret)
              ~auth:(auth_of resolved secret) ()
          in
          (match env.http request with
           | Error error -> Error (provider_error ref.provider error)
           | Ok _ ->
               Background_jobs.settle_by_id id Background_jobs.Cancelled "";
               Ok
                 (Json.Object
                    [
                      ("id", Json.String id);
                      ("status", Json.String "cancelled");
                    ]))
      | Ok _, None ->
          Error
            (SM.Video_not_found
               { id; message = Printf.sprintf "Video not found: %s" id })))

(* Video download: result URLs on the provider origin (OpenRouter
   content URLs, Google uri delivery) only download with the API
   key (route/media.ts headers); cross-origin redirects strip it. *)
(* Download one result URL of a known job with the provider
   credential scoped to the provider origin (media-io.ts). *)
let video_download_url env id url =
  let known =
    match Hashtbl.find_opt env.video_jobs id with
    | Some _ as known -> known
    | None -> (
        match video_service_of env with
        | Some service -> (
            match Video_generation.load service id with
            | Some record -> (
                match
                  ( video_ref_of_record record,
                    video_remote_of_record record )
                with
                | Some ref, Some remote -> Some (ref, remote)
                | _ -> None)
            | None -> None)
        | None -> None)
  in
  match known with
  | None ->
      Error
        (SM.Video_not_found
           { id; message = Printf.sprintf "Video not found: %s" id })
  | Some (ref, _provider_id) ->
      let* resolved = resolve env ref "video" in
      let* secret = require_secret resolved in
      let provider_origin =
        match video_route ref.provider with
        | Some (default_base, _, _) ->
            origin_of
              (Option.value (setting_of resolved "baseURL")
                 ~default:default_base)
        | None -> origin_of url
      in
      download_asset ~provider_origin env resolved secret url

let video_blob_bytes env blob_id =
  match video_service_of env with
  | Some service -> Video_generation.blob_bytes service blob_id
  | None -> None

let video_download env id =
  let* json = video_get env id in
  match string_field json "status" with
  | Some "completed"
    when (match Json.find "blobs" json with
          | Some (Json.Array (_ :: _)) -> true
          | _ -> false) -> (
      match (video_service_of env, Json.find "blobs" json) with
      | Some service, Some (Json.Array (first :: _)) -> (
          match string_field first "id" with
          | Some blob_id -> (
              match Video_generation.blob_bytes service blob_id with
              | Some bytes ->
                  Ok
                    ( { Provider_transport.status = 200; headers = [] },
                      bytes )
              | None ->
                  Error
                    (SM.Invalid_request
                       {
                         message =
                           Printf.sprintf "Video %s has no downloadable URL"
                             id;
                         field = None;
                       }))
          | None ->
              Error
                (SM.Invalid_request
                   {
                     message =
                       Printf.sprintf "Video %s has no downloadable URL" id;
                     field = None;
                   }))
      | _ ->
          Error
            (SM.Invalid_request
               {
                 message =
                   Printf.sprintf "Video %s has no downloadable URL" id;
                 field = None;
               }))
  | Some "completed" -> (
      let url =
        match Json.find "videos" json with
        | Some (Json.Array (first :: _)) -> string_field first "url"
        | _ -> None
      in
      match (url, Hashtbl.find_opt env.video_jobs id) with
      | Some url, Some (ref, _provider_id)
        when not (String.length url >= 5 && String.sub url 0 5 = "data:") ->
          let* resolved = resolve env ref "video" in
          let* secret = require_secret resolved in
          let provider_origin =
            match video_route ref.provider with
            | Some (default_base, _, _) ->
                origin_of
                  (Option.value (setting_of resolved "baseURL")
                     ~default:default_base)
            | None -> origin_of url
          in
          download_asset ~provider_origin env resolved secret url
      | _ ->
          Error
            (SM.Invalid_request
               {
                 message =
                   Printf.sprintf "Video %s has no downloadable URL" id;
                 field = None;
               }))
  | _ ->
      Error
        (SM.Invalid_request
           {
             message = Printf.sprintf "Video %s has not completed" id;
             field = None;
           })

let files_base env ref =
  let* resolved = resolve env ref "chat" in
  let* secret = require_secret resolved in
  let base =
    Option.value (setting_of resolved "baseURL")
      ~default:
        (if ref.provider = "google" then
           "https://generativelanguage.googleapis.com/v1beta"
         else "https://api.openai.com/v1")
  in
  Ok (resolved, secret, base)

let is_google_files (ref : SM.model_ref) base =
  ref.provider = "google"
  && Ai_media_jobs.contains base "generativelanguage.googleapis.com"

(* Google Files resumable upload: start session, then upload +
   finalize the bytes to the session URL (X-Goog-Upload headers). *)
let google_files_upload env (ref : SM.model_ref) resolved secret base ~filename ~mime bytes =
  let start_request =
    Provider_transport.make_request
      ~url:(origin_of base ^ "/upload/v1beta/files")
      ~body:
        (Json.to_string
           (Json.Object
              [
                ( "file",
                  Json.Object [ ("display_name", Json.String filename) ] );
              ]))
      ~headers:
        (("User-Agent", env.user_agent)
        :: ("X-Goog-Upload-Protocol", "resumable")
        :: ("X-Goog-Upload-Command", "start")
        :: ( "X-Goog-Upload-Header-Content-Length",
             string_of_int (String.length bytes) )
        :: ("X-Goog-Upload-Header-Content-Type", mime)
        :: headers_for resolved secret)
      ~auth:(auth_of resolved secret) ()
  in
  match env.http start_request with
  | Error error -> Error (provider_error ref.provider error)
  | Ok (info, text) -> (
      match
        Provider_transport.header_value "x-goog-upload-url" info.headers
      with
      | None ->
          Error
            (SM.Provider_request
               {
                 provider = ref.provider;
                 reason = "provider";
                 message = "Google Files upload returned no session URL";
                 status = Some info.status;
                 retry_after_ms = None;
               })
      | Some session_url ->
          let _ = text in
          let upload_request =
            Provider_transport.make_request ~url:session_url ~body:bytes
              ~headers:
                [
                  ("Content-Length", string_of_int (String.length bytes));
                  ("X-Goog-Upload-Offset", "0");
                  ("X-Goog-Upload-Command", "upload, finalize");
                ]
              ~auth:Provider_transport.No_auth ~content_type:mime ()
          in
          (match env.http upload_request with
           | Error error -> Error (provider_error ref.provider error)
           | Ok (info, text) ->
               let* json =
                 parse_json_body ~status:info.status ref.provider text
               in
               (match Json.find "file" json with
                | Some file -> Ok file
                | None -> Ok json)))

let files_upload env ref ~filename ~mime ~purpose bytes =
  let* resolved, secret, base = files_base env ref in
  if is_google_files ref base then
    google_files_upload env ref resolved secret base ~filename ~mime bytes
  else
  let boundary, body =
    multipart_body [ ("purpose", purpose) ]
      (Some ("file", filename, mime, bytes))
  in
  let request =
    Provider_transport.make_request ~url:(join_url base "/files") ~body
      ~headers:
        (("User-Agent", env.user_agent) :: headers_for resolved secret)
      ~auth:(auth_of resolved secret)
      ~content_type:("multipart/form-data; boundary=" ^ boundary)
      ()
  in
  match env.http request with
  | Error error -> Error (provider_error ref.provider error)
  | Ok (info, text) -> parse_json_body ~status:info.status ref.provider text

let files_download env ref file_id =
  let* resolved, secret, base = files_base env ref in
  if is_google_files ref base then
    let name =
      if Ai_media_jobs.contains file_id "files/" then file_id
      else "files/" ^ file_id
    in
    download_asset ~provider_origin:(origin_of base) env resolved secret
      (join_url base ("/" ^ name ^ ":download?alt=media"))
  else
    download_asset env resolved secret
      (join_url base ("/files/" ^ url_encode file_id ^ "/content"))

let files_delete env ref file_id =
  let* resolved, secret, base = files_base env ref in
  let path =
    if is_google_files ref base then
      if Ai_media_jobs.contains file_id "files/" then "/" ^ file_id
      else "/files/" ^ file_id
    else "/files/" ^ url_encode file_id
  in
  let request =
    Provider_transport.make_request
      ~url:(join_url base path)
      ~body:"" ~method_:"DELETE"
      ~headers:
        (("User-Agent", env.user_agent) :: headers_for resolved secret)
      ~auth:(auth_of resolved secret) ()
  in
  match env.http request with
  | Error error -> Error (provider_error ref.provider error)
  | Ok (info, text) -> parse_json_body ~status:info.status ref.provider text



(* ---------- transcription / speech job ops ---------- *)

(* media-client.ts: only queued routes start/status/result/cancel.
   Transcription: AssemblyAI queued, others inline/stream.
   Speech: every route streams, so all job ops Unsupported. *)
let media_job_route env payload ~modality ~type_ kind operation =
  let ref = Option.get (SM.model_ref payload) in
  let* resolved = resolve env ref type_ in
  let* secret = require_secret resolved in
  match route_for resolved kind with
  | None -> Error (unsupported_route resolved kind)
  | Some route -> (
      match Ai_media_jobs.media_job_check ~modality route operation with
      | Error e ->
          Error
            (SM.Unsupported_model
               {
                 provider = ref.provider;
                 model = ref.id;
                 capability = modality;
                 message = e.message;
               })
      | Ok () -> Ok (ref, resolved, secret, route))

let transcription_job_start env payload =
  let* ref, resolved, secret, route =
    media_job_route env payload ~modality:"transcription"
      ~type_:"transcription" PM.Transcription "start"
  in
  let audio = Json.find "audio" payload in
  let audio_data =
    Option.bind audio (fun a -> string_field a "data")
    |> Option.value ~default:""
  in
  let audio_bytes = PM.base64_decode audio_data in
  let audio_url = Option.bind audio (fun a -> string_field a "url") in
  let* audio_url =
    match audio_url with
    | Some url -> Ok url
    | None ->
        let* info, text =
          post env resolved route ~path:"/v2/upload" ~body:audio_bytes
            ~content_type:"application/octet-stream" secret
        in
        let* json = parse_json_body ~status:info.status ref.provider text in
        Ok (Option.value (string_field json "upload_url") ~default:"")
  in
  let request =
    PM.transcription_request ~model:resolved.model.model_id
      ?language:(string_field payload "language")
      ?prompt:(string_field payload "prompt")
      ?native:(Json.find "native" payload) ()
  in
  let body =
    PM.assemblyai_transcription_body
      { request with audio_url = Some audio_url }
  in
  let path =
    PM.path_of route ~model:resolved.model.model_id ~voice:"" ~edit:false
  in
  let* info, text =
    post env resolved route ~path ~body:(Json.to_string body) secret
  in
  let* json = parse_json_body ~status:info.status ref.provider text in
  match string_field json "id" with
  | None ->
      Error
        (SM.Provider_request
           {
             provider = ref.provider;
             reason = "provider";
             message =
               Printf.sprintf "%s/%s returned no transcription job"
                 ref.provider ref.id;
             status = Some info.status;
             retry_after_ms = None;
           })
  | Some id ->
      let status =
        match PM.assemblyai_job_status json with
        | `Completed -> "completed"
        | `Failed -> "failed"
        | _ -> "running"
      in
      Ok
        (Json.Object
           [ ("id", Json.String id); ("status", Json.String status) ])

let transcription_job_read env payload operation =
  let* ref, resolved, secret, route =
    media_job_route env payload ~modality:"transcription"
      ~type_:"transcription" PM.Transcription operation
  in
  if operation = "cancel" then
    (* AssemblyAI has no cancel endpoint (media-client cancel). *)
    Error
      (SM.Unsupported_model
         {
           provider = ref.provider;
           model = ref.id;
           capability = "transcription";
           message =
             Printf.sprintf
               "%s/%s has no way to cancel a transcription generation"
               ref.provider route.PM.id;
         })
  else
    let id = Option.value (string_field payload "id") ~default:"" in
    let path =
      PM.path_of route ~model:resolved.model.model_id ~voice:"" ~edit:false
      ^ "/" ^ url_encode id
    in
    let* info, text = get env resolved route ~path secret in
    let* json = parse_json_body ~status:info.status ref.provider text in
    let status =
      match PM.assemblyai_job_status json with
      | `Completed -> "completed"
      | `Failed -> "failed"
      | `Pending -> "running"
      | `Unknown -> "running"
    in
    if operation = "status" then
      Ok
        (Json.Object
           [ ("id", Json.String id); ("status", Json.String status) ])
    else if status = "running" then
      Error
        (SM.Provider_request
           {
             provider = ref.provider;
             reason = "provider";
             message =
               Printf.sprintf
                 "%s generation %s has not finished; await it before                   reading the result"
                 route.PM.name id;
             status = Some info.status;
             retry_after_ms = None;
           })
    else if status <> "completed" then
      Error
        (SM.Provider_request
           {
             provider = ref.provider;
             reason = "provider";
             message =
               Printf.sprintf "AssemblyAI transcription failed%s"
                 (match string_field json "error" with
                  | Some error -> ": " ^ error
                  | None -> "");
             status = Some info.status;
             retry_after_ms = None;
           })
    else
      match PM.decode_transcription route json with
      | Error error -> Error (media_error ~status:info.status ref.provider error)
      | Ok result ->
          Ok
            (Json.Object
               ([ ("text", Json.String result.text) ]
               @ (match
                    Option.map String.lowercase_ascii
                      (string_field json "language_code")
                  with
                  | Some language -> [ ("language", Json.String language) ]
                  | None -> [])
               @
               match Json.find "audio_duration" json with
               | Some duration -> [ ("duration", duration) ]
               | None -> []))

let transcription_job_status env payload =
  transcription_job_read env payload "status"

let transcription_job_result env payload =
  transcription_job_read env payload "result"

let transcription_job_cancel env payload =
  transcription_job_read env payload "cancel"

let speech_job env payload operation =
  match
    media_job_route env payload ~modality:"speech" ~type_:"speech"
      PM.Speech operation
  with
  | Error error -> Error error
  | Ok (_ref, _resolved, _secret, route) ->
      (* No queued speech route exists; defensive. *)
      Error
        (SM.Unsupported_model
           {
             provider = route.PM.provider;
             model = "";
             capability = "speech";
             message =
               Printf.sprintf
                 "%s/%s is not a queued route; use generate or stream"
                 route.PM.provider route.PM.id;
           })

let speech_job_start env payload = speech_job env payload "start"
let speech_job_status env payload = speech_job env payload "status"
let speech_job_result env payload = speech_job env payload "result"
let speech_job_cancel env payload = speech_job env payload "cancel"

let generate_ops env : SM.generate_ops =
  {
    text =
      (fun ~prompt ~model ->
        (* Resolution first: a named model of another type is
           unsupported, an unknown one not found, before the runner
           is asked. *)
        match model with
        | Some ref -> (
            match resolve env ref "chat" with
            | Error error -> Error error
            | Ok _ -> env.text_generate ~prompt ~model)
        | None -> env.text_generate ~prompt ~model);
    image = generate_image env;
    decisions = generate_decisions env;
    transcription = generate_transcription env;
    speech = generate_speech env;
    video_create = video_create env;
    video_get = video_get env;
  }

(* ---------- voice offered() ---------- *)

type offer = {
  info : SM.voice_model;
  connection : connection option;
  model_info : MC.model_info option;
  custom : bool;
}

let realtime_config (model : MC.model_info) =
  match model.body with
  | Some body -> Json.find "realtime" body
  | None -> None

let non_empty = function Some "" | None -> None | Some _ as v -> v

let configured_base_url (model : MC.model_info option) =
  non_empty
    (Option.bind model (fun model -> setting_string model.settings "baseURL"))

let configured_key (model : MC.model_info option) =
  non_empty
    (Option.bind model (fun model -> setting_string model.settings "apiKey"))

let has_direct_access (model : MC.model_info) =
  (match realtime_config model with
   | Some config -> string_field config "auth" = Some "none"
   | None -> false)
  || configured_key (Some model) <> None

let resolve_transports (engine : SM.voice_engine) (model : MC.model_info option) =
  let configured =
    Option.bind model (fun model ->
        Option.bind (realtime_config model) (fun config ->
            match Json.find "transports" config with
            | Some (Json.Array items) ->
                Some
                  (List.filter_map
                     (function Json.String s -> Some s | _ -> None)
                     items)
            | _ -> None))
  in
  match configured with
  | None | Some [] -> engine.SM.transports
  | Some transports ->
      List.filter (fun t -> List.mem t engine.SM.transports) transports

let voices_of env provider api =
  match snapshot_of env provider with
  | None -> []
  | Some snapshot ->
      snapshot.models
      |> List.filter (fun (model : MC.model_info) ->
             model.type_ = "realtime" && model.package = Some api
             && model.status <> "deprecated"
             && model.capabilities.tools
             && List.exists
                  (fun output ->
                    String.length output >= 5
                    && String.sub output 0 5 = "audio")
                  model.capabilities.output)
      |> List.sort (fun a b -> compare b.MC.released a.MC.released)

let realtime_models env =
  List.concat_map
    (fun (snapshot : MC.snapshot) ->
      List.filter
        (fun (model : MC.model_info) ->
          model.type_ = "realtime" && model.enabled
          && model.status <> "deprecated")
        snapshot.models)
    env.catalog

let offered env =
  let realtime = realtime_models env in
  let offered_ids = Hashtbl.create 16 in
  let source (engine : SM.voice_engine) =
    match find_connection env engine.SM.provider () with
    | Some connection -> Some (engine.SM.provider, connection)
    | None ->
        if engine.SM.engine_id <> "openai-live" then None
        else
          Option.map
            (fun connection -> ("opencode", connection))
            (find_connection env "opencode" ~methods:[ "key"; "oauth" ] ())
  in
  let built_ins =
    List.concat_map
      (fun (engine : SM.voice_engine) ->
        let found = source engine in
        let provider =
          match found with Some (provider, _) -> provider | None -> engine.SM.provider
        in
        let voices = voices_of env provider engine.SM.api in
        let matched =
          List.filter
            (fun (model : MC.model_info) ->
              model.provider_id = provider
              && List.exists
                   (fun (voice : MC.model_info) -> voice.id = model.model_id)
                   voices)
            realtime
        in
        let configured = List.exists has_direct_access matched in
        let offer ~model_id ~name ?model ?override () =
          (match model with
           | Some (model : MC.model_info) ->
               Hashtbl.replace offered_ids
                 (model.provider_id ^ "/" ^ model.id) ()
           | None -> ());
          let target_provider, target_connection =
            match override with
            | Some (provider, connection) -> (provider, Some connection)
            | None ->
                ( provider,
                  Option.map snd found )
          in
          let transports = resolve_transports engine model in
          let available =
            transports <> []
            && (target_connection <> None
               || (match model with
                   | Some model -> has_direct_access model
                   | None -> false))
          in
          {
            info =
              {
                SM.model = model_id;
                name;
                engine;
                provider = target_provider;
                transports;
                available;
              };
            connection = target_connection;
            model_info = model;
            custom = false;
          }
        in
        let primary =
          if found = None && not configured then
            List.map
              (fun (voice : MC.model_info) ->
                offer ~model_id:voice.id ~name:voice.name ())
              voices
          else
            List.map
              (fun (model : MC.model_info) ->
                offer ~model_id:model.id ~name:model.name ~model ())
              matched
        in
        if engine.SM.engine_id <> "openai-live" || provider = "opencode" then
          primary
        else
          match find_connection env "opencode" ~methods:[ "key"; "oauth" ] () with
          | None -> primary
          | Some hosted ->
              let hosted_voices = voices_of env "opencode" engine.SM.api in
              let hosted_matched =
                List.filter
                  (fun (model : MC.model_info) ->
                    model.provider_id = "opencode"
                    && realtime_config model = None
                    && List.exists
                         (fun (voice : MC.model_info) ->
                           voice.id = model.model_id)
                         hosted_voices)
                  realtime
              in
              primary
              @ List.map
                  (fun (model : MC.model_info) ->
                    offer
                      ~model_id:("opencode/" ^ model.id)
                      ~name:model.name ~model
                      ~override:("opencode", hosted) ())
                  hosted_matched)
      SM.voice_engines
  in
  let custom =
    List.filter_map
      (fun (model : MC.model_info) ->
        if
          Hashtbl.mem offered_ids (model.provider_id ^ "/" ^ model.id)
          || realtime_config model = None
        then None
        else
          let config = Option.get (realtime_config model) in
          match
            List.find_opt
              (fun engine ->
                Some engine.SM.engine_id = string_field config "protocol")
              SM.voice_engines
          with
          | None -> None
          | Some engine ->
              let transports = resolve_transports engine (Some model) in
              if transports = [] then None
              else
                let methods =
                  if model.provider_id = "opencode" then [ "key"; "oauth" ]
                  else [ "key" ]
                in
                let connection =
                  find_connection env model.provider_id ~methods ()
                in
                let auth =
                  Option.value (string_field config "auth")
                    ~default:"ephemeral"
                in
                let has_endpoint =
                  model.provider_id = engine.SM.provider
                  || configured_base_url (Some model) <> None
                in
                let has_credential =
                  auth = "none" || configured_key (Some model) <> None
                  ||
                  match connection with
                  | Some connection ->
                      auth <> "direct"
                      || connection.method_name = "env"
                      || connection.method_name = "key"
                  | None -> false
                in
                Some
                  {
                    info =
                      {
                        SM.model = model.provider_id ^ "/" ^ model.id;
                        name = model.name;
                        engine;
                        provider = model.provider_id;
                        transports;
                        available = has_endpoint && has_credential;
                      };
                    connection;
                    model_info = Some model;
                    custom = true;
                  })
      realtime
  in
  let available_custom = List.filter (fun o -> o.info.available) custom in
  let unavailable_custom =
    List.filter (fun o -> not o.info.available) custom
  in
  available_custom @ built_ins @ unavailable_custom

(* ---------- Realtime.connect ---------- *)

let iso8601_of_ms ms =
  let seconds = float_of_int ms /. 1000. in
  let tm = Unix.gmtime seconds in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.000Z" (tm.tm_year + 1900)
    (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec

let realtime_error provider (error : Provider_transport.error) =
  (* REJECTED tags -> InvalidRequestError, else UnavailableError. *)
  match error.status with
  | Some (400 | 404 | 413 | 422) ->
      SM.Invalid_request { message = error.message; field = None }
  | _ ->
      SM.Unavailable { message = error.message; service = Some provider }

let realtime_post env ~route ~url ~secret ~body ~content_type ~headers =
  let auth =
    match secret with
    | Some secret when secret <> "" ->
        if route = "gemini-live" then
          Provider_transport.api_key ~header:"x-goog-api-key" secret
        else Provider_transport.api_key secret
    | _ -> Provider_transport.No_auth
  in
  let request =
    Provider_transport.make_request ~url ~body ~headers ~auth ~content_type ()
  in
  match env.http request with
  | Ok (_info, text) -> Ok text
  | Error error -> Error error

let direct_websocket env ~route ~url ~auth ~secret =
  let token =
    if auth = "none" then "" else Option.value secret ~default:""
  in
  if auth = "direct" && token = "" then
    Error
      (SM.Invalid_request
         {
           message = Printf.sprintf "%s direct auth requires an API key" route;
           field = None;
         })
  else
    Ok
      (Json.Object
         [
           ("type", Json.String "websocket");
           ("url", Json.String url);
           ("token", Json.String token);
           ( "expiresAt",
             Json.Number
               (string_of_int ((env.now_ms () + 3_600_000) / 1000)) );
         ])

let ws_url base =
  let base = trim_slashes base in
  if String.length base >= 5 && String.sub base 0 5 = "https" then
    "wss" ^ String.sub base 5 (String.length base - 5)
  else if String.length base >= 4 && String.sub base 0 4 = "http" then
    "ws" ^ String.sub base 4 (String.length base - 4)
  else base

let strip_version_suffix url =
  List.fold_left
    (fun url suffix ->
      let len = String.length url and slen = String.length suffix in
      if len >= slen && String.sub url (len - slen) slen = suffix then
        String.sub url 0 (len - slen)
      else url)
    url [ "/v1alpha"; "/v1beta" ]

let realtime_connect env ~(engine : SM.voice_engine) ~model ~session ~transport ~secret ~base_url
    ~headers ~auth =
  let transport_type =
    Option.value (string_field transport "type") ~default:""
  in
  if not (List.mem transport_type engine.SM.transports) then
    Error
      (SM.Invalid_request
         {
           message =
             Printf.sprintf "%s only supports %s transport" model
               (String.concat ", " engine.SM.transports);
           field = None;
         })
  else
    let session_json =
      let fields =
        match session with
        | Some (Json.Object fields) ->
            List.filter (fun (k, _) -> k <> "model") fields
        | _ -> []
      in
      Json.Object (fields @ [ ("model", Json.String model) ])
    in
    let invalid_response route =
      SM.Unavailable
        {
          message = Printf.sprintf "%s returned an invalid response" route;
          service = Some engine.SM.provider;
        }
    in
    let client_secret base body =
      match
        realtime_post env ~route:engine.SM.engine_id
          ~url:(join_url base "/realtime/client_secrets") ~secret
          ~body:(Json.to_string body) ~content_type:"application/json"
          ~headers
      with
      | Error error -> Error (realtime_error engine.SM.provider error)
      | Ok text -> (
          match Json.parse text with
          | Ok json -> (
              match
                (string_field json "value", float_field json "expires_at")
              with
              | Some value, Some expires ->
                  Ok
                    (Json.Object
                       [
                         ("type", Json.String "websocket");
                         ( "url",
                           Json.String
                             (ws_url base ^ "/realtime?model="
                             ^ url_encode model) );
                         ("token", Json.String value);
                         ( "expiresAt",
                           Json.Number
                             (string_of_int (int_of_float expires)) );
                       ])
              | _ -> Error (invalid_response engine.SM.engine_id))
          | Error _ -> Error (invalid_response engine.SM.engine_id))
    in
    match engine.SM.engine_id with
    | "openai-live" ->
        let base = Option.value base_url ~default:"https://api.openai.com/v1" in
        let body =
          Json.Object
            [ ("session", session_json); ("transport", transport) ]
        in
        (match
           realtime_post env ~route:"openai-live"
             ~url:(join_url base "/live/sessions") ~secret
             ~body:(Json.to_string body) ~content_type:"application/json"
             ~headers
         with
         | Error error -> Error (realtime_error engine.SM.provider error)
         | Ok text -> (
             match Json.parse text with
             | Ok json -> (
                 match
                   Option.bind (Json.find "transport" json) (fun t ->
                       string_field t "sdp")
                 with
                 | Some sdp ->
                     Ok
                       (Json.Object
                          [
                            ("type", Json.String "webrtc");
                            ("sdp", Json.String sdp);
                          ])
                 | None -> Error (invalid_response "openai-live"))
             | Error _ -> Error (invalid_response "openai-live")))
    | "openai-realtime" ->
        let base = Option.value base_url ~default:"https://api.openai.com/v1" in
        if transport_type = "websocket" then
          if auth <> "ephemeral" then
            direct_websocket env ~route:"openai-realtime"
              ~url:(ws_url base ^ "/realtime?model=" ^ url_encode model)
              ~auth ~secret
          else
            client_secret base
              (Json.Object
                 [
                   ( "expires_after",
                     Json.Object
                       [
                         ("anchor", Json.String "created_at");
                         ("seconds", Json.Number "60");
                       ] );
                   ("session", session_json);
                 ])
        else
          let sdp =
            Option.value (string_field transport "sdp") ~default:""
          in
          let boundary, body =
            multipart_body
              [ ("sdp", sdp); ("session", Json.to_string session_json) ]
              None
          in
          let query =
            match int_field transport "dcid" with
            | Some dcid -> "?dcid=" ^ string_of_int dcid
            | None -> ""
          in
          (match
             realtime_post env ~route:"openai-realtime"
               ~url:(join_url base "/realtime/calls" ^ query) ~secret ~body
               ~content_type:("multipart/form-data; boundary=" ^ boundary)
               ~headers
           with
           | Error error -> Error (realtime_error engine.SM.provider error)
           | Ok sdp ->
               Ok
                 (Json.Object
                    [
                      ("type", Json.String "webrtc");
                      ("sdp", Json.String sdp);
                    ]))
    | "xai-realtime" ->
        let base = Option.value base_url ~default:"https://api.x.ai/v1" in
        if auth <> "ephemeral" then
          direct_websocket env ~route:"xai-realtime"
            ~url:(ws_url base ^ "/realtime?model=" ^ url_encode model) ~auth
            ~secret
        else
          client_secret base
            (Json.Object
               [
                 ( "expires_after",
                   Json.Object [ ("seconds", Json.Number "60") ] );
               ])
    | "gemini-live" ->
        let base =
          Option.value base_url
            ~default:"https://generativelanguage.googleapis.com/v1beta"
        in
        let ws_base = strip_version_suffix (ws_url base) in
        let ws_path =
          "/ws/google.ai.generativelanguage.v1beta.GenerativeService.BidiGenerateContent"
        in
        if auth <> "ephemeral" then
          direct_websocket env ~route:"gemini-live" ~url:(ws_base ^ ws_path)
            ~auth ~secret
        else
          let now = env.now_ms () in
          let expires_at = now + 60_000 in
          let setup_fields =
            match session with
            | Some (Json.Object fields) ->
                List.filter (fun (k, _) -> k <> "model") fields
            | _ -> []
          in
          let body =
            Json.Object
              [
                ("uses", Json.Number "1");
                ( "expireTime",
                  Json.String (iso8601_of_ms (now + (30 * 60_000))) );
                ( "newSessionExpireTime",
                  Json.String (iso8601_of_ms expires_at) );
                ( "bidiGenerateContentSetup",
                  Json.Object
                    (setup_fields
                    @ [ ("model", Json.String ("models/" ^ model)) ]) );
              ]
          in
          (match
             realtime_post env ~route:"gemini-live"
               ~url:(join_url base "/auth_tokens") ~secret
               ~body:(Json.to_string body) ~content_type:"application/json"
               ~headers
           with
           | Error error -> Error (realtime_error engine.SM.provider error)
           | Ok text -> (
               match Json.parse text with
               | Ok json -> (
                   match string_field json "name" with
                   | Some name ->
                       Ok
                         (Json.Object
                            [
                              ("type", Json.String "websocket");
                              ( "url",
                                Json.String (ws_base ^ ws_path ^ "Constrained") );
                              ("token", Json.String name);
                              ( "expiresAt",
                                Json.Number
                                  (string_of_int (expires_at / 1000)) );
                            ])
                   | None -> Error (invalid_response "gemini-live"))
               | Error _ -> Error (invalid_response "gemini-live")))
    | _ ->
        Error
          (SM.Invalid_request
             {
               message =
                 Printf.sprintf "Unsupported voice engine: %s"
                   engine.SM.engine_id;
               field = None;
             })

(* ---------- voice session (voice.ts session) ---------- *)

let voice_connect env (offer_info : SM.voice_model) ~session ~transport =
  let offers = offered env in
  match
    List.find_opt (fun offer -> offer.info.model = offer_info.model) offers
  with
  | None ->
      Error
        (SM.Invalid_request
           {
             message =
               Printf.sprintf "Unsupported voice model: %s. This server lists %s."
                 offer_info.model
                 (match offers with
                  | [] -> "none"
                  | _ ->
                      String.concat ", "
                        (List.map (fun o -> o.info.model) offers));
             field = None;
           })
  | Some offer ->
      let engine = offer.info.engine in
      let base_url = configured_base_url offer.model_info in
      if offer.custom && offer.info.provider <> engine.SM.provider && base_url = None
      then
        Error
          (SM.Unavailable
             {
               service = Some offer.info.provider;
               message =
                 Printf.sprintf
                   "Voice model %s requires settings.baseURL on provider %s."
                   offer.info.model offer.info.provider;
             })
      else
        let auth =
          match Option.bind offer.model_info realtime_config with
          | Some config ->
              Option.value (string_field config "auth") ~default:"ephemeral"
          | None -> "ephemeral"
        in
        let model_headers =
          match Option.bind offer.model_info (fun m -> m.MC.headers) with
          | Some headers -> headers
          | None -> []
        in
        let access =
          if auth = "none" then
            Some (None, base_url, model_headers, auth)
          else
            let resolved =
              Option.bind offer.connection (connection_secret env)
            in
            let secret =
              match resolved with
              | Some _ as secret -> secret
              | None -> configured_key offer.model_info
            in
            (match secret with
             | None -> None
             | Some secret ->
                 if offer.info.provider <> "opencode" then
                   (* Non-console: key credentials only. *)
                   (match offer.connection with
                    | Some { method_name = "oauth"; _ }
                      when configured_key offer.model_info = None ->
                        None
                    | _ -> Some (Some secret, base_url, model_headers, auth))
                 else if base_url = None then None
                 else if
                   auth = "direct"
                   &&
                   match offer.connection with
                   | Some { method_name = "oauth"; _ } -> true
                   | _ -> false
                 then None
                 else
                   let headers =
                     match
                       Option.bind offer.connection connection_org_id
                     with
                     | Some org ->
                         ("x-opencode-org-id", org)
                         :: List.filter
                              (fun (k, _) -> k <> "x-opencode-org-id")
                              model_headers
                     | None -> model_headers
                   in
                   Some (Some secret, base_url, headers, auth))
        in
        (match access with
         | None ->
             Error
               (SM.Unavailable
                  {
                    service =
                      Some
                        (if offer.custom then offer.info.provider
                         else engine.SM.provider);
                    message =
                      (if offer.custom then
                         Printf.sprintf
                           "Voice needs an API key on the server for \
                            provider %s (or realtime.auth: \"none\" for \
                            keyless local endpoints)."
                           offer.info.provider
                       else if engine.SM.engine_id = "openai-live" then
                         SM.missing_live_key_message
                       else SM.missing_key_message engine.SM.provider);
                  })
         | Some (secret, base_url, headers, auth) ->
             let model =
               match offer.model_info with
               | Some model -> model.model_id
               | None -> offer.info.model
             in
             realtime_connect env ~engine ~model ~session ~transport ~secret
               ~base_url ~headers ~auth)

let voice_ops env : SM.voice_ops =
  {
    models = (fun () -> List.map (fun offer -> offer.info) (offered env));
    connect = voice_connect env;
  }

let configure env =
  SM.configure ~generate_ops:(generate_ops env) ~voice_ops:(voice_ops env) ()
