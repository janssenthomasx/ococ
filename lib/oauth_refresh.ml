(* OAuth refresh and external credential resolution, mirroring
   opencode: packages/core/src/credential.ts (expiring, refresh lock,
   stale re-check, changed-meanwhile discard, empty-token Updated
   event), packages/core/src/integration.ts connection.resolve
   (non-OAuth values returned as-is; OAuth refreshed only when a
   refresh implementation exists and the token is expiring; failures
   wrapped in AuthorizationError), and the token-endpoint shape of
   plugin/provider/chatgpt.ts (form grant_type=refresh_token,
   invalid_grant replaced by the provider's reconnect message, other
   failures "Request failed: <status>", expires_in default 3600).
   External credentials carry no token: the provider fetches one
   itself (e.g. Azure CLI, cached until five minutes before expiry). *)

let expiring = Credential.expiring

let default_margin_ms = 5 * 60 * 1000
let refresh_timeout_ms = 30_000

type error = Authorization_error of string

let error_message = function Authorization_error message -> message

(* --- Refresh lock: credential-refresh:<id> file lock (flock) plus an
   in-process pending registry. Synchronous OCaml cannot join a
   running refresh the way Effect fibers do, so a re-entrant call for
   the same id reports the in-progress refresh instead of sharing it;
   separate processes still serialize on the file lock. --- *)

let pending : (string, unit) Hashtbl.t = Hashtbl.create 8

let lock_filename id =
  let sanitize c =
    match c with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> c
    | _ -> '_'
  in
  "credential-refresh-" ^ String.map sanitize id ^ ".lock"

let with_file_lock lock_dir id f =
  match lock_dir with
  | None -> f ()
  | Some dir ->
      let path = Filename.concat dir (lock_filename id) in
      let fd = Unix.openfile path [ Unix.O_CLOEXEC; Unix.O_CREAT; Unix.O_RDWR ] 0o600 in
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          Unix.lockf fd Unix.F_LOCK 0;
          Fun.protect
            ~finally:(fun () -> Unix.lockf fd Unix.F_ULOCK 0)
            f)

type outcome =
  | Refreshed of Credential.value
  | Already_refreshed of Credential.value
  | Discarded_changed of Credential.value
  | Gone

let outcome_value = function
  | Refreshed value | Already_refreshed value | Discarded_changed value ->
      Some value
  | Gone -> None

(* Credential.refresh: re-read under the lock, skip when not stale,
   discard the result when the row changed while refreshing, save
   otherwise, and notify when a renewal leaves no token at all.
   Resolves Gone when the credential is missing or not OAuth. *)
let refresh store ?lock_dir ?(timeout_ms = refresh_timeout_ms)
    ?(now_ms = fun () -> int_of_float (Unix.gettimeofday () *. 1000.))
    ?(on_updated = fun ~integration_id:_ ~credential_id:_ -> ()) ~id ~stale
    ~refresh () =
  if Hashtbl.mem pending id then
    Error (Authorization_error "credential refresh already in progress")
  else begin
    Hashtbl.replace pending id ();
    Fun.protect
      ~finally:(fun () -> Hashtbl.remove pending id)
      (fun () ->
        with_file_lock lock_dir id (fun () ->
            let current_entry = Credential.get store id in
            match current_entry with
            | None -> Ok Gone
            | Some entry -> (
                match entry.Credential.value with
                | Credential.Key _ | Credential.External _ -> Ok Gone
                | Credential.OAuth
                    {
                      access = current_access;
                      refresh = current_refresh;
                      _;
                    } as current ->
                    if not (stale current (now_ms ())) then
                      Ok (Already_refreshed current)
                    else
                      let started = now_ms () in
                      let refreshed = refresh current in
                      match refreshed with
                      | Error message ->
                          Error (Authorization_error message)
                      | Ok value ->
                          if now_ms () - started > timeout_ms then
                            Error
                              (Authorization_error
                                 (Printf.sprintf
                                    "credential refresh timed out after %d \
                                     seconds"
                                    (timeout_ms / 1000)))
                          else
                            let latest_entry = Credential.get store id in
                            match latest_entry with
                            | None -> Ok Gone
                            | Some latest -> (
                                match latest.Credential.value with
                                | Credential.Key _
                                | Credential.External _ ->
                                    Ok Gone
                                | Credential.OAuth
                                    {
                                      access = latest_access;
                                      refresh = latest_refresh;
                                      _;
                                    } as latest_value ->
                                    if
                                      latest_access <> current_access
                                      || latest_refresh <> current_refresh
                                    then Ok (Discarded_changed latest_value)
                                    else begin
                                      ignore
                                        (Credential.update store id ~value ());
                                      (match value with
                                      | Credential.OAuth
                                          { access = ""; refresh = ""; _ }
                                        when current_access <> ""
                                             || current_refresh <> "" ->
                                          on_updated
                                            ~integration_id:
                                              entry.integration_id
                                            ~credential_id:id
                                      | _ -> ());
                                      Ok (Refreshed value)
                                    end))))
  end

(* --- Token endpoint (mockable transport) --- *)

type token_response = {
  access_token : string;
  refresh_token : string;
  expires_in : int option;
  scope : string option;
}

let parse_token_response body =
  match Json.parse body with
  | Error _ -> Error "token response is not valid JSON"
  | Ok json -> (
      let string_field name =
        match Json.find name json with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      match (string_field "access_token", string_field "refresh_token") with
      | Some access_token, Some refresh_token ->
          Ok
            {
              access_token;
              refresh_token;
              expires_in =
                (match Json.find "expires_in" json with
                | Some value -> Json.as_int value
                | None -> None);
              scope = string_field "scope";
            }
      | _ -> Error "token response is missing access_token or refresh_token")

let is_invalid_grant body =
  match Json.parse body with
  | Ok json -> Json.find "error" json = Some (Json.String "invalid_grant")
  | Error _ -> false

let form_encode pairs =
  let encode text =
    let buffer = Buffer.create (String.length text) in
    String.iter
      (fun c ->
        match c with
        | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' ->
            Buffer.add_char buffer c
        | ' ' -> Buffer.add_char buffer '+'
        | c -> Printf.bprintf buffer "%%%02X" (Char.code c))
      text;
    Buffer.contents buffer
  in
  pairs
  |> List.map (fun (name, value) -> encode name ^ "=" ^ encode value)
  |> String.concat "&"

type token_request = {
  url : string;
  content_type : string;
  body : string;
}

(* chatgpt.ts refresh(): form body grant_type/client_id/refresh_token
   (+resource when the provider uses one). *)
let refresh_request ~url ~client_id ?resource current =
  match current with
  | Credential.OAuth { refresh = refresh_token; _ } ->
      Ok
        {
          url;
          content_type = "application/x-www-form-urlencoded";
          body =
            form_encode
              ([
                 ("grant_type", "refresh_token");
                 ("client_id", client_id);
                 ("refresh_token", refresh_token);
               ]
              @
              match resource with
              | Some resource -> [ ("resource", resource) ]
              | None -> []);
        }
  | _ -> Error "credential is not an OAuth credential"

let apply_token_response ~now_ms current tokens =
  match current with
  | Credential.OAuth { method_id; metadata; _ } ->
      let metadata =
        match (metadata, tokens.scope) with
        | fields_opt, Some scope ->
            let fields = Option.value fields_opt ~default:[] in
            let scopes =
              String.split_on_char ' ' scope
              |> List.filter (fun part -> part <> "")
              |> List.map (fun part -> Json.String part)
            in
            Some
              (List.filter (fun (name, _) -> name <> "scopes") fields
              @ [ ("scopes", Json.Array scopes) ])
        | _ -> metadata
      in
      Credential.OAuth
        {
          method_id;
          refresh = tokens.refresh_token;
          access = tokens.access_token;
          expires = now_ms + (Option.value tokens.expires_in ~default:3600 * 1000);
          metadata;
        }
  | other -> other

(* [send] is the mockable transport: request -> (status, body). *)
let refresh_via_endpoint ~url ~client_id ?resource ?rejected_message ~send
    ~now_ms current =
  match refresh_request ~url ~client_id ?resource current with
  | Error message -> Error message
  | Ok request -> (
      match send request with
      | Error message -> Error message
      | Ok (status, body) ->
          if status >= 200 && status < 300 then
            match parse_token_response body with
            | Ok tokens -> Ok (apply_token_response ~now_ms current tokens)
            | Error message -> Error message
          else if is_invalid_grant body then
            Error
              (Option.value rejected_message
                 ~default:(Printf.sprintf "Request failed: %d" status))
          else Error (Printf.sprintf "Request failed: %d" status))

(* --- External credential token fetch with expiry cache (azure.ts:
   reuse while more than five minutes remain) --- *)

type external_token = { access : string; expires : int }

type external_provider = {
  method_id : string;
  fetch : Credential.metadata option -> (external_token, string) result;
  cache : (string, external_token) Hashtbl.t;
}

let external_provider ~method_id ~fetch =
  { method_id; fetch; cache = Hashtbl.create 4 }

let external_token provider ?(scope = "") ~now_ms metadata =
  match Hashtbl.find_opt provider.cache scope with
  | Some cached when cached.expires - now_ms > default_margin_ms -> Ok cached
  | _ -> (
      match provider.fetch metadata with
      | Error message -> Error (Authorization_error message)
      | Ok token ->
          if token.expires <= 0 then
            Error
              (Authorization_error
                 "external provider returned an invalid token expiration")
          else begin
            Hashtbl.replace provider.cache scope token;
            Ok token
          end)

(* --- connection.resolve --- *)

(* Returns the usable credential value: key/external as stored,
   OAuth refreshed only when expiring and a refresh implementation
   exists. External token fetching stays with the provider plugin;
   [external_token] above is its cache helper. *)
let resolve store ?lock_dir ?now_ms ~id ~refresh_impl () =
  match Credential.get store id with
  | None -> Ok None
  | Some entry -> (
      match entry.Credential.value with
      | Credential.OAuth _ as value -> (
          let now =
            match now_ms with
            | Some now_ms -> now_ms ()
            | None -> int_of_float (Unix.gettimeofday () *. 1000.)
          in
          match refresh_impl with
          | Some refresh_fn when expiring ~now_ms:now value -> (
              match
                refresh store ?lock_dir ~id ~stale:(fun value now -> expiring ~now_ms:now value)
                  ~refresh:refresh_fn ()
              with
              | Ok outcome -> Ok (outcome_value outcome)
              | Error error -> Error error)
          | _ -> Ok (Some value))
      | value -> Ok (Some value))
