(* Identity sign-in, mirroring opencode (read as plain text only):
   - packages/schema/src/config/identity.ts (Oidc / Command config)
   - packages/core/src/identity.ts (token service, header filling,
     owns/invalidated, signIn method, command tokens)
   - packages/core/src/identity/oidc.ts (discovery with issuer
     validation, authorization code + PKCE over the loopback
     callback or a pasted redirect, token-endpoint client auth
     negotiated from the discovered metadata, refresh with
     RefreshRejected classification)
   Transport and clock are injected through Oauth_exec.env; the
   loopback listener and command spawn are real. No login happens
   until a caller drives authorize/token. *)

(* The method ID an oidc identity's credentials carry; see owns. *)
let method_id = "oidc"

(* The integration that holds an identity's credentials, in a
   namespace of its own. *)
let integration_id id = "identity:" ^ id

(* Renew this close to expiry, like MCP OAuth. *)
let refresh_ahead_ms = 30_000

(* How long a command's token without expires_at is used. *)
let command_ttl_ms = 5 * 60 * 1000
let command_timeout_ms = 60_000
let default_scope = "openid"
let unknown_lifetime_ms = 60 * 60 * 1000

type token_kind = Access | Id

type oidc = {
  name : string;
  issuer : string;
  client_id : string;
  client_secret : string option;
  scope : string option;
  token : token_kind option;
  callback_port : int option;
  redirect_uri : string option;
}

type command = { command_name : string; argv : string list }

type info = Oidc of oidc | Command of command

let name_of = function
  | Oidc identity -> identity.name
  | Command identity -> identity.command_name

(* --- config decoding (Config.Identity) --- *)

let string_field fields key =
  match List.assoc_opt key fields with
  | Some (Json.String text) -> Some text
  | _ -> None

let info_of_json = function
  | Json.Object fields -> (
      match string_field fields "type" with
      | Some "oidc" -> (
          match
            ( string_field fields "name",
              string_field fields "issuer",
              string_field fields "client_id" )
          with
          | Some name, Some issuer, Some client_id ->
              let token =
                match string_field fields "token" with
                | Some "id" -> Some Id
                | Some "access" -> Some Access
                | _ -> None
              in
              let callback_port =
                match List.assoc_opt "callback_port" fields with
                | Some value -> (
                    match Json.as_int value with
                    | Some port when port >= 1 && port <= 65535 -> Some port
                    | _ -> None)
                | None -> None
              in
              Some
                (Oidc
                   {
                     name;
                     issuer;
                     client_id;
                     client_secret = string_field fields "client_secret";
                     scope = string_field fields "scope";
                     token;
                     callback_port;
                     redirect_uri = string_field fields "redirect_uri";
                   })
          | _ -> None)
      | Some "command" -> (
          match
            (string_field fields "name", List.assoc_opt "command" fields)
          with
          | Some name, Some (Json.Array items) ->
              let argv =
                List.filter_map
                  (function Json.String text -> Some text | _ -> None)
                  items
              in
              if List.length argv = List.length items then
                Some (Command { command_name = name; argv })
              else None
          | _ -> None)
      | _ -> None)
  | _ -> None

(* Identities from every config document, a later document replacing
   an earlier one's identity of the same ID. Input is each document's
   "identities" object in entry order. *)
let configured documents =
  List.fold_left
    (fun acc document ->
      match document with
      | Json.Object fields ->
          List.fold_left
            (fun acc (id, value) ->
              match info_of_json value with
              | Some info ->
                  (id, info) :: List.remove_assoc id acc
              | None -> acc)
            acc fields
      | _ -> acc)
    [] documents
  |> List.rev

(* --- errors (Identity.NotFound / SignInRequired / Token) --- *)

type error =
  | Not_found of string
  | Sign_in_required of {
      identity : string;
      name : string;
      reason : string option;
    }
  | Token_error of { identity : string; name : string; detail : string }

let error_message = function
  | Not_found identity ->
      Printf.sprintf
        "Identity \"%s\" isn't defined. Add it to \"identities\" in your \
         config."
        identity
  | Sign_in_required { name; reason; _ } ->
      Printf.sprintf "%sSign in to %s in /connect."
        (match reason with Some reason -> reason ^ ". " | None -> "")
        name
  | Token_error { name; detail; _ } ->
      Printf.sprintf "Could not get a token for %s: %s" name detail

(* --- header placeholders --- *)

(* The identities header values reference as {identity:<id>}. *)
let referenced headers =
  let found = ref [] in
  let scan value =
    let n = String.length value in
    let rec loop i =
      if i + 11 <= n && String.sub value i 10 = "{identity:" then
        match String.index_from_opt value (i + 10) '}' with
        | Some close when close > i + 10 ->
            let id = String.sub value (i + 10) (close - i - 10) in
            if not (List.mem id !found) then found := id :: !found;
            loop (close + 1)
        | _ -> loop (i + 1)
      else if i < n then loop (i + 1)
    in
    loop 0
  in
  List.iter (fun (_, value) -> scan value) headers;
  List.rev !found

let fill_value tokens value =
  let buf = Buffer.create (String.length value) in
  let n = String.length value in
  let rec loop i =
    if i < n then
      if i + 11 <= n && String.sub value i 10 = "{identity:" then
        match String.index_from_opt value (i + 10) '}' with
        | Some close when close > i + 10 ->
            let id = String.sub value (i + 10) (close - i - 10) in
            Buffer.add_string buf
              (Option.value ~default:"" (List.assoc_opt id tokens));
            loop (close + 1)
        | _ ->
            Buffer.add_char buf value.[i];
            loop (i + 1)
      else begin
        Buffer.add_char buf value.[i];
        loop (i + 1)
      end
  in
  loop 0;
  Buffer.contents buf

(* Sends token as the bearer token, replacing any Authorization
   header in headers. *)
let bearer headers token =
  List.filter
    (fun (key, _) -> String.lowercase_ascii key <> "authorization")
    headers
  @ [ ("Authorization", "Bearer " ^ token) ]

(* What a request to a provider that names identity sends. *)
let request_headers ~identity ~token ~headers ~filled =
  if List.mem identity (referenced headers) then filled
  else bearer filled token

(* --- credential ownership --- *)

let strip_trailing_slashes text =
  let rec loop n =
    if n > 0 && text.[n - 1] = '/' then loop (n - 1) else n
  in
  String.sub text 0 (loop (String.length text))

let metadata_string metadata key =
  match metadata with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Json.String text) -> Some text
      | _ -> None)
  | None -> None

(* Whether a credential is a sign-in for this identity: made by its
   OAuth method for the same issuer and client. *)
let owns (identity : oidc) = function
  | Credential.OAuth { method_id = mid; metadata; _ } ->
      mid = method_id
      &&
      (match metadata_string metadata "issuer" with
       | Some issuer ->
           strip_trailing_slashes issuer
           = strip_trailing_slashes identity.issuer
           && metadata_string metadata "client_id" = Some identity.client_id
       | None -> false)
  | Credential.Key _ | Credential.External _ -> false

(* The credential a refused refresh leaves: still selected, so no
   other account takes over, but unusable. *)
let invalidated = function
  | Credential.OAuth ({ metadata; _ } as oauth) ->
      let fields =
        List.remove_assoc "rejected"
          (Option.value ~default:[] metadata)
      in
      Credential.OAuth
        {
          oauth with
          access = "";
          refresh = "";
          expires = 0;
          metadata = Some (fields @ [ ("rejected", Json.Bool true) ]);
        }
  | other -> other

let rejected = function
  | Credential.OAuth { metadata = Some fields; _ } ->
      List.assoc_opt "rejected" fields = Some (Json.Bool true)
  | _ -> false

(* --- JWT claims (not verified) --- *)

type claims = {
  exp : float option;
  email : string option;
  preferred_username : string option;
  claim_name : string option;
}

let claims jwt =
  match String.split_on_char '.' jwt with
  | _ :: payload :: _ -> (
      match Json.parse (Oauth_exec.base64url_decode payload) with
          | Ok (Json.Object fields) ->
              Some
                {
                  exp =
                    (match List.assoc_opt "exp" fields with
                     | Some value -> Json.as_float value
                     | None -> None);
                  email = string_field fields "email";
                  preferred_username =
                    string_field fields "preferred_username";
                  claim_name = string_field fields "name";
                }
          | _ -> None)
  | _ -> None

(* The exp claim of a JWT in milliseconds, or None. *)
let expiry jwt =
  match claims jwt with
  | Some { exp = Some exp; _ } -> Some (int_of_float (exp *. 1000.))
  | _ -> None

(* --- the sign-in an integration offers (Identity.signIn) --- *)

type sign_in = {
  sign_in_method_id : string;
  sign_in_label : string;
  identity_integration_id : string;
  identity_name : string;
  required : (string * string) option; (* status, message *)
}

let sign_in ~id ~identity ~required =
  {
    sign_in_method_id = "identity:" ^ id;
    sign_in_label = "Sign in with " ^ identity.name;
    identity_integration_id = integration_id id;
    identity_name = identity.name;
    required =
      (if required then
         Some ("needs_auth", "Sign in with " ^ identity.name)
       else None);
  }

(* A sign-in that can't be used shows as needing a new one. *)
let sign_in_status (identity : oidc) credential =
  match credential with
  | Credential.OAuth _ when owns identity credential ->
      if rejected credential then
        Some ("needs_auth", "The sign-in expired")
      else if
        identity.token = Some Id
        &&
        match credential with
        | Credential.OAuth { metadata; _ } ->
            metadata_string metadata "idToken" = None
        | _ -> true
      then
        Some ("needs_auth", "The identity provider returned no ID token")
      else None
  | _ ->
      Some
        ( "needs_auth",
          "The saved sign-in is for a different identity provider" )

let sign_in_label (identity : oidc) credential =
  let person =
    match credential with
    | Credential.OAuth { metadata; _ } -> (
        match metadata_string metadata "idToken" with
        | Some id_token -> claims id_token
        | None -> None)
    | _ -> None
  in
  let who =
    match person with
    | Some person -> (
        match person.email with
        | Some _ as who -> who
        | None -> (
            match person.preferred_username with
            | Some _ as who -> who
            | None -> person.claim_name))
    | None -> None
  in
  match who with
  | Some who -> who ^ " · " ^ identity.name
  | None -> identity.name

(* --- discovery (McpOAuth.discoverMetadata over the issuer) --- *)

type metadata = Mcp_remote.server_metadata

(* Candidates are tried in order until one answers with usable
   metadata. A document that names another issuer is not skipped
   for the next candidate: discoverMetadata throws the SDK's
   IssuerMismatchError (forgiving only a trailing slash, see
   Mcp_remote.validate_metadata_issuer), so a code or refresh
   token is never sent to an endpoint a different issuer
   advertised. 推定: a candidate that answers without usable
   metadata (non-2xx, unparseable, missing endpoints) is passed
   over for the next well-known spelling, as the fixture's 404 on
   oauth-authorization-server before openid-configuration
   requires; only exhausting every candidate is the
   "No OpenID configuration" failure oidc.ts reports when
   discovery returns nothing. *)
let discover env (identity : oidc) =
  let urls = Mcp_remote.authorization_server_metadata_urls identity.issuer in
  let rec loop = function
    | [] ->
        Error
          (Printf.sprintf "No OpenID configuration found for %s at %s"
             identity.name identity.issuer)
    | url :: rest -> (
        match
          env.Oauth_exec.transport
            {
              Oauth_exec.meth = "GET";
              url;
              headers = [ ("Accept", "application/json") ];
              body = "";
            }
        with
        | Ok response when response.Oauth_exec.status >= 200
                           && response.Oauth_exec.status < 300 -> (
            match Json.parse response.Oauth_exec.body with
            | Ok json -> (
                match Mcp_remote.decode_server_metadata json with
                | Some metadata
                  when metadata.Mcp_remote.authorization_endpoint <> None
                       && metadata.Mcp_remote.token_endpoint <> None -> (
                    match
                      Mcp_remote.validate_metadata_issuer
                        ~expected:identity.issuer metadata
                    with
                    | Ok () -> Ok metadata
                    | Error _ as error -> error)
                | _ -> loop rest)
            | Error _ -> loop rest)
        | _ -> loop rest)
  in
  loop urls

(* --- token response -> credential (oidc.ts toCredential) --- *)

type tokens = {
  access_token : string;
  refresh_token : string option;
  id_token : string option;
  expires_in : int option;
  scope : string option;
}

let decode_tokens body =
  match Json.parse body with
  | Ok (Json.Object fields) -> (
      match string_field fields "access_token" with
      | Some access_token ->
          Ok
            {
              access_token;
              refresh_token = string_field fields "refresh_token";
              id_token = string_field fields "id_token";
              expires_in =
                (match List.assoc_opt "expires_in" fields with
                 | Some value -> Json.as_int value
                 | None -> None);
              scope = string_field fields "scope";
            }
      | None -> Error "OAuth token response did not include an access_token")
  | _ -> Error "OAuth token response was not an object"

let to_credential ~now_ms ~(identity : oidc) ~tokens ~previous =
  let previous_id =
    match previous with
    | Some (Credential.OAuth { metadata; _ }) ->
        metadata_string metadata "idToken"
    | _ -> None
  in
  let reusable =
    match previous_id with
    | Some id_token when Option.value ~default:0 (expiry id_token) > now_ms
      ->
        Some id_token
    | _ -> None
  in
  let id_token =
    match tokens.id_token with Some _ as token -> token | None -> reusable
  in
  let refresh =
    match tokens.refresh_token with
    | Some refresh -> refresh
    | None -> (
        match previous with
        | Some (Credential.OAuth { refresh; _ }) -> refresh
        | _ -> "")
  in
  (* Without a lifetime, a JWT access token's own expiry applies. An
     opaque token is renewed hourly while there is a refresh token,
     and otherwise sent until the gateway refuses it. *)
  let access =
    match tokens.expires_in with
    | Some seconds when seconds <> 0 -> now_ms + (seconds * 1000)
    | _ -> (
        match expiry tokens.access_token with
        | Some expires -> expires
        | None -> if refresh <> "" then now_ms + unknown_lifetime_ms else 0)
  in
  let id_expires =
    match (identity.token, id_token) with
    | Some Id, Some id_token -> Option.value ~default:0 (expiry id_token)
    | _ -> 0
  in
  let expires =
    if access <> 0 && id_expires <> 0 then min access id_expires
    else if access <> 0 then access
    else id_expires
  in
  Credential.OAuth
    {
      method_id;
      access = tokens.access_token;
      refresh;
      expires;
      metadata =
        Some
          ([ ("issuer", Json.String identity.issuer);
             ("client_id", Json.String identity.client_id) ]
          @ (match tokens.scope with
             | Some scope -> [ ("scope", Json.String scope) ]
             | None -> [])
          @ match id_token with
            | Some id_token -> [ ("idToken", Json.String id_token) ]
            | None -> []);
    }

(* --- refresh (oidc.ts refresh) --- *)

type refresh_error =
  | Refresh_rejected of string
  | Refresh_failed of string

let refresh_error_message = function
  | Refresh_rejected message | Refresh_failed message -> message

(* RefreshRejected classification (oidc.ts rejections): an
   OAuthError whose code is invalid_grant, invalid_client or
   unauthorized_client; Mcp_remote.refresh_rejected is the same
   set mcp/oauth.ts uses. Any other error -- including the
   server_error an unparseable body parses to -- is a transient
   Refresh_failed. *)
let rejections = [ "invalid_grant"; "invalid_client"; "unauthorized_client" ]

(* One token request, exchange or refresh: the grant fields plus
   client authentication negotiated from the discovered metadata
   (Mcp_remote.token_client_auth). The identity client is static
   (oidc.ts client(): client_id and the configured secret, no
   registered method), so with a secret basic wins when the
   server advertises it, and without one the request is "none"
   with client_id only. *)
let post_token env ~url ~metadata (identity : oidc) fields =
  let auth_headers, auth_fields =
    Mcp_remote.token_client_auth
      ~supported:metadata.Mcp_remote.token_endpoint_auth_methods_supported
      ~registered_method:None ~client_id:identity.client_id
      ~client_secret:identity.client_secret
  in
  env.Oauth_exec.transport
    {
      Oauth_exec.meth = "POST";
      url;
      headers =
        [ ("Content-Type", "application/x-www-form-urlencoded");
          ("Accept", "application/json") ]
        @ auth_headers;
      body = Mcp_remote.form_encode (fields @ auth_fields);
    }

let refresh env (identity : oidc) current =
  if not (owns identity current) then
    Error
      (Refresh_failed
         (Printf.sprintf
            "The credential wasn't issued by %s for this client"
            identity.issuer))
  else
    match current with
    | Credential.OAuth { refresh = refresh_token; _ } ->
        if refresh_token = "" then
          Error (Refresh_rejected "no refresh token")
        else
          (match discover env identity with
           | Error message -> Error (Refresh_failed message)
           | Ok metadata -> (
               let url =
                 Option.value ~default:""
                   metadata.Mcp_remote.token_endpoint
               in
               let fields =
                 [ ("grant_type", "refresh_token");
                   ("refresh_token", refresh_token);
                   ( "scope",
                     Option.value ~default:default_scope identity.scope ) ]
               in
               match post_token env ~url ~metadata identity fields with
               | Error message -> Error (Refresh_failed message)
               | Ok response
                 when response.Oauth_exec.status >= 200
                      && response.Oauth_exec.status < 300 -> (
                   match decode_tokens response.Oauth_exec.body with
                   | Error message -> Error (Refresh_failed message)
                   | Ok tokens ->
                       let renewed =
                         to_credential ~now_ms:(env.Oauth_exec.now_ms ())
                           ~identity ~tokens ~previous:(Some current)
                       in
                       let has_id =
                         match renewed with
                         | Credential.OAuth { metadata; _ } ->
                             metadata_string metadata "idToken" <> None
                         | _ -> false
                       in
                       if identity.token = Some Id && not has_id then
                         Error
                           (Refresh_rejected
                              "the refresh returned no ID token and the \
                               previous one expired")
                       else Ok renewed)
               | Ok response ->
                   let error =
                     Mcp_remote.parse_oauth_error response.Oauth_exec.body
                   in
                   if List.mem error.Mcp_remote.code rejections then
                     Error (Refresh_rejected error.Mcp_remote.message)
                   else Error (Refresh_failed error.Mcp_remote.message)))
    | _ -> Error (Refresh_rejected "no refresh token")

(* --- authorize (oidc.ts authorize) --- *)

(* The redirect URI must reach this sign-in's listener. Returns
   (host, port, path). *)
let loopback_redirect (identity : oidc) =
  match identity.redirect_uri with
  | None -> Ok None
  | Some redirect_uri ->
      let invalid reason =
        Error
          (Printf.sprintf "Invalid redirect_uri for %s: %s %s" identity.name
             redirect_uri reason)
      in
      (match Mcp_remote.parse_url redirect_uri with
       | None -> invalid "isn't an http:// URL"
       | Some parts ->
           if parts.Mcp_remote.scheme <> "http" then
             invalid "isn't an http:// URL"
           else
             let host, port =
               match String.rindex_opt parts.Mcp_remote.authority ':' with
               | Some i ->
                   ( String.sub parts.Mcp_remote.authority 0 i,
                     int_of_string_opt
                       (String.sub parts.Mcp_remote.authority (i + 1)
                          (String.length parts.Mcp_remote.authority - i - 1))
                   )
               | None -> (parts.Mcp_remote.authority, None)
             in
             if host <> "127.0.0.1" && host <> "localhost" then
               invalid "isn't on 127.0.0.1 or localhost"
             else
               match port with
               | None -> invalid "names no port"
               | Some port ->
                   if
                     identity.callback_port <> None
                     && identity.callback_port <> Some port
                   then
                     invalid
                       (Printf.sprintf "doesn't use callback_port %d"
                          (Option.value ~default:0 identity.callback_port))
                   else
                     Ok
                       (Some
                          ( host,
                            port,
                            if parts.Mcp_remote.path = "" then "/"
                            else parts.Mcp_remote.path )))

let authorize env ~id ~(identity : oidc) =
  let name = identity.name in
  match discover env identity with
  | Error _ as error -> error
  | Ok metadata -> (
      match loopback_redirect identity with
      | Error _ as error -> error
      | Ok redirect -> (
          let path =
            match redirect with Some (_, _, path) -> path | None -> "/callback"
          in
          let state = Mcp_remote.new_state () in
          let verifier = Mcp_remote.new_code_verifier () in
          let listen_port =
            match identity.callback_port with
            | Some port -> port
            | None -> (
                match redirect with Some (_, port, _) -> port | None -> 0)
          in
          match
            Oauth_exec.listen_loopback ~host:"127.0.0.1" ~port:listen_port
              ~in_use:
                (Some
                   (fun port ->
                     Printf.sprintf
                       "Port %d for the %s sign-in callback is in use" port
                       name))
          with
          | Error _ as error -> error
          | Ok server ->
              let port = server.Oauth_exec.port in
              (match redirect with
               | Some (_, redirect_port, _) when redirect_port <> port ->
                   Oauth_exec.close_loopback server;
                   Error
                     (Printf.sprintf
                        "The %s sign-in callback listens on %d, not %d" name
                        port redirect_port)
               | _ ->
                   let redirect_uri =
                     match identity.redirect_uri with
                     | Some uri -> uri
                     | None ->
                         Printf.sprintf "http://127.0.0.1:%d%s" port path
                   in
                   let endpoint =
                     Option.value ~default:""
                       metadata.Mcp_remote.authorization_endpoint
                   in
                   let url =
                     Mcp_remote.authorization_url ~endpoint
                       ~client_id:identity.client_id ~redirect_uri
                       ~scope:
                         (Some
                            (Option.value ~default:default_scope
                               identity.scope))
                       ~state ~verifier ~resource:None
                   in
                   (* Google issues a refresh token only with access_type. *)
                   let url =
                     match
                       Mcp_remote.prepare_authorization_url
                         ~server_url:identity.issuer url
                     with
                     | Ok url -> url
                     | Error _ -> url
                   in
                   let received :
                       (string * string option
                        * (int -> string -> string -> unit) option,
                        string)
                       result
                       option
                       ref =
                     ref None
                   in
                   let handle request =
                     if request.Oauth_exec.path <> path then
                       request.Oauth_exec.respond 404 "text/plain"
                         "Not found"
                     else
                       let params = request.Oauth_exec.params in
                       let param key = List.assoc_opt key params in
                       (* Prefetches/reloads without OAuth parameters keep
                          waiting. *)
                       if
                         param "state" = None && param "code" = None
                         && param "error" = None
                       then
                         request.Oauth_exec.respond 400 "text/html"
                           (Oauth_exec.page_error (Some name)
                              "Missing authorization code")
                       else if param "state" <> Some state then
                         request.Oauth_exec.respond 400 "text/html"
                           (Oauth_exec.page_error (Some name)
                              "This link belongs to a different sign-in")
                       else
                         let fail reason cancelled =
                           if !received = None then
                             received := Some (Error reason);
                           request.Oauth_exec.respond 400 "text/html"
                             (if cancelled then
                                Oauth_exec.page_cancelled (Some name)
                              else Oauth_exec.page_error (Some name) reason)
                         in
                         let error =
                           match param "error_description" with
                           | Some _ as error -> error
                           | None -> param "error"
                         in
                         match error with
                         | Some error ->
                             fail error (param "error" = Some "access_denied")
                         | None -> (
                             match param "code" with
                             | None | Some "" ->
                                 fail "Missing authorization code" false
                             | Some code ->
                                 if !received <> None then
                                   request.Oauth_exec.respond 409
                                     "text/plain"
                                     "OAuth callback already received"
                                 else
                                   received :=
                                     Some
                                       (Ok
                                          ( code,
                                            param "iss",
                                            Some request.Oauth_exec.respond )))
                   in
                   let exchange code iss =
                     let issuer_ok =
                       match iss with
                       | Some iss ->
                           strip_trailing_slashes iss
                           = strip_trailing_slashes
                               (Option.value ~default:identity.issuer
                                  metadata.Mcp_remote.issuer)
                       | None -> true
                     in
                     if not issuer_ok then
                       Error "Authorization response issuer mismatch"
                     else
                       let url =
                         Option.value ~default:""
                           metadata.Mcp_remote.token_endpoint
                       in
                       let fields =
                         [ ("grant_type", "authorization_code");
                           ("code", code);
                           ("redirect_uri", redirect_uri);
                           ("code_verifier", verifier) ]
                       in
                       (match post_token env ~url ~metadata identity fields with
                        | Error _ as error -> error
                        | Ok response
                          when response.Oauth_exec.status >= 200
                               && response.Oauth_exec.status < 300 -> (
                            match decode_tokens response.Oauth_exec.body with
                            | Error _ as error -> error
                            | Ok tokens ->
                                Ok
                                  ( None,
                                    to_credential
                                      ~now_ms:(env.Oauth_exec.now_ms ())
                                      ~identity ~tokens ~previous:None ))
                        | Ok response ->
                            Error
                              (Mcp_remote.parse_oauth_error
                                 response.Oauth_exec.body)
                                .Mcp_remote.message)
                   in
                   let poll () =
                     let rec drain () =
                       match Oauth_exec.poll_loopback server with
                       | Some request ->
                           handle request;
                           drain ()
                       | None -> ()
                     in
                     drain ();
                     match !received with
                     | None -> None
                     | Some (Error message) ->
                         Oauth_exec.close_loopback server;
                         Some (Oauth_exec.Failed message)
                     | Some (Ok (code, iss, respond)) -> (
                         match exchange code iss with
                         | Ok (label, value) ->
                             (match respond with
                              | Some respond ->
                                  respond 200 "text/html"
                                    (Oauth_exec.page_success (Some name))
                              | None -> ());
                             Oauth_exec.close_loopback server;
                             Some (Oauth_exec.Settled (label, value))
                         | Error message ->
                             (match respond with
                              | Some respond ->
                                  respond 400 "text/html"
                                    (Oauth_exec.page_error (Some name) message)
                              | None -> ());
                             Oauth_exec.close_loopback server;
                             Some (Oauth_exec.Failed message))
                   in
                   let submit text =
                     match Oauth_exec.pasted ~state text with
                     | Error _ as error -> error
                     | Ok (`Provider_error (params, error)) ->
                         if !received = None then
                           received :=
                             Some
                               (Error
                                  (Option.value ~default:error
                                     (match
                                        List.assoc_opt "error_description"
                                          params
                                      with
                                      | Some _ as value -> value
                                      | None ->
                                          List.assoc_opt "error" params)));
                         Ok ()
                     | Ok (`Code (params, code)) ->
                         if !received = None then
                           received :=
                             Some
                               (Ok (code, List.assoc_opt "iss" params, None));
                         Ok ()
                   in
                   ignore id;
                   Ok
                     (Oauth_exec.authorization ~paste:true ~url
                        ~instructions:
                          (Printf.sprintf
                             "Sign in to %s in your browser. This window \
                              will close automatically. If the browser shows \
                              an error instead, cancel here and contact your \
                              administrator."
                             name)
                        ~poll ~submit
                        ~cancel:(fun () -> Oauth_exec.close_loopback server)
                        ()))))

(* --- command identity (identity.ts command) --- *)

(* A command prints a bare token, or JSON with token and an optional
   expires_at in ISO 8601 or Unix seconds. An expires_at that is
   neither comes back as NaN (None here with the flag set). *)
type command_output = { token : string; expires : int option; bad_expiry : bool }

let parse_iso8601_ms text =
  (* YYYY-MM-DD[T ]HH:MM:SS(.fff)?(Z|+HH:MM|-HH:MM)? *)
  try
    let int_at start len = int_of_string (String.sub text start len) in
    if String.length text < 19 then None
    else
      let year = int_at 0 4 and month = int_at 5 2 and day = int_at 8 2 in
      let hour = int_at 11 2 and minute = int_at 14 2 in
      let second = int_at 17 2 in
      let rest =
        String.sub text 19 (String.length text - 19)
      in
      let fraction_ms, rest =
        if String.length rest > 0 && rest.[0] = '.' then
          let digits = ref 0 in
          while
            1 + !digits < String.length rest
            && rest.[1 + !digits] >= '0' && rest.[1 + !digits] <= '9'
          do
            incr digits
          done;
          let frac =
            String.sub rest 1 !digits
          in
          let padded = frac ^ String.make (max 0 (3 - String.length frac)) '0' in
          ( int_of_string (String.sub padded 0 3),
            String.sub rest (1 + !digits)
              (String.length rest - 1 - !digits) )
        else (0, rest)
      in
      let offset_ms =
        match rest with
        | "" | "Z" | "z" -> 0
        | _ when String.length rest >= 3
                 && (rest.[0] = '+' || rest.[0] = '-') ->
            let sign = if rest.[0] = '-' then -1 else 1 in
            let body =
              String.concat "" (String.split_on_char ':' (String.sub rest 1 (String.length rest - 1)))
            in
            let hours = int_of_string (String.sub body 0 2) in
            let minutes =
              if String.length body >= 4 then
                int_of_string (String.sub body 2 2)
              else 0
            in
            sign * ((hours * 60 + minutes) * 60 * 1000)
        | _ -> raise Exit
      in
      (* Days since epoch (Howard Hinnant's algorithm). *)
      let y = if month <= 2 then year - 1 else year in
      let era = (if y >= 0 then y else y - 399) / 400 in
      let yoe = y - (era * 400) in
      let mp = (month + 9) mod 12 in
      let doy = ((153 * mp + 2) / 5) + day - 1 in
      let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
      let days = (era * 146097) + doe - 719468 in
      Some
        ((((days * 24 + hour) * 60 + minute) * 60 + second) * 1000
         + fraction_ms - offset_ms)
  with _ -> None

let parse_output stdout =
  let text = String.trim stdout in
  if text = "" then None
  else if text.[0] <> '{' then
    Some { token = text; expires = None; bad_expiry = false }
  else
    match Json.parse text with
    | Ok (Json.Object fields) -> (
        match string_field fields "token" with
        | Some token when token <> "" -> (
            match List.assoc_opt "expires_at" fields with
            | None -> Some { token; expires = None; bad_expiry = false }
            | Some value -> (
                match Json.as_float value with
                | Some seconds ->
                    if Float.is_finite seconds then
                      Some
                        {
                          token;
                          expires = Some (int_of_float (seconds *. 1000.));
                          bad_expiry = false;
                        }
                    else Some { token; expires = None; bad_expiry = true }
                | None -> (
                    match value with
                    | Json.String at -> (
                        match parse_iso8601_ms at with
                        | Some expires ->
                            Some { token; expires = Some expires; bad_expiry = false }
                        | None ->
                            Some { token; expires = None; bad_expiry = true })
                    | _ -> Some { token; expires = None; bad_expiry = true })))
        | _ -> None)
    | _ -> None

(* Run argv with stdin ignored, capturing stdout up to the cap.
   Returns (exit_code, stdout, truncated) or Error on start failure /
   timeout. Its output can hold secrets, so callers report only the
   status. *)
let run_command ~timeout_ms argv =
  match argv with
  | [] -> Error ()
  | program :: _ -> (
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      match Unix.fork () with
      | 0 ->
          let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
          Unix.dup2 devnull Unix.stdin;
          Unix.dup2 stdout_write Unix.stdout;
          Unix.close stdout_read;
          Unix.close stdout_write;
          Unix.close devnull;
          (try Unix.execvp program (Array.of_list argv) with _ -> ());
          exit 127
      | pid ->
          Unix.close stdout_write;
          Unix.set_nonblock stdout_read;
          let buf = Buffer.create 4096 in
          let chunk = Bytes.create 8192 in
          let deadline =
            Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.)
          in
          let truncated = ref false in
          let rec loop () =
            match Unix.select [ stdout_read ] [] [] 0.05 with
            | [ _ ], _, _ -> (
                match Unix.read stdout_read chunk 0 (Bytes.length chunk) with
                | 0 -> `Eof
                | count ->
                    if Buffer.length buf + count > 1024 * 1024 then
                      truncated := true
                    else Buffer.add_subbytes buf chunk 0 count;
                    loop ()
                | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ())
            | _ ->
                if Unix.gettimeofday () > deadline then `Timeout else loop ()
          in
          (match loop () with
           | `Timeout ->
               (try Unix.kill pid Sys.sigkill with _ -> ());
               ignore (Unix.waitpid [] pid);
               Unix.close stdout_read;
               Error ()
           | `Eof ->
               Unix.close stdout_read;
               let _, status = Unix.waitpid [] pid in
               let exit_code =
                 match status with
                 | Unix.WEXITED code -> code
                 | Unix.WSIGNALED signal -> 128 + signal
                 | Unix.WSTOPPED signal -> 128 + signal
               in
               Ok (exit_code, Buffer.contents buf, !truncated)))

type service = {
  get : string -> info option;
  token : string -> (string, error) result;
  headers :
    (string * string) list option -> ((string * string) list option, error) result;
}

(* credentials: latest saved credential for an integration id.
   save: persist a renewed/invalidated credential value. *)
let create_service env ~identities ~credentials ~save =
  let cache :
      (string, string * string * int) Hashtbl.t =
    Hashtbl.create 4
  in
  let get id = List.assoc_opt id identities in
  let oidc_token id (identity : oidc) =
    let sign_in reason =
      Error (Sign_in_required { identity = id; name = identity.name; reason })
    in
    match credentials (integration_id id) with
    | Some (Credential.OAuth _ as saved) ->
        if not (owns identity saved) then
          sign_in
            (Some "The saved sign-in is for a different identity provider")
        else
          let due current now =
            Credential.expiring ~margin_ms:refresh_ahead_ms ~now_ms:now
              current
            ||
            identity.token = Some Id
            &&
            match current with
            | Credential.OAuth { metadata; _ } -> (
                match metadata_string metadata "idToken" with
                | Some id_token ->
                    Option.value ~default:0 (expiry id_token)
                    <= now + refresh_ahead_ms
                | None -> false)
            | _ -> false
          in
          let now = env.Oauth_exec.now_ms () in
          let value_result =
            if due saved now && not (rejected saved) then
              match refresh env identity saved with
              | Ok renewed -> (
                  match save ~integration_id:(integration_id id) renewed with
                  | Ok () -> Ok renewed
                  | Error message ->
                      Error
                        (Token_error
                           {
                             identity = id;
                             name = identity.name;
                             detail =
                               "saving the renewed credential failed: "
                               ^ message;
                           }))
              | Error (Refresh_rejected _) -> (
                  let invalid = invalidated saved in
                  match save ~integration_id:(integration_id id) invalid with
                  | Ok () -> Ok invalid
                  | Error message ->
                      Error
                        (Token_error
                           {
                             identity = id;
                             name = identity.name;
                             detail =
                               "saving the invalidated credential failed: "
                               ^ message;
                           }))
              | Error (Refresh_failed message) ->
                  Error
                    (Token_error
                       {
                         identity = id;
                         name = identity.name;
                         detail = "renewing the token failed: " ^ message;
                       })
            else Ok saved
          in
          (match value_result with
           | Error _ as error -> error
           | Ok value ->
               if not (owns identity value) then sign_in None
               else if rejected value then
                 sign_in (Some "The sign-in expired")
               else if identity.token <> Some Id then
                 (match value with
                  | Credential.OAuth { access; _ } -> Ok access
                  | _ -> sign_in None)
               else
                 let id_token =
                   match value with
                   | Credential.OAuth { metadata; _ } ->
                       metadata_string metadata "idToken"
                   | _ -> None
                 in
                 (match id_token with
                  | None | Some "" ->
                      sign_in
                        (Some "The identity provider returned no ID token")
                  | Some id_token ->
                      if
                        Option.value ~default:0 (expiry id_token)
                        <= env.Oauth_exec.now_ms ()
                      then sign_in (Some "The ID token expired")
                      else Ok id_token))
    | _ -> sign_in None
  in
  let command_token id (identity : command) =
    let key = String.concat "\000" identity.argv in
    let now = env.Oauth_exec.now_ms () in
    match Hashtbl.find_opt cache id with
    | Some (cached_command, token, expires)
      when cached_command = key && expires > now + refresh_ahead_ms ->
        Ok token
    | _ ->
        let fail detail =
          Error
            (Token_error
               { identity = id; name = identity.command_name; detail })
        in
        (match identity.argv with
         | [] -> fail "the command is empty"
         | _ -> (
             match run_command ~timeout_ms:command_timeout_ms identity.argv with
             | Error () ->
                 fail
                   "the command failed to start or did not finish within \
                    60 seconds"
             | Ok (exit_code, stdout, truncated) ->
                 if exit_code <> 0 then
                   fail
                     (Printf.sprintf "the command exited with status %d"
                        exit_code)
                 else if truncated then
                   fail "the command printed more than 1 MiB"
                 else
                   (match parse_output stdout with
                    | None -> fail "the command printed no token"
                    | Some output ->
                        if output.bad_expiry then
                          fail
                            "the command printed an expires_at that is \
                             neither ISO 8601 nor Unix seconds"
                        else
                          let ran = env.Oauth_exec.now_ms () in
                          (match output.expires with
                           | Some expires when expires <= ran ->
                               fail
                                 "the command printed a token that has \
                                  already expired"
                           | _ ->
                               let expires =
                                 Option.value
                                   ~default:(ran + command_ttl_ms)
                                   output.expires
                               in
                               Hashtbl.replace cache id
                                 (key, output.token, expires);
                               Ok output.token))))
  in
  let token id =
    match get id with
    | None -> Error (Not_found id)
    | Some (Command identity) -> command_token id identity
    | Some (Oidc identity) -> oidc_token id identity
  in
  let headers = function
    | None -> Ok None
    | Some headers ->
        let ids = referenced headers in
        if ids = [] then Ok (Some headers)
        else
          let rec collect acc = function
            | [] -> Ok (List.rev acc)
            | id :: rest -> (
                match token id with
                | Ok value -> collect ((id, value) :: acc) rest
                | Error _ as error -> error)
          in
          (match collect [] ids with
           | Error _ as error -> error
           | Ok tokens ->
               Ok
                 (Some
                    (List.map
                       (fun (key, value) -> (key, fill_value tokens value))
                       headers)))
  in
  { get; token; headers }
