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



type service = {
  token : string -> (string, string) result;
  headers : (string * string) list option -> ((string * string) list option, string) result;
}

let token_script : (string * (string, string) result) list ref = ref []
let headers_script : ((string * string) list option, string) result ref = ref (Ok None)

let create_service _env ~identities:_ ~credentials:_ ~save:_ =
  {
    token =
      (fun id ->
        match List.assoc_opt id !token_script with
        | Some r -> r
        | None -> Error "unknown identity");
    headers = (fun _ -> !headers_script);
  }
