(* Identity service stub: real decision logic, scripted host
   effects (refresh outcomes, command runs) via refs the harness
   seeds. Mirrors lib/identity.ml semantics for the paths the
   differential exercises. *)

let method_id = "oidc"
let integration_id id = "identity:" ^ id
let refresh_ahead_ms = 30_000
let command_ttl_ms = 5 * 60 * 1000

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

let bearer_headers headers token =
  List.filter
    (fun (key, _) -> String.lowercase_ascii key <> "authorization")
    headers
  @ [ ("Authorization", "Bearer " ^ token) ]

let request_headers ~identity ~token ~headers ~filled =
  if List.mem identity (referenced headers) then filled
  else bearer_headers headers token

(* --- credential ownership --- *)

let strip_trailing_slashes text =
  let rec loop n = if n > 0 && text.[n - 1] = '/' then loop (n - 1) else n in
  String.sub text 0 (loop (String.length text))

let metadata_string metadata key =
  match metadata with
  | Some fields -> (
      match List.assoc_opt key fields with
      | Some (Json.String text) -> Some text
      | _ -> None)
  | None -> None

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

let invalidated = function
  | Credential.OAuth ({ metadata; _ } as oauth) ->
      let fields =
        List.remove_assoc "rejected" (Option.value ~default:[] metadata)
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

(* --- JWT claims --- *)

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
              preferred_username = string_field fields "preferred_username";
              claim_name = string_field fields "name";
            }
      | _ -> None)
  | _ -> None

let expiry jwt =
  match claims jwt with
  | Some { exp = Some exp; _ } -> Some (int_of_float (exp *. 1000.))
  | _ -> None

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
  | Some who -> who ^ " \xc2\xb7 " ^ identity.name
  | None -> identity.name

(* --- scripted host effects --- *)

type refresh_error =
  | Refresh_rejected of string
  | Refresh_failed of string

let refresh_queue :
    (Credential.value, refresh_error) result list ref =
  ref []

let refresh _env id _identity _saved =
  Trace.add ("refresh|" ^ id);
  match !refresh_queue with
  | [] -> Error (Refresh_failed "no refresh script")
  | outcome :: rest ->
      refresh_queue := rest;
      outcome

type command_run =
  | Run_ok of int * string * bool
  | Run_start_failed

let command_runs : (string * command_run) list ref = ref []

let run_command argv =
  let key = String.concat "\000" argv in
  match List.assoc_opt key !command_runs with
  | Some (Run_ok (code, stdout, truncated)) -> Ok (code, stdout, truncated)
  | _ -> Error ()

(* --- command output parsing --- *)

type command_output = { token : string; expires : int option; bad_expiry : bool }

let parse_iso8601_ms text =
  try
    let int_at start len = int_of_string (String.sub text start len) in
    if String.length text < 19 then None
    else
      let year = int_at 0 4 and month = int_at 5 2 and day = int_at 8 2 in
      let hour = int_at 11 2 and minute = int_at 14 2 in
      let second = int_at 17 2 in
      let rest = String.sub text 19 (String.length text - 19) in
      let fraction_ms, rest =
        if String.length rest > 0 && rest.[0] = '.' then
          let digits = ref 0 in
          while
            1 + !digits < String.length rest
            && rest.[1 + !digits] >= '0'
            && rest.[1 + !digits] <= '9'
          do
            incr digits
          done;
          let frac = String.sub rest 1 !digits in
          let padded =
            frac ^ String.make (max 0 (3 - String.length frac)) '0'
          in
          ( int_of_string (String.sub padded 0 3),
            String.sub rest (1 + !digits)
              (String.length rest - 1 - !digits) )
        else (0, rest)
      in
      let offset_ms =
        match rest with
        | "" | "Z" | "z" -> 0
        | _ when String.length rest >= 3 && (rest.[0] = '+' || rest.[0] = '-')
          ->
            let sign = if rest.[0] = '-' then -1 else 1 in
            let body =
              String.concat ""
                (String.split_on_char ':'
                   (String.sub rest 1 (String.length rest - 1)))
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
                            Some
                              { token; expires = Some expires; bad_expiry = false }
                        | None ->
                            Some { token; expires = None; bad_expiry = true })
                    | _ -> Some { token; expires = None; bad_expiry = true })))
        | _ -> None)
    | _ -> None

(* --- service --- *)

type service = {
  get : string -> info option;
  token : string -> (string, error) result;
  headers :
    (string * string) list option ->
    ((string * string) list option, error) result;
  cache_expires : string -> int;
}

let create_service env ~identities ~credentials ~save =
  Trace.add ("identity.service|" ^ string_of_int (List.length identities));
  let cache : (string, string * string * int) Hashtbl.t = Hashtbl.create 4 in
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
            Credential.expiring ~margin_ms:refresh_ahead_ms ~now_ms:now current
            || identity.token = Some Id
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
              match refresh env id identity saved with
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
             Trace.add ("run_command|" ^ id);
             match run_command identity.argv with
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
                                 Option.value ~default:(ran + command_ttl_ms)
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
  let cache_expires id =
    match Hashtbl.find_opt cache id with
    | Some (_, _, expires) -> expires
    | None -> 0
  in
  { get; token; headers; cache_expires }
