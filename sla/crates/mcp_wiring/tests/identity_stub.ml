(* Identity stub: info / error / service surface with the real
   name_of / error_message / integration_id text. The service
   itself is built by the oracle driver with scripted token
   queues (and mirrored by the SLA harness). *)

type oidc = {
  name : string;
  issuer : string;
  client_id : string;
  client_secret : string option;
  scope : string option;
  token : string option;
  callback_port : int option;
  redirect_uri : string option;
}

type command = { command_name : string; argv : string list }

type info = Oidc of oidc | Command of command

let name_of = function
  | Oidc identity -> identity.name
  | Command identity -> identity.command_name

let integration_id id = "identity:" ^ id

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

type service = {
  get : string -> info option;
  token : string -> (string, error) result;
  headers :
    (string * string) list option ->
    ((string * string) list option, error) result;
}
