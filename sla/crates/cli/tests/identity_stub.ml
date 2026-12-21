type error = Not_found of string | Sign_in_required of { identity : string; name : string; reason : string option } | Token_error of { identity : string; name : string; detail : string }
let error_message = function
  | Not_found identity -> Printf.sprintf "Identity \"%s\" isn't defined. Add it to \"identities\" in your config." identity
  | Sign_in_required { name; reason; _ } -> Printf.sprintf "%sSign in to %s in /connect." (match reason with Some r->r^". "|None->"") name
  | Token_error { name; detail; _ } -> Printf.sprintf "Could not get a token for %s: %s" name detail
type info = { id : string; name : string }
type service = { get : string -> info option; token : string -> (string, error) result; headers : (string*string) list option -> ((string*string) list option, error) result }

type oidc = { id : string }
type t = Oidc of oidc
let authorize _env ~id:_ ~identity:_ : (Oauth_exec.authorization, string) result = Error ""
let integration_id id = id
