type status = { message : string; url : string option }
(* Connection.Status: status is always the literal "needs_auth". *)

type connection =
  | Credential_connection of {
      id : string;
      label : string;
      method_name : string; (* "key" | "oauth" | "external" *)
      status : status option;
      identity : string option;
    }
  | Env_connection of { name : string; status : status option }

type integration = {
  id : string;
  name : string;
  connections : connection list;
}

type format = Default | Json

let format_of_string = function
  | "default" -> Ok Default
  | "json" -> Ok Json
  | other -> Error ("Invalid format: " ^ other)

(* resolveConnections: shared sign-in credentials first, then own
   credentials, each group reversed from store order, then present
   environment variables in method order. Shared sign-ins join with
   the integration segment; own credentials and env are here. *)
type shared_group = {
  identity_name : string;
  shared_integration_id : string;
  status_of : Credential.value -> status option;
}

