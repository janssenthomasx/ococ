(* Stub of lib/auth_models.ml: only the connection surface
   connect_exec and the Connect stub use. *)

type status = { message : string; url : string option }

type credential_connection = {
  id : string;
  label : string;
  method_name : string;
  status : status option;
  identity : string option;
}

type env_connection = { name : string; status : status option }

type connection =
  | Credential_connection of credential_connection
  | Env_connection of env_connection
