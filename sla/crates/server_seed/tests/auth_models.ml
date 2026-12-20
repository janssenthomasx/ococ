(* Stub Auth_models: types Server_seed touches (verbatim from
   lib/auth_models.ml). *)

type status = { message : string; url : string option }

type connection =
  | Credential_connection of {
      id : string;
      label : string;
      method_name : string;
      status : status option;
      identity : string option;
    }
  | Env_connection of { name : string; status : status option }

type integration = {
  id : string;
  name : string;
  connections : connection list;
}
