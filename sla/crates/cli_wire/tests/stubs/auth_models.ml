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

type shared_group = {
  identity_name : string;
  shared_integration_id : string;
  status_of : Credential.value -> status option;
}
