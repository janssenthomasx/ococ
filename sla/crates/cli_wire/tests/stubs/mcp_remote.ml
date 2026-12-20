type challenge = { resource_metadata_url : string option; scope : string option }

type auth_provider = {
  token : unit -> string option;
  on_unauthorized : challenge -> (unit, string) result;
}
