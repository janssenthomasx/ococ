type model_ref = { provider_id : string; id : string }
type connection =
  | Credential_connection of { id : string; label : string; method_name : string; status : string option; identity : string option }
  | Env_connection of { name : string; status : string option }
type integration = { id : string; name : string; connections : connection list }
type format = Default | Json
let connections ~store:_ ~integration_id:_ ~env_names:_ ~getenv:_ ?shared:_ () = []
let integration_of_store ~store:_ ~id ~name ~env_names:_ ~getenv:_ ~shared:_ () = { id; name; connections=[] }
let auth_list_output ~format:_ _integrations = ""
let models_output _models = ""
