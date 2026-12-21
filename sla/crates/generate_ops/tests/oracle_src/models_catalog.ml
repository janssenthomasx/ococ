(* Models_catalog types generate_ops reads (verbatim type
   shapes from lib/models_catalog.ml; catalog construction is
   the caller's, fed through env). *)
type activation = Auto | Enabled | Disabled
type cost = {
  tier_size : int option;
  input : float;
  output : float;
  cache_read : float;
  cache_write : float;
}
type capabilities = {
  tools : bool;
  input : string list;
  output : string list;
  temperature : bool option;
  reasoning_updates : bool option;
  reasoning_block_binding : bool option;
  tools_async : bool option;
  tools_freeform : string list option;
  tools_updates : string list;
  system_updates : bool option;
}
type variant = {
  id : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
}
type model_info = {
  id : string;
  model_id : string;
  provider_id : string;
  canonical : string option;
  type_ : string;
  family : string option;
  name : string;
  package : string option;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  capabilities : capabilities;
  variants : variant list;
  released : float;
  cost : cost list;
  status : string;
  enabled : bool;
  speed : (string * string * bool) option;
  promotion : (float * string) option;
  limit_context : int;
  limit_input : int option;
  limit_output : int;
}
type provider_info = {
  id : string;
  canonical : string option;
  integration_id : string option;
  name : string;
  activation : activation;
  package : string;
  settings : Json.t option;
  headers : (string * string) list option;
  body : Json.t option;
  identity : string option;
}
type snapshot = {
  provider : provider_info;
  models : model_info list;
  environment : string list;
}
type catalog = snapshot list
