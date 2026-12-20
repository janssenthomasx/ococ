(* Verbatim extraction of the subscription_models-reachable
   closure of lib/models_catalog.ml: the record types plus
   empty_provider / empty_model. The real module pulls in
   Service and the whole catalog machinery, which
   subscription_models never reaches (TODO(G252)). *)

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
  (* capabilities.reasoning.updates: catalog api.capabilities.
     effort_updates (only a tested true turns it on) or config
     compatibility.supportsEffortUpdates, which may also turn it
     off. None keeps the protocol's model-id detection. *)
  reasoning_updates : bool option;
  (* capabilities.reasoning.blockBinding: config compatibility
     supportsThinkingBlockBinding. None keeps Claude >= 5.1
     model-id detection (claude-model.ts). *)
  reasoning_block_binding : bool option;
  (* capabilities.tools.async: catalog tools.async or config
     compatibility.supportsAsyncTools. None keeps model-id
     detection (gpt-6). *)
  tools_async : bool option;
  (* capabilities.tools.freeform: catalog api.capabilities.tools.
     freeform formats (models-dev.ts route freeform, known formats
     only), or config capabilities.freeform. None/empty: freeform
     tools go out as JSON tools. *)
  tools_freeform : string list option;
  (* capabilities.tools.updates: bundled ai catalog
     (providers/catalog/{anthropic,openai,opencode}.json) kinds
     add/remove/replace; core models.dev does not read it. *)
  tools_updates : string list;
  (* capabilities.systemUpdates: models.dev
     api.capabilities.system_updates === true, or config
     compatibility.supportsSystemUpdates (may turn off). None
     keeps protocol model-id detection. *)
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
  (* experimental.speed (schema/model.ts Speed): base model id, speed
     name, faster flag. *)
  speed : (string * string * bool) option;
  (* experimental.promotion (schema/model.ts Promotion): factor and
     the UTC day it runs until. *)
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

let empty_provider id =
  {
    id;
    canonical = None;
    integration_id = None;
    name = id;
    activation = Auto;
    package = "";
    settings = None;
    headers = None;
    body = None;
    identity = None;
  }

(* Model.Info.default in packages/schema/src/model.ts. *)
let empty_model provider_id id =
  {
    id;
    model_id = id;
    provider_id;
    canonical = None;
    type_ = "chat";
    family = None;
    name = id;
    package = None;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      { tools = true; input = [ "text"; "image" ]; output = [ "text" ]; temperature = None; reasoning_updates = None; reasoning_block_binding = None; tools_async = None; tools_freeform = None; tools_updates = []; system_updates = None };
    variants = [];
    released = 0.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 200_000;
    limit_input = None;
    limit_output = 32_000;
  }

