(* Test stub for Models_catalog: only the surface
   Provider_plugins.Attribution touches, extracted verbatim
   from lib/models_catalog.ml (activation + provider_info).
   The full module pulls the catalog decode/overlay machinery
   and dune deps absent from the oracle build. *)

type activation = Auto | Enabled | Disabled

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
