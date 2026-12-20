(* Compile-only stub for lib/models_catalog.ml: the
   provider_info surface lib/provider_plugins.ml compiles
   against (gateway matching, which connect never reaches). *)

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
