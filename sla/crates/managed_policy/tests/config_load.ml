(* Minimal extract of lib/config_load.ml for the managed_policy
   differential oracle: the entry type, verbatim (lines 18-32). *)
type entry =
  | Document of { path : string option; info : Config.t }
  | Directory of string
  | Integration of {
      integration_id : string;
      organization : string option;
      info : Config.t;
    }
  | Wellknown of { integration_id : string; info : Config.t }
