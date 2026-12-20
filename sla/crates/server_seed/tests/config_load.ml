(* Stub Config_load: entry type only (verbatim from
   lib/config_load.ml). *)

type entry =
  | Document of { path : string option; info : Config.t }
  | Directory of string
  | Integration of {
      integration_id : string;
      organization : string option;
      info : Config.t;
    }
  | Wellknown of { integration_id : string; info : Config.t }
