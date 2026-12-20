type entry =
  | Document of { path : string; info : Config.t }
  | Directory of string
  | Integration of {
      integration_id : string;
      organization : string option;
      info : Config.t;
    }
  | Wellknown of { integration_id : string; info : Config.t }
