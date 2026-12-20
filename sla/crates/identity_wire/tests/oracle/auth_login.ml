type form_field = { fname : string }
type method_ =
  | Key_method of { label : string option; form : form_field list option }
  | OAuth_method of {
      id : string;
      label : string;
      form : form_field list option;
    }
  | Command_method of { id : string; label : string; command : string list }
  | External_method of {
      id : string;
      label : string;
      form : form_field list option;
    }
  | Env_method of { names : string list }

