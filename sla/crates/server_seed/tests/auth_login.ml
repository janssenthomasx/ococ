(* Stub Auth_login: types Server_seed touches (verbatim shapes
   from lib/auth_login.ml). *)

type form_field = {
  key : string;
  field_type : string;
  title : string option;
  description : string option;
  required : bool;
  hidden : bool;
  when_ : (string * string * Json.t) list;
  format : string option;
  min_length : int option;
  max_length : int option;
  pattern : string option;
  minimum : float option;
  maximum : float option;
  min_items : int option;
  max_items : int option;
  options : (string * string) list;
  option_descriptions : (string * string) list;
  placeholder : string option;
  custom : bool;
  default : Json.t option;
  url : string option;
}

let form_field ?title ?description ?(required = false) ?(hidden = false)
    ?(when_ = []) ?format ?min_length ?max_length ?pattern ?minimum ?maximum
    ?min_items ?max_items ?(options = []) ?(option_descriptions = [])
    ?placeholder ?(custom = false) ?default ?url
    ~key field_type =
  {
    key;
    field_type;
    title;
    description;
    required;
    hidden;
    when_;
    format;
    min_length;
    max_length;
    pattern;
    minimum;
    maximum;
    min_items;
    max_items;
    options;
    option_descriptions;
    placeholder;
    custom;
    default;
    url;
  }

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

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : method_ list;
  connections : Auth_models.connection list;
  experimental_status : Auth_models.status option;
}
