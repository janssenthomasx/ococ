(* Verbatim extraction of Auth_login.form_field + constructor
   from lib/auth_login.ml (the only Auth_login surface
   lib/mcp.ml uses). *)
type form_field = {
  key : string;
  field_type : string; (* string|number|integer|boolean|multiselect|external *)
  title : string option;
  description : string option;
  required : bool;
  hidden : bool;
  when_ : (string * string * Json.t) list; (* key, "eq"|"neq", value *)
  format : string option; (* email|uri|date|date-time *)
  min_length : int option;
  max_length : int option;
  pattern : string option;
  minimum : float option;
  maximum : float option;
  min_items : int option;
  max_items : int option;
  options : (string * string) list; (* value, label *)
  option_descriptions : (string * string) list; (* value, description *)
  placeholder : string option;
  custom : bool;
  default : Json.t option;
  url : string option; (* external fields *)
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
