(* Auth_login stub: only the form_field record mcp_wiring's
   form_field_json renders (and Mcp.form_request carries). *)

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

let field ?title ?description ?(required = false) ?(hidden = false)
    ?(when_ = []) ?format ?min_length ?max_length ?pattern ?minimum ?maximum
    ?min_items ?max_items ?(options = []) ?(custom = false) ?default ?url
    ~key ~field_type () =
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
    option_descriptions = [];
    placeholder = None;
    custom;
    default;
    url;
  }
