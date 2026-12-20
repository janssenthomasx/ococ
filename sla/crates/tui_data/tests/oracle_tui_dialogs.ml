type usage_row = {
  usage_value : string;
  usage_title : string;
  usage_category : string option;
  usage_description : string option;
  usage_footer : string option;
  usage_footer_danger : bool;
  usage_footer_selected_only : bool;
}
let usage_row ~value ~title ?category ?description ?footer
    ?(footer_danger = false) ?(footer_selected_only = false) () =
  {
    usage_value = value;
    usage_title = title;
    usage_category = category;
    usage_description = description;
    usage_footer = footer;
    usage_footer_danger = footer_danger;
    usage_footer_selected_only = footer_selected_only;
  }
type usage_view =
  | Usage_signed_out_view
  | Usage_loading_view
  | Usage_lines_view of string list
  | Usage_limits_view of { description : string; rows : usage_row list }
