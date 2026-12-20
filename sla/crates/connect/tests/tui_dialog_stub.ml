(* Mirror stub for lib/tui_dialog.ml: the item/state
   shapes, make_item/create defaults, group_order and the
   visible_options semantics reachable from connect
   (create-time states, filter always ""), carrying the
   same surface as the SLA mirror in connect.sla (G281).
   The fuzzy-filter branch needs a non-empty filter,
   which connect never sets. *)

type kind = Commands | Model | Agent | Sessions

type item = {
  value : string;
  title : string;
  description : string option;
  search_description : string option;
  footer : string option;
  search_footer : string option;
  category : string option;
  search_text : string;
  current : bool;
  disabled : bool;
  suggested : bool;
  footer_danger : bool;
  footer_selected_only : bool;
  details : string list;
  detail : string option;
  gutter : string option;
  footer_warning : bool;
  row_bg : Tui_theme.color option;
  row_fg : Tui_theme.color option;
}

let make_item ?description ?search_description ?footer ?search_footer ?category
    ?(search_text = "") ?(current = false) ?(disabled = false)
    ?(suggested = false) ?(footer_danger = false)
    ?(footer_selected_only = false) ?(details = []) ?detail ?gutter
    ?(footer_warning = false) ?row_bg ?row_fg ~value ~title () =
  {
    value;
    title;
    description;
    search_description;
    footer;
    search_footer;
    category;
    search_text;
    current;
    disabled;
    suggested;
    footer_danger;
    footer_selected_only;
    details;
    detail;
    gutter;
    footer_warning;
    row_bg;
    row_fg;
  }

type size = Medium | Large | Xlarge

let dialog_width = function Medium -> 60 | Large -> 88 | Xlarge -> 116

let dialog_inset = 3

type state = {
  kind : kind;
  title : string;
  title_placeholder : string;
  options : item list;
  filter : string;
  selected : int;
  current : string option;
  flat : bool;
  filter_threshold : float;
  size : size;
  footer_actions : (string * string) list;
  footer_secondary : int;
  navigated : bool;
  scroll_offset : int;
  scroll_reveal : bool;
  description : string option;
  search_in_title : bool;
  render_filter : bool;
  empty_view : string option;
  no_match_view : string option;
  empty_error : bool;
  skip_filter : bool;
  buttons : string list;
  footer_text : string option;
  hide_list : bool;
  centered : bool;
  fit : bool;
  new_designs : bool;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let group_order items =
  let order = ref [] in
  let table : (string, item list ref) Hashtbl.t = Hashtbl.create 64 in
  List.iter
    (fun (item : item) ->
      let category = Option.value item.category ~default:"" in
      match Hashtbl.find_opt table category with
      | Some items -> items := item :: !items
      | None ->
          order := category :: !order;
          Hashtbl.add table category (ref [ item ]))
    items;
  List.rev !order
  |> List.concat_map (fun category -> List.rev !(Hashtbl.find table category))

let create ?(flat = false) ?(filter_threshold = 0.0) ?current ?(size = Medium)
    ?(footer_actions = []) ?(footer_secondary = 0) ?description
    ?(search_in_title = false) ?(render_filter = true) ?empty_view
    ?no_match_view ?(empty_error = false) ?(skip_filter = false)
    ?(buttons = []) ?footer_text ?(hide_list = false) ?(centered = false)
    ?(fit = false) ?(new_designs = true) ?(theme = Tui_theme.default)
    ?(color_enabled = true) ~kind ~title ~title_placeholder options =
  let selected =
    match current with
    | None -> 0
    | Some value -> (
        let rec find index = function
          | [] -> 0
          | item :: rest ->
              if item.value = value then index else find (index + 1) rest
        in
        find 0 (group_order (List.filter (fun item -> not item.disabled) options)))
  in
  {
    kind;
    title;
    title_placeholder;
    options;
    filter = "";
    selected;
    current;
    flat;
    filter_threshold;
    size;
    footer_actions;
    footer_secondary;
    navigated = false;
    scroll_offset = 0;
    scroll_reveal = true;
    description;
    search_in_title;
    render_filter;
    empty_view;
    no_match_view;
    empty_error;
    skip_filter;
    buttons;
    footer_text;
    hide_list;
    centered;
    fit;
    new_designs;
    theme;
    color_enabled;
  }

let is_setting_option item =
  String.length item.value > 8 && String.sub item.value 0 8 = "setting:"

let visible_options (state : state) =
  let enabled = List.filter (fun item -> not item.disabled) state.options in
  let ordered items =
    if state.flat && state.filter <> "" then items else group_order items
  in
  if state.skip_filter || not state.render_filter then ordered enabled
  else if state.filter = "" then
    ordered
      (match state.kind with
       | Commands ->
           let rank item =
             match item.value with
             | "session.list" -> 0
             | "session.new" -> 1
             | "model.list" -> 2
             | "provider.connect" -> 3
             | "opencode.settings" -> 4
             | _ -> 5
           in
           let suggested =
             enabled
             |> List.filter (fun item -> item.suggested)
             |> List.stable_sort (fun a b -> compare (rank a) (rank b))
             |> List.map (fun item ->
                    {
                      item with
                      value = "suggested:" ^ item.value;
                      category = Some "Suggested";
                    })
           in
           suggested
           @ List.filter
               (fun item ->
                 (not (is_setting_option item))
                 && not
                      (item.category = Some "Session"
                      && String.length item.value > 8
                      && String.sub item.value 0 8 = "session:"))
               enabled
       | Model | Agent | Sessions -> enabled)
  else ordered enabled
