(* Face of lib/tui_dialog.ml: verbatim kind/item/make_item/
   size/dialog_width/dialog_inset/state/group_order/create
   and the key type -- the surface tui_screens uses. *)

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
  footer_danger : bool; (* footerColor = feedback error (usage limits) *)
  footer_selected_only : bool; (* usage model rows: footer on selected only *)
  details : string list; (* muted lines under the row *)
  detail : string option; (* reserved detail area below the list *)
  gutter : string option; (* marker cell glyph (connect check) *)
  footer_warning : bool; (* footerColor = feedback warning *)
  row_bg : Tui_theme.color option; (* activeBackground override *)
  row_fg : Tui_theme.color option; (* activeColor override *)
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

(* ui/dialog.tsx dialogWidth *)
let dialog_width = function Medium -> 60 | Large -> 88 | Xlarge -> 116

let dialog_inset = 3
let dialog_list_inset = dialog_inset + 1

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
  footer_actions : (string * string) list; (* title, key label *)
  footer_secondary : int; (* leading actions on the left (selection none) *)
  navigated : bool; (* false until move/filter: initial current centered *)
  scroll_offset : int; (* scrollbox view offset, in entry rows *)
  scroll_reveal : bool; (* keyboard move reveals selection minimally;
                           wheel scrolls the view alone *)
  description : string option; (* muted line under the title *)
  search_in_title : bool;
  render_filter : bool;
  empty_view : string option; (* replaces "No items available" *)
  no_match_view : string option; (* replaces "No results found" *)
  empty_error : bool; (* empty view in feedback-error color *)
  skip_filter : bool; (* DialogSelect skipFilter: caller searches *)
  buttons : string list; (* DialogButtons row, active = selected *)
  footer_text : string option; (* muted footer line *)
  hide_list : bool; (* alert/confirm/prompt body, no select list *)
  centered : bool; (* ui/dialog.tsx centered: justifyContent center *)
  fit : bool; (* ui/dialog.tsx fit: raise top gap, then tight *)
  new_designs : bool; (* config useNewDesigns: on unless turned off *)
  theme : Tui_theme.t;
  color_enabled : bool;
}

(* dialog-select.tsx: flat is the grouped order (categories in
   first-seen order, items keep order within a category); the
   selected index addresses that order, and disabled options are
   already removed. *)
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
  |> List.concat_map (fun category ->
         List.rev !(Hashtbl.find table category))

let create ?(flat = false) ?(filter_threshold = 0.0) ?current ?(size = Medium)
    ?(footer_actions = []) ?(footer_secondary = 0) ?description ?(search_in_title = false) ?(render_filter = true)
    ?empty_view ?no_match_view ?(empty_error = false) ?(skip_filter = false)
    ?(buttons = []) ?footer_text ?(hide_list = false) ?(centered = false)
    ?(fit = false) ?(new_designs = true)
    ?(theme = Tui_theme.default)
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
        find 0
          (group_order
             (List.filter (fun item -> not item.disabled) options)))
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

type key =
  | Char of string
  | Enter
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Ctrl_p
  | Ctrl_n
  | Page_up
  | Page_down
  | Home
  | End
  | Backspace
  | Ctrl_c
  | Ctrl_r
  | Ctrl_d
  | Tab
  | Other
