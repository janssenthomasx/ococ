(* Verbatim extraction of the Tui_dialog closure lib/tui_dialogs.ml
   reaches, from lib/tui_dialog.ml lines 14-280 (kind/item/make_item/
   size/dialog_width/dialog_inset/state/group_order/create/fuzzy
   filtering/visible_options/selected_option/empty_message),
   1063-1082 (key), 1222-1223 (text_width/truncate aliases),
   1390-1447 (footer_item_width/footer_cells). The full module
   pulls Message/Model/Tui_keybind/Unix surfaces tui_dialogs
   never reaches. *)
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

(* --- fuzzy filtering (dialog-select.tsx: fuzzysort.go over
   title/category/searchText, scoreFn title*2 + category +
   searchText, threshold filterThreshold; needle lowercased). --- *)

let fuzzy_score needle haystack = Fuzzy.single_score needle haystack

let visible_scored needle threshold items =
  let arr = Array.of_list items in
  Fuzzy.go ~threshold
    ~keys:(fun (item : item) ->
      [ Some item.title; item.category; Some item.search_text ])
    ~score_fn:(fun scores _combined _index ->
      match scores with
      | [ title; category; search ] -> (title *. 2.0) +. category +. search
      | _ -> 0.0)
    (String.lowercase_ascii needle) items
  |> List.map (fun i -> arr.(i))

(* command-palette.tsx: no filter shows Suggested first (duplicated),
   then all commands grouped; filtering flattens. *)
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
      (
    match state.kind with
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
  else if state.kind = Model then
    (* dialog-model.tsx search: fuzzysort keys title/category
       over the single model list (category = provider name,
       carried in search_description for Favorites/Recent rows),
       favorites prioritized; dialog-model-free.tsx: title only *)
    let free = state.title = "Free models" in
    let arr = Array.of_list enabled in
    Fuzzy.go ~threshold:state.filter_threshold
      ~keys:(fun (item : item) ->
        if free then [ Some item.title ]
        else [ Some item.title; item.search_description ])
      ~score_fn:(fun scores _combined _index ->
        List.fold_left ( +. ) 0.0 scores)
      (String.lowercase_ascii state.filter) enabled
    |> List.map (fun i -> arr.(i))
    |> List.stable_sort (fun a b ->
           compare (a.footer <> Some "*") (b.footer <> Some "*"))
  else
    visible_scored state.filter state.filter_threshold enabled

let selected_option (state : state) =
  let options = visible_options state in
  if options = [] then None
  else
    Some
      (List.nth options
         (max 0 (min state.selected (List.length options - 1))))

(* dialog-select.tsx empty/noMatch views: a filter with no hits
   shows the no-match view even when an empty view is set. *)
let empty_message (state : state) =
  if state.filter <> "" then
    Option.value state.no_match_view ~default:"No results found"
  else Option.value state.empty_view ~default:"No items available"

(* --- constructors mirroring each dialog --- *)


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

let text_width = Tui.text_width
let truncate = Tui.truncate

let footer_item_width (title, key) =
  text_width title + if key = "" then 0 else 1 + text_width key

let footer_cells ~new_designs ~inset ~box_width ~width ~secondary actions =
  let indexed = List.mapi (fun i action -> (i, action)) actions in
  let rec split n acc = function
    | rest when n <= 0 -> (List.rev acc, rest)
    | [] -> (List.rev acc, [])
    | item :: rest -> split (n - 1) (item :: acc) rest
  in
  let secondary_items, primary_items = split secondary [] indexed in
  let pad = if new_designs then 1 else 0 in
  let cell_w action = footer_item_width action + (2 * pad) in
  let left = dialog_inset + inset - pad in
  let right = box_width - dialog_inset - inset + pad in
  let narrow = width < 60 in
  let primary_gap = if new_designs then 1 else 2 in
  let primary_width =
    List.fold_left (fun acc (_, a) -> acc + cell_w a) 0 primary_items
    + (primary_gap * max 0 (List.length primary_items - 1))
  in
  let primary_cells =
    let start = right - primary_width in
    let _, cells =
      List.fold_left
        (fun (x, acc) (index, action) ->
          (x + cell_w action + primary_gap, (index, 0, x, cell_w action) :: acc))
        (start, []) primary_items
    in
    List.rev cells
  in
  let secondary_cells =
    if narrow then
      List.mapi
        (fun row (index, action) -> (index, row, left, cell_w action))
        secondary_items
    else
      let gap = if new_designs then 1 else 2 in
      (* secondary wraps within the space left of the primary
         group (flexWrap + flexShrink under new designs; legacy
         keeps one row and may overflow like the original) *)
      let limit =
        if new_designs && primary_items <> [] then right - primary_width - 2
        else right
      in
      let _, _, cells =
        List.fold_left
          (fun (x, row, acc) (index, action) ->
            let w = cell_w action in
            let x, row =
              if x > left && x + w > limit then (left, row + 1) else (x, row)
            in
            (x + w + gap, row, (index, row, x, w) :: acc))
          (left, 0, []) secondary_items
      in
      List.rev cells
  in
  secondary_cells @ primary_cells
