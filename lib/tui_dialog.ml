(* TUI command palette and select dialogs mirroring opencode.
   Evidence: packages/tui/src/component/command-palette.tsx,
   component/dialog-{model,agent,session-list}.tsx,
   ui/dialog.tsx (inset 3, list inset 4, widths 60/88/116,
   top gap height/4, header esc), ui/dialog-select.tsx
   (fuzzysort keys title/category/searchText, title weight 2,
   category headers, current marker, selected bar, wrap movement,
   page +-10, No results found / No items available),
   config/keybind.ts (leader ctrl+x, command.palette.show ctrl+p,
   dialog.select.prev up/ctrl+p, next down/ctrl+n, pageup/pagedown,
   home/end, submit return), config/index.tsx (new-designs on
   unless turned off, so search-in-title is the default look). *)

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
}

let make_item ?description ?search_description ?footer ?search_footer ?category
    ?(search_text = "") ?(current = false) ?(disabled = false)
    ?(suggested = false) ~value ~title () =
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
  theme : Tui_theme.t;
  color_enabled : bool;
}

let create ?(flat = false) ?(filter_threshold = 0.0) ?current ?(size = Medium)
    ?(footer_actions = []) ?(theme = Tui_theme.default)
    ?(color_enabled = true) ~kind ~title ~title_placeholder options =
  let selected =
    match current with
    | None -> 0
    | Some value -> (
        let rec find index = function
          | [] -> 0
          | item :: rest ->
              if item.value = value && not item.disabled then index
              else find (index + 1) rest
        in
        find 0 options)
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
    theme;
    color_enabled;
  }

(* --- fuzzy filtering (dialog-select.tsx: fuzzysort over
   title/category/searchText, score = title*2 + category + searchText).
   Subsequence score approximating fuzzysort: consecutive and
   word-start matches score higher. --- *)

let lowercase = String.lowercase_ascii

let fuzzy_score needle haystack =
  let needle = lowercase needle and haystack = lowercase haystack in
  let n = String.length needle and h = String.length haystack in
  if n = 0 then Some 0.0
  else begin
    let rec go i j score last =
      if i = n then Some (score /. float_of_int n)
      else if j >= h then None
      else if needle.[i] = haystack.[j] then begin
        let bonus =
          if j = last + 1 then 1.0
          else if j = 0 || haystack.[j - 1] = ' ' || haystack.[j - 1] = '-'
                  || haystack.[j - 1] = '.' || haystack.[j - 1] = '/'
          then 0.9
          else 0.5
        in
        go (i + 1) (j + 1) (score +. bonus) j
      end
      else go i (j + 1) score last
    in
    go 0 0 0.0 (-2)
  end

let option_score needle (item : item) =
  match fuzzy_score needle item.title with
  | None -> (
      (* fuzzysort keys: any key may carry the match *)
      let category =
        Option.value item.category ~default:"" |> fuzzy_score needle
      in
      let search = fuzzy_score needle item.search_text in
      match (category, search) with
      | None, None -> None
      | Some c, None -> Some c
      | None, Some s -> Some s
      | Some c, Some s -> Some (c +. s))
  | Some title ->
      let category =
        Option.value item.category ~default:""
        |> fuzzy_score needle |> Option.value ~default:0.0
      in
      let search =
        fuzzy_score needle item.search_text |> Option.value ~default:0.0
      in
      Some ((title *. 2.0) +. category +. search)

(* command-palette.tsx: no filter shows Suggested first (duplicated),
   then all commands grouped; filtering flattens. *)
let visible_options (state : state) =
  let enabled = List.filter (fun item -> not item.disabled) state.options in
  if state.filter = "" then
    match state.kind with
    | Commands ->
        let suggested =
          enabled
          |> List.filter (fun item -> item.suggested)
          |> List.map (fun item ->
                 {
                   item with
                   value = "suggested:" ^ item.value;
                   category = Some "Suggested";
                 })
        in
        suggested @ enabled
    | Model | Agent | Sessions -> enabled
  else
    enabled
    |> List.filter_map (fun item ->
           match option_score state.filter item with
           | Some score when score >= state.filter_threshold ->
               Some (score, item)
           | _ -> None)
    |> List.stable_sort (fun (a, _) (b, _) -> compare b a)
    |> List.map snd

let selected_option (state : state) =
  let options = visible_options state in
  if options = [] then None
  else Some (List.nth options (min state.selected (List.length options - 1)))

(* --- constructors mirroring each dialog --- *)

type command = {
  id : string;
  title : string;
  group : string;
  description : string option;
  shortcut : string;
  suggested : bool;
  palette : bool;
}

(* app.tsx appCommands palette-visible entries and keybind.ts shortcuts.
   command.palette.show itself is excluded from the palette. *)
let default_commands =
  let cmd ?(description = None) ?(shortcut = "") ?(suggested = false)
      ?(palette = true) id title group =
    { id; title; group; description; shortcut; suggested; palette }
  in
  [
    cmd ~shortcut:"ctrl+x l" "session.list" "Switch session" "Session";
    cmd ~shortcut:"ctrl+x n" "session.new" "New session" "Session";
    cmd "session.clear" "Clear session" "Session";
    cmd "open.menu" "Open session or project" "Session";
    cmd ~shortcut:"ctrl+x m" ~suggested:true "model.list" "Switch model"
      "Agent";
    cmd ~shortcut:"ctrl+x a" "agent.list" "Switch agent" "Agent";
    cmd "usage.show" "View usage" "Agent";
    cmd "mcp.list" "MCP servers" "Agent";
    cmd "variant.list" "Switch model variant" "Agent";
    cmd ~suggested:true "provider.connect" "Connect an integration"
      "Integration";
    cmd ~suggested:true "opencode.settings" "Open settings" "System";
    cmd ~shortcut:"ctrl+x s" "opencode.status" "View status" "System";
    cmd "server.pair" "Pair device" "System";
    cmd "location.reload" "Reload configuration" "System";
    cmd "theme.switch" "Switch theme" "System";
    cmd "help.show" "Help" "System";
    cmd "docs.open" "Open docs" "System";
    cmd ~shortcut:"ctrl+c" "app.exit" "Exit the app" "System";
  ]

let command_palette ?theme ?color_enabled ?(commands = default_commands) () =
  let options =
    commands
    |> List.filter (fun item ->
           item.palette && item.id <> "command.palette.show")
    |> List.map (fun item ->
           make_item ~value:item.id ~title:item.title
             ?description:item.description ~category:item.group
             ~search_text:
               (item.id
               ^ Option.fold ~none:"" ~some:(fun d -> " " ^ d) item.description)
             ~search_footer:
               (if item.shortcut = "" then item.group
                else item.group ^ " · " ^ item.shortcut)
             ?footer:
               (if item.shortcut = "" then None else Some item.shortcut)
             ~suggested:item.suggested ())
  in
  create ?theme ?color_enabled ~kind:Commands ~title:"Commands"
    ~title_placeholder:"Search commands" ~flat:true ~filter_threshold:0.7
    options

type model_entry = {
  provider_id : string;
  provider_name : string;
  model_id : string;
  name : string;
  favorite : bool;
  free : bool;
}

(* dialog-model.tsx: title Select model, placeholder Search models,
   category provider name (Free group last for opencode free models),
   favorite marker * in the trailing slot, footer actions
   connect integration ctrl+a / favorite ctrl+f. *)
let model_dialog ?theme ?color_enabled ?current ?(connected = true) models =
  let options =
    models
    |> List.map (fun model ->
           make_item
             ~value:(model.provider_id ^ "/" ^ model.model_id)
             ~title:model.name
             ~category:
               (if model.free && model.provider_id = "opencode" then "Free"
                else model.provider_name)
             ~search_description:model.provider_name
             ?footer:(if model.favorite then Some "*" else None)
             ~search_footer:(if model.favorite then "*" else "")
             ~search_text:(model.provider_name ^ " " ^ model.model_id)
             ())
  in
  create ?theme ?color_enabled ?current ~kind:Model ~title:"Select model"
    ~title_placeholder:"Search models" ~flat:true
    ~footer_actions:
      [
        ( (if connected then "connect integration"
           else "view all integrations"),
          "ctrl+a" );
        ("favorite", "ctrl+f");
      ]
    options

(* dialog-agent.tsx: title Select agent, placeholder Search agents,
   title is the agent id, description beside it, current marked. *)
let agent_dialog ?theme ?color_enabled ?current agents =
  let options =
    agents
    |> List.map (fun (id, description) ->
           make_item ~value:id ~title:id ?description ())
  in
  create ?theme ?color_enabled ?current ~kind:Agent ~title:"Select agent"
    ~title_placeholder:"Search agents" options

type session_entry = {
  id : string;
  title : string;
  category : string; (* Pinned / Today / date *)
  footer : string option;
}

(* dialog-session-list.tsx: title Sessions, placeholder Search
   sessions, large size, footer pin/unpin ctrl+f, delete ctrl+d,
   rename ctrl+r, all projects ctrl+a. *)
let session_dialog ?theme ?color_enabled ?current ?(project = None) sessions =
  let options =
    sessions
    |> List.map (fun session ->
           make_item ~value:session.id ~title:session.title
             ~category:session.category ?footer:session.footer
             ~search_text:session.id ())
  in
  create ?theme ?color_enabled ?current ~kind:Sessions ~title:"Sessions"
    ~title_placeholder:
      (match project with
       | Some name -> "Search sessions in " ^ name
       | None -> "Search sessions")
    ~size:Large
    ~footer_actions:
      [
        ("pin/unpin", "ctrl+f");
        ("delete", "ctrl+d");
        ("rename", "ctrl+r");
        ("all projects", "ctrl+a");
      ]
    options

(* --- key handling --- *)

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
  | Other

type action = Continue | Close | Select of string

let strip_suggested value =
  let prefix = "suggested:" in
  if
    String.length value > String.length prefix
    && String.sub value 0 (String.length prefix) = prefix
  then String.sub value (String.length prefix)
         (String.length value - String.length prefix)
  else value

let move (state : state) delta =
  let count = List.length (visible_options state) in
  if count = 0 then state
  else
    let next = ((state.selected + delta) mod count + count) mod count in
    { state with selected = next }

let drop_last_char s =
  let len = String.length s in
  if len = 0 then s
  else begin
    let rec go i =
      if i <= 0 then 0
      else if Char.code s.[i] land 0xC0 <> 0x80 then i
      else go (i - 1)
    in
    String.sub s 0 (go (len - 1))
  end

let step (state : state) key =
  match key with
  | Escape | Ctrl_c -> (state, Close)
  | Up | Ctrl_p -> (move state (-1), Continue)
  | Down | Ctrl_n -> (move state 1, Continue)
  | Page_up -> (move state (-10), Continue)
  | Page_down -> (move state 10, Continue)
  | Home -> ({ state with selected = 0 }, Continue)
  | End ->
      let count = List.length (visible_options state) in
      ({ state with selected = max 0 (count - 1) }, Continue)
  | Enter -> (
      match selected_option state with
      | None -> (state, Continue)
      | Some item -> (state, Select (strip_suggested item.value)))
  | Backspace ->
      ({ state with filter = drop_last_char state.filter; selected = 0 }, Continue)
  | Char text ->
      ({ state with filter = state.filter ^ text; selected = 0 }, Continue)
  | Left | Right | Other -> (state, Continue)

(* Outside a dialog: ctrl+p opens the palette; leader ctrl+x then a
   key runs the bound command (config/keybind.ts). *)
type leader_state = Idle | Leader_pending

type global_action =
  | Open_palette
  | Run_command of string
  | Leader_armed
  | Noop

let leader_commands =
  [
    ("q", "app.exit");
    ("n", "session.new");
    ("l", "session.list");
    ("m", "model.list");
    ("a", "agent.list");
    ("b", "session.sidebar.toggle");
    ("s", "opencode.status");
    ("x", "session.export");
    ("g", "session.timeline");
    ("c", "session.compact");
    ("u", "session.undo");
    ("r", "session.redo");
    ("e", "prompt.editor");
    ("t", "terminal.toggle");
    ("f", "session.find");
    ("y", "messages.copy");
  ]

let global_step leader key =
  match (leader, key) with
  | Idle, Ctrl_p -> (Idle, Open_palette)
  | Idle, Char "\024" -> (Leader_pending, Leader_armed) (* ctrl+x *)
  | Leader_pending, Char text -> (
      match List.assoc_opt text leader_commands with
      | Some command -> (Idle, Run_command command)
      | None -> (Idle, Noop))
  | Leader_pending, _ -> (Idle, Noop)
  | Idle, _ -> (Idle, Noop)

(* --- rendering --- *)

let text_width = Tui.text_width
let truncate = Tui.truncate

let styled ?color state = Tui_theme.style ~enabled:(Option.value color ~default:state.color_enabled)

(* Group visible options by category in first-seen order; filtering
   flattens (dialog-select.tsx flatten when flat && filter). *)
let grouped (state : state) =
  let options = visible_options state in
  if state.flat && state.filter <> "" then [ ("", options) ]
  else begin
    let rec go acc = function
      | [] -> List.rev acc
      | (item : item) :: rest ->
          let category = Option.value item.category ~default:"" in
          if List.mem_assoc category acc then
            go
              (List.map
                 (fun (name, items) ->
                   if name = category then (name, items @ [ item ])
                   else (name, items))
                 acc)
              rest
          else go ((category, [ item ]) :: acc) rest
    in
    go [] options
  end

let render_lines ?color ~width ~height (state : state) =
  let theme = state.theme in
  let width = max 1 width and height = max 1 height in
  let box_width = min (dialog_width state.size) (max 1 (width - 2)) in
  let left = max 0 ((width - box_width) / 2) in
  let top = int_of_float (Float.ceil (float_of_int height /. 4.0)) in
  let bg = theme.dialog_background_base in
  let blank_backdrop = String.make width ' ' in
  let dialog_line segments =
    (* segments: (visible_width, rendered) covering box_width cells *)
    let rendered = String.concat "" (List.map snd segments) in
    let visible = List.fold_left (fun acc (w, _) -> acc + w) 0 segments in
    String.make left ' ' ^ rendered
    ^ styled ?color state ~bg (String.make (max 0 (box_width - visible)) ' ')
    ^ String.make (max 0 (width - left - box_width)) ' '
  in
  let inset_line text fg bold =
    let visible = truncate (box_width - (dialog_list_inset * 2)) text in
    dialog_line
      [
        (dialog_list_inset, styled ?color state ~bg (String.make dialog_list_inset ' '));
        (text_width visible, styled ?color state ~fg ~bg ~bold visible);
      ]
  in
  (* header: search input in place of the title, esc at the right *)
  let search_visible =
    if state.filter = "" then state.title_placeholder else state.filter
  in
  let search_fg =
    if state.filter = "" then theme.text_muted else theme.text_base
  in
  let header =
    let inner = box_width - (dialog_list_inset * 2) in
    let shown = truncate (max 0 (inner - 4)) search_visible in
    let gap = max 1 (inner - text_width shown - 3) in
    dialog_line
      [
        (dialog_list_inset, styled ?color state ~bg (String.make dialog_list_inset ' '));
        (text_width shown, styled ?color state ~fg:search_fg ~bg shown);
        (gap, styled ?color state ~bg (String.make gap ' '));
        (3, styled ?color state ~fg:theme.text_muted ~bg "esc");
      ]
  in
  let flatten = state.flat && state.filter <> "" in
  let row index (item : item) =
    let active = index = state.selected in
    let current =
      item.current
      || (match state.current with Some value -> value = item.value | None -> false)
    in
    let description =
      if flatten then
        match item.search_description with
        | Some _ as value -> value
        | None -> item.description
      else
        match item.description with
        | Some text when Some text <> item.category -> Some text
        | _ -> None
    in
    let footer =
      if flatten then
        match item.search_footer with
        | Some _ as value -> value
        | None -> (
            match item.category with
            | Some _ as value -> value
            | None -> item.footer)
      else item.footer
    in
    let row_bg =
      if active then theme.background_action_primary.focused else bg
    in
    let title_fg =
      if active then theme.text_action_primary.focused else theme.text_base
    in
    let secondary_fg =
      if active then theme.text_action_secondary.focused else theme.text_muted
    in
    let bar = if active then "┃" else " " in
    let marker = if current then "▪" else " " in
    (* bar(1) + padding to list inset, marker in the gutter cell *)
    let title_col = dialog_list_inset in
    let footer_text = Option.value footer ~default:"" in
    let title_budget =
      box_width - title_col - dialog_list_inset
      - (if footer_text = "" then 0 else text_width footer_text + 1)
    in
    let title_visible = truncate (max 0 title_budget) item.title in
    let description_visible =
      match description with
      | None -> ""
      | Some text ->
          let budget = title_budget - text_width title_visible - 1 in
          if budget <= 0 then "" else " " ^ truncate budget text
    in
    let used =
      title_col + text_width title_visible + text_width description_visible
    in
    let gap =
      max 0 (box_width - dialog_list_inset - text_width footer_text - used)
    in
    dialog_line
      [
        (1, styled ?color state ~fg:theme.text_formfield.focused ~bg:row_bg bar);
        (1, styled ?color state ~bg:row_bg " ");
        (1, styled ?color state ~fg:theme.text_formfield.selected ~bg:row_bg marker);
        (1, styled ?color state ~bg:row_bg " ");
        (text_width title_visible, styled ?color state ~fg:title_fg ~bg:row_bg title_visible);
        ( text_width description_visible,
          styled ?color state ~fg:secondary_fg ~bg:row_bg description_visible );
        (gap, styled ?color state ~bg:row_bg (String.make gap ' '));
        (text_width footer_text, styled ?color state ~fg:secondary_fg ~bg:row_bg footer_text);
      ]
  in
  let list_lines =
    let options = visible_options state in
    if options = [] then
      [
        inset_line
          (if state.filter <> "" then "No results found"
           else "No items available")
          theme.text_muted false;
      ]
    else begin
      let index = ref 0 in
      grouped state
      |> List.concat_map (fun (category, items) ->
             let header_lines =
               if category = "" then []
               else
                 (if !index = 0 then [] else [ dialog_line [] ])
                 @ [ inset_line category theme.text_muted true ]
             in
             let rows =
               items
               |> List.map (fun item ->
                      let line = row !index item in
                      incr index;
                      line)
             in
             header_lines @ rows)
    end
  in
  let footer_lines =
    match state.footer_actions with
    | [] -> []
    | actions ->
        let band_bg = theme.dialog_background_raised_high in
        let rendered =
          actions
          |> List.map (fun (title, key) ->
                 styled ?color state ~fg:theme.text_base ~bg:band_bg (" " ^ title)
                 ^ styled ?color state ~fg:theme.text_muted ~bg:band_bg (" " ^ key ^ " "))
          |> String.concat
               (styled ?color state ~bg:band_bg " ")
        in
        let visible =
          actions
          |> List.map (fun (title, key) -> text_width title + text_width key + 3)
          |> List.fold_left ( + ) 0
        in
        [
          dialog_line [];
          String.make left ' '
          ^ styled ?color state ~bg:band_bg (String.make dialog_inset ' ')
          ^ rendered
          ^ styled ?color state ~bg:band_bg
              (String.make
                 (max 0 (box_width - dialog_inset - visible))
                 ' ')
          ^ String.make (max 0 (width - left - box_width)) ' ';
        ]
  in
  let dialog =
    [ dialog_line []; header; dialog_line [] ] @ list_lines @ footer_lines
    @ [ dialog_line [] ]
  in
  let dialog =
    if List.length dialog > height - top then
      List.filteri (fun i _ -> i < height - top) dialog
    else dialog
  in
  let lines =
    List.init top (fun _ -> blank_backdrop) @ dialog
  in
  let lines =
    if List.length lines > height then
      List.filteri (fun i _ -> i < height) lines
    else lines @ List.init (height - List.length lines) (fun _ -> blank_backdrop)
  in
  lines

let render ?color ~width ~height state =
  String.concat "\r\n" (render_lines ?color ~width ~height state)
