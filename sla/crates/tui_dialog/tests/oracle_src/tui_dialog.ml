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

type command = {
  id : string;
  title : string;
  group : string;
  description : string option;
  shortcut : string;
  suggested : bool;
  palette : bool;
  (* plugin keymap layer fields; builtins are base/priority 0 *)
  enabled : bool;
  bind_disabled : bool;
  layer_mode : string;
  layer_priority : int;
  layer_enabled : bool;
  layer_target_active : bool;
  key_only : bool; (* layer bindings entry: keys, no palette row *)
}

let make_command ?description ?(shortcut = "") ?(suggested = false)
    ?(palette = true) ?(enabled = true) ?(bind_disabled = false)
    ?(layer_mode = "base") ?(layer_priority = 0) ?(layer_enabled = true)
    ?(layer_target_active = true) ?(key_only = false) ~id ~title ~group () =
  {
    id;
    title;
    group;
    description;
    shortcut;
    suggested;
    palette;
    enabled;
    bind_disabled;
    layer_mode;
    layer_priority;
    layer_enabled;
    layer_target_active;
    key_only;
  }

(* app.tsx appCommands palette-visible entries and keybind.ts shortcuts.
   command.palette.show itself is excluded from the palette. *)
let default_commands =
  let cmd ?description ?(shortcut = "") ?(suggested = false)
      ?(palette = true) id title group =
    make_command ?description ~shortcut ~suggested ~palette ~id ~title
      ~group ()
  in
  [
    (* order observed in the original palette (home): category
       first-seen order VCS, System, Help, Session, Prompt, Agent,
       Integration; Suggested duplicates model/connect/settings *)
    cmd "diff.open" "Open diff viewer" "VCS";
    cmd "stats.open" "Usage statistics" "System";
    cmd "plugins.list" "Plugins" "System";
    cmd "opencode.highlights" "Show release highlights" "System";
    cmd ~suggested:true "opencode.settings" "Open settings" "System";
    cmd ~shortcut:"ctrl+x s" "opencode.status" "View status" "System";
    cmd "opencode.update" "Update OpenCode" "System";
    cmd "server.pair" "Pair device" "System";
    cmd "service.restart" "Restart service" "System";
    cmd "location.reload" "Reload configuration" "System";
    cmd "opencode.debug" "View debug info" "System";
    cmd "theme.switch" "Switch theme" "System";
    cmd "docs.open" "Open docs" "Help";
    cmd ~shortcut:"ctrl+c,ctrl+d,ctrl+x q" "app.exit" "Exit the app" "Help";
    cmd "app.console" "Toggle console" "Help";
    cmd
      ~description:
        "One-shot answer from the session's context without adding to \
         the conversation"
      "session.aside" "Ask a side question" "Session";
    cmd ~shortcut:"ctrl+x e" "prompt.editor" "Open editor" "Session";
    cmd "session.move" "Manage workspaces" "Session";
    cmd ~shortcut:"ctrl+x l" "session.list" "Switch session" "Session";
    cmd ~shortcut:"ctrl+x n" "session.new" "New session" "Session";
    cmd "session.clear" "Clear session" "Session";
    cmd ~shortcut:"ctrl+o" "open.menu" "Open session or project" "Session";
    cmd ~shortcut:"ctrl+x w" "session.tab.close" "Close tab" "Session";
    cmd ~shortcut:"ctrl+shift+t" "session.tab.reopen" "Reopen closed tab"
      "Session";
    cmd ~shortcut:"ctrl+x enter" "prompt.queue" "Queue prompt" "Prompt";
    cmd "prompt.skills" "Skills" "Prompt";
    cmd ~shortcut:"ctrl+x m" ~suggested:true "model.list" "Switch model"
      "Agent";
    cmd ~shortcut:"ctrl+x a" "agent.list" "Switch agent" "Agent";
    cmd "usage.show" "View usage" "Agent";
    cmd "mcp.list" "MCP servers" "Agent";
    cmd ~shortcut:"ctrl+t" "variant.cycle" "Variant cycle" "Agent";
    cmd ~suggested:true "provider.connect" "Connect an integration"
      "Integration";
    cmd "help.show" "Help" "System";
    cmd "variant.list" "Switch model variant" "Agent";
    (* routes/session palette commands (session route only,
       filtered out of the home palette) *)
    cmd "session.rename" "Rename session" "Session";
    cmd "session.fork" "Fork session" "Session";
    cmd "session.compact" "Compact session" "Session";
    cmd "session.undo" "Undo previous message" "Session";
    cmd "session.redo" "Redo" "Session";
    cmd "session.copy" "Copy last assistant message" "Session";
    cmd "session.copy.id" "Copy session ID" "Session";
    cmd "session.export" "Export session transcript" "Session";
    cmd "session.media.view" "View media" "Session";
    cmd "session.queued_prompts" "View queued prompts" "Session";
    cmd "session.find" "Find in session" "Session";
    (* routes/session globalCommands: session route only, filtered
       out of the home palette by command_palette ~home *)
    cmd ~palette:false ~shortcut:"pageup" "session.page.up" "Page up" "Session";
    cmd ~palette:false ~shortcut:"pagedown" "session.page.down" "Page down" "Session";
    cmd ~palette:false ~shortcut:"ctrl+alt+y" "session.line.up" "Line up" "Session";
    cmd ~palette:false ~shortcut:"ctrl+alt+e" "session.line.down" "Line down" "Session";
    cmd ~palette:false ~shortcut:"ctrl+alt+u" "session.half.page.up" "Half page up"
      "Session";
    cmd ~palette:false ~shortcut:"ctrl+alt+d" "session.half.page.down" "Half page down"
      "Session";
    cmd ~palette:false ~shortcut:"ctrl+g" "session.first" "First message" "Session";
    cmd ~palette:false ~shortcut:"ctrl+alt+g" "session.last" "Last message" "Session";
    cmd ~palette:false "session.toggle.scrollbar" "Toggle session scrollbar" "Session";
    cmd ~palette:false "session.toggle.thinking" "Toggle thinking" "Session";
    (* palette: undefined in the original: keybind-only *)
    cmd ~palette:false "session.toggle.exploration_grouping"
      "Show tool calls individually" "Session";
    cmd "session.verbosity.cycle" "Verbosity: Low" "Session";
  ]

let session_only_commands =
  [
    "session.rename"; "session.fork"; "session.compact";
    "session.undo"; "session.redo"; "session.copy";
    "session.copy.id"; "session.export"; "session.media.view";
    "session.queued_prompts"; "session.find";
    "session.page.up"; "session.page.down"; "session.line.up";
    "session.line.down"; "session.half.page.up"; "session.half.page.down";
    "session.first"; "session.last"; "session.toggle.scrollbar";
    "session.toggle.thinking";
    "session.toggle.exploration_grouping"; "session.verbosity.cycle";
  ]

(* command-palette.tsx settingOptions: every DialogConfig setting
   joins the palette search (value setting:<path>), shown only
   while filtering; selecting opens DialogConfig at that setting. *)
type palette_setting = {
  setting_id : string;
  setting_title : string;
  setting_category : string;
  setting_keywords : string list;
}

type session_entry = {
  id : string;
  title : string;
  directory : string;
  project_id : string;
  subpath : string option;
  parent_id : string option;
  archived : bool;
  created_ms : int64;
  updated_ms : int64;
  footer : string option;
  gutter : string option;
}

let make_session_entry ?(directory = "") ?(project_id = "") ?subpath
    ?parent_id ?(archived = false) ?(created_ms = 0L) ?(updated_ms = 0L)
    ?footer ?gutter ~id ~title () =
  {
    id;
    title;
    directory;
    project_id;
    subpath;
    parent_id;
    archived;
    created_ms;
    updated_ms;
    footer;
    gutter;
  }

(* util/session-mention.ts parseSessionID: a complete
   @session:ses_<26 alnum> mention, or a raw ses_ id longer
   than 20 chars without whitespace. *)
let parse_session_id text =
  let trimmed = String.trim text in
  let mention_prefix = "@session:" in
  let is_alnum c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9')
  in
  if
    String.length trimmed = String.length mention_prefix + 30
    && String.sub trimmed 0 (String.length mention_prefix) = mention_prefix
    && String.sub trimmed (String.length mention_prefix) 4 = "ses_"
    && String.for_all is_alnum
         (String.sub trimmed (String.length mention_prefix + 4) 26)
  then
    Some
      (String.sub trimmed (String.length mention_prefix)
         (String.length trimmed - String.length mention_prefix))
  else if
    String.length trimmed > 20
    && String.sub trimmed 0 4 = "ses_"
    && not (String.exists (fun c -> c = ' ' || c = '\t' || c = '\n') trimmed)
  then Some trimmed
  else None

(* command-palette.tsx sessionID memo, for the caller's remote
   lookup decision: parseSessionID, else an exact local id. *)
let palette_session_id ~sessions filter =
  match parse_session_id filter with
  | Some _ as id -> id
  | None ->
      let trimmed = String.trim filter in
      if
        trimmed <> ""
        && List.exists
             (fun (session : session_entry) -> session.id = trimmed)
             sessions
      then Some trimmed
      else None

let truncate_chars limit text =
  if Tui.text_width text <= limit then text else Tui.truncate limit text

let command_palette ?theme ?color_enabled ?(commands = default_commands)
    ?(home = false) ?(has_sessions = false) ?(connected = false)
    ?(has_variants = false) ?(settings = []) ?(sessions = [])
    ?(projects = []) ?(filter = "") ?remote_session ?(searching = false)
    () =
  let command_options =
    commands
    |> List.filter (fun item ->
           item.palette && item.id <> "command.palette.show"
           (* app.tsx variant.list: palette only when the current
              model has variants *)
           && (item.id <> "variant.list" || has_variants)
           && not (home && List.mem item.id session_only_commands))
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
             ~suggested:
               (match item.id with
                | "session.list" -> has_sessions
                | "session.new" -> not home
                | "provider.connect" -> not connected
                | _ -> item.suggested)
             ())
  in
  let setting_options =
    List.map
      (fun setting ->
        make_item
          ~value:("setting:" ^ setting.setting_id)
          ~title:setting.setting_title ~category:setting.setting_category
          ~search_text:(String.concat " " setting.setting_keywords)
          ~search_footer:("Settings \u{00b7} " ^ setting.setting_category)
          ())
      settings
  in
  (* command-palette.tsx: an exact session id in the filter
     prepends that session. sessionID = parseSessionID(trimmed)
     ?? (data.session.get(trimmed) ? trimmed); a local miss runs
     the remote session.get resource, and Searching session…
     shows only while that lookup is loading. *)
  let trimmed = String.trim filter in
  let session_id =
    match parse_session_id filter with
    | Some _ as id -> id
    | None ->
        if
          trimmed <> ""
          && List.exists
               (fun (session : session_entry) -> session.id = trimmed)
               sessions
        then Some trimmed
        else None
  in
  let matched =
    match session_id with
    | Some id -> (
        match
          List.find_opt
            (fun (session : session_entry) -> session.id = id)
            sessions
        with
        | Some _ as local -> local
        | None -> (
            match remote_session with
            | Some (session : session_entry) when session.id = id ->
                Some session
            | _ -> None))
    | None -> None
  in
  let session_options =
    match matched with
    | None -> []
    | Some session ->
        let project_name, canonical =
          match
            List.find_opt
              (fun (id, _, _) -> id = session.project_id)
              projects
          with
          | Some (_, name, canonical) -> (name, canonical)
          | None -> (None, None)
        in
        let basename = Filename.basename session.directory in
        let label =
          match project_name with
          | Some name
            when Some session.directory <> canonical
                 && String.lowercase_ascii name
                    <> String.lowercase_ascii basename ->
              name ^ " \u{00b7} " ^ basename
          | Some name -> name
          | None -> basename
        in
        let search_footer =
          (if session.archived then "Archived session" else "Session")
          ^ if label = "" then ""
            else " \u{00b7} " ^ truncate_chars 30 label
        in
        [
          make_item ~value:("session:" ^ session.id) ~title:session.title
            ~category:"Session" ~search_text:(String.trim filter)
            ~search_footer ();
        ]
  in
  let dialog =
    create ?theme ?color_enabled ~kind:Commands ~title:"Commands"
      ~title_placeholder:"Search commands" ~flat:true
      ~filter_threshold:0.7 ~search_in_title:true
      ?no_match_view:
        (if session_id <> None && searching then
           Some "Searching session\u{2026}"
         else None)
      (session_options @ command_options @ setting_options)
  in
  { dialog with filter }

type model_entry = {
  provider_id : string;
  provider_name : string;
  model_id : string;
  name : string;
  favorite : bool;
  free : bool;
  detail_text : string option; (* model-options.tsx ModelDetail facts *)
  recent_rank : int option; (* model-preference recent order *)
  favorite_rank : int option; (* model-preference favorite order *)
}

(* dialog-model.tsx: title Select model, placeholder Search models,
   category provider name (Free group last for opencode free models),
   favorite marker * in the trailing slot, footer actions
   connect integration ctrl+a / favorite ctrl+f. *)
let model_dialog ?theme ?color_enabled ?current ?(connected = true)
    ?integration_id ?integration_name ?(discovering = false) models =
  if (not connected) && integration_id = None then
    (* dialog-model-free.tsx: no connected provider -> Free models,
       flat list, description, connect provider action *)
    (* dialog-model-free.tsx: favorites first, then most
       recently used, then server order (preferred free first) *)
    let preferred_rank model =
      let preferred =
        [ "big-pickle"; "deepseek-v4.1-flash-free";
          "muse-spark-1.3-contributor-free" ]
      in
      let rec go i = function
        | [] -> 100
        | id :: rest -> if id = model.model_id then i else go (i + 1) rest
      in
      go 0 preferred
    in
    let models =
      models
      |> List.mapi (fun index model -> (index, model))
      |> List.sort (fun (ia, a) (ib, b) ->
             let favorite =
               compare (not a.favorite) (not b.favorite)
             in
             if favorite <> 0 then favorite
             else
               let recent =
                 compare
                   (Option.value a.recent_rank ~default:max_int)
                   (Option.value b.recent_rank ~default:max_int)
               in
               if recent <> 0 then recent
               else
                 let preferred =
                   compare (preferred_rank a) (preferred_rank b)
                 in
                 if preferred <> 0 then preferred else compare ia ib)
      |> List.map snd
    in
    let options =
      models
      |> List.map (fun model ->
             make_item
               ~value:(model.provider_id ^ "/" ^ model.model_id)
               ~title:model.name
               ~search_description:model.provider_name
               ?detail:model.detail_text
               ?footer:(if model.favorite then Some "*" else None)
               ~search_footer:(if model.favorite then "*" else "")
               ~search_text:(model.provider_name ^ " " ^ model.model_id)
               ())
    in
    create ?theme ?color_enabled ?current ~kind:Model
      ~title:"Free models" ~title_placeholder:"Search" ~flat:true
      ~description:"Connect a provider for access to more models"
      ~footer_actions:
        [
          ("connect provider", "ctrl+a");
          ( (if
               List.exists
                 (fun model ->
                   model.favorite
                   && Some (model.provider_id ^ "/" ^ model.model_id)
                      = current)
                 models
             then "unfavorite"
             else "favorite"),
            "ctrl+f" );
        ]
      ~footer_secondary:1
      options
  else
    (* dialog-model.tsx DialogConnectedModels: Favorites and Recent
       sections first (excluded from the main list), then
       sortModelOptions grouping (opencode-go, opencode, provider
       name, free first within a provider, server order otherwise)
       with the opencode Free group last. The input list is the
       server's Model.available order (newest release first). *)
    let show_sections = connected && integration_id = None in
    let free_group model =
      integration_id = None && model.free && model.provider_id = "opencode"
    in
    let category_of model =
      if not connected then ""
      else if free_group model then "Free"
      else model.provider_name
    in
    let item_of ~category ?description model =
      make_item
        ~value:(model.provider_id ^ "/" ^ model.model_id)
        ~title:model.name ~category ?description
        ~search_description:model.provider_name
        (* dialog-model.tsx connected options carry no detail;
           only the Free models dialog shows facts *)
        ?footer:(if model.favorite then Some "*" else None)
        ~search_footer:(if model.favorite then "*" else "")
        ~search_text:(model.provider_name ^ " " ^ model.model_id)
        ()
    in
    (* dialog-model.tsx toOptions(favorites): the Favorites
       section follows local.model.favorite() order (most
       recently favorited first), not server order *)
    let favorites =
      if not show_sections then []
      else
        models
        |> List.filter (fun model -> model.favorite)
      |> List.sort (fun a b ->
             compare
               (Option.value a.favorite_rank ~default:max_int)
               (Option.value b.favorite_rank ~default:max_int))
    in
    let recents =
      if not show_sections then []
      else
        models
        |> List.filter (fun model ->
               (not model.favorite) && model.recent_rank <> None)
      |> List.sort (fun a b ->
             compare
               (Option.value a.recent_rank ~default:max_int)
               (Option.value b.recent_rank ~default:max_int))
    in
    let listed =
      models
      |> List.filter (fun model ->
             (not show_sections)
             || ((not model.favorite) && model.recent_rank = None))
      |> List.mapi (fun index model -> (index, model))
      |> List.sort (fun (ia, a) (ib, b) ->
             let provider_rank model =
               if model.provider_id = "opencode-go" then 0
               else if model.provider_id = "opencode" then 1
               else 2
             in
             let rank = compare (provider_rank a) (provider_rank b) in
             if rank <> 0 then rank
             else
               let name = String.compare a.provider_name b.provider_name in
               if name <> 0 then name
               else
                 let free = compare (not a.free) (not b.free) in
                 if free <> 0 then free else compare ia ib)
      |> List.map snd
    in
    let listed =
      List.filter (fun model -> not (free_group model)) listed
      @ List.filter free_group listed
    in
    let options =
      List.map
        (fun model ->
          item_of ~category:"Favorites" ~description:model.provider_name
            model)
        favorites
      @ List.map
          (fun model ->
            item_of ~category:"Recent" ~description:model.provider_name
              model)
          recents
      @ List.map (fun model -> item_of ~category:(category_of model) model)
          listed
    in
    create ?theme ?color_enabled ?current ~kind:Model
      ~title:
        (match integration_name with
         | Some name when name <> "" -> name
         | _ -> "Select model")
      ~title_placeholder:"Search models" ~flat:true ~search_in_title:true
      ?empty_view:
        (if discovering then Some "Loading models\u{2026}" else None)
      ~footer_actions:
        [
          ( (if connected then "connect integration"
             else "view all integrations"),
            "ctrl+a" );
          ( (if
               List.exists
                 (fun model ->
                   model.favorite
                   && Some (model.provider_id ^ "/" ^ model.model_id)
                      = current)
                 models
             then "unfavorite"
             else "favorite"),
            "ctrl+f" );
        ]
      ~footer_secondary:1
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
    ~title_placeholder:"Search agents" ~search_in_title:true options

(* dialog-session-list.tsx: server list limit 50 desc, parentID
   null, archived false, scoped to the picker project/directory
   unless allProjects; exact session id prepends even a child or
   archived session; pins are global (tabs disabled only) and
   lead under Pinned; remaining group Today or Date.toDateString;
   search matches the fallback title or id, case-insensitive. *)
let session_date_category ~now_ms updated_ms =
  let day ms =
    let tm = Host.localtime (Int64.to_float ms /. 1000.) in
    (tm.Unix.tm_year, tm.tm_yday)
  in
  if day updated_ms = day now_ms then "Today"
  else
    let tm = Host.localtime (Int64.to_float updated_ms /. 1000.) in
    let weekday =
      [| "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" |].(tm.tm_wday)
    in
    let month =
      [|
        "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep";
        "Oct"; "Nov"; "Dec";
      |].(tm.tm_mon)
    in
    Printf.sprintf "%s %s %02d %04d" weekday month tm.tm_mday
      (tm.tm_year + 1900)

(* util/locale.ts datetime: timeStyle short + toLocaleDateString *)
let locale_datetime ms =
  let tm = Host.localtime (ms /. 1000.) in
  let hour12 = match tm.Unix.tm_hour mod 12 with 0 -> 12 | h -> h in
  Printf.sprintf "%d:%02d %s \xc2\xb7 %d/%d/%d" hour12 tm.tm_min
    (if tm.tm_hour < 12 then "AM" else "PM")
    (tm.tm_mon + 1) tm.tm_mday (tm.tm_year + 1900)

let session_contains haystack needle =
  let haystack = String.lowercase_ascii haystack in
  let needle = String.lowercase_ascii needle in
  let rec go index =
    index + String.length needle <= String.length haystack
    && (String.sub haystack index (String.length needle) = needle
       || go (index + 1))
  in
  needle = "" || go 0

let session_matches query (session : session_entry) =
  let query = String.trim query in
  query = "" || session_contains session.title query
  || session_contains session.id query

let session_exact_id = parse_session_id

let session_options ?theme ?(now_ms = Message.now_ms ()) ?(all_projects = false)
    ?(tabs_enabled = true) ?(pinned = []) ?to_delete ~directory ~project_id
    ~filter sessions =
  let query = String.trim filter in
  let exact =
    match session_exact_id query with
    | Some id -> List.find_opt (fun (s : session_entry) -> s.id = id) sessions
    | None -> None
  in
  let scoped (session : session_entry) =
    all_projects || session.directory = directory
    || (project_id <> "" && session.project_id = project_id)
  in
  let listed =
    sessions
    |> List.filter (fun (session : session_entry) ->
           session.parent_id = None && not session.archived
           && scoped session && session_matches query session)
    |> List.sort (fun a b ->
           let by = Int64.compare b.updated_ms a.updated_ms in
           if by <> 0 then by else String.compare b.id a.id)
  in
  let listed =
    let rec take n = function
      | [] -> []
      | _ when n <= 0 -> []
      | item :: rest -> item :: take (n - 1) rest
    in
    take 50 listed
  in
  let listed =
    match exact with
    | Some session ->
        session
        :: List.filter (fun (s : session_entry) -> s.id <> session.id) listed
    | None -> listed
  in
  let pinned_sessions =
    if tabs_enabled then []
    else
      pinned
      |> List.filter_map (fun id ->
             List.find_opt
               (fun (s : session_entry) ->
                 s.id = id && s.parent_id = None && not s.archived
                 && session_matches query s)
               sessions)
  in
  let pinned_ids = List.map (fun (s : session_entry) -> s.id) pinned_sessions in
  let slot_of id =
    if tabs_enabled then None
    else
      let slots =
        pinned
        |> List.filter (fun id ->
               List.exists
                 (fun (s : session_entry) ->
                   s.id = id && s.parent_id = None && not s.archived)
                 sessions)
        |> fun ids ->
        let rec take n = function
          | [] -> []
          | _ when n <= 0 -> []
          | item :: rest -> item :: take (n - 1) rest
        in
        take 9 ids
      in
      let rec go index = function
        | [] -> None
        | item :: rest ->
            if item = id then Some (index + 1) else go (index + 1) rest
      in
      go 0 slots
  in
  let option category (session : session_entry) =
    let deleting = to_delete = Some session.id in
    make_item ~value:session.id
      ~title:
        (if deleting then "Press ctrl+d again to confirm"
         else session.title)
      ~category ?footer:session.footer
      ?gutter:
        (match session.gutter with
         | Some _ as gutter -> gutter
         | None -> Option.map string_of_int (slot_of session.id))
      ?row_bg:
        (if deleting then
           Option.map
             (fun (theme : Tui_theme.t) ->
               theme.background_action_destructive.base)
             theme
         else None)
      ?row_fg:
        (if deleting then
           Option.map
             (fun (theme : Tui_theme.t) ->
               theme.text_action_destructive.base)
             theme
         else None)
      ~search_text:session.id ()
  in
  List.map (option "Pinned") pinned_sessions
  @ (listed
     |> List.filter (fun (s : session_entry) ->
            not (List.mem s.id pinned_ids))
     |> List.map (fun (session : session_entry) ->
            option
              (session_date_category ~now_ms session.updated_ms)
              session))

let session_dialog ?theme ?color_enabled ?current ?(all_projects = false)
    ?(tabs_enabled = true) ?(pinned = []) ?to_delete ?(filter = "")
    ?(selected = 0) ?(navigated = false) ?(search_state = `Idle)
    ~directory ~project_id ?project_name sessions =
  let options =
    session_options ?theme ~all_projects ~tabs_enabled ~pinned ?to_delete
      ~directory ~project_id ~filter sessions
  in
  (* dialog-session-list.tsx footer: scope toggle left,
     delete/rename right *)
  let footer_actions =
    [ ((if all_projects then "current directory" else "all projects"), "ctrl+a") ]
    @ (if tabs_enabled then [] else [ ("pin/unpin", "ctrl+f") ])
    @ [ ("delete", "ctrl+d"); ("rename", "ctrl+r") ]
  in
  (* dialog-session-list.tsx searchState wording *)
  let query = String.trim filter in
  let message, message_error =
    match search_state with
    | `Loading -> ("Loading sessions\u{2026}", false)
    | `Searching -> ("Searching sessions\u{2026}", false)
    | `Error ->
        ( (if query = "" then "Could not load sessions."
           else "Could not search sessions. Change the search to try again."),
          true )
    | `Idle ->
        ((if query = "" then "No sessions available" else "No sessions found"), false)
  in
  let dialog =
    create ?theme ?color_enabled ~kind:Sessions
      ~title:
        (match (all_projects, project_name) with
         | false, Some name when name <> "" -> "Sessions for " ^ name
         | _ -> "Sessions")
      ~title_placeholder:
        (match (all_projects, project_name) with
         | false, Some name when name <> "" ->
             "Search sessions in " ^ name
         | _ -> "Search sessions")
      ~size:Large ~search_in_title:true ~skip_filter:true
      ~empty_view:message ~no_match_view:message
      ~empty_error:message_error
      ~footer_actions ~footer_secondary:1 options
  in
  {
    dialog with
    filter;
    selected =
      max 0 (min selected (max 0 (List.length options - 1)));
    current;
    navigated;
  }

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
  | Ctrl_r
  | Ctrl_d
  | Tab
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
    (* select-controller.ts moveSelection wrap: past either end
       jumps to the opposite end, not modulo (page keys) *)
    let raw = state.selected + delta in
    let next = if raw < 0 then count - 1 else if raw >= count then 0 else raw in
    { state with selected = next; navigated = true; scroll_reveal = true }

(* Delete one grapheme cluster, not one code point: combining
   marks / ZWJ emoji / flags must not split (2.6.1 non-ASCII
   input class). *)
let drop_last_char s =
  match List.rev (Tui_util.graphemes s) with
  | [] -> s
  | last :: _ -> String.sub s 0 (String.length s - String.length last)

(* dialog-select.tsx keymap: navigation/submit resolve through
   the dialog.select.* keybind registry; escape/ctrl+c close,
   backspace/typing filter. [key_string] is the canonical
   config/keybind.ts notation for the event. *)
let step_bound bindings key_string (state : state) key =
  let bound name =
    match key_string with
    | Some ks -> Tui_keybind.matches bindings name ks
    | None -> false
  in
  if bound "dialog.select.prev" then (move state (-1), Continue)
  else if bound "dialog.select.next" then (move state 1, Continue)
  else if bound "dialog.select.page_up" then (move state (-10), Continue)
  else if bound "dialog.select.page_down" then (move state 10, Continue)
  else if bound "dialog.select.home" then
    ({ state with selected = 0; navigated = true; scroll_reveal = true }, Continue)
  else if bound "dialog.select.end" then
    let count = List.length (visible_options state) in
    ({ state with selected = max 0 (count - 1); navigated = true; scroll_reveal = true }, Continue)
  else if bound "dialog.select.submit" then
    match selected_option state with
    | None -> (state, Continue)
    | Some item -> (state, Select (strip_suggested item.value))
  else
    match key with
    | Escape -> (state, Close)
    | Ctrl_c when state.filter <> "" ->
        (* ui/dialog.tsx: ctrl+c clears the focused editor text
           before it closes the dialog *)
        ({ state with filter = ""; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true }, Continue)
    | Ctrl_c -> (state, Close)
    | Backspace when state.render_filter ->
        ( { state with filter = drop_last_char state.filter; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true },
          Continue )
    | Char text when state.render_filter ->
        ({ state with filter = state.filter ^ text; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true }, Continue)
    | _ -> (state, Continue)

let step (state : state) key =
  match key with
  | Escape -> (state, Close)
  | Ctrl_c when state.filter <> "" ->
      ({ state with filter = ""; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true }, Continue)
  | Ctrl_c -> (state, Close)
  | Up | Ctrl_p -> (move state (-1), Continue)
  | Down | Ctrl_n -> (move state 1, Continue)
  | Page_up -> (move state (-10), Continue)
  | Page_down -> (move state 10, Continue)
  | Home -> ({ state with selected = 0; navigated = true; scroll_reveal = true }, Continue)
  | End ->
      let count = List.length (visible_options state) in
      ({ state with selected = max 0 (count - 1); navigated = true; scroll_reveal = true }, Continue)
  | Enter -> (
      match selected_option state with
      | None -> (state, Continue)
      | Some item -> (state, Select (strip_suggested item.value)))
  | Backspace when state.render_filter ->
      ({ state with filter = drop_last_char state.filter; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true }, Continue)
  | Char text when state.render_filter ->
      ({ state with filter = state.filter ^ text; selected = 0; navigated = true; scroll_offset = 0; scroll_reveal = true }, Continue)
  | Backspace | Char _ | Left | Right | Ctrl_r | Ctrl_d | Tab | Other ->
      (state, Continue)

(* Outside a dialog: ctrl+p opens the palette; leader ctrl+x then a
   key runs the bound command (config/keybind.ts). *)
(* registerTimedLeader: pending until deadline (epoch seconds),
   config leader.timeout default 2000ms *)
type leader_state = Idle | Leader_pending of float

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
  | Idle, Char "\024" ->
      (Leader_pending (Host.gettimeofday () +. 2.0), Leader_armed)
  | Leader_pending _, Char text -> (
      match List.assoc_opt text leader_commands with
      | Some command -> (Idle, Run_command command)
      | None -> (Idle, Noop))
  | Leader_pending _, _ -> (Idle, Noop)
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
    (* Linear grouping: the model dialog can hold thousands of
       options; the naive append-per-item version spun the CPU for
       seconds on /models. Categories keep first-seen order, items
       keep their order within a category. *)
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
      options;
    List.rev_map
      (fun category -> (category, List.rev !(Hashtbl.find table category)))
      !order
  end


(* dialog-select.tsx optionDescription / optionFooter *)
let flatten (state : state) = state.flat && state.filter <> ""

let option_description (state : state) (item : item) =
  if flatten state then
    match item.search_description with
    | Some _ as value -> value
    | None -> item.description
  else
    match item.description with
    | Some text when Some text <> item.category -> Some text
    | _ -> None

let option_footer (state : state) (item : item) =
  if flatten state then
    match item.search_footer with
    | Some _ as value -> value
    | None -> (
        match item.category with
        | Some _ as value -> value
        | None -> item.footer)
  else item.footer

let footer_visible ~active (item : item) =
  (not item.footer_selected_only) || active

(* Listed entries in render order: category headers (paddingTop 1
   unless first), option rows, detail lines under their row. *)
type entry =
  | Category of string * bool (* title, first *)
  | Option_row of int * item (* flat index *)
  | Detail_line of string

let entries (state : state) =
  let index = ref 0 in
  let first = ref true in
  grouped state
  |> List.concat_map (fun (category, items) ->
         let header =
           if category = "" then []
           else [ Category (category, !first) ]
         in
         first := false;
         let rows =
           items
           |> List.concat_map (fun item ->
                  let row = Option_row (!index, item) in
                  incr index;
                  row :: List.map (fun d -> Detail_line d) item.details)
         in
         header @ rows)

let entry_height = function Category (_, first) -> if first then 1 else 2 | _ -> 1

(* --- geometry (ui/dialog.tsx + dialog-select.tsx) ---
   Box width dialogWidth capped at terminal-2, top gap height/4,
   paddingTop 1, header (search-in-title 1 row; otherwise title +
   optional description + blank + search input), gap 1, list
   scrollbox maxHeight floor(height/2)-6, reserved detail area,
   footerGap 1 + footer band 3 when actions exist, else one blank
   row at the bottom. Shared by the pixel renderer and mouse
   hit-testing so they cannot drift. *)
type layout = {
  box_x : int;
  box_y : int;
  box_width : int;
  header_y : int;
  header_height : int;
  list_y : int;
  list_height : int;
  scroll_offset : int; (* first visible entry row, in entry rows *)
  detail_y : int option;
  detail_height : int;
  footer_y : int option; (* band content row *)
  box_height : int;
  tight : bool; (* fit dialog dropped its vertical spacing *)
}


(* word-wrap line count (wrapMode="word"), for header/detail sizing *)
let wrap_line_count width text =
  if width <= 0 then 1
  else
    text |> String.split_on_char '\n'
    |> List.fold_left
         (fun total line ->
           let words =
             String.split_on_char ' ' line |> List.filter (fun w -> w <> "")
           in
           let lines, _ =
             List.fold_left
               (fun (lines, col) word ->
                 let w = text_width word in
                 if col = 0 then (lines, w)
                 else if col + 1 + w <= width then (lines, col + 1 + w)
                 else (lines + 1, w))
               (1, 0) words
           in
           total + lines)
         0

(* dialog-select.tsx searchInTitle: new-designs only, and not
   when renderFilter is off *)
let search_in_title (state : state) =
  state.new_designs && state.search_in_title && state.render_filter

let header_height ~width (state : state) =
  if search_in_title state then 1
  else
    1
    + (match if state.new_designs then state.description else None with
       | Some text ->
           let inner = max 1 (min (dialog_width state.size) (max 1 (width - 2)) - (2 * dialog_list_inset)) in
           max 1 (wrap_line_count inner text)
       | None -> 0)
    + (if state.render_filter then 2 else 0)

let detail_text (state : state) =
  match selected_option state with
  | Some (item : item) -> item.detail
  | None -> None

let has_detail (state : state) =
  state.new_designs
  && List.exists (fun (item : item) -> item.detail <> None) (visible_options state)

(* --- DialogFooter geometry (ui/dialog.tsx) ---
   secondary actions left, primary right. New designs: raised
   band, each item padded 1 cell a side (hover), secondary
   columnGap 1 / primary gap 1, secondary wraps. Legacy: plain
   text, gap 2, no band/padding. Narrow (<60): secondary group
   stacks in a column. [inset] is the DialogFooter inset prop
   (1 for DialogSelect, 0 for DialogLayout panels); the layout
   itself pads DIALOG_INSET, and the band gives back the item
   padding cell so labels keep their column. Cells are
   (action index, row, x, width) with x relative to the box. *)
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

let footer_rows ~new_designs ~inset ~box_width ~width ~secondary actions =
  match actions with
  | [] -> 0
  | _ ->
      footer_cells ~new_designs ~inset ~box_width ~width ~secondary actions
      |> List.fold_left (fun acc (_, row, _, _) -> max acc (row + 1)) 1


let layout ~width ~height (state : state) =
  let width = max 1 width and height = max 1 height in
  let bw = min (dialog_width state.size) (max 1 (width - 2)) in
  let box_x = max 0 ((width - bw) / 2) in
  let header_h = header_height ~width state in
  let listed = entries state in
  let total_rows =
    List.fold_left (fun acc e -> acc + entry_height e) 0 listed
  in
  let limit = max 0 (height / 2 - 6) in
  let list_height =
    if state.hide_list then 0
    else if listed = [] then 1
    else min total_rows limit
  in
  let detail_height =
    if has_detail state then
      1
      + (match detail_text state with
         | Some text ->
             let inner = max 1 (bw - (2 * dialog_list_inset)) in
             max 1 (wrap_line_count inner text)
         | None -> 1)
    else 0
  in
  let has_footer =
    state.footer_actions <> [] || state.buttons <> []
    || state.footer_text <> None
  in
  (* loose box: pad + header + gap + list + detail + footer
     gap/band or trailing pad (DialogLayout chrome) *)
  let footer_row_count =
    if state.footer_actions <> [] then
      footer_rows ~new_designs:state.new_designs ~inset:1 ~box_width:bw
        ~width ~secondary:state.footer_secondary state.footer_actions
    else if has_footer then 1
    else 0
  in
  let loose_height =
    1 + header_h + 1 + list_height + detail_height
    + if has_footer then 3 + footer_row_count else 1
  in
  (* ui/dialog.tsx fit/tight: tight once content exceeds the
     terminal, dropping pad/gap/trailing rows; top gap raised
     so nothing is cut *)
  let tight = state.fit && loose_height > height in
  let box_height = if tight then loose_height - 3 else loose_height in
  let base_y = int_of_float (Float.ceil (float_of_int height /. 4.0)) in
  let box_y =
    if state.centered then max 0 ((height - box_height) / 2)
    else if state.fit then
      let trailing = if tight then 0 else 1 in
      max 0 (min base_y (height - (box_height - trailing)))
    else base_y
  in
  let head = if tight then header_h else 1 + header_h + 1 in
  let list_y = box_y + head in
  let selected_row =
    let rec go row = function
      | [] -> 0
      | Option_row (index, _) :: _ when index = state.selected -> row
      | entry :: rest -> go (row + entry_height entry) rest
    in
    go 0 listed
  in
  let scroll_offset =
    if list_height <= 0 then 0
    else
      let base =
        if (not state.navigated) && state.current <> None then
          (* dialog-select.tsx scrollAfterLayout(center=true) on open *)
          selected_row - (list_height / 2)
        else state.scroll_offset
      in
      (* scrollToSelection(center=false): scroll only when the
         selection leaves the view; reveal at the near edge,
         first option scrolls to 0 (category header visible).
         Wheel sets scroll_reveal=false: view moves alone. *)
      let desired =
        if not state.scroll_reveal then base
        else if selected_row < base then
          if state.selected = 0 then 0 else selected_row
        else if selected_row >= base + list_height then
          selected_row - list_height + 1
        else base
      in
      max 0 (min (max 0 (total_rows - list_height)) desired)
  in
  let after_list = list_y + list_height + detail_height in
  let footer_y =
    if has_footer then
      Some (after_list + if tight then 1 else 2)
    else None
  in
  {
    box_x;
    box_y;
    box_width = bw;
    header_y = box_y + if tight then 0 else 1;
    header_height = header_h;
    list_y;
    list_height;
    scroll_offset;
    detail_y =
      (if detail_height > 0 then Some (list_y + list_height) else None);
    detail_height;
    footer_y;
    box_height;
    tight;
  }

(* Entry at a terminal cell, if it is an option row. *)
let option_at ~width ~height (state : state) ~x ~y =
  let lay = layout ~width ~height state in
  if x < lay.box_x || x >= lay.box_x + lay.box_width then None
  else if y < lay.list_y || y >= lay.list_y + lay.list_height then None
  else
    let target = lay.scroll_offset + (y - lay.list_y) in
    let rec go row = function
      | [] -> None
      | entry :: rest ->
          let h = entry_height entry in
          if target >= row && target < row + h then
            match entry with
            | Option_row (index, item) -> Some (index, item)
            | _ -> None
          else go (row + h) rest
    in
    go 0 (entries state)

(* Persist the effective view offset after a keyboard move, like
   the original scrollbox: the next reveal starts from here. *)
let sync_scroll ~width ~height (state : state) =
  let lay = layout ~width ~height state in
  if lay.scroll_offset = state.scroll_offset then state
  else { state with scroll_offset = lay.scroll_offset }

(* dialog-select.tsx scrollbox wheel: the view scrolls, the
   selection stays (scrollAcceleration default step 3 rows). *)
let wheel_step ~width ~height (state : state) delta =
  let lay = layout ~width ~height state in
  let total_rows =
    List.fold_left (fun acc e -> acc + entry_height e) 0 (entries state)
  in
  let max_offset = max 0 (total_rows - lay.list_height) in
  {
    state with
    scroll_offset = max 0 (min max_offset (lay.scroll_offset + delta));
    scroll_reveal = false;
  }

let inside_box ~width ~height (state : state) ~x ~y =
  let lay = layout ~width ~height state in
  x >= lay.box_x && x < lay.box_x + lay.box_width && y >= lay.box_y
  && y < lay.box_y + lay.box_height

(* esc close label cell span in the header row *)
let close_at ~width ~height (state : state) ~x ~y =
  let lay = layout ~width ~height state in
  y = lay.header_y
  && x >= lay.box_x + lay.box_width - dialog_list_inset - 3
  && x < lay.box_x + lay.box_width - dialog_list_inset

(* Footer action index at a cell: the exact cells the footer
   renders (footer_cells), including narrow stacking. *)
let footer_action_at ~width ~height (state : state) ~x ~y =
  let lay = layout ~width ~height state in
  match lay.footer_y with
  | Some fy when y >= fy ->
      footer_cells ~new_designs:state.new_designs ~inset:1
        ~box_width:lay.box_width ~width
        ~secondary:state.footer_secondary state.footer_actions
      |> List.find_map (fun (index, row, cx, w) ->
             if y = fy + row && x >= lay.box_x + cx && x < lay.box_x + cx + w
             then Some index
             else None)
  | _ -> None

(* --- mouse (dialog-select.tsx onMouseMove/Down/Up, dialog.tsx
   backdrop + esc label) --- *)

type mouse_kind = Mouse_move | Mouse_down | Mouse_up

type mouse_action =
  | Mouse_continue
  | Mouse_close
  | Mouse_select of string
  | Mouse_footer of int

let mouse_step ~width ~height (state : state) kind ~x ~y =
  match kind with
  | Mouse_move | Mouse_down -> (
      match option_at ~width ~height state ~x ~y with
      | Some (index, _) ->
          let lay = layout ~width ~height state in
          ( {
              state with
              selected = index;
              scroll_offset = lay.scroll_offset;
              scroll_reveal = false;
            },
            Mouse_continue )
      | None -> (state, Mouse_continue))
  | Mouse_up -> (
      match option_at ~width ~height state ~x ~y with
      | Some (index, item) ->
          let lay = layout ~width ~height state in
          ( {
              state with
              selected = index;
              scroll_offset = lay.scroll_offset;
              scroll_reveal = false;
            },
            Mouse_select (strip_suggested item.value) )
      | None ->
          if close_at ~width ~height state ~x ~y then (state, Mouse_close)
          else
            match footer_action_at ~width ~height state ~x ~y with
            | Some index -> (state, Mouse_footer index)
            | None ->
                if inside_box ~width ~height state ~x ~y then
                  (state, Mouse_continue)
                else (state, Mouse_close))

let render_lines ?color ~width ~height (state : state) =
  let theme = state.theme in
  let width, height = Tui_util.clamp_terminal_size width height in
  let box_width = min (dialog_width state.size) (max 1 (width - 2)) in
  let left = max 0 ((width - box_width) / 2) in
  let lay = layout ~width ~height state in
  let top = lay.box_y in
  let tight = lay.tight in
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
  let inset_line ?(inset = dialog_list_inset) text fg bold =
    let visible = truncate (box_width - (inset * 2)) text in
    dialog_line
      [
        (inset, styled ?color state ~bg (String.make inset ' '));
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
  let row index (item : item) =
    let active = index = state.selected in
    let current =
      item.current
      || (match state.current with Some value -> value = item.value | None -> false)
    in
    let description = option_description state item in
    let footer =
      if footer_visible ~active item then option_footer state item else None
    in
    let row_bg =
      if active then theme.background_action_primary.focused else bg
    in
    let title_fg =
      if active then theme.text_action_primary.focused
      else if current && not state.new_designs then
        theme.text_formfield.selected
      else theme.text_base
    in
    let secondary_fg =
      if active then theme.text_action_secondary.focused else theme.text_muted
    in
    let footer_fg =
      if item.footer_danger && not active then
        theme.text_feedback_error.base
      else secondary_fg
    in
    (* legacy rows have no selection bar (1-cell scroll pad) and
       mark current with ●; new designs ┃ + ▪ *)
    let bar = if active && state.new_designs then "┃" else " " in
    let marker =
      if current then if state.new_designs then "▪" else "●" else " "
    in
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
        ( text_width title_visible,
          styled ?color state ~fg:title_fg ~bg:row_bg
            ~bold:(active && not state.new_designs) title_visible );
        ( text_width description_visible,
          styled ?color state ~fg:secondary_fg ~bg:row_bg description_visible );
        (gap, styled ?color state ~bg:row_bg (String.make gap ' '));
        (text_width footer_text, styled ?color state ~fg:footer_fg ~bg:row_bg footer_text);
      ]
  in
  let list_lines =
    let options = visible_options state in
    if state.hide_list then []
    else if options = [] then
      [
        inset_line
          (empty_message state)
          (if state.empty_error then theme.text_feedback_error.base
           else theme.text_muted)
          false;
      ]
    else begin
      let index = ref 0 in
      (* thousands of model options: tail-recursive row building,
         the List.concat_map/List.map form overflowed small
         thread stacks *)
      grouped state
      |> List.fold_left
           (fun acc (category, items) ->
             let header_lines =
               if category = "" then []
               else
                 (if !index = 0 then [] else [ dialog_line [] ])
                 @ [ inset_line category theme.text_muted true ]
             in
             let rows =
               items
               |> Tui_util.map_tail (fun item ->
                      let line = row !index item in
                      incr index;
                      line)
             in
             List.rev_append (List.rev_append header_lines rows) acc)
           []
      |> List.rev
    end
  in
  let footer_lines =
    match (state.buttons, state.footer_text, state.footer_actions) with
    | _ :: _, _, _ ->
        let rendered =
          state.buttons
          |> List.mapi (fun index label ->
                 let active = index = state.selected in
                 styled ?color state
                   ~fg:
                     (if active then theme.text_action_primary.focused
                      else theme.text_muted)
                   ~bg:
                     (if active then
                        theme.background_action_primary.focused
                      else bg)
                   (" " ^ label ^ " "))
          |> String.concat ""
        in
        let visible =
          List.fold_left
            (fun acc label -> acc + text_width label + 2)
            0 state.buttons
        in
        (if tight then [] else [ dialog_line [] ])
        @ [
          dialog_line
            [
              ( max 0 (box_width - dialog_list_inset - visible),
                styled ?color state ~bg
                  (String.make
                     (max 0 (box_width - dialog_list_inset - visible))
                     ' ') );
              (visible, rendered);
            ];
        ]
    | [], Some footer, [] ->
        (if tight then [] else [ dialog_line [] ])
        @ [ inset_line footer theme.text_muted false ]
    | _, _, [] -> []
    | _, _, actions ->
        (* DialogFooter: secondary left, primary right; raised
           band + hover padding under new designs, plain legacy *)
        let band_bg =
          if state.new_designs then theme.dialog_background_raised_high
          else bg
        in
        let cells =
          footer_cells ~new_designs:state.new_designs ~inset:1 ~box_width
            ~width ~secondary:state.footer_secondary actions
        in
        let rows =
          List.fold_left (fun acc (_, row, _, _) -> max acc (row + 1)) 1 cells
        in
        let pad = if state.new_designs then 1 else 0 in
        let render_row row =
          let row_cells =
            cells
            |> List.filter (fun (_, r, _, _) -> r = row)
            |> List.sort (fun (_, _, a, _) (_, _, b, _) -> compare a b)
          in
          let segments, _ =
            List.fold_left
              (fun (segments, cursor) (index, _, cx, w) ->
                let title, key = List.nth actions index in
                let gap = max 0 (cx - cursor) in
                let label =
                  styled ?color state ~bg:band_bg (String.make pad ' ')
                  ^ styled ?color state ~fg:theme.text_base ~bg:band_bg title
                  ^ (if key = "" then ""
                     else
                       styled ?color state ~fg:theme.text_muted ~bg:band_bg
                         (" " ^ key))
                  ^ styled ?color state ~bg:band_bg (String.make pad ' ')
                in
                ( segments
                  @ [
                      (gap, styled ?color state ~bg:band_bg (String.make gap ' '));
                      (w, label);
                    ],
                  cx + w ))
              ([], 0) row_cells
          in
          (* band spans the whole box; legacy line is dialog bg *)
          String.make left ' '
          ^ String.concat "" (List.map snd segments)
          ^ styled ?color state ~bg:band_bg
              (String.make
                 (max 0
                    (box_width
                    - List.fold_left (fun acc (w, _) -> acc + w) 0 segments))
                 ' ')
          ^ String.make (max 0 (width - left - box_width)) ' '
        in
        (if tight then [] else [ dialog_line [] ])
        @ List.init rows render_row
  in
  let body_lines =
    if search_in_title state then []
    else
      inset_line state.title theme.text_base (not state.new_designs)
      :: (match if state.new_designs then state.description else None with
          | Some text -> [ inset_line text theme.text_muted false ]
          | None -> [])
      @
      if state.render_filter then
        [
          dialog_line [];
          inset_line
            (if state.filter = "" then state.title_placeholder
             else state.filter)
            (if state.filter = "" then theme.text_muted
             else theme.text_base)
            false;
        ]
      else []
  in
  let pad = if tight then [] else [ dialog_line [] ] in
  let list_lines =
    if state.hide_list then list_lines
    else
      let window =
        list_lines
        |> List.filteri (fun i _ ->
               i >= lay.scroll_offset
               && i < lay.scroll_offset + lay.list_height)
      in
      window
      @ List.init
          (max 0 (lay.list_height - List.length window))
          (fun _ -> dialog_line [])
  in
  let dialog =
    pad
    @ (if search_in_title state then [ header ] else body_lines)
    @ pad @ list_lines @ footer_lines @ pad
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
