(* TUI dialogs beyond the select family, 1:1 opencode:
   ui/dialog-help.tsx, component/dialog-config.tsx (Settings),
   dialog-status.tsx, dialog-debug.tsx, dialog-variant.tsx,
   dialog-mcp.tsx, dialog-skill.tsx, dialog-session-rename.tsx,
   component/usage.tsx. Select-shaped dialogs reuse Tui_dialog;
   info panels render with the ui/dialog.tsx layout constants
   (width 60/88, top gap height/4, list inset 4, esc header).
   Pure state/step/render; effects (config save, mcp toggle,
   rename submit, clipboard) return as actions for the caller. *)

type mcp_server = {
  name : string;
  status : string; (* connected|failed|disabled|needs_auth|pending *)
  error : string option;
  integration_id : string option;
}

(* --- DialogHelp --- *)

let help_title = "Help"
let help_close_label = "esc/enter"

let help_text palette_shortcut =
  "Press " ^ palette_shortcut
  ^ " to see all available actions and commands in any context."

(* return/escape close; footer primary ok/enter *)
let help_step = function
  | Tui_dialog.Enter | Tui_dialog.Escape | Tui_dialog.Ctrl_c -> `Close
  | _ -> `Continue

(* --- DialogStatus --- *)

let status_title = "Status"

let status_lines servers =
  match servers with
  | [] -> [ "No MCP servers" ]
  | _ ->
      let header =
        Printf.sprintf "%d MCP server%s" (List.length servers)
          (if List.length servers = 1 then "" else "s")
      in
      header
      :: List.map
           (fun (server : mcp_server) ->
             let detail =
               match server.status with
               | "connected" -> "Connected"
               | "failed" -> Option.value server.error ~default:"failed"
               | "disabled" -> "Disabled in configuration"
               | "needs_auth" ->
                   "Needs authentication: "
                   ^ Option.value server.error ~default:""
               | other -> other
             in
             "• " ^ server.name ^ " " ^ detail)
           servers

(* --- DialogDebug --- *)

let debug_title = "Debug"
let debug_description = "Share this when reporting an issue"
let debug_copied_toast = "Debug info copied to clipboard"

type debug_entry = { label : string; value : string }

let debug_entries ~version ~channel ~date ~os ~terminal ~session_id ~model =
  [
    { label = "Version"; value = version ^ " (" ^ channel ^ ")" };
    { label = "Date"; value = date };
    { label = "OS"; value = os };
    { label = "Terminal"; value = terminal };
    { label = "Session ID"; value = Option.value session_id ~default:"n/a" };
    { label = "Model"; value = Option.value model ~default:"n/a" };
  ]

let debug_copy_text entries =
  entries
  |> List.map (fun entry -> entry.label ^ ": " ^ entry.value)
  |> String.concat "\n"

let debug_lines entries =
  List.map
    (fun entry ->
      let label =
        entry.label ^ String.make (max 0 (10 - String.length entry.label)) ' '
      in
      label ^ " " ^ entry.value)
    entries

(* new-designs: c copies; legacy: return copies *)
let debug_step ~new_designs copied = function
  | Tui_dialog.Escape | Tui_dialog.Ctrl_c -> `Close
  | Tui_dialog.Char "c" when new_designs -> `Copy (not copied)
  | Tui_dialog.Enter when not new_designs -> `Copy (not copied)
  | _ -> `Continue

let debug_footer_action ~new_designs ~copied =
  ( (if copied then "✓ copied" else "copy"),
    if new_designs then "c" else "enter" )

(* --- DialogVariant --- *)

let variant_dialog ?theme ?color_enabled ?current variants =
  let options =
    Tui_dialog.make_item ~value:"default" ~title:"Default" ()
    :: (variants
       |> List.filter (fun variant -> variant <> "default")
       |> List.map (fun variant ->
              Tui_dialog.make_item ~value:variant ~title:variant ()))
  in
  Tui_dialog.create ?theme ?color_enabled
    ~current:(Option.value current ~default:"default")
    ~kind:Tui_dialog.Commands ~title:"Select variant"
    ~title_placeholder:"Search variants" ~flat:true
    ~render_filter:false options

(* variant.set(undefined) for default *)
let variant_value = function "default" -> None | variant -> Some variant

(* --- DialogSkill --- *)

type skill = { id : string; skill_name : string; description : string option }

type skill_load = Loading | Loaded of skill list | Failed of string

let collapse_ws text =
  let buffer = Buffer.create (String.length text) in
  let pending_space = ref false in
  String.iter
    (fun char ->
      if char = ' ' || char = '\t' || char = '\n' || char = '\r' then
        pending_space := Buffer.length buffer > 0
      else begin
        if !pending_space then Buffer.add_char buffer ' ';
        pending_space := false;
        Buffer.add_char buffer char
      end)
    text;
  Buffer.contents buffer

let skill_dialog ?theme ?color_enabled load =
  let options =
    match load with
    | Loaded skills ->
        let max_width =
          List.fold_left
            (fun acc skill -> max acc (String.length skill.skill_name))
            0 skills
        in
        skills
        |> List.map (fun skill ->
               let title =
                 skill.skill_name
                 ^ String.make (max_width - String.length skill.skill_name) ' '
               in
               let description =
                 match skill.description with
                 | Some text ->
                     let text = collapse_ws text in
                     if text = "" then None else Some text
                 | None -> None
               in
               Tui_dialog.make_item ~value:skill.id ~title ?description
                 ?detail:description ())
    | Loading | Failed _ -> []
  in
  (* dialog-skill.tsx: no placeholder (default "Search"),
     renderFilter off while loading/error, empty/noMatch views *)
  let empty_view, render_filter =
    match load with
    | Loading -> ("Loading skills\xe2\x80\xa6", false)
    | Failed message ->
        ( "Could not load skills\n" ^ message
          ^ "\nClose and reopen Skills to try again.",
          false )
    | Loaded _ -> ("No skills available", true)
  in
  Tui_dialog.create ?theme ?color_enabled ~kind:Tui_dialog.Commands
    ~title:"Skills" ~title_placeholder:"Search"
    ~size:Tui_dialog.Large ~empty_view
    ~no_match_view:"No skills found" ~render_filter options

let skill_empty_lines = function
  | Loading -> [ "Loading skills…" ]
  | Failed message ->
      [
        "Could not load skills";
        message;
        "Close and reopen Skills to try again.";
      ]
  | Loaded [] -> [ "No skills available" ]
  | Loaded _ -> []

let skill_no_match = "No skills found"

(* --- DialogMcp --- *)

let mcp_status_label ~loading (server : mcp_server) =
  if loading || server.status = "pending" then "Connecting …"
  else
    match server.status with
    | "connected" -> "Connected ✓"
    | "failed" -> "Failed !"
    | "needs_auth" -> "Sign in required →"
    | _ -> "Disabled ○"

let mcp_toggle_title (server : mcp_server option) =
  match server with
  | Some { status = "connected"; _ } -> "disconnect"
  | Some { status = "failed"; _ } -> "retry"
  | Some { status = "needs_auth"; _ } -> "sign in"
  | _ -> "connect"

(* dialog-mcp.tsx actions/footerHints: toggle (space, primary,
   title by focused status) then view error enter when the
   focused server has an error *)
let mcp_footer_actions (servers : mcp_server list) focused =
  let server =
    match focused with
    | Some name -> List.find_opt (fun s -> s.name = name) servers
    | None -> List.nth_opt servers 0
  in
  [ (mcp_toggle_title server, "space") ]
  @ (match server with
     | Some { error = Some _; _ } -> [ ("view error", "enter") ]
     | _ -> [])

let mcp_dialog ?theme ?color_enabled ?initial ?(loading = []) (servers : mcp_server list) =
  let servers =
    List.stable_sort (fun (a : mcp_server) (b : mcp_server) -> compare a.name b.name) servers
  in
  let options =
    servers
    |> List.map (fun (server : mcp_server) ->
           Tui_dialog.make_item ~value:server.name ~title:server.name
             ~footer:(mcp_status_label ~loading:(List.mem server.name loading) server)
             ())
  in
  Tui_dialog.create ?theme ?color_enabled ?current:initial
    ~kind:Tui_dialog.Commands ~title:"MCP servers"
    ~title_placeholder:"Search MCP servers" ~search_in_title:true
    ~footer_actions:(mcp_footer_actions servers initial) options

type mcp_select =
  | Mcp_sign_in of string (* integrationID *)
  | Mcp_detail of mcp_server
  | Mcp_nothing

let mcp_select (servers : mcp_server list) name =
  match List.find_opt (fun server -> server.name = name) servers with
  | None -> Mcp_nothing
  | Some server -> (
      match (server.status, server.integration_id, server.error) with
      | "needs_auth", Some integration, _ -> Mcp_sign_in integration
      | ("failed" | "needs_auth"), _, Some _ -> Mcp_detail server
      | _ -> Mcp_nothing)

(* --- DialogConfig (Settings) --- *)

type setting_value = SBool of bool | SString of string | SNumber of float

type setting = {
  title : string;
  category : string;
  path : string list;
  description : string;
  default : setting_value;
  rich_media_default : setting_value option;
  values : setting_value list option;
  labels : string list option;
  step : float option;
  min_value : float option;
  max_value : float option;
  format : (setting_value -> string) option;
  keywords : string list;
  opens_picker : bool; (* theme.name opens DialogThemeList *)
}

let setting ?rich_media_default ?values ?labels ?step ?min_value ?max_value
    ?format ?(keywords = []) ?(opens_picker = false) ~title ~category ~path
    ~description ~default () =
  {
    title;
    category;
    path;
    description;
    default;
    rich_media_default;
    values;
    labels;
    step;
    min_value;
    max_value;
    format;
    keywords;
    opens_picker;
  }

let bool_values = [ SBool false; SBool true ]
let bool_labels = [ "off"; "on" ]
let strings values = List.map (fun value -> SString value) values

(* dialog-config.tsx settings registry, verbatim order *)
let settings =
  [
    setting ~title:"Theme" ~category:"Appearance" ~path:[ "theme"; "name" ]
      ~description:"Color theme used across the interface"
      ~default:(SString "opencode") ~keywords:[ "color scheme"; "colors" ]
      ~opens_picker:true ();
    setting ~title:"Color mode" ~category:"Appearance"
      ~path:[ "theme"; "mode" ]
      ~description:"Dark or light variant, or follow the system"
      ~default:(SString "system") ~values:(strings [ "system"; "dark"; "light" ])
      ~keywords:[ "dark mode"; "light mode"; "system theme" ] ();
    setting ~title:"Animations" ~category:"Appearance" ~path:[ "animations" ]
      ~description:"Whether spinners and transitions animate"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "motion"; "effects" ] ();
    setting ~title:"Sidebar" ~category:"Session" ~path:[ "session"; "sidebar" ]
      ~description:"Whether the sidebar shows when there is room"
      ~default:(SString "auto") ~values:(strings [ "hide"; "auto" ])
      ~keywords:[ "side panel" ] ();
    setting ~title:"Scrollbar" ~category:"Session"
      ~path:[ "session"; "scrollbar" ]
      ~description:"Whether a scrollbar is shown next to the chat"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "scroll bar" ] ();
    setting ~title:"Scroll on send" ~category:"Session"
      ~path:[ "session"; "submit_scroll" ]
      ~description:"Whether sending a prompt jumps to the latest message"
      ~default:(SString "bottom") ~values:(strings [ "bottom"; "keep" ])
      ~labels:[ "jump to latest"; "keep position" ]
      ~keywords:[ "submit"; "scroll position"; "jump to latest"; "follow" ] ();
    setting ~title:"Thinking" ~category:"Session"
      ~path:[ "session"; "thinking" ]
      ~description:"Whether model thinking is shown in the chat"
      ~default:(SString "hide") ~values:(strings [ "hide"; "show" ])
      ~keywords:[ "reasoning"; "chain of thought" ] ();
    setting ~title:"Markdown" ~category:"Session"
      ~path:[ "session"; "markdown" ]
      ~description:"Whether chat markdown is rendered or shown as source"
      ~default:(SString "rendered") ~values:(strings [ "source"; "rendered" ])
      ~keywords:[ "syntax"; "concealment"; "rendering" ] ();
    setting ~title:"Tool grouping" ~category:"Session"
      ~path:[ "session"; "grouping" ]
      ~description:"Whether consecutive reads and searches are grouped"
      ~default:(SString "auto") ~values:(strings [ "none"; "auto" ])
      ~keywords:[ "transcript"; "messages"; "reads"; "searches" ] ();
    setting ~title:"Verbosity" ~category:"Session"
      ~path:[ "session"; "verbosity" ]
      ~description:"How much tool activity is shown in the chat"
      ~default:(SString "low") ~values:(strings [ "low"; "medium"; "high" ])
      ~keywords:[ "detail"; "activity"; "summary"; "transcript" ] ();
    setting ~title:"Transcript images" ~category:"Session"
      ~path:[ "session"; "image_preview" ]
      ~description:"Whether images are shown in the chat"
      ~default:(SBool false) ~rich_media_default:(SBool true)
      ~values:bool_values ~labels:bool_labels
      ~keywords:[ "attachments"; "images"; "tool output" ] ();
    setting ~title:"TPS" ~category:"Session" ~path:[ "session"; "tps" ]
      ~description:"Whether tokens per second are shown for responses"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "tokens per second"; "throughput" ] ();
    setting ~title:"New session location" ~category:"Session"
      ~path:[ "session"; "new_location" ]
      ~description:"Directory new sessions start in"
      ~default:(SString "launch") ~values:(strings [ "launch"; "inherit" ])
      ~labels:[ "launch directory"; "active session" ]
      ~keywords:[ "directory"; "cwd"; "inherit" ] ();
    setting ~title:"Permissions" ~category:"Session"
      ~path:[ "session"; "permissions" ]
      ~description:"Whether permission requests ask you or auto accept"
      ~default:(SString "prompt") ~values:(strings [ "prompt"; "autoaccept" ])
      ~labels:[ "prompt"; "auto accept" ]
      ~keywords:[ "approve"; "accept"; "permission requests" ] ();
    setting ~title:"Mode" ~category:"Tabs" ~path:[ "tabs"; "mode" ]
      ~description:"Whether sessions open in tabs" ~default:(SString "auto")
      ~values:(strings [ "off"; "on"; "auto" ]) ();
    setting ~title:"Scope" ~category:"Tabs" ~path:[ "tabs"; "scope" ]
      ~description:"Whether tabs are per directory or shared everywhere"
      ~default:(SString "cwd") ~values:(strings [ "cwd"; "global" ])
      ~labels:[ "current directory"; "global" ] ();
    setting ~title:"Layout" ~category:"Tabs" ~path:[ "tabs"; "layout" ]
      ~description:"Whether tabs run along the top or down the side"
      ~default:(SString "horizontal")
      ~values:(strings [ "horizontal"; "vertical" ])
      ~keywords:[ "sidebar"; "orientation"; "left" ] ();
    setting ~title:"Indicators" ~category:"Tabs" ~path:[ "tabs"; "indicators" ]
      ~description:"Whether tabs show status icons or always numbers"
      ~default:(SString "status") ~values:(strings [ "status"; "numbers" ])
      ~labels:[ "status icons"; "always show numbers" ]
      ~keywords:[ "tab numbers"; "number mode"; "status icons" ] ();
    setting ~title:"Layout" ~category:"Diffs" ~path:[ "diffs"; "view" ]
      ~description:"Whether diffs are side by side or in one column"
      ~default:(SString "auto") ~values:(strings [ "auto"; "split"; "unified" ])
      ~keywords:[ "diff layout"; "split diff"; "unified diff" ] ();
    setting ~title:"Wrapping" ~category:"Diffs" ~path:[ "diffs"; "wrap" ]
      ~description:"Whether long lines in diffs wrap"
      ~default:(SString "word") ~values:(strings [ "none"; "word" ])
      ~keywords:[ "diff wrap"; "word wrap"; "line wrap" ] ();
    setting ~title:"File tree" ~category:"Diffs" ~path:[ "diffs"; "tree" ]
      ~description:"Whether a file tree is shown next to diffs"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "diff files" ] ();
    setting ~title:"Single patch" ~category:"Diffs" ~path:[ "diffs"; "single" ]
      ~description:"Whether diffs show one file at a time"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "one file"; "selected file" ] ();
    setting ~title:"Scroll speed" ~category:"Input" ~path:[ "scroll"; "speed" ]
      ~description:"How far each scroll step moves" ~default:(SNumber 3.0)
      ~step:0.25 ~min_value:0.25 ~max_value:10.0
      ~format:(function
        | SNumber value -> Printf.sprintf "%.2f" value
        | _ -> "")
      ~keywords:[ "scrolling" ] ();
    setting ~title:"Acceleration" ~category:"Input"
      ~path:[ "scroll"; "acceleration" ]
      ~description:"Whether scrolling speeds up the faster you scroll"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "scroll acceleration" ] ();
    setting ~title:"Mouse" ~category:"Input" ~path:[ "mouse" ]
      ~description:"Whether the interface responds to the mouse"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "mouse capture" ] ();
    setting ~title:"Editor context" ~category:"Input"
      ~path:[ "prompt"; "editor" ]
      ~description:"Whether your editor's selection is added to prompts"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "file context"; "prompt context"; "editor selection" ] ();
    setting ~title:"Large pastes" ~category:"Input" ~path:[ "prompt"; "paste" ]
      ~description:"Whether large pastes are summarized or shown in full"
      ~default:(SString "compact") ~values:(strings [ "compact"; "full" ])
      ~keywords:[ "paste summary"; "clipboard"; "pasted content" ] ();
    setting ~title:"Image previews" ~category:"Input"
      ~path:[ "prompt"; "image_preview" ]
      ~description:"Whether attached images are previewed in the prompt"
      ~default:(SBool false) ~rich_media_default:(SBool true)
      ~values:bool_values ~labels:bool_labels
      ~keywords:[ "attachments"; "clipboard"; "images"; "prompt" ] ();
    setting ~title:"Shortcut hints" ~category:"Input"
      ~path:[ "prompt"; "hints" ]
      ~description:"Whether agent and command shortcuts are shown under the prompt"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:
        [ "footer hints"; "keybind hints"; "tab agents"; "ctrl+p commands";
          "prompt" ]
      ();
    setting ~title:"Leader timeout" ~category:"Input"
      ~path:[ "leader"; "timeout" ]
      ~description:"How long the leader key waits for the next key"
      ~default:(SNumber 2000.0) ~step:250.0 ~min_value:250.0
      ~max_value:10000.0
      ~format:(function
        | SNumber value -> Printf.sprintf "%g ms" value
        | _ -> "")
      ~keywords:[ "leader key"; "shortcut timeout" ] ();
    setting ~title:"Notifications" ~category:"Alerts"
      ~path:[ "attention"; "notifications" ]
      ~description:"Whether to notify when a session needs attention"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "system notifications"; "desktop notifications"; "alerts" ]
      ();
    setting ~title:"Sounds" ~category:"Alerts" ~path:[ "attention"; "sound" ]
      ~description:"Whether a sound plays when a session needs attention"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "audio"; "sound effects"; "alerts" ] ();
    setting ~title:"Volume" ~category:"Alerts" ~path:[ "attention"; "volume" ]
      ~description:"Volume of alert sounds" ~default:(SNumber 0.4) ~step:0.1
      ~min_value:0.0 ~max_value:1.0
      ~format:(function
        | SNumber value -> Printf.sprintf "%d%%" (int_of_float (Float.round (value *. 100.0)))
        | _ -> "")
      ~keywords:[ "sound volume"; "audio volume" ] ();
    setting ~title:"Release highlights" ~category:"Alerts"
      ~path:[ "highlights" ]
      ~description:"Whether release highlights are shown after an update"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "what's new"; "changelog"; "release notes" ] ();
    setting ~title:"Window title" ~category:"Terminal"
      ~path:[ "terminal"; "title" ]
      ~description:"Whether the window title shows the current session"
      ~default:(SBool true) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "terminal title"; "tab title" ] ();
    setting ~title:"Copy behavior" ~category:"Terminal"
      ~path:[ "terminal"; "copy" ]
      ~description:"Whether selecting text copies it"
      ~default:(SString "select") ~values:(strings [ "manual"; "select" ])
      ~keywords:[ "selection"; "clipboard" ] ();
    setting ~title:"Developer tools" ~category:"Debug"
      ~path:[ "debug"; "devtools" ]
      ~description:"Whether the developer tools bar is shown"
      ~default:(SBool false) ~values:bool_values ~labels:bool_labels
      ~keywords:[ "debug bar"; "developer tools" ] ();
  ]

let setting_id setting = String.concat "." setting.path

let setting_value ?(rich_media = false) stored setting =
  match stored with
  | Some value -> value
  | None -> (
      match (rich_media, setting.rich_media_default) with
      | true, Some value -> value
      | _ -> setting.default)

let setting_display stored setting =
  let current = setting_value stored setting in
  match setting.format with
  | Some format -> format current
  | None -> (
      match setting.values with
      | None -> (
          match current with
          | SBool value -> string_of_bool value
          | SString value -> value
          | SNumber value -> Printf.sprintf "%g" value)
      | Some values -> (
          let rec index_of index = function
            | [] -> None
            | value :: rest ->
                if value = current then Some index
                else index_of (index + 1) rest
          in
          match index_of 0 values with
          | None -> (
              match current with
              | SBool value -> string_of_bool value
              | SString value -> value
              | SNumber value -> Printf.sprintf "%g" value)
          | Some index -> (
              match setting.labels with
              | Some labels when index < List.length labels ->
                  List.nth labels index
              | _ -> (
                  match current with
                  | SBool value -> string_of_bool value
                  | SString value -> value
                  | SNumber value -> Printf.sprintf "%g" value))))

(* change(direction): cycle values with wrap, or step clamped;
   None when unchanged (saving/no-op in the original) *)
let setting_change ?theme_names stored setting direction =
  let current = setting_value stored setting in
  let choices =
    if setting_id setting = "theme.name" then
      Option.map
        (fun names ->
          names
          |> List.sort (fun a b ->
                 compare (String.lowercase_ascii a) (String.lowercase_ascii b))
          |> strings)
        theme_names
    else setting.values
  in
  match choices with
  | Some choices ->
      let count = List.length choices in
      if count = 0 then None
      else
        let rec index_of index = function
          | [] -> -1
          | value :: rest ->
              if value = current then index else index_of (index + 1) rest
        in
        let next =
          List.nth choices
            (((index_of 0 choices + direction) mod count + count) mod count)
        in
        if next = current then None else Some next
  | None -> (
      match (current, setting.step, setting.min_value, setting.max_value) with
      | SNumber value, Some step, Some min_value, Some max_value ->
          let next =
            Float.min max_value
              (Float.max min_value (value +. (float_of_int direction *. step)))
          in
          if next = value then None else Some (SNumber next)
      | _ -> None)

let config_dialog ?theme ?color_enabled ?current ?selected_id
    ?(new_designs = true) ~stored () =
  (* dialog-config.tsx: new designs show the selected setting
     description in the detail area and a DialogSelectChoice
     footer (selected: \xe2\x80\xb9 value \xe2\x80\xba, theme: value \xe2\x86\xb5;
     unselected padded), no current marker, no footer hints.
     Legacy: current marker + change \xe2\x86\x90/\xe2\x86\x92 hint. *)
  let selected_id =
    match selected_id with Some _ as value -> value | None -> current
  in
  let options =
    settings
    |> List.mapi (fun index setting ->
           let value = setting_display (stored setting) setting in
           let footer =
             if not new_designs then value
             else if selected_id = Some (setting_id setting) then
               if setting_id setting = "theme.name" then value ^ " \xe2\x86\xb5"
               else "\xe2\x80\xb9 " ^ value ^ " \xe2\x80\xba"
             else "  " ^ value ^ "  "
           in
           Tui_dialog.make_item
             ~value:(string_of_int index) ~title:setting.title
             ~category:setting.category
             ~search_text:(String.concat " " setting.keywords)
             ~footer ~detail:setting.description ())
  in
  let current_index =
    match current with
    | None -> None
    | Some id ->
        let rec find index = function
          | [] -> None
          | setting :: rest ->
              if setting_id setting = id then Some (string_of_int index)
              else find (index + 1) rest
        in
        find 0 settings
  in
  Tui_dialog.create ?theme ?color_enabled
    ?current:(if new_designs then None else current_index)
    ~kind:Tui_dialog.Commands ~title:"Settings"
    ~title_placeholder:"Search settings" ~filter_threshold:0.7
    ~search_in_title:true
    ~footer_actions:
      (if new_designs then [] else [ ("change", "\xe2\x86\x90/\xe2\x86\x92") ])
    options
  |> fun dialog ->
  (* focusTarget=current in both designs *)
  match current_index with
  | None -> dialog
  | Some value ->
      let rec find index = function
        | [] -> dialog
        | (item : Tui_dialog.item) :: rest ->
            if item.value = value then
              { dialog with Tui_dialog.selected = index; navigated = true }
            else find (index + 1) rest
      in
      find 0 (Tui_dialog.visible_options dialog)

(* --- DialogSessionRename (ui/dialog-prompt) --- *)

let rename_title = "Rename session"
let rename_placeholder = "Session title"

let rename_confirm value =
  let title = String.trim value in
  if title = "" then None else Some title

let rename_error message = "Failed to rename session: " ^ message

(* --- DialogUsage --- *)

let usage_title = "Usage"
let usage_loading = "Loading…"

let usage_no_limits model_name = "No limits apply to " ^ model_name ^ "."


(* Structured DialogUsage rows (component/usage.tsx): Go windows
   first under "OpenCode Go" (description resets..., footer percent
   used, error-colored when limited), then model rows under
   "Console limits" when Go exists; a model row's "$X left" footer
   shows only while selected and is error-colored at out/reached.
   Selecting a model row opens DialogUsageModel. *)
type usage_row = {
  usage_value : string; (* go:<window> or provider/model *)
  usage_title : string;
  usage_category : string option;
  usage_description : string option;
  usage_footer : string option;
  usage_footer_danger : bool;
  usage_footer_selected_only : bool;
}

let usage_row ?category ?description ?footer ?(footer_danger = false)
    ?(footer_selected_only = false) ~value ~title () =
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
  | Usage_loading_view
  | Usage_signed_out_view
  | Usage_limits_view of { description : string; rows : usage_row list }
  | Usage_lines_view of string list

let usage_signed_out_text =
  "Sign in to OpenCode Console with /connect to see your workspace's \
   usage limits."

let usage_empty_text =
  "No limits apply to your models. Paid models stop only if the \
   workspace runs out of credits."

let usage_dialog ?theme ?color_enabled ~description rows =
  let options =
    rows
    |> List.map (fun row ->
           Tui_dialog.make_item ~value:row.usage_value
             ~title:row.usage_title ?category:row.usage_category
             ?description:row.usage_description ?footer:row.usage_footer
             ~footer_danger:row.usage_footer_danger
             ~footer_selected_only:row.usage_footer_selected_only ())
  in
  Tui_dialog.create ?theme ?color_enabled ~kind:Tui_dialog.Commands
    ~title:usage_title ~title_placeholder:"Search models"
    ?description:(if description = "" then None else Some description)
    ~empty_view:usage_empty_text options

(* DialogUsageModel: every limit on one model, the binding one
   marked. [limits] are (spent, budget, scope) preformatted. *)
type usage_model_detail = {
  model_name : string;
  left : string option; (* "$X" *)
  resets : string option;
  short : bool; (* out / reached: remaining in error color *)
  reached : bool;
  limits : (string * string * string) list;
}

(* --- info panel rendering (ui/dialog.tsx DialogLayout) --- *)

type panel = {
  title : string;
  close_label : string;
  lines : string list;
  muted_lines : int list; (* line indices in muted color *)
  footer_actions : (string * string) list;
  footer_secondary : int; (* leading actions on the left *)
  size : Tui_dialog.size;
  new_designs : bool;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let make_panel ?(close_label = "esc") ?(footer_actions = [])
    ?(footer_secondary = 0) ?(muted_lines = [])
    ?(size = Tui_dialog.Medium) ?(new_designs = true)
    ?(theme = Tui_theme.default) ?(color_enabled = true) ~title lines =
  {
    title;
    close_label;
    lines;
    muted_lines;
    footer_actions;
    footer_secondary;
    size;
    new_designs;
    theme;
    color_enabled;
  }

let help_panel ?theme ?color_enabled palette_shortcut =
  make_panel ?theme ?color_enabled ~title:help_title
    ~close_label:help_close_label
    ~footer_actions:[ ("ok", "enter") ]
    [ help_text palette_shortcut ]

let status_panel ?theme ?color_enabled servers =
  make_panel ?theme ?color_enabled ~title:status_title (status_lines servers)

let debug_panel ?theme ?color_enabled ~new_designs ~copied entries =
  make_panel ?theme ?color_enabled ~title:debug_title
    ~size:Tui_dialog.Large
    ~footer_actions:[ debug_footer_action ~new_designs ~copied ]
    (debug_lines entries)

let usage_panel ?theme ?color_enabled lines =
  make_panel ?theme ?color_enabled ~title:usage_title lines

let render_panel_lines ~width ~height (panel : panel) =
  let theme = panel.theme in
  let width = max 1 width and height = max 1 height in
  let box_width =
    min (Tui_dialog.dialog_width panel.size) (max 1 (width - 2))
  in
  let left = max 0 ((width - box_width) / 2) in
  let top = int_of_float (Float.ceil (float_of_int height /. 4.0)) in
  let bg = theme.dialog_background_base in
  let styled = Tui_theme.style ~enabled:panel.color_enabled in
  let blank = String.make width ' ' in
  let dialog_line segments =
    let rendered = String.concat "" (List.map snd segments) in
    let visible = List.fold_left (fun acc (w, _) -> acc + w) 0 segments in
    String.make left ' ' ^ rendered
    ^ styled ~bg (String.make (max 0 (box_width - visible)) ' ')
    ^ String.make (max 0 (width - left - box_width)) ' '
  in
  let inset = Tui_dialog.dialog_inset in
  let header =
    let inner = box_width - (inset * 2) in
    let shown = Tui.truncate (max 0 (inner - String.length panel.close_label - 1)) panel.title in
    let gap =
      max 1 (inner - Tui.text_width shown - String.length panel.close_label)
    in
    dialog_line
      [
        (inset, styled ~bg (String.make inset ' '));
        ( Tui.text_width shown,
          styled ~fg:theme.text_base ~bg ~bold:(not panel.new_designs) shown );
        (gap, styled ~bg (String.make gap ' '));
        ( String.length panel.close_label,
          styled ~fg:theme.text_muted ~bg panel.close_label );
      ]
  in
  let body =
    panel.lines
    |> List.mapi (fun index line ->
           let visible = Tui.truncate (box_width - (inset * 2)) line in
           let fg =
             if List.mem index panel.muted_lines then theme.text_muted
             else theme.text_base
           in
           dialog_line
             [
               (inset, styled ~bg (String.make inset ' '));
               (Tui.text_width visible, styled ~fg ~bg visible);
             ])
  in
  let footer =
    match panel.footer_actions with
    | [] -> []
    | actions ->
        let band_bg =
          if panel.new_designs then theme.dialog_background_raised_high
          else bg
        in
        let cells =
          Tui_dialog.footer_cells ~new_designs:panel.new_designs ~inset:0
            ~box_width ~width ~secondary:panel.footer_secondary actions
        in
        let rows =
          List.fold_left (fun acc (_, row, _, _) -> max acc (row + 1)) 1 cells
        in
        let pad = if panel.new_designs then 1 else 0 in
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
                  styled ~bg:band_bg (String.make pad ' ')
                  ^ styled ~fg:theme.text_base ~bg:band_bg title
                  ^ (if key = "" then ""
                     else styled ~fg:theme.text_muted ~bg:band_bg (" " ^ key))
                  ^ styled ~bg:band_bg (String.make pad ' ')
                in
                ( segments
                  @ [
                      (gap, styled ~bg:band_bg (String.make gap ' '));
                      (w, label);
                    ],
                  cx + w ))
              ([], 0) row_cells
          in
          String.make left ' '
          ^ String.concat "" (List.map snd segments)
          ^ styled ~bg:band_bg
              (String.make
                 (max 0
                    (box_width
                    - List.fold_left (fun acc (w, _) -> acc + w) 0 segments))
                 ' ')
          ^ String.make (max 0 (width - left - box_width)) ' '
        in
        dialog_line [] :: List.init rows render_row
  in
  let dialog =
    [ dialog_line []; header; dialog_line [] ] @ body @ footer
    @ [ dialog_line [] ]
  in
  let lines = List.init top (fun _ -> blank) @ dialog in
  if List.length lines > height then
    List.filteri (fun i _ -> i < height) lines
  else lines @ List.init (height - List.length lines) (fun _ -> blank)
