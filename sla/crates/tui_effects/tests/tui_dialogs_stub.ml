(* Test stub for Tui_dialogs: the exact surface Tui_effects uses,
   with the real settings registry (title/category/path/description/
   default extracted from lib/tui_dialogs.ml). *)
type mcp_server = {
  name : string;
  status : string;
  error : string option;
  integration_id : string option;
}

type setting_value = SBool of bool | SString of string | SNumber of float

type setting = {
  title : string;
  category : string;
  path : string list;
  description : string;
  default : setting_value;
}

let settings =
  [
    { title = "Theme"; category = "Appearance"; path = [ "theme"; "name" ]; description = "Color theme used across the interface"; default = SString "opencode" };
    { title = "Color mode"; category = "Appearance"; path = [ "theme"; "mode" ]; description = "Dark or light variant, or follow the system"; default = SString "system" };
    { title = "Animations"; category = "Appearance"; path = [ "animations" ]; description = "Whether spinners and transitions animate"; default = SBool false };
    { title = "Sidebar"; category = "Session"; path = [ "session"; "sidebar" ]; description = "Whether the sidebar shows when there is room"; default = SString "auto" };
    { title = "Scrollbar"; category = "Session"; path = [ "session"; "scrollbar" ]; description = "Whether a scrollbar is shown next to the chat"; default = SBool false };
    { title = "Scroll on send"; category = "Session"; path = [ "session"; "submit_scroll" ]; description = "Whether sending a prompt jumps to the latest message"; default = SString "bottom" };
    { title = "Thinking"; category = "Session"; path = [ "session"; "thinking" ]; description = "Whether model thinking is shown in the chat"; default = SString "hide" };
    { title = "Markdown"; category = "Session"; path = [ "session"; "markdown" ]; description = "Whether chat markdown is rendered or shown as source"; default = SString "rendered" };
    { title = "Tool grouping"; category = "Session"; path = [ "session"; "grouping" ]; description = "Whether consecutive reads and searches are grouped"; default = SString "auto" };
    { title = "Verbosity"; category = "Session"; path = [ "session"; "verbosity" ]; description = "How much tool activity is shown in the chat"; default = SString "low" };
    { title = "Transcript images"; category = "Session"; path = [ "session"; "image_preview" ]; description = "Whether images are shown in the chat"; default = SBool false };
    { title = "TPS"; category = "Session"; path = [ "session"; "tps" ]; description = "Whether tokens per second are shown for responses"; default = SBool true };
    { title = "New session location"; category = "Session"; path = [ "session"; "new_location" ]; description = "Directory new sessions start in"; default = SString "launch" };
    { title = "Permissions"; category = "Session"; path = [ "session"; "permissions" ]; description = "Whether permission requests ask you or auto accept"; default = SString "prompt" };
    { title = "Mode"; category = "Tabs"; path = [ "tabs"; "mode" ]; description = "Whether sessions open in tabs"; default = SString "auto" };
    { title = "Scope"; category = "Tabs"; path = [ "tabs"; "scope" ]; description = "Whether tabs are per directory or shared everywhere"; default = SString "cwd" };
    { title = "Layout"; category = "Tabs"; path = [ "tabs"; "layout" ]; description = "Whether tabs run along the top or down the side"; default = SString "horizontal" };
    { title = "Indicators"; category = "Tabs"; path = [ "tabs"; "indicators" ]; description = "Whether tabs show status icons or always numbers"; default = SString "status" };
    { title = "Layout"; category = "Diffs"; path = [ "diffs"; "view" ]; description = "Whether diffs are side by side or in one column"; default = SString "auto" };
    { title = "Wrapping"; category = "Diffs"; path = [ "diffs"; "wrap" ]; description = "Whether long lines in diffs wrap"; default = SString "word" };
    { title = "File tree"; category = "Diffs"; path = [ "diffs"; "tree" ]; description = "Whether a file tree is shown next to diffs"; default = SBool true };
    { title = "Single patch"; category = "Diffs"; path = [ "diffs"; "single" ]; description = "Whether diffs show one file at a time"; default = SBool false };
    { title = "Scroll speed"; category = "Input"; path = [ "scroll"; "speed" ]; description = "How far each scroll step moves"; default = SNumber 3.0 };
    { title = "Acceleration"; category = "Input"; path = [ "scroll"; "acceleration" ]; description = "Whether scrolling speeds up the faster you scroll"; default = SBool false };
    { title = "Mouse"; category = "Input"; path = [ "mouse" ]; description = "Whether the interface responds to the mouse"; default = SBool true };
    { title = "Editor context"; category = "Input"; path = [ "prompt"; "editor" ]; description = "Whether your editor's selection is added to prompts"; default = SBool true };
    { title = "Large pastes"; category = "Input"; path = [ "prompt"; "paste" ]; description = "Whether large pastes are summarized or shown in full"; default = SString "compact" };
    { title = "Image previews"; category = "Input"; path = [ "prompt"; "image_preview" ]; description = "Whether attached images are previewed in the prompt"; default = SBool false };
    { title = "Shortcut hints"; category = "Input"; path = [ "prompt"; "hints" ]; description = "Whether agent and command shortcuts are shown under the prompt"; default = SBool true };
    { title = "Leader timeout"; category = "Input"; path = [ "leader"; "timeout" ]; description = "How long the leader key waits for the next key"; default = SNumber 2000.0 };
    { title = "Notifications"; category = "Alerts"; path = [ "attention"; "notifications" ]; description = "Whether to notify when a session needs attention"; default = SBool false };
    { title = "Sounds"; category = "Alerts"; path = [ "attention"; "sound" ]; description = "Whether a sound plays when a session needs attention"; default = SBool false };
    { title = "Volume"; category = "Alerts"; path = [ "attention"; "volume" ]; description = "Volume of alert sounds"; default = SNumber 0.4 };
    { title = "Release highlights"; category = "Alerts"; path = [ "highlights" ]; description = "Whether release highlights are shown after an update"; default = SBool true };
    { title = "Window title"; category = "Terminal"; path = [ "terminal"; "title" ]; description = "Whether the window title shows the current session"; default = SBool true };
    { title = "Copy behavior"; category = "Terminal"; path = [ "terminal"; "copy" ]; description = "Whether selecting text copies it"; default = SString "select" };
    { title = "Developer tools"; category = "Debug"; path = [ "debug"; "devtools" ]; description = "Whether the developer tools bar is shown"; default = SBool false };
  ]

let setting_id setting = String.concat "." setting.path

let rename_confirm value =
  let title = String.trim value in
  if title = "" then None else Some title

let usage_loading = "Loading\226\128\166"

let usage_no_limits model_name = "No limits apply to " ^ model_name ^ "."
