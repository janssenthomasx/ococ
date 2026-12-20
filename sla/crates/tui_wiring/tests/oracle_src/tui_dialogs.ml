type setting = { path:string list; id:string }
let settings =
  [ { path=["tabs";"mode"]; id="tabs.mode" };
    { path=["tabs";"scope"]; id="tabs.scope" };
    { path=["theme";"name"]; id="theme.name" };
    { path=["theme";"mode"]; id="theme.mode" } ]
type setting_value = SString of string | SBool of bool | SNumber of float
let setting_value_s = function
  | SString s -> "string:" ^ Twlog.esc s
  | SBool b -> "bool:" ^ Twlog.bool_s b
  | SNumber f -> "number:" ^ Twlog.float_bits f
type usage_row = { usage_value:string; usage_footer:string option;
                   usage_footer_danger:bool }
type usage_view = Usage_lines_view of string list
                | Usage_limits_view of { rows:usage_row list; title:string }
let usage_view_s = function
  | Usage_lines_view lines -> "lines:[" ^ Twlog.list_s lines ^ "]"
  | Usage_limits_view { rows; title } ->
      "limits:title=" ^ Twlog.esc title ^ " rows=[" ^
      String.concat ";" (List.map (fun r ->
        Twlog.esc r.usage_value ^ " footer=" ^ Twlog.opt_s r.usage_footer
        ^ " danger=" ^ Twlog.bool_s r.usage_footer_danger) rows) ^ "]"
type mcp_server = { name:string; status:string }
let mcp_server_s s = Twlog.esc s.name ^ ":" ^ Twlog.esc s.status
type skill = { id:string; description:string option }
type skill_load = Loaded of skill list | Loading | Failed of string
let skill_load_s = function
  | Loaded skills -> "loaded:[" ^ String.concat ";"
      (List.map (fun s -> Twlog.esc s.id ^ "=" ^ Twlog.opt_s s.description) skills) ^ "]"
  | Loading -> "loading"
  | Failed msg -> "failed:" ^ Twlog.esc msg
type debug_entry = { label:string; value:string }
let debug_entry_s e = Twlog.esc e.label ^ "=" ^ Twlog.esc e.value
let rename_error message =
  Twlog.logf "tui_dialogs.rename_error msg=%s" (Twlog.esc message);
  "rename:" ^ message
