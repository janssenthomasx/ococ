type todo_status = Pending | In_progress | Completed | Cancelled
let todo_status_s = function Pending -> "pending"
  | In_progress -> "in_progress" | Completed -> "completed"
  | Cancelled -> "cancelled"
type todo = { content:string; status:todo_status }
let todo_s t = Twlog.esc t.content ^ ":" ^ todo_status_s t.status
type mcp_status = Connected | Failed | Disabled | Needs_auth | Pending_mcp
let mcp_status_s = function Connected -> "connected" | Failed -> "failed"
  | Disabled -> "disabled" | Needs_auth -> "needs_auth"
  | Pending_mcp -> "pending"
type mcp_entry = { name:string; status:mcp_status }
let mcp_entry_s e = Twlog.esc e.name ^ ":" ^ mcp_status_s e.status
type sidebar = { visible:bool; mcp_open:bool; todo_open:bool; scroll:int;
  title:string; title_pending:bool; tokens:int option; percent:int option;
  cost:float; limit_left:float option; limit_danger:bool;
  mcp:mcp_entry list; todos:todo list; onboarding:bool; directory:string;
  theme_name:string; color_enabled:bool }
let sidebar_s s =
  Printf.sprintf "visible=%s mcp_open=%s todo_open=%s scroll=%d title=%s title_pending=%s tokens=%s percent=%s cost=%s limit_left=%s limit_danger=%s mcp=[%s] todos=[%s] onboarding=%s dir=%s theme=%s color=%s"
    (Twlog.bool_s s.visible) (Twlog.bool_s s.mcp_open)
    (Twlog.bool_s s.todo_open) s.scroll (Twlog.esc s.title)
    (Twlog.bool_s s.title_pending) (Twlog.int_opt_s s.tokens)
    (Twlog.int_opt_s s.percent) (Twlog.float_bits s.cost)
    (match s.limit_left with Some f -> Twlog.float_bits f | None -> "-")
    (Twlog.bool_s s.limit_danger)
    (String.concat ";" (List.map mcp_entry_s s.mcp))
    (String.concat ";" (List.map todo_s s.todos))
    (Twlog.bool_s s.onboarding) (Twlog.esc s.directory)
    (Twlog.esc s.theme_name) (Twlog.bool_s s.color_enabled)
let create_sidebar ~visible ~mcp_open ~todo_open ~scroll ~title
    ~title_pending ?tokens ?percent ~cost ?limit_left ~limit_danger ~mcp
    ~todos ~onboarding ~directory ~theme ~color_enabled () =
  let s = { visible; mcp_open; todo_open; scroll; title; title_pending;
    tokens; percent; cost; limit_left; limit_danger; mcp; todos;
    onboarding; directory; theme_name=theme.Tui_theme.name;
    color_enabled } in
  Twlog.logf "tui_sidebar.create_sidebar %s" (sidebar_s s); s
type tab = { session_id:string; title:string option; draft:bool }
let tab_s t = Printf.sprintf "id=%s title=%s draft=%s"
  (Twlog.esc t.session_id) (Twlog.opt_s t.title) (Twlog.bool_s t.draft)
let new_session_tab_title = "New session"
let make_tab ?title ?(draft=false) session_id =
  let t = { session_id; title; draft } in
  Twlog.logf "tui_sidebar.make_tab %s" (tab_s t); t
type tabs = { tabs:tab list; active:string; theme_name:string;
              color_enabled:bool }
let tabs_s t =
  Printf.sprintf "tabs=[%s] active=%s theme=%s color=%s"
    (String.concat ";" (List.map tab_s t.tabs)) (Twlog.esc t.active)
    (Twlog.esc t.theme_name) (Twlog.bool_s t.color_enabled)
let create_tabs ~theme ~color_enabled tabs active =
  let t = { tabs; active; theme_name=theme.Tui_theme.name; color_enabled } in
  Twlog.logf "tui_sidebar.create_tabs %s" (tabs_s t); t
let dedupe_tabs tabs =
  let seen = ref [] in
  let result = List.filter (fun t ->
    if List.mem t.session_id !seen then false
    else (seen := t.session_id :: !seen; true)) tabs in
  Twlog.logf "tui_sidebar.dedupe_tabs [%s] -> [%s]"
    (String.concat ";" (List.map tab_s tabs))
    (String.concat ";" (List.map tab_s result));
  result
let stored_tabs : tab list ref = ref []
let load_stored_tabs ~scope ~directory () =
  Twlog.logf "tui_sidebar.load_stored_tabs scope=%s dir=%s -> [%s]"
    (Twlog.esc scope) (Twlog.esc directory)
    (String.concat ";" (List.map tab_s !stored_tabs));
  !stored_tabs
let save_stored_tabs ~scope ~directory tabs =
  Twlog.logf "tui_sidebar.save_stored_tabs scope=%s dir=%s tabs=[%s]"
    (Twlog.esc scope) (Twlog.esc directory)
    (String.concat ";" (List.map tab_s tabs));
  stored_tabs := tabs
let load_mcp_open () =
  let r = Twlog.get_flag "mcp_open" in
  Twlog.logf "tui_sidebar.load_mcp_open -> %s" (Twlog.bool_s r); r
let load_todo_open () =
  let r = Twlog.get_flag "todo_open" in
  Twlog.logf "tui_sidebar.load_todo_open -> %s" (Twlog.bool_s r); r
let save_mcp_open v =
  Twlog.logf "tui_sidebar.save_mcp_open %s" (Twlog.bool_s v);
  Twlog.set_flag "mcp_open" v
let save_todo_open v =
  Twlog.logf "tui_sidebar.save_todo_open %s" (Twlog.bool_s v);
  Twlog.set_flag "todo_open" v
let onboarding_dismissed () =
  let r = Twlog.get_flag "onboarding_dismissed" in
  Twlog.logf "tui_sidebar.onboarding_dismissed -> %s" (Twlog.bool_s r); r
let dismiss_onboarding () =
  Twlog.logf "tui_sidebar.dismiss_onboarding";
  Twlog.set_flag "onboarding_dismissed" true
type composer_tab_id = Subagents | Shell | Scripts | Terminals
let composer_tab_s = function Subagents -> "subagents" | Shell -> "shell"
  | Scripts -> "scripts" | Terminals -> "terminals"
