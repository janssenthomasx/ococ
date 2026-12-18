(* TUI sidebar, session tabs and composer mirroring opencode.
   Evidence (original source, read as plain text):
   - routes/session/sidebar.tsx: width SESSION_SIDEBAR_WIDTH (42,
     ui/layout.ts), background.raised.base, padding 1/1/2/2, bold
     session title, scrollable sidebar.content slot (gap 1), then
     sidebar.footer slot. Builtin slot order (plugin/builtins.ts):
     Context, Limit, MCP, Todo; footer is onboarding + directory.
   - feature-plugins/sidebar/context.tsx: "Context" bold, then
     "<tokens> tokens", "<percent>% used", "$<cost> spent" muted;
     shown only with usage or cost > 0.
   - feature-plugins/sidebar/limit.tsx: "Limit" bold,
     "<dollars> remaining" muted, error color when out/reached.
   - feature-plugins/sidebar/mcp.tsx: "MCP" bold with ▼/▶ when more
     than 2 servers, collapsed " (N active[, M error[s]])", rows
     "• name  Connected|Connecting|Error|Disabled|Sign in".
   - feature-plugins/sidebar/todo.tsx + component/todo-item.tsx +
     util/todo.ts: "Todo" bold, ▼/▶ when more than 2, collapsed
     " (N remaining)", markers [✓]/[•]/[-]/[ ], in_progress warning,
     cancelled faint + strikethrough, others muted.
   - feature-plugins/sidebar/footer.tsx: Getting started card
     (height >= 22, no connected provider, not dismissed) and the
     directory[:branch] path, muted, max width 38.
   - component/session-tabs.tsx + context/session-tabs-model.ts:
     vertical tab rail, number prefix, title + project detail rows,
     compact rail under width 12 with ⌕ search control, unread
     markers, open/close/reopen/move/cycle/history semantics.
   - routes/session/composer/: tab order subagents/shell/scripts/
     terminals, labels Subagents/Shell/Scripts/Terminals, header
     with esc, footer hints + "tabs ←/→", left/right switch,
     escape/ctrl+c close (composer mode keymap layer).
   - config/keybind.ts: session.sidebar.toggle <leader>b,
     session.tab.next ctrl+tab/alt+down, previous
     ctrl+shift+tab/alt+up, next_unread alt+shift+down,
     previous_unread alt+shift+up, close <leader>w,
     reopen ctrl+shift+t, select <leader>1..9,0 / ctrl+1..0,
     history.forward ctrl+i. Sidebar overlay closes on
     escape/ctrl+c when width - tabs <= 120 (routes/session).
   Rendering is pure; the caller owns data fetching and effects. *)

(* ui/layout.ts *)
let sidebar_width = 42
let tabs_compact_width = 5
let tabs_compact_breakpoint = 12
let sidebar_max_width = 72
let content_min_width = 44
let content_preferred_width = 64
let panel_split_min_width = content_preferred_width + content_min_width

let tabs_fit_vertically ?(width = sidebar_width) total =
  total >= width + content_preferred_width

let clamp_tabs_width width total =
  max tabs_compact_width
    (min width (min sidebar_max_width (total - content_min_width)))

let clamp_pane_width width total =
  let half = max 1 (total / 2) in
  max (min 24 half) (min width (max half (total - content_min_width)))

(* --- text helpers (code-point width, as in tui.ml) --- *)

let text_width = Tui.text_width
let truncate = Tui.truncate
let pad = Tui.pad

let wrap width s =
  if width <= 0 then []
  else
    String.split_on_char '\n' s
    |> List.concat_map (fun line ->
           if line = "" then [ "" ]
           else
             let words = String.split_on_char ' ' line in
             let rec go acc cur = function
               | [] -> List.rev (if cur = "" then acc else cur :: acc)
               | word :: rest ->
                   let candidate =
                     if cur = "" then word else cur ^ " " ^ word
                   in
                   if text_width candidate <= width then go acc candidate rest
                   else if text_width word > width then
                     (* hard-split an overlong word *)
                     let head = truncate width word in
                     let tail =
                       String.sub word (String.length head)
                         (String.length word - String.length head)
                     in
                     go (head :: (if cur = "" then acc else cur :: acc)) ""
                       (tail :: rest)
                   else go (cur :: acc) word rest
             in
             go [] "" words)

(* title_shimmer wraps by character (capture: timestamp title
   fills the 35-cell row then breaks mid-word) *)
let wrap_chars width s =
  if width <= 0 then []
  else
    let rec go acc rest =
      if rest = "" then List.rev acc
      else if text_width rest <= width then List.rev (rest :: acc)
      else
        let head = truncate width rest in
        let tail =
          String.sub rest (String.length head)
            (String.length rest - String.length head)
        in
        go (head :: acc) tail
    in
    match go [] s with [] -> [ "" ] | lines -> lines

let find_index predicate list =
  let rec go index = function
    | [] -> None
    | item :: rest -> if predicate item then Some index else go (index + 1) rest
  in
  go 0 list

let group_thousands n =
  let s = string_of_int (abs n) in
  let len = String.length s in
  let buf = Buffer.create (len + len / 3) in
  if n < 0 then Buffer.add_char buf '-';
  String.iteri
    (fun i c ->
      if i > 0 && (len - i) mod 3 = 0 then Buffer.add_char buf ',';
      Buffer.add_char buf c)
    s;
  Buffer.contents buf

(* Intl.NumberFormat en-US USD: $1,234.56 *)
let money amount =
  let cents = int_of_float (Float.round (abs_float amount *. 100.)) in
  Printf.sprintf "%s$%s.%02d"
    (if amount < 0. then "-" else "")
    (group_thousands (cents / 100))
    (cents mod 100)

(* --- sidebar --- *)

type todo_status = Pending | In_progress | Completed | Cancelled

type todo = { content : string; status : todo_status }

let todo_marker = function
  | Completed -> "[✓]"
  | In_progress -> "[•]"
  | Cancelled -> "[-]"
  | Pending -> "[ ]"

type mcp_status = Connected | Pending_mcp | Failed | Disabled | Needs_auth

type mcp_server = { name : string; status : mcp_status }

let mcp_status_label = function
  | Connected -> "Connected"
  | Pending_mcp -> "Connecting"
  | Failed -> "Error"
  | Disabled -> "Disabled"
  | Needs_auth -> "Sign in"

type sidebar = {
  visible : bool;
  title : string;
  title_pending : bool;
  tokens : int option;
  percent : int option;
  cost : float;
  limit_left : float option;
  limit_danger : bool;
  mcp : mcp_server list;
  mcp_open : bool;
  todos : todo list;
  todo_open : bool;
  onboarding : bool;
  scroll : int; (* sidebar scrollbox offset into content rows *)
  directory : string option; (* already formatted, may carry :branch *)
  theme : Tui_theme.t;
  color_enabled : bool;
}

let create_sidebar ?(visible = true) ?(title = "Untitled session")
    ?(title_pending = false) ?tokens ?percent ?(cost = 0.) ?limit_left
    ?(limit_danger = false) ?(mcp = []) ?(mcp_open = true) ?(todos = [])
    ?(todo_open = true) ?(onboarding = false) ?(scroll = 0) ?directory
    ?(theme = Tui_theme.default) ?(color_enabled = true) () =
  {
    visible;
    title;
    title_pending;
    tokens;
    percent;
    cost;
    limit_left;
    limit_danger;
    mcp;
    mcp_open;
    todos;
    todo_open;
    onboarding;
    scroll;
    directory;
    theme;
    color_enabled;
  }

let styled ?color (s : sidebar) =
  Tui_theme.style
    ~enabled:(Option.value color ~default:s.color_enabled)

(* One sidebar line: paddingLeft 2, content, right padding to width,
   all on background.raised.base. [visible] is the plain text. *)
let sidebar_line ?color ~width s fg bold visible =
  let bg = s.theme.background_raised_base in
  let inner = max 0 (width - 4) in
  let visible = truncate inner visible in
  styled ?color s ~bg (String.make (min 2 width) ' ')
  ^ styled ?color s ~fg ~bg ~bold visible
  ^ styled ?color s ~bg
      (String.make (max 0 (width - 2 - text_width visible)) ' ')

let sidebar_blank ?color ~width s =
  sidebar_line ?color ~width s s.theme.text_base false ""

let context_section ?color ~width s =
  if s.tokens = None && s.cost <= 0. then []
  else
    let muted = s.theme.text_muted in
    [ sidebar_line ?color ~width s s.theme.text_base true "Context" ]
    @ (match s.tokens with
       | None -> []
       | Some tokens ->
           [ sidebar_line ?color ~width s muted false
               (group_thousands tokens ^ " tokens") ]
           @ (match s.percent with
              | None -> []
              | Some percent ->
                  [ sidebar_line ?color ~width s muted false
                      (string_of_int percent ^ "% used") ]))
    @ (if s.cost > 0. then
         [ sidebar_line ?color ~width s muted false (money s.cost ^ " spent") ]
       else [])

let limit_section ?color ~width s =
  match s.limit_left with
  | None -> []
  | Some left ->
      let fg =
        if s.limit_danger then s.theme.text_feedback_error.base
        else s.theme.text_muted
      in
      [
        sidebar_line ?color ~width s s.theme.text_base true "Limit";
        sidebar_line ?color ~width s fg false (money left ^ " remaining");
      ]

let mcp_section ?color ~width s =
  let list = s.mcp in
  if list = [] then []
  else
    let many = List.length list > 2 in
    let on =
      List.length (List.filter (fun m -> m.status = Connected) list)
    in
    let bad =
      List.length
        (List.filter
           (fun m -> m.status = Failed || m.status = Needs_auth)
           list)
    in
    let header =
      (if many then (if s.mcp_open then "▼ " else "▶ ") else "")
      ^ "MCP"
      ^ (if not s.mcp_open then
           Printf.sprintf " (%d active%s)" on
             (if bad > 0 then
                Printf.sprintf ", %d error%s" bad
                  (if bad > 1 then "s" else "")
              else "")
         else "")
    in
    let rows =
      if many && not s.mcp_open then []
      else
        List.map
          (fun m ->
            let dot =
              match m.status with
              | Connected -> s.theme.text_feedback_success.base
              | Failed -> s.theme.text_feedback_error.base
              | Needs_auth -> s.theme.text_feedback_warning.base
              | Disabled | Pending_mcp -> s.theme.text_muted
            in
            let label = mcp_status_label m.status in
            let inner = max 0 (width - 4) in
            let name_width = max 0 (inner - 2 - 1 - text_width label) in
            let name = truncate name_width m.name in
            let gap = max 1 (inner - 2 - text_width name - text_width label) in
            let bg = s.theme.background_raised_base in
            styled ?color s ~bg "  "
            ^ styled ?color s ~fg:dot ~bg "•"
            ^ styled ?color s ~bg " "
            ^ styled ?color s ~fg:s.theme.text_base ~bg ~bold:true name
            ^ styled ?color s ~bg (String.make gap ' ')
            ^ styled ?color s
                ~fg:
                  (if m.status = Failed then
                     s.theme.text_feedback_error.base
                   else s.theme.text_muted)
                ~bg label
            ^ styled ?color s ~bg "  ")
          list
    in
    sidebar_line ?color ~width s s.theme.text_base true header :: rows

let todo_section ?color ~width s =
  let list = s.todos in
  if list = [] then []
  else
    let many = List.length list > 2 in
    let remaining =
      List.length
        (List.filter
           (fun (t : todo) -> t.status = Pending || t.status = In_progress)
           list)
    in
    let header =
      (if many then (if s.todo_open then "▼ " else "▶ ") else "")
      ^ "Todo"
      ^ (if many && not s.todo_open then
           Printf.sprintf " (%d remaining)" remaining
         else "")
    in
    let rows =
      if many && not s.todo_open then []
      else
        List.concat_map
          (fun (t : todo) ->
            let fg =
              match t.status with
              | In_progress -> s.theme.text_feedback_warning.base
              | Cancelled -> s.theme.text_faint
              | Pending | Completed -> s.theme.text_muted
            in
            let inner = max 0 (width - 2 - 4) in
            wrap inner t.content
            |> List.mapi (fun i line ->
                   sidebar_line ?color ~width s fg false
                     ((if i = 0 then todo_marker t.status ^ " "
                       else "    ")
                      ^ line)))
          list
    in
    sidebar_line ?color ~width s s.theme.text_base true header :: rows

let onboarding_lines ?color ~width ~height s =
  if (not s.onboarding) || height < 22 then []
  else
    (* footer.tsx: card padding 1/1/2/2, icon column + gap 1,
       inner box gap 1 between title/body/body/connect *)
    let inner = max 0 (width - 10) in
    let bg = s.theme.background_raised_high in
    let base_bg = s.theme.background_raised_base in
    let blank =
      styled ?color s ~bg:base_bg "  "
      ^ styled ?color s ~bg (String.make (max 0 (width - 4)) ' ')
      ^ styled ?color s ~bg:base_bg "  "
    in
    let body_line fg bold visible =
      let visible = truncate inner visible in
      styled ?color s ~bg:base_bg "  "
      ^ styled ?color s ~bg "    "
      ^ styled ?color s ~fg ~bg ~bold visible
      ^ styled ?color s ~bg
          (String.make (max 0 (inner - text_width visible)) ' ')
      ^ styled ?color s ~bg "  "
      ^ styled ?color s ~bg:base_bg "  "
    in
    let title_line =
      let title = "Getting started" in
      let gap = max 0 (inner - text_width title - 1) in
      styled ?color s ~bg:base_bg "  "
      ^ styled ?color s ~bg "  "
      ^ styled ?color s ~fg:s.theme.text_base ~bg "\u{2b16} "
      ^ styled ?color s ~fg:s.theme.text_base ~bg ~bold:true title
      ^ styled ?color s ~bg (String.make gap ' ')
      ^ styled ?color s ~fg:s.theme.text_muted ~bg "\u{2715}"
      ^ styled ?color s ~bg "  "
      ^ styled ?color s ~bg:base_bg "  "
    in
    let muted = s.theme.text_muted in
    [ blank; title_line; blank ]
    @ List.map (body_line muted false)
        (wrap inner "OpenCode includes free models so you can start immediately.")
    @ [ blank ]
    @ List.map (body_line muted false)
        (wrap inner
           "Connect from 75+ providers to use other models, including Claude, GPT, Gemini etc")
    @ [
        blank;
        body_line s.theme.text_base false
          (pad (max 0 (inner - 8)) "Connect provider" ^ "/connect");
        blank;
      ]

(* Content rows of the builtin sections (sidebar.content host
   children), gap 1 between sections. *)
let content_rows ?color ~width s =
  let sections =
    List.filter (fun section -> section <> [])
      [
        context_section ?color ~width s;
        limit_section ?color ~width s;
        mcp_section ?color ~width s;
        todo_section ?color ~width s;
      ]
  in
  List.concat
    (List.mapi
       (fun i section ->
         if i = 0 then section
         else sidebar_blank ?color ~width s :: section)
       sections)

let clamp_sidebar_scroll ~body_height s =
  let total = List.length (content_rows ~width:sidebar_width s) in
  max 0 (min s.scroll (max 0 (total - max 0 body_height)))

let scroll_sidebar ~body_height ~delta s =
  { s with scroll = clamp_sidebar_scroll ~body_height { s with scroll = s.scroll + delta } }

(* sidebar/mcp.tsx + todo.tsx header onMouseDown: only when more
   than 2 rows; the fold persists through storage.store("view"). *)
let toggle_mcp s =
  if List.length s.mcp <= 2 then s else { s with mcp_open = not s.mcp_open }

let toggle_todo s =
  if List.length s.todos <= 2 then s
  else { s with todo_open = not s.todo_open }

type sidebar_hit =
  | Hit_mcp_header
  | Hit_todo_header
  | Hit_mcp_row of string
  | Hit_none

(* Row hit-testing against the rendered sidebar (head 3 rows,
   content windowed by scroll, footer pinned). [x]/[y] are
   sidebar-local cells. *)
let sidebar_hit ~width ~height s ~x ~y =
  if (not s.visible) || x < 0 || x >= width || y < 0 || y >= height then
    Hit_none
  else
    let onboarding = onboarding_lines ~width ~height s in
    let footer_rows =
      List.length onboarding
      + (match s.directory with
         | None -> 0
         | Some _ -> if onboarding = [] then 1 else 2)
    in
    let tail = if footer_rows = 0 then 1 else footer_rows + 2 in
    let head = 2 + List.length (wrap_chars (max 1 (width - 8)) s.title) in
    let body_height = max 0 (height - head - tail) in
    let row = y - head in
    if row < 0 || row >= body_height then Hit_none
    else
      let offset = clamp_sidebar_scroll ~body_height s in
      let target = offset + row in
      (* walk sections in render order with their row spans *)
      let spans =
        let cursor = ref 0 in
        let add name rows =
          if rows = 0 then []
          else begin
            let start = !cursor in
            cursor := !cursor + rows + 1;
            [ (name, start, rows) ]
          end
        in
        let context = add "context" (List.length (context_section ~width s)) in
        let limit = add "limit" (List.length (limit_section ~width s)) in
        let mcp = add "mcp" (List.length (mcp_section ~width s)) in
        let todo = add "todo" (List.length (todo_section ~width s)) in
        context @ limit @ mcp @ todo
      in
      match
        List.find_opt
          (fun (_, start, rows) -> target >= start && target < start + rows)
          spans
      with
      | Some ("mcp", start, _) ->
          if target = start then Hit_mcp_header
          else
            let index = target - start - 1 in
            (match List.nth_opt s.mcp index with
             | Some server -> Hit_mcp_row server.name
             | None -> Hit_none)
      | Some ("todo", start, _) ->
          if target = start then Hit_todo_header else Hit_none
      | _ -> Hit_none


(* Drop the last visible cell of a styled line, keeping ANSI
   sequences (the scrollbox thumb overwrites the reserved right
   padding cell). *)
let drop_last_cell line =
  let n = String.length line in
  let rec scan i last_visible =
    if i >= n then last_visible
    else if line.[i] = '\027' then begin
      let rec skip j =
        if j >= n then j
        else if line.[j] >= '@' && line.[j] <= '~' then j + 1
        else skip (j + 1)
      in
      scan (skip (i + 1)) last_visible
    end
    else
      let len =
        let c = Char.code line.[i] in
        if c < 0x80 then 1 else if c < 0xE0 then 2
        else if c < 0xF0 then 3 else 4
      in
      scan (i + len) (Some i)
  in
  match scan 0 None with
  | None -> line
  | Some at -> String.sub line 0 at

let render_sidebar ?color ?(width = sidebar_width) ~height s =
  let width = max 1 width and height = max 1 height in
  if not s.visible then List.init height (fun _ -> pad width "")
  else
    let sections =
      List.filter (fun section -> section <> [])
        [
          context_section ?color ~width s;
          limit_section ?color ~width s;
          mcp_section ?color ~width s;
          todo_section ?color ~width s;
        ]
    in
    let content =
      List.concat
        (List.mapi
           (fun i section ->
             if i = 0 then section
             else sidebar_blank ?color ~width s :: section)
           sections)
    in
    let footer =
      onboarding_lines ?color ~width ~height s
      @ (match s.directory with
         | None -> []
         | Some directory ->
             (if onboarding_lines ?color ~width ~height s = [] then []
              else [ sidebar_blank ?color ~width s ])
             @ [
                 sidebar_line ?color ~width s s.theme.text_muted false
                   (Tui_util.truncate_file_path directory 38);
               ])
    in
    (* sidebar.tsx title box paddingRight 2 inside padding 2/2,
       scrollbox reserves a cell: wrap at width - 7 *)
    let title =
      wrap_chars (max 1 (width - 8)) s.title
      |> List.map
           (sidebar_line ?color ~width s s.theme.text_base
              (not s.title_pending))
    in
    (* paddingTop 1, title, paddingBottom 1, content, footer pinned
       to the bottom with paddingTop 1 and paddingBottom 1 *)
    let head =
      sidebar_blank ?color ~width s :: title
      @ [ sidebar_blank ?color ~width s ]
    in
    let tail =
      if footer = [] then [ sidebar_blank ?color ~width s ]
      else
        sidebar_blank ?color ~width s :: footer
        @ [ sidebar_blank ?color ~width s ]
    in
    let body_height = max 0 (height - List.length head - List.length tail) in
    let total = List.length content in
    let offset = clamp_sidebar_scroll ~body_height s in
    let window =
      content
      |> List.filteri (fun i _ -> i >= offset && i < offset + body_height)
    in
    let body =
      window
      @ List.init (max 0 (body_height - List.length window)) (fun _ ->
            sidebar_blank ?color ~width s)
    in
    (* sidebar.tsx scrollbox: vertical bar absolute right 0 over
       the content's reserved right padding, track raised base,
       thumb theme.scrollbar.base; only while content overflows *)
    let body =
      if total <= body_height || body_height <= 0 || width < 2 then body
      else
        let thumb_h =
          max 1 (body_height * body_height / max 1 total)
        in
        let thumb_y =
          if total - body_height <= 0 then 0
          else
            offset * (body_height - thumb_h) / (total - body_height)
        in
        List.mapi
          (fun i line ->
            if i >= thumb_y && i < thumb_y + thumb_h then
              (* replace the last cell with the thumb block *)
              drop_last_cell line
              ^ styled ?color s
                  ~fg:s.theme.scrollbar_base
                  ~bg:s.theme.background_raised_base "█"
            else line)
          body
    in
    head @ body @ tail

(* --- session tabs (context/session-tabs-model.ts) --- *)

type unread = Activity | Error_unread

(* context/session-tabs.tsx status.attention: a pending
   permission ("!") outranks a pending question/form ("?"),
   both outrank the busy spinner (component/session-tabs.tsx
   TabStatusIcon). *)
type attention = Attention_permission | Attention_question

type tab = {
  session_id : string;
  title : string option;
  detail : string; (* project [⎇ branch], sessionTabDetail *)
  unread : unread option;
  busy : bool;
  attention : attention option;
  draft : bool; (* home new-session tab, label "+" *)
}

(* component/spinner-frames.ts SPINNER_FRAMES, 80ms interval *)
let tab_spinner_frames =
  [ "⠋"; "⠙"; "⠹"; "⠸"; "⠼"; "⠴"; "⠦"; "⠧"; "⠇"; "⠏" ]

let tab_marker ?(frame = 0) tab =
  match tab.attention with
  | Some Attention_permission -> "!"
  | Some Attention_question -> "?"
  | None ->
      if tab.busy then
        List.nth tab_spinner_frames
          (((frame mod 10) + 10) mod 10)
      else
        match tab.unread with
        | Some Error_unread -> "●"
        | Some Activity -> "▪"
        | None -> if tab.draft then "+" else " "

let new_session_tab_title = "New session"

let make_tab ?title ?(detail = "") ?unread ?(busy = false) ?attention
    ?(draft = false) session_id =
  { session_id; title; detail; unread; busy; attention; draft }

let tab_title tab = Option.value tab.title ~default:"Untitled session"

(* context/session-tabs.tsx storage: state/<channel>/tui/tabs.json
   {global:{tabs,unread}, cwd:{<directory>:{tabs,unread}}}; tabs
   scope defaults to cwd. Draft tabs are never stored. *)
let tabs_file_path () =
  let state = (Global_paths.of_env Sys.getenv_opt).Global_paths.state in
  Filename.concat state "latest/tui/tabs.json"

let read_tabs_file path =
  try
    let channel = open_in_bin path in
    let text = really_input_string channel (in_channel_length channel) in
    close_in channel;
    (match Json.parse text with Ok json -> Some json | Error _ -> None)
  with _ -> None

(* One tab per session, first occurrence wins. Stored files
   written by older builds can carry duplicates; pinning the
   active tab then surfaced the same tab twice at the front. *)
let dedupe_tabs tabs =
  let seen = Hashtbl.create 16 in
  let has_dup =
    List.exists
      (fun tab ->
        if Hashtbl.mem seen tab.session_id then true
        else begin
          Hashtbl.add seen tab.session_id ();
          false
        end)
      tabs
  in
  if not has_dup then tabs
  else
    let seen = Hashtbl.create 16 in
    List.filter
    (fun tab ->
      if Hashtbl.mem seen tab.session_id then false
      else begin
        Hashtbl.add seen tab.session_id ();
        true
      end)
    tabs

let tabs_of_json json =
  match json with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match Option.bind (Json.find "sessionID" item) Json.as_string with
          | Some session_id when session_id <> "" ->
              Some
                (make_tab
                   ?title:
                     (Option.bind (Json.find "title" item) Json.as_string)
                   session_id)
          | _ -> None)
        items
      |> dedupe_tabs
  | _ -> []

let load_stored_tabs ?path ?(scope = "cwd") ~directory () =
  let path = Option.value path ~default:(tabs_file_path ()) in
  match read_tabs_file path with
  | None -> []
  | Some json -> (
      (* Legacy shapes from older builds (flat array, {tabs:[...]},
         {global:[...]}): migrate on load instead of landing on an
         empty tab list after upgrade (2.6.1 #72087 class). *)
      let legacy =
        match json with
        | Json.Array _ -> tabs_of_json (Some json)
        | _ -> (
            match Json.find "tabs" json with
            | Some (Json.Array _ as tabs) -> tabs_of_json (Some tabs)
            | _ -> [])
      in
      if legacy <> [] then legacy
      else if scope = "global" then
        match Json.find "global" json with
        | Some (Json.Array _ as tabs) -> tabs_of_json (Some tabs)
        | Some entry -> tabs_of_json (Json.find "tabs" entry)
        | None -> []
      else
        match Json.find "cwd" json with
        | Some cwd -> (
            match Json.find directory cwd with
            | Some entry -> tabs_of_json (Json.find "tabs" entry)
            | None -> [])
        | None -> [])

let save_stored_tabs ?path ?(scope = "cwd") ~directory tabs =
  let path = Option.value path ~default:(tabs_file_path ()) in
  let stored = dedupe_tabs (List.filter (fun tab -> not tab.draft) tabs) in
  let encode_tabs tabs =
    Json.Array
      (List.map
         (fun tab ->
           Json.Object
             (("sessionID", Json.String tab.session_id)
              ::
              (match tab.title with
               | Some title -> [ ("title", Json.String title) ]
               | None -> [])))
         tabs)
  in
  let existing =
    match read_tabs_file path with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let entry =
    Json.Object
      [ ("tabs", encode_tabs stored); ("unread", Json.Object []) ]
  in
  let global =
    if scope = "global" then entry
    else
      Option.value (List.assoc_opt "global" existing)
        ~default:
          (Json.Object [ ("tabs", Json.Array []); ("unread", Json.Object []) ])
  in
  let cwd_fields =
    match List.assoc_opt "cwd" existing with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  let cwd_fields =
    if scope = "global" then cwd_fields
    else
      (directory, entry)
      :: List.filter (fun (name, _) -> name <> directory) cwd_fields
  in
  let json =
    Json.Object
      [ ("global", global); ("cwd", Json.Object cwd_fields) ]
  in
  try
    let dir = Filename.dirname path in
    let rec mkdir_p dir =
      if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
        mkdir_p (Filename.dirname dir);
        try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
      end
    in
    mkdir_p dir;
    (* Atomic replace: a crash mid-write must not corrupt the
       stored tabs into an empty landing on next start. *)
    let tmp = path ^ ".tmp" in
    let channel = open_out_bin tmp in
    output_string channel (Json.to_string json);
    close_out channel;
    Unix.rename tmp path
  with _ -> ()

(* sidebar/footer.tsx storage.store("getting-started",
   {initial:{dismissed:false}}): state/<channel>/tui/
   getting-started.json (context/storage.tsx). *)
let onboarding_file_path () =
  let state = (Global_paths.of_env Sys.getenv_opt).Global_paths.state in
  Filename.concat state "latest/tui/getting-started.json"

let onboarding_dismissed ?path () =
  let path = Option.value path ~default:(onboarding_file_path ()) in
  match read_tabs_file path with
  | Some json -> Json.find "dismissed" json = Some (Json.Bool true)
  | None -> false

let dismiss_onboarding ?path () =
  let path = Option.value path ~default:(onboarding_file_path ()) in
  try
    let dir = Filename.dirname path in
    let rec mkdir_p dir =
      if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
        mkdir_p (Filename.dirname dir);
        try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
      end
    in
    mkdir_p dir;
    let channel = open_out_bin path in
    output_string channel
      (Json.to_string (Json.Object [ ("dismissed", Json.Bool true) ]));
    close_out channel
  with _ -> ()


(* feature-plugins/sidebar/{mcp,todo}.tsx storage.store("view",
   {initial:{open:true}}) under plugin ids opencode.sidebar.mcp /
   opencode.sidebar.todo: state/<channel>/tui/
   plugin.<id>.view.json {"open":bool} (plugin/api.tsx storage
   prefix, context/storage.tsx file layout). *)
let sidebar_view_path plugin =
  let state = (Global_paths.of_env Sys.getenv_opt).Global_paths.state in
  Filename.concat state ("latest/tui/plugin." ^ plugin ^ ".view.json")

let load_sidebar_open ?path plugin =
  let path = Option.value path ~default:(sidebar_view_path plugin) in
  match read_tabs_file path with
  | Some json -> Json.find "open" json <> Some (Json.Bool false)
  | None -> true

let save_sidebar_open ?path plugin open_ =
  let path = Option.value path ~default:(sidebar_view_path plugin) in
  try
    let dir = Filename.dirname path in
    let rec mkdir_p dir =
      if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
        mkdir_p (Filename.dirname dir);
        try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ()
      end
    in
    mkdir_p dir;
    let channel = open_out_bin path in
    output_string channel
      (Json.to_string (Json.Object [ ("open", Json.Bool open_) ]));
    close_out channel
  with _ -> ()

let load_mcp_open ?path () = load_sidebar_open ?path "opencode.sidebar.mcp"
let load_todo_open ?path () = load_sidebar_open ?path "opencode.sidebar.todo"
let save_mcp_open ?path open_ =
  save_sidebar_open ?path "opencode.sidebar.mcp" open_
let save_todo_open ?path open_ =
  save_sidebar_open ?path "opencode.sidebar.todo" open_

let tab_detail ~project ~current ~default_branch ~worktree =
  let branch =
    if worktree && current <> default_branch then current else None
  in
  match (branch, project) with
  | Some branch, project when project <> "" -> project ^ " ⎇ " ^ branch
  | Some branch, _ -> branch
  | None, project -> project

let open_tab tabs tab =
  if List.exists (fun t -> t.session_id = tab.session_id) tabs then
    List.map
      (fun t ->
        if t.session_id = tab.session_id && tab.title <> None then
          { t with title = tab.title }
        else t)
      tabs
  else tabs @ [ tab ]

let close_tab tabs session_id =
  let rec go index = function
    | [] -> ([], None)
    | t :: rest ->
        if t.session_id = session_id then
          let next =
            match rest with
            | next :: _ -> Some next.session_id
            | [] ->
                if index = 0 then None
                else Some (List.nth tabs (index - 1)).session_id
          in
          (rest, next)
        else
          let kept, next = go (index + 1) rest in
          (t :: kept, next)
  in
  go 0 tabs

type closed_tab = { tab : tab; index : int }

let closed_tab_limit = 25

let record_closed stack tab index =
  let kept =
    List.filter (fun entry -> entry.tab.session_id <> tab.session_id) stack
    @ [ { tab; index } ]
  in
  let excess = List.length kept - closed_tab_limit in
  if excess <= 0 then kept
  else List.filteri (fun i _ -> i >= excess) kept

let reopen_tab stack tabs =
  let rec go = function
    | [] -> (stack, None, None)
    | entry :: rest ->
        if List.exists (fun t -> t.session_id = entry.tab.session_id) tabs
        then go rest
        else
          let at = min entry.index (List.length tabs) in
          let next =
            List.filteri (fun i _ -> i < at) tabs
            @ [ entry.tab ]
            @ List.filteri (fun i _ -> i >= at) tabs
          in
          (List.rev rest, Some next, Some entry.tab.session_id)
  in
  go (List.rev stack)

(* context/session-tabs.tsx reopen(sessionID): specific entry,
   consumed from the stack, inserted at its old index *)
let reopen_tab_by_id stack tabs session_id =
  match
    List.find_opt (fun entry -> entry.tab.session_id = session_id) stack
  with
  | None -> (stack, None, None)
  | Some entry ->
      let stack =
        List.filter (fun e -> e.tab.session_id <> session_id) stack
      in
      if List.exists (fun t -> t.session_id = session_id) tabs then
        (stack, None, None)
      else
        let at = min entry.index (List.length tabs) in
        let next =
          List.filteri (fun i _ -> i < at) tabs
          @ [ entry.tab ]
          @ List.filteri (fun i _ -> i >= at) tabs
        in
        (stack, Some next, Some session_id)

let move_tab tabs session_id index =
  let from =
    find_index (fun t -> t.session_id = session_id) tabs
  in
  match from with
  | None -> tabs
  | Some from ->
      let to_ = max 0 (min (List.length tabs - 1) index) in
      if from = to_ then tabs
      else
        let tab = List.nth tabs from in
        let rest = List.filteri (fun i _ -> i <> from) tabs in
        List.filteri (fun i _ -> i < to_) rest
        @ [ tab ]
        @ List.filteri (fun i _ -> i >= to_) rest

let cycle_tab ?(matches = fun _ -> true) tabs active direction =
  let len = List.length tabs in
  if len = 0 then None
  else
    let index =
      find_index (fun t -> t.session_id = active) tabs
    in
    let start =
      match index with
      | Some i -> i
      | None -> if direction > 0 then -1 else 0
    in
    let rec go offset =
      if offset > len then None
      else
        let tab =
          List.nth tabs (((start + (direction * offset)) mod len + len) mod len)
        in
        if matches tab then Some tab else go (offset + 1)
    in
    go 1

type tab_history = { entries : string list; index : int }

let empty_history = { entries = []; index = -1 }

let record_history history session_id =
  if
    history.index >= 0
    && List.nth_opt history.entries history.index = Some session_id
  then history
  else
    let entries =
      List.filteri (fun i _ -> i <= history.index) history.entries
      @ [ session_id ]
    in
    let excess = List.length entries - 100 in
    let entries =
      if excess <= 0 then entries
      else List.filteri (fun i _ -> i >= excess) entries
    in
    { entries; index = List.length entries - 1 }

let move_history history tabs direction =
  let candidates =
    history.entries
    |> List.mapi (fun index session_id -> (index, session_id))
    |> List.filter (fun (index, _) ->
           if direction < 0 then index < history.index
           else index > history.index)
  in
  let candidates =
    if direction < 0 then List.rev candidates else candidates
  in
  match
    List.find_opt
      (fun (_, session_id) ->
        List.exists (fun t -> t.session_id = session_id) tabs)
      candidates
  with
  | None -> (history, None)
  | Some (index, session_id) -> ({ history with index }, Some session_id)

type tabs_state = {
  tabs : tab list;
  active : string;
  closed : closed_tab list;
  history : tab_history;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let create_tabs ?(theme = Tui_theme.default) ?(color_enabled = true) tabs
    active =
  {
    tabs = dedupe_tabs tabs;
    active;
    closed = [];
    history = empty_history;
    theme;
    color_enabled;
  }

type tab_action =
  | Activate of string
  | Closed of string
  | Reopened of string
  | No_tab_action

(* mouse close \u{00d7} (session-tabs.tsx tabs.close) *)
let close_tab_by_id state session_id =
  match find_index (fun t -> t.session_id = session_id) state.tabs with
  | None -> (state, No_tab_action)
  | Some index ->
      let tab = List.nth state.tabs index in
      let tabs, next = close_tab state.tabs session_id in
      let active =
        if state.active = session_id then Option.value next ~default:""
        else state.active
      in
      ( {
          state with
          tabs;
          closed = record_closed state.closed tab index;
          active;
        },
        Closed session_id )

(* 2.6.3 tab rail: the current session's tab always sits
   first; the rest keep their relative order. *)
let pin_active tabs active =
  let tabs = dedupe_tabs tabs in
  match List.partition (fun t -> t.session_id = active) tabs with
  | [ _ ] as head, rest when tabs = head @ rest -> tabs
  | head, rest -> head @ rest

(* Cycling must rotate, not move-to-front: pinning the target
   first while keeping the rest in place makes the next cycle
   step land back on the previous tab, so tabs beyond the
   second are unreachable by Ctrl+Tab. Rotating preserves the
   cyclic order with the active tab first. *)
let rotate_to_front tabs session_id =
  let tabs = dedupe_tabs tabs in
  let rec go acc = function
    | [] -> tabs
    | tab :: rest when tab.session_id = session_id ->
        (tab :: rest) @ List.rev acc
    | tab :: rest -> go (tab :: acc) rest
  in
  go [] tabs

let activate_cyclic state session_id =
  if List.exists (fun t -> t.session_id = session_id) state.tabs then
    ( {
        state with
        tabs = rotate_to_front state.tabs session_id;
        active = session_id;
        history = record_history state.history session_id;
      },
      Activate session_id )
  else (state, No_tab_action)

let activate state session_id =
  if List.exists (fun t -> t.session_id = session_id) state.tabs then
    ( {
        state with
        tabs = pin_active state.tabs session_id;
        active = session_id;
        history = record_history state.history session_id;
      },
      Activate session_id )
  else (state, No_tab_action)

type key =
  | Leader_b
  | Leader_w
  | Leader_digit of int (* 1..10, leader 0 selects tab 10 *)
  | Ctrl_tab
  | Ctrl_shift_tab
  | Alt_down
  | Alt_up
  | Alt_shift_down
  | Alt_shift_up
  | Ctrl_shift_t
  | Ctrl_i
  | Escape
  | Ctrl_c
  | Other_key

let step_tabs state = function
  | Ctrl_tab | Alt_down -> (
      match cycle_tab state.tabs state.active 1 with
      | Some tab -> activate_cyclic state tab.session_id
      | None -> (state, No_tab_action))
  | Ctrl_shift_tab | Alt_up -> (
      match cycle_tab state.tabs state.active (-1) with
      | Some tab -> activate_cyclic state tab.session_id
      | None -> (state, No_tab_action))
  | Alt_shift_down -> (
      match
        cycle_tab
          ~matches:(fun t -> t.unread <> None)
          state.tabs state.active 1
      with
      | Some tab -> activate_cyclic state tab.session_id
      | None -> (state, No_tab_action))
  | Alt_shift_up -> (
      match
        cycle_tab
          ~matches:(fun t -> t.unread <> None)
          state.tabs state.active (-1)
      with
      | Some tab -> activate_cyclic state tab.session_id
      | None -> (state, No_tab_action))
  | Leader_digit n -> (
      match (if n < 1 then None else List.nth_opt state.tabs (n - 1)) with
      | Some tab -> activate state tab.session_id
      | None -> (state, No_tab_action))
  | Leader_w -> (
      match
        find_index (fun t -> t.session_id = state.active) state.tabs
      with
      | None -> (state, No_tab_action)
      | Some index ->
          let tab = List.nth state.tabs index in
          let tabs, next = close_tab state.tabs state.active in
          let state =
            {
              state with
              tabs;
              closed = record_closed state.closed tab index;
              active = Option.value next ~default:"";
            }
          in
          (state, Closed tab.session_id))
  | Ctrl_shift_t -> (
      match reopen_tab state.closed state.tabs with
      | closed, Some tabs, Some session_id ->
          let state, _ = activate { state with tabs; closed } session_id in
          (state, Reopened session_id)
      | closed, _, _ -> ({ state with closed }, No_tab_action))
  | Ctrl_i -> (
      match move_history state.history state.tabs 1 with
      | history, Some session_id ->
          ({ state with history; active = session_id }, Activate session_id)
      | history, None -> ({ state with history }, No_tab_action))
  | Leader_b | Escape | Ctrl_c | Other_key -> (state, No_tab_action)

(* Vertical rail: paddingTop 1, gap 1 between tabs; each tab is a
   number+title row and a detail row (compact: one row, ⌕ control). *)
let render_tabs ?color ?hovered ?(frame = 0) ?(width = sidebar_width) ~height state =
  let width = max 1 width and height = max 1 height in
  let theme = state.theme in
  let bg = theme.background_raised_base in
  let enabled = Option.value color ~default:state.color_enabled in
  let line bg fg bold visible =
    let visible = truncate width visible in
    Tui_theme.style ~enabled ~fg ~bg ~bold visible
    ^ Tui_theme.style ~enabled ~bg
        (String.make (max 0 (width - text_width visible)) ' ')
  in
  let compact = width < tabs_compact_breakpoint in
  let number_width =
    max 2 (String.length (string_of_int (List.length state.tabs)))
  in
  let tab_rows =
    List.mapi
         (fun index tab ->
           let selected = tab.session_id = state.active in
           let is_hovered = hovered = Some tab.session_id in
           let tab_bg =
             if selected || is_hovered then theme.background_raised_high
             else bg
           in
           let fg =
             if selected || is_hovered then theme.text_base
             else theme.text_muted
           in
           let marker = tab_marker ~frame tab in
           if compact then
             [
               line tab_bg fg selected
                 (Printf.sprintf "%s %d" marker (index + 1));
             ]
           else
             let prefix =
               Printf.sprintf "%-*d " number_width (index + 1)
             in
             let title_width =
               max 1 (width - text_width prefix - 1 - if is_hovered then 2 else 0)
             in
             let title_line =
               prefix ^ truncate title_width (tab_title tab)
             in
             let title_line =
               if is_hovered && width >= 4 then
                 truncate (width - 2)
                   (title_line
                   ^ String.make
                       (max 0 (width - 2 - text_width title_line))
                       ' ')
                 ^ "\u{2715} "
               else title_line
             in
             [
               line tab_bg fg selected title_line;
               line tab_bg theme.text_muted false
                 (String.make (text_width prefix) ' '
                  ^ truncate title_width tab.detail);
             ])
         state.tabs
  in
  let rows =
    List.concat
      (List.mapi
         (fun i group ->
           if i = 0 then group
           else line bg theme.text_base false "" :: group)
         tab_rows)
  in
  let head =
    if compact then
      [
        line bg theme.text_base false "";
        line bg theme.text_base false
          (String.make (max 0 ((width - 1) / 2)) ' ' ^ "⌕");
        line bg theme.text_base false "";
      ]
    else [ line bg theme.text_base false "" ]
  in
  let all = head @ rows in
  if List.length all > height then
    List.filteri (fun i _ -> i < height) all
  else
    all
    @ List.init (height - List.length all) (fun _ ->
          line bg theme.text_base false "")

(* Horizontal strip (config tabs.layout default "horizontal",
   component/session-tabs.tsx): one row, each tab a padded title
   cell (active raised), then the " + " add button. A fresh
   session tab reads "New session" until titled. *)
(* util/marquee.ts: GAP " \u{00b7} ", cycle = title+gap, offset
   scrolls the loop; offset<=0 or fitting title truncates. *)
let marquee_gap = " \u{00b7} "
let marquee_overflows title width = text_width title > width
let marquee_cycle_width title = text_width (title ^ marquee_gap)
let marquee_text title width offset =
  if width <= 0 then ""
  else if not (marquee_overflows title width) || offset <= 0 then
    truncate width title
  else
    let loop = title ^ marquee_gap in
    let cycle = marquee_cycle_width title in
    let cursor = offset mod cycle in
    (* drop [cursor] columns grapheme-wise via truncate widths *)
    let rec drop text n =
      if n <= 0 || text = "" then text
      else
        let head = truncate 1 text in
        let head = if head = "" then String.sub text 0 1 else head in
        drop
          (String.sub text (String.length head)
             (String.length text - String.length head))
          (n - text_width head)
    in
    truncate width (drop (loop ^ loop) cursor)

(* session-tabs-model.ts adaptiveSessionTabLayout: min width 8,
   active 22, max 32; overflow markers "\u{2039}N " / " N\u{203a}"
   reserve digits+2; then the " + " add button. One geometry for
   rendering and mouse hit-testing: the hit test used to divide
   by the total tab count with no overflow-marker offset, so
   clicks landed on the wrong tab (or none) once tabs overflowed
   the strip. *)
type horizontal_layout = {
  hl_start : int; (* first visible tab index *)
  hl_count : int; (* visible tab count *)
  hl_cell_width : int;
  hl_before_width : int; (* left overflow marker columns *)
  hl_after : int; (* tabs hidden right *)
  hl_markers : int; (* both markers' columns *)
}

let horizontal_layout ~width state =
  let width = max 1 width in
  let tabs = state.tabs in
  let total_tabs = List.length tabs in
  let available = max 8 (width - 3) in
  let active_index =
    match find_index (fun t -> t.session_id = state.active) tabs with
    | Some i -> i
    | None -> 0
  in
  let overflow_width n = String.length (string_of_int n) + 2 in
  let fit avail =
    min total_tabs (max 1 (1 + ((max 0 avail - 22) / 8)))
  in
  let rec solve count attempts =
    let start =
      max 0
        (min (total_tabs - count)
           (if active_index >= count then active_index - count + 1
            else 0))
    in
    let markers =
      (if start > 0 then overflow_width start else 0)
      + if start + count < total_tabs then
          overflow_width (total_tabs - start - count)
        else 0
    in
    let next = fit (available - markers) in
    if next = count || attempts = 0 then (count, start)
    else solve next (attempts - 1)
  in
  let count, start =
    if total_tabs = 0 then (0, 0) else solve (fit available) 3
  in
  let before = start in
  let after = total_tabs - start - count in
  let before_width = if before > 0 then overflow_width before else 0 in
  let markers =
    before_width + if after > 0 then overflow_width after else 0
  in
  let content = max 1 (available - markers) in
  let cell_width =
    if count = 0 then 8 else max 8 (min 32 (content / count))
  in
  {
    hl_start = start;
    hl_count = count;
    hl_cell_width = cell_width;
    hl_before_width = before_width;
    hl_after = after;
    hl_markers = markers;
  }

(* Tab under strip column [x]: (absolute index, tab, close-x
   column). The close glyph renders at cell end - 2 on hover. *)
let tab_at_horizontal ~width state x =
  let layout = horizontal_layout ~width state in
  let rel = x - layout.hl_before_width in
  if rel < 0 || layout.hl_count = 0 then None
  else
    let slot = rel / layout.hl_cell_width in
    if slot >= layout.hl_count then None
    else
      let index = layout.hl_start + slot in
      match List.nth_opt state.tabs index with
      | None -> None
      | Some tab ->
          let close_x =
            layout.hl_before_width
            + (slot * layout.hl_cell_width)
            + layout.hl_cell_width - 2
          in
          Some (index, tab, close_x)

(* Tab under vertical-rail row [y], sharing render_tabs geometry:
   head rows (compact 3, else 1), then per tab 1 compact / 2 rows
   with a blank separator between tabs. The vertical rail had no
   mouse hit test at all, so click/drag-reorder did nothing there
   (2.6.1 #72093/#72108 class). *)
let tab_at_vertical ~width state y =
  let compact = width < tabs_compact_breakpoint in
  let head = if compact then 3 else 1 in
  let row_height = if compact then 1 else 2 in
  let rel = y - head in
  if rel < 0 then None
  else
    let slot = rel / (row_height + 1) in
    let within = rel mod (row_height + 1) in
    if within >= row_height then None
    else
      match List.nth_opt state.tabs slot with
      | None -> None
      | Some tab -> Some (slot, tab)

(* The " + " add button after the last visible cell (and after
   the right overflow marker): session-tabs.tsx showPlus renders
   it only when no promoted new-session (draft) tab is present,
   onMouseUp calls tabs.add (navigate home / new session). The
   hit test used to return None there, so the + did nothing. *)
let add_at_horizontal ~width state x =
  let layout = horizontal_layout ~width state in
  let has_draft = List.exists (fun tab -> tab.draft) state.tabs in
  if has_draft then false
  else
    let start =
      layout.hl_markers + (layout.hl_cell_width * layout.hl_count)
    in
    x >= start && x < start + 3

let render_tabs_horizontal ?color ?hovered ?(frame = 0) ?(marquee_offset = 0) ~width state =
  let width = max 1 width in
  let theme = state.theme in
  let enabled = Option.value color ~default:state.color_enabled in
  let tabs = state.tabs in
  let layout = horizontal_layout ~width state in
  let start = layout.hl_start in
  let count = layout.hl_count in
  let visible =
    tabs |> List.filteri (fun i _ -> i >= start && i < start + count)
  in
  let before = start in
  let after = layout.hl_after in
  let markers = layout.hl_markers in
  let cell_width = layout.hl_cell_width in
  let cell tab =
    let selected = tab.session_id = state.active in
    (* session-tabs.tsx tabBackground: selected raised, hovered or
       dragging actionHovered (raised.high), else base; hovered
       title text.base *)
    let is_hovered = hovered = Some tab.session_id in
    let bg =
      if selected || is_hovered then theme.background_raised_high
      else theme.background_base
    in
    let fg =
      if selected || is_hovered then theme.text_base else theme.text_muted
    in
    let title = Option.value tab.title ~default:new_session_tab_title in
    let marker = tab_marker ~frame tab in
    let prefix = " " ^ marker ^ " " in
    let title_width = max 1 (cell_width - 3 - if is_hovered then 2 else 0) in
    let title =
      if is_hovered then marquee_text title title_width marquee_offset
      else truncate title_width title
    in
    let visible_text = prefix ^ title in
    let pad = max 0 (cell_width - text_width visible_text) in
    let cell_text = visible_text ^ String.make pad ' ' in
    let cell_text =
      if is_hovered && cell_width >= 4 then
        truncate (cell_width - 2) cell_text ^ "\u{2715} "
      else cell_text
    in
    Tui_theme.style ~enabled ~fg ~bg cell_text
  in
  let marker_text text =
    Tui_theme.style ~enabled ~fg:theme.text_muted
      ~bg:theme.background_base text
  in
  let before_text =
    if before > 0 then
      marker_text ("\u{2039}" ^ string_of_int before ^ " ")
    else ""
  in
  let after_text =
    if after > 0 then
      marker_text (" " ^ string_of_int after ^ "\u{203a}")
    else ""
  in
  let cells = List.map cell visible in
  (* the home draft tab is the add affordance; no extra + button *)
  let has_draft = List.exists (fun tab -> tab.draft) tabs in
  let add =
    if has_draft then ""
    else
      Tui_theme.style ~enabled ~fg:theme.text_muted
        ~bg:theme.background_base " + "
  in
  let line = before_text ^ String.concat "" cells ^ after_text ^ add in
  let used = markers + (cell_width * count) + if has_draft then 0 else 3 in
  let pad = max 0 (width - used) in
  truncate width
    (line
    ^ Tui_theme.style ~enabled ~bg:theme.background_base
        (String.make pad ' '))

(* The hover marquee only moves when the hovered title actually
   overflows its cell (render_tabs_horizontal: prefix 3 columns,
   hover close glyph 2). A fitting title is static: treating
   every hover as animation kept the wiring loop force-drawing
   the full frame every 80ms for as long as the pointer rested
   on the strip -- after a tab click that is exactly where it
   rests, so switching tabs saturated slow web terminals. *)
let hover_marquee_active ~width state hovered =
  match hovered with
  | None -> false
  | Some session_id -> (
      match
        List.find_opt (fun tab -> tab.session_id = session_id) state.tabs
      with
      | None -> false
      | Some tab ->
          let layout = horizontal_layout ~width state in
          let title_width = max 1 (layout.hl_cell_width - 3 - 2) in
          let title =
            Option.value tab.title ~default:new_session_tab_title
          in
          marquee_overflows title title_width)

(* Sidebar visibility: <leader>b toggles; escape/ctrl+c close the
   overlay form when the content column is at most 120 wide. *)
let step_sidebar ~total_width ~tabs_width sidebar = function
  | Leader_b -> { sidebar with visible = not sidebar.visible }
  | Escape | Ctrl_c ->
      if sidebar.visible && total_width - tabs_width <= 120 then
        { sidebar with visible = false }
      else sidebar
  | _ -> sidebar

(* --- composer (routes/session/composer) --- *)

type composer_tab_id = Subagents | Shell | Scripts | Terminals

let composer_tab_label = function
  | Subagents -> "Subagents"
  | Shell -> "Shell"
  | Scripts -> "Scripts"
  | Terminals -> "Terminals"

let composer_tab_order = [ Subagents; Shell; Scripts; Terminals ]

(* tabs.ts busyTab *)
let busy_tab ~scripts ~subagents ~shells =
  if subagents > 0 then Subagents
  else if scripts > 0 then Scripts
  else if shells > 0 then Shell
  else Subagents

type composer = {
  open_ : bool;
  registered : composer_tab_id list;
  active_tab : composer_tab_id;
  chosen : bool;
  entries : (composer_tab_id * string list) list;
  entry_ids : (composer_tab_id * string list) list;
  selected : int;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let create_composer ?(open_ = false) ?(registered = [ Subagents; Shell ])
    ?default_tab ?(entries = []) ?(entry_ids = []) ?(theme = Tui_theme.default)
    ?(color_enabled = true) () =
  let registered =
    List.filter (fun id -> List.mem id registered) composer_tab_order
  in
  let active_tab =
    match default_tab with
    | Some id when List.mem id registered -> id
    | _ -> (
        match registered with [] -> Subagents | first :: _ -> first)
  in
  {
    open_;
    registered;
    active_tab;
    chosen = false;
    entries;
    entry_ids;
    selected = 0;
    theme;
    color_enabled;
  }

let composer_entries composer =
  Option.value (List.assoc_opt composer.active_tab composer.entries)
    ~default:[]

let composer_empty_text = function
  | Subagents -> " No active subagents"
  | Shell -> " No shell commands"
  | Scripts -> " No scripts"
  | Terminals -> " No terminals"

(* Per-tab footer hints (label, shortcut) from the tab components. *)
let composer_hints composer =
  let has_entries = composer_entries composer <> [] in
  match composer.active_tab with
  | Subagents ->
      (if has_entries then [ ("interrupt", "ctrl+d") ] else [])
      @ [ ("show inactive", "tab") ]
  | Shell ->
      if has_entries then [ ("output", "return"); ("kill", "ctrl+d") ]
      else []
  | Scripts -> if has_entries then [ ("cancel", "ctrl+d") ] else []
  | Terminals -> []

type composer_key =
  | Left
  | Right
  | Up
  | Down
  | Return
  | Ctrl_d
  | Composer_escape
  | Composer_ctrl_c
  | Other_composer_key

type composer_action =
  | Composer_continue
  | Close_composer
  | Select_entry of composer_tab_id * int
  | Interrupt_entry of composer_tab_id * int

let step_composer composer key =
  if not composer.open_ then (composer, Composer_continue)
  else
    let switch direction =
      let list = composer.registered in
      if List.length list <= 1 then composer
      else
        let index =
          Option.value
            (find_index (fun id -> id = composer.active_tab) list)
            ~default:0
        in
        let next =
          List.nth list
            (((index + direction) mod List.length list
              + List.length list)
             mod List.length list)
        in
        { composer with active_tab = next; chosen = true; selected = 0 }
    in
    match key with
    | Left -> (switch (-1), Composer_continue)
    | Right -> (switch 1, Composer_continue)
    | Composer_escape | Composer_ctrl_c ->
        ({ composer with open_ = false }, Close_composer)
    | Up ->
        ( {
            composer with
            selected = max 0 (composer.selected - 1);
          },
          Composer_continue )
    | Down ->
        let last = max 0 (List.length (composer_entries composer) - 1) in
        ( {
            composer with
            selected = min last (composer.selected + 1);
          },
          Composer_continue )
    | Return ->
        if composer_entries composer = [] then (composer, Composer_continue)
        else
          (composer, Select_entry (composer.active_tab, composer.selected))
    | Ctrl_d ->
        if composer_entries composer = [] then (composer, Composer_continue)
        else
          ( composer,
            Interrupt_entry (composer.active_tab, composer.selected) )
    | Other_composer_key -> (composer, Composer_continue)

(* Composer box: SplitBorder left ┃, raised background, padding
   1/1/1/2; header labels gap 2 with esc right; entries; footer
   hints gap 2 plus "tabs ←/→" when more than one tab. *)
let render_composer ?color ~width composer =
  if not composer.open_ then []
  else
    let width = max 1 width in
    let theme = composer.theme in
    let bg = theme.background_raised_base in
    let enabled = Option.value color ~default:composer.color_enabled in
    let inner = max 0 (width - 1 - 1 - 2) in
    let line segments visible =
      Tui_theme.style ~enabled ~fg:theme.border_base ~bg "┃"
      ^ Tui_theme.style ~enabled ~bg " "
      ^ segments
      ^ Tui_theme.style ~enabled ~bg
          (String.make (max 0 (inner - text_width visible)) ' ')
      ^ Tui_theme.style ~enabled ~bg "  "
    in
    let plain fg bold visible =
      line
        (Tui_theme.style ~enabled ~fg ~bg ~bold
           (truncate inner visible))
        (truncate inner visible)
    in
    let header_visible =
      let labels =
        List.map composer_tab_label composer.registered
        |> String.concat "  "
      in
      let gap = max 1 (inner - 1 - text_width labels - 3) in
      " " ^ labels ^ String.make gap ' ' ^ "esc"
    in
    let header =
      let labels =
        composer.registered
        |> List.map (fun id ->
               let active = id = composer.active_tab in
               Tui_theme.style ~enabled
                 ~fg:(if active then theme.text_base else theme.text_muted)
                 ~bg ~bold:active (composer_tab_label id))
        |> String.concat
             (Tui_theme.style ~enabled ~bg "  ")
      in
      let labels_visible =
        List.map composer_tab_label composer.registered
        |> String.concat "  "
      in
      let gap = max 1 (inner - 1 - text_width labels_visible - 3) in
      line
        (Tui_theme.style ~enabled ~bg " " ^ labels
         ^ Tui_theme.style ~enabled ~bg (String.make gap ' ')
         ^ Tui_theme.style ~enabled ~fg:theme.text_muted ~bg "esc")
        header_visible
    in
    let entries = composer_entries composer in
    let entry_lines =
      if entries = [] then
        [ plain theme.text_muted false (composer_empty_text composer.active_tab) ]
      else
        List.mapi
          (fun i entry ->
            let selected = i = composer.selected in
            plain
              (if selected then theme.text_base else theme.text_muted)
              selected
              ((if selected then "┃ " else "  ") ^ entry))
          entries
    in
    let hints =
      composer_hints composer
      @ (if List.length composer.registered > 1 then
           [ ("tabs", "←/→") ]
         else [])
    in
    let footer_visible =
      " "
      ^ (hints
         |> List.map (fun (label, shortcut) -> label ^ " " ^ shortcut)
         |> String.concat "  ")
    in
    let footer =
      line
        (Tui_theme.style ~enabled ~bg " "
         ^ (hints
            |> List.map (fun (label, shortcut) ->
                   Tui_theme.style ~enabled ~fg:theme.text_base ~bg
                     ~bold:true label
                   ^ Tui_theme.style ~enabled ~bg " "
                   ^ Tui_theme.style ~enabled ~fg:theme.text_muted ~bg
                       shortcut)
            |> String.concat (Tui_theme.style ~enabled ~bg "  ")))
        footer_visible
    in
    [ plain theme.text_base false ""; header; plain theme.text_base false "" ]
    @ entry_lines
    @ [ plain theme.text_base false ""; footer; plain theme.text_base false "" ]
