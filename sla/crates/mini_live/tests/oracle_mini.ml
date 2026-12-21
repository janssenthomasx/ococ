(* Mini host face: state/options/key/action shapes and the pure
   helpers mini_live uses, with submit/display_label/command
   predicates copied from lib/mini.ml; rendering is the documented
   simplified face (codepoint width, "> " prompt, notice/status
   statusline, entry lines split on newline) mirrored in SLA. *)
type mode = Normal | Shell
type phase = Idle | Running
type entry_kind = User | Assistant | Reasoning | Tool | System | Error_entry | Summary
type entry = { kind : entry_kind; text : string }
type options = { continue_ : bool; session_id : string option; fork : bool; replay : bool;
  replay_limit : int option; model : string option; agent : string option; prompt : string option;
  directory : string; version : string; mono : bool; footer_show : bool; splash_show : bool;
  show_timing : bool; demo : bool; shell_output_show : bool; turn_summary_show : bool;
  thinking_show : bool; tools_show : bool }
let default_options = { continue_=false; session_id=None; fork=false; replay=true; replay_limit=None;
  model=None; agent=None; prompt=None; directory=""; version=""; mono=false; footer_show=true;
  splash_show=true; show_timing=false; demo=false; shell_output_show=false; turn_summary_show=true;
  thinking_show=true; tools_show=false }
type state = { session : Session.t; options : options; input : string; cursor : int; mode : mode;
  phase : phase; first : bool; agent : string; model : string; provider : string;
  variant : string option; status : string; notice : string; interrupt_armed : bool;
  exit_armed : bool; entries : entry list; history : string list; history_index : int option;
  history_draft : string; attachments : Tui_input.file_chip list }
let trim = String.trim
let lower = String.lowercase_ascii
let display_label id = match id with
  | "opencode" -> "OpenCode" | "big-pickle" -> "Big Pickle" | "openai" -> "OpenAI"
  | _ -> if String.contains id '-' || String.contains id '_' then id
         else if id = "" then id
         else String.make 1 (Char.uppercase_ascii id.[0]) ^ String.sub id 1 (String.length id - 1)
let is_exit_command input = let t = lower (trim input) in t = ":q" || List.mem t ["/exit";"/quit";"/q"]
let is_new_command input = lower (trim input) = "/new"
let is_compact_command input = lower (trim input) = "/compact"
let is_settings_command input = lower (trim input) = "/settings"
let is_editor_command input = lower (trim input) = "/editor"
let is_goal_command input = let t = trim input in t = "/goal" ||
  (String.length t > 6 && String.sub t 0 5 = "/goal" && List.mem t.[5] [' ';'\t';'\n';'\r'])
let take_last limit list = let len = List.length list in
  if len <= limit then list else List.filteri (fun i _ -> i >= len - limit) list
let codepoints s =
  let n = String.length s in let rec go i acc =
    if i >= n then List.rev acc else
    let b = Char.code s.[i] in
    let len = if b < 0x80 then 1 else if b < 0xE0 then 2 else if b < 0xF0 then 3 else 4 in
    let len = min len (n - i) in go (i+len) (String.sub s i len :: acc) in go 0 []
let text_width s = List.length (codepoints s)
let truncate width s =
  if width <= 0 then "" else
  let cps = codepoints s in
  if List.length cps <= width then s
  else String.concat "" (List.filteri (fun i _ -> i < width) cps)
let pad width s = let w = text_width s in
  if w >= width then s else s ^ String.make (width - w) ' '
let create ?(options = default_options) session =
  let model, provider, variant = match options.model with
    | Some value -> (match String.index_opt value '/' with
        | Some i -> (String.sub value (i+1) (String.length value - i - 1),
                     String.sub value 0 i, None)
        | None -> (value, "", None))
    | None -> ("", "", None) in
  { session; options; input=""; cursor=0; mode=Normal; phase=Idle;
    first = Session.count session = 0;
    agent = Option.value options.agent ~default:Session.default_agent;
    model; provider; variant; status=""; notice=""; interrupt_armed=false; exit_armed=false;
    entries=[]; history=[]; history_index=None; history_draft=""; attachments=[] }
let entry_lines ~width ~mono:_ entry =
  List.map (fun line -> pad width (truncate width line)) (String.split_on_char '\n' entry.text)
let scrollback_lines ~width state =
  List.concat_map (entry_lines ~width ~mono:state.options.mono) state.entries
let statusline ~width state =
  pad width (truncate width (if state.notice <> "" then state.notice else state.status))
let prompt_lines ~width ~height:_ state = [ pad width (truncate width ("> " ^ state.input)) ]
let footer_lines ~width ~height state =
  prompt_lines ~width ~height state @ [ statusline ~width state ]
let prompt_cursor ~width:_ ~height:_ state = (0, 2 + state.cursor)
let sync_attachments input attachments =
  let find_from from label =
    let n = String.length input and m = String.length label in
    let rec go i = if i + m > n then None
      else if String.sub input i m = label then Some i else go (i+1) in go from in
  let _, kept = List.fold_left (fun (from, acc) (chip : Tui_input.file_chip) ->
    match find_from from chip.label with
    | None -> (from, acc)
    | Some byte -> let start = List.length (codepoints (String.sub input 0 byte)) in
        (byte + String.length chip.label,
         acc @ [ { chip with Tui_input.start; stop = start + String.length chip.label } ]))
    (0, []) attachments in kept
let push_history state text =
  if trim text = "" then state else
  match List.rev state.history with
  | last :: _ when last = text -> { state with history_index=None; history_draft="" }
  | _ -> { state with history = state.history @ [text]; history_index=None; history_draft="" }
let submit ?message_id ?admitted_at state =
  let text = state.input in
  if trim text = "" then
    let message = if state.phase = Running then "waiting for current response" else "empty prompt ignored" in
    ({ state with notice = message }, `Status message)
  else if state.mode <> Shell && is_exit_command text then (state, `Exit)
  else if state.mode <> Shell && is_settings_command text then
    ({ state with input=""; cursor=0; attachments=[] }, `Settings)
  else if state.mode <> Shell && is_editor_command text then
    ({ state with input=""; cursor=0; attachments=[] }, `Editor)
  else if state.mode <> Shell && is_new_command text then
    let old = state.session in
    let fresh = Session.create_new ~location:old.Session.location ?agent:old.Session.agent ?model:old.Session.model () in
    ({ state with session=fresh; input=""; cursor=0; first=true; entries=[]; history=[];
       history_index=None; history_draft=""; notice=""; attachments=[] }, `New_session)
  else if state.mode <> Shell && is_compact_command text then
    (push_history { state with input=""; cursor=0; attachments=[] } text, `Compact)
  else if state.mode <> Shell && is_goal_command text then
    (push_history { state with input=""; cursor=0; first=false; notice=""; attachments=[] } text, `Submit text)
  else if state.mode = Shell then
    (push_history { state with input=""; cursor=0; first=false; notice=""; mode=Normal; attachments=[];
       entries = state.entries @ [ { kind=System; text = "$ " ^ text } ] } text, `Shell_submit text)
  else begin
    ignore (Session.add_message state.session
      (Message.user ?id:message_id ?time_created:admitted_at text));
    (push_history { state with input=""; cursor=0; first=false; notice=""; attachments=[];
       entries = state.entries @ [ { kind=User; text } ] } text, `Submit text)
  end
type key = Char of string | Paste of string | Enter | Newline | Backspace | Delete
  | Ctrl_a | Ctrl_c | Ctrl_d | Ctrl_e | Ctrl_k | Ctrl_l | Ctrl_p | Ctrl_t | Ctrl_u | Ctrl_w | Ctrl_x
  | Escape | Up | Down | Left | Right | Word_left | Word_right | Home | End | Tab | Shift_tab | Eof | Other
type action = Continue | Exit | Submit of string | Shell_submit of string | New_session | Compact
  | Settings | Editor | Interrupt | Clear_screen | Command_palette | Agent_cycle | Variant_cycle
  | Status of string
let insert_at_cursor state text =
  let chars = codepoints state.input in
  let before = List.filteri (fun i _ -> i < state.cursor) chars in
  let after = List.filteri (fun i _ -> i >= state.cursor) chars in
  { state with input = String.concat "" (before @ [text] @ after);
               cursor = state.cursor + List.length (codepoints text) }
let delete_before state =
  if state.cursor <= 0 then state else
  let chars = codepoints state.input in
  let kept = List.filteri (fun i _ -> i <> state.cursor - 1) chars in
  { state with input = String.concat "" kept; cursor = state.cursor - 1 }
let delete_at state =
  let chars = codepoints state.input in
  if state.cursor >= List.length chars then state else
  { state with input = String.concat "" (List.filteri (fun i _ -> i <> state.cursor) chars) }
let request_exit state =
  if state.input <> "" then ({ state with input=""; cursor=0; exit_armed=false; attachments=[] }, Continue)
  else if state.exit_armed then (state, Exit)
  else ({ state with exit_armed=true; interrupt_armed=false }, Continue)
let delete_word_before state =
  let chars = codepoints state.input in
  let before = List.filteri (fun i _ -> i < state.cursor) chars in
  let after = List.filteri (fun i _ -> i >= state.cursor) chars in
  let rec drop_spaces = function " " :: rest -> drop_spaces rest | other -> other in
  let rec drop_word = function [] -> [] | " " :: _ as other -> other | _ :: rest -> drop_word rest in
  let kept = before |> List.rev |> drop_spaces |> drop_word |> List.rev in
  { state with input = String.concat "" (kept @ after); cursor = List.length kept }
let step state key = match key with
  | Eof -> (state, Exit)
  | Paste text | Char text -> (insert_at_cursor state text, Continue)
  | Enter | Newline ->
      let state, a = submit state in
      (state, match a with `Status m -> Status m | `Exit -> Exit | `Settings -> Settings
        | `Editor -> Editor | `New_session -> New_session | `Compact -> Compact
        | `Submit t -> Submit t | `Shell_submit t -> Shell_submit t)
  | Backspace -> (delete_before state, Continue)
  | Delete -> (delete_at state, Continue)
  | Ctrl_a | Home -> ({ state with cursor=0 }, Continue)
  | Ctrl_e | End -> ({ state with cursor = List.length (codepoints state.input) }, Continue)
  | Ctrl_k -> let chars = codepoints state.input in
      ({ state with input = String.concat "" (List.filteri (fun i _ -> i < state.cursor) chars) }, Continue)
  | Ctrl_u -> ({ state with input=""; cursor=0 }, Continue)
  | Ctrl_w -> (delete_word_before state, Continue)
  | Ctrl_l -> (state, Clear_screen)
  | Ctrl_p -> (state, Command_palette)
  | Ctrl_t -> (state, Variant_cycle)
  | Tab -> (state, Agent_cycle)
  | Shift_tab -> (state, Variant_cycle)
  | Ctrl_d -> if state.input = "" then (state, Exit) else (delete_at state, Continue)
  | Ctrl_c -> if state.phase = Running then (state, Interrupt) else request_exit state
  | Escape -> if state.phase = Running then (state, Interrupt) else (state, Continue)
  | Left -> ({ state with cursor = max 0 (state.cursor - 1) }, Continue)
  | Right -> ({ state with cursor = min (List.length (codepoints state.input)) (state.cursor + 1) }, Continue)
  | Word_left | Word_right | Up | Down | Ctrl_x | Other -> (state, Continue)
