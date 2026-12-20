(* Verbatim copy of lib/tui.ml. *)
(* TUI shell mirroring opencode's TUI layout. See docs/TUI.md for the
   original-source evidence. Rendering is a pure function of state so it
   can be tested without a terminal; [run] is the raw-terminal loop. *)

type mode = Normal | Shell

type state = {
  session : Session.t;
  input : string;
  mode : mode;
  agent : string;
  model : string;
  provider : string;
  (* promptDisplay labels (component/prompt/index.tsx): catalog
     display names, empty falls back to the id *)
  model_label : string;
  provider_label : string;
  variant : string option;
  directory : string;
  placeholder_index : int;
  theme : Tui_theme.t;
  color_enabled : bool;
  (* config session.thinking: true = "show", default "hide" *)
  thinking_show : bool;
  (* config session.grouping: true = "auto", default auto *)
  session_grouping_auto : bool;
  (* config session.verbosity: low|medium|high, default low *)
  session_verbosity : string;
  (* config session.markdown: true = "source", default rendered *)
  session_markdown_source : bool;
  (* config session.tps: default true (AssistantFooter tok/s) *)
  tps_show : bool;
  (* context/local.tsx agent color: config color override (hex)
     wins over categorical[400] by visible-agent index *)
  agent_color_override : string option;
  agent_index : int;
  (* prompt metadata auto (permission mode autoaccept) *)
  auto : bool;
  (* model limit.context for footer context usage percent *)
  context_limit : int option;
}

(* routes/home.tsx placeholders *)
let normal_placeholders =
  [ "Fix a TODO in the codebase"; "What is the tech stack of this project?"; "Fix broken tests" ]

let shell_placeholders = [ "ls -la"; "git status"; "pwd" ]

(* component/prompt/index.tsx placeholderText *)
let placeholder_text state =
  match state.mode with
  | Normal ->
      let examples = Array.of_list normal_placeholders in
      Printf.sprintf "Ask anything… \"%s\""
        examples.(state.placeholder_index mod Array.length examples)
  | Shell ->
      let examples = Array.of_list shell_placeholders in
      Printf.sprintf "Run a command… \"%s\""
        examples.(state.placeholder_index mod Array.length examples)

(* config/keybind.ts: leader ctrl+x, app.exit ctrl+c/ctrl+d/<leader>q,
   command.palette.show ctrl+p, agent.cycle shift+tab,
   input.submit return, input.newline shift+return/ctrl+j *)
let footer_hints = "shift+tab agents  ctrl+p commands"

let shell_footer_hints width =
  if width < 44 then "esc shell" else "esc exit shell mode"

(* util/locale.ts titlecase: uppercase each word-boundary letter *)
let titlecase s =
  let buf = Buffer.create (String.length s) in
  let boundary = ref true in
  String.iter
    (fun c ->
      let word =
        (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9') || c = '_'
      in
      Buffer.add_char buf
        (if !boundary && word then Char.uppercase_ascii c else c);
      boundary := not word)
    s;
  Buffer.contents buf

let agent_label state = titlecase state.agent

(* context/local.tsx agent color: agent.color override
   (RGBA.fromHex) wins; else categorical[400] by visible-agent
   index (unknown agent -> colors()[0]). *)
let agent_color state =
  match state.agent_color_override with
  | Some hex -> (
      match Tui_theme.of_hex hex with
      | color -> color
      | exception Invalid_argument _ ->
          let scales = state.theme.categorical in
          Tui_theme.hue_get
            (List.nth scales (state.agent_index mod List.length scales))
            400)
  | None ->
      let scales = state.theme.categorical in
      Tui_theme.hue_get
        (List.nth scales (state.agent_index mod List.length scales))
        400

let model_label state =
  if state.model_label <> "" then state.model_label else state.model

let provider_label state =
  if state.provider_label <> "" then state.provider_label
  else state.provider

(* component/prompt/metadata.tsx: agent · model provider · variant,
   labels are display names (Build · Big Pickle OpenCode) *)
let metadata_line state =
  match state.mode with
  | Shell -> "Shell"
  | Normal ->
      let agent =
        agent_label state ^ if state.auto then " auto" else ""
      in
      let base =
        if state.model = "" then agent
        else if state.provider = "" then
          Printf.sprintf "%s · %s" agent (model_label state)
        else
          Printf.sprintf "%s · %s %s" agent (model_label state)
            (provider_label state)
      in
      (match state.variant with
       | None -> base
       | Some variant -> base ^ " · " ^ variant)

let create ?(agent = "build") ?(model = "") ?(provider = "")
    ?(model_label = "") ?(provider_label = "") ?variant
    ?(directory = "") ?(theme = Tui_theme.default) ?(color_enabled = true)
    ?(thinking_show = false) ?(session_grouping_auto = true)
    ?(session_verbosity = "low") ?(session_markdown_source = false)
    ?(tps_show = true) ?agent_color_override
    ?agent_index
    ?(auto = false) ?context_limit session =
  {
    session;
    input = "";
    mode = Normal;
    agent;
    model;
    provider;
    model_label;
    provider_label;
    variant;
    directory;
    (* prompt/index.tsx: placeholder starts at a random index *)
    placeholder_index =
      (Random.self_init ();
       Random.int 1000);
    theme;
    color_enabled;
    thinking_show;
    session_grouping_auto;
    session_verbosity;
    session_markdown_source;
    tps_show;
    agent_color_override;
    agent_index =
      Option.value agent_index
        ~default:(match agent with "plan" -> 1 | _ -> 0);
    auto;
    context_limit;
  }

let styled ?color state = Tui_theme.style ~enabled:(Option.value color ~default:state.color_enabled)

(* --- pure rendering --- *)

(* Terminal cell width (util/string-width: Bun.stringWidth /
   string-width): wide and emoji-presentation graphemes count 2,
   combining and control count 0. *)
let text_width = Tui_util.string_width

let truncate width s =
  if text_width s <= width then s else Tui_util.take_width s width

let pad width s =
  let s = truncate width s in
  s ^ String.make (max 0 (width - text_width s)) ' '

let center width s =
  let left = max 0 ((width - text_width s) / 2) in
  pad width (String.make left ' ' ^ s)

(* logo.ts left/right, rendered as in component/logo.tsx: left half
   text.muted, right half text.base bold, shadow tint(background.base,
   fg, 0.25) for the _ ^ ~ glyphs. *)
let logo_left =
  [ "                   "; "█▀▀█ █▀▀█ █▀▀█ █▀▀▄"; "█__█ █__█ █^^^ █__█"; "▀▀▀▀ █▀▀▀ ▀▀▀▀ ▀~~▀" ]

let logo_right =
  [ "             ▄     "; "█▀▀▀ █▀▀█ █▀▀█ █▀▀█"; "█___ █__█ █__█ █^^^"; "▀▀▀▀ ▀▀▀▀ ▀▀▀▀ ▀▀▀▀" ]

let logo_lines = List.map2 (fun l r -> l ^ " " ^ r) logo_left logo_right

let logo_segment ?color state fg bold segment =
  let shadow = Tui_theme.tint state.theme.background_base fg 0.25 in
  let buf = Buffer.create (String.length segment * 2) in
  let rec go i =
    if i < String.length segment then begin
      let c = segment.[i] in
      if c = '_' then Buffer.add_string buf (styled ?color state ~fg ~bg:shadow ~bold " ")
      else if c = '^' then Buffer.add_string buf (styled ?color state ~fg ~bg:shadow ~bold "▀")
      else if c = '~' then Buffer.add_string buf (styled ?color state ~fg:shadow ~bold "▀")
      else if c = ',' then Buffer.add_string buf (styled ?color state ~fg:shadow ~bold "▄")
      else begin
        let step =
          let code = Char.code c in
          if code < 0x80 then 1 else if code < 0xE0 then 2 else if code < 0xF0 then 3 else 4
        in
        Buffer.add_string buf
          (styled ?color state ~fg ~bold (String.sub segment i step));
        go (i + step);
        raise Exit
      end;
      go (i + 1)
    end
  in
  (try go 0 with Exit -> ());
  Buffer.contents buf

let logo_line ?color ~width state index =
  let left = List.nth logo_left index and right = List.nth logo_right index in
  let visible = text_width left + 1 + text_width right in
  let left_pad = max 0 ((width - visible + 1) / 2) in
  let rendered =
    String.make left_pad ' '
    ^ logo_segment ?color state state.theme.text_muted false left
    ^ " "
    ^ logo_segment ?color state state.theme.text_base true right
  in
  rendered ^ String.make (max 0 (width - left_pad - visible)) ' '

(* component/logo.tsx responsive forms: height < 12 no logo;
   width < 22 only go.right (slice 1) in text.base bold;
   width < 44 logo.left (slice 1, muted) stacked over logo.right
   (base bold); otherwise side by side with gap 1. *)
let go_right = [ "    "; "█▀▀█"; "█__█"; "▀▀▀▀" ]

let logo_block ?color ~width ~height state =
  if height < 12 then []
  else if width < 22 then
    List.tl go_right
    |> List.map (fun segment ->
           let visible = text_width segment in
           let left_pad = max 0 ((width - visible + 1) / 2) in
           String.make left_pad ' '
           ^ logo_segment ?color state state.theme.text_base true segment
           ^ String.make (max 0 (width - left_pad - visible)) ' ')
  else if width < 44 then
    let stacked segment fg bold =
      let visible = text_width segment in
      let left_pad = max 0 ((width - visible + 1) / 2) in
      String.make left_pad ' '
      ^ logo_segment ?color state fg bold segment
      ^ String.make (max 0 (width - left_pad - visible)) ' '
    in
    List.map
      (fun segment -> stacked segment state.theme.text_muted false)
      (List.tl logo_left)
    @ List.map
        (fun segment -> stacked segment state.theme.text_base true)
        logo_right
  else
    List.mapi (fun index _ -> logo_line ?color ~width state index) logo_left

(* Prompt box: left border, padding 2 (1 under width 44), input line,
   metadata line, bottom-left ╹. See component/prompt/index.tsx. *)
let metadata_segments ?color state =
  let theme = state.theme in
  match state.mode with
  | Shell ->
      styled ?color state
        ~fg:(Tui_theme.hue_get theme.hue.purple 400)
        "Shell"
  | Normal ->
      let agent =
        styled ?color state ~fg:(agent_color state) (agent_label state)
        ^ (if state.auto then
             " " ^ styled ?color state ~fg:theme.text_muted "auto"
           else "")
      in
      let model_part =
        if state.model = "" then ""
        else
          styled ?color state ~fg:theme.text_muted " · "
          ^ styled ?color state ~fg:theme.text_base (model_label state)
          ^ (if state.provider = "" then ""
             else
               " "
               ^ styled ?color state ~fg:theme.text_muted
                   (provider_label state))
      in
      let variant_part =
        match state.variant with
        | None -> ""
        | Some variant ->
            styled ?color state ~fg:theme.text_muted " · "
            ^ styled ?color state ~fg:theme.text_feedback_warning.base ~bold:true variant
      in
      agent ^ model_part ^ variant_part

let prompt_lines ?color ~width state =
  let theme = state.theme in
  let padding = if width < 44 then 1 else 2 in
  let inner = max 0 (width - 1 - padding) in
  (* prompt/index.tsx: promptBg = decrease(background.raised.base);
     border highlight is the agent color, categorical purple in shell
     mode under new designs, else border.base. *)
  let bg = Tui_theme.decrease theme theme.background_raised_base 1 in
  let border_color =
    match state.mode with
    | Shell -> Tui_theme.hue_get theme.hue.purple 400
    | Normal -> agent_color state
  in
  let line visible rendered =
    styled ?color state ~fg:border_color ~bg "┃"
    ^ styled ?color state ~bg
        (String.make padding ' ' ^ rendered
         ^ String.make (max 0 (inner - text_width visible)) ' ')
  in
  let text_lines =
    if state.input = "" then
      let shown_visible = truncate inner (placeholder_text state) in
      [
        line shown_visible
          (styled ?color state ~fg:theme.text_muted ~bg shown_visible);
      ]
    else
      (* textarea soft wrap: long input wraps, never truncates *)
      Tui_util.wrap_rows (max 1 inner) state.input
      |> List.map (fun (a, b) ->
             let visible = String.sub state.input a (b - a) in
             line visible
               (styled ?color state ~fg:theme.text_base ~bg visible))
  in
  let metadata_visible = truncate inner (metadata_line state) in
  line "" "" :: text_lines
  @ [
      line "" "";
    line metadata_visible
      (if metadata_visible = metadata_line state then metadata_segments ?color state
       else styled ?color state ~fg:theme.text_muted ~bg metadata_visible);
    styled ?color state ~fg:bg
      ("╹" ^ String.concat "" (List.init (max 0 (width - 1)) (fun _ -> "▀")));
  ]

(* component/prompt/index.tsx location label: directory[:branch],
   branch from vcs info; here read .git/HEAD upward from the
   directory (worktree .git file resolved via gitdir:). *)
let git_branch directory =
  let read_head gitdir =
    try
      let ic = open_in (Filename.concat gitdir "HEAD") in
      let line = input_line ic in
      close_in ic;
      let prefix = "ref: refs/heads/" in
      if
        String.length line > String.length prefix
        && String.sub line 0 (String.length prefix) = prefix
      then
        Some
          (String.sub line (String.length prefix)
             (String.length line - String.length prefix))
      else None
    with _ -> None
  in
  let rec up dir depth =
    if depth > 32 || dir = "" then None
    else
      let git = Filename.concat dir ".git" in
      if Sys.file_exists git then
        if Sys.is_directory git then read_head git
        else
          try
            let ic = open_in git in
            let line = input_line ic in
            close_in ic;
            let prefix = "gitdir: " in
            if
              String.length line > String.length prefix
              && String.sub line 0 (String.length prefix) = prefix
            then
              let target =
                String.sub line (String.length prefix)
                  (String.length line - String.length prefix)
              in
              let target =
                if Filename.is_relative target then
                  Filename.concat dir target
                else target
              in
              read_head target
            else None
          with _ -> None
      else
        let parent = Filename.dirname dir in
        if parent = dir then None else up parent (depth + 1)
  in
  up directory 0

let footer_line ?color ~width state =
  let theme = state.theme in
  (* feature-plugins/prompt/footer.tsx: context usage + cost
     replace the agents hint; ctrl+p commands stays right *)
  let usage =
    match state.mode with
    | Shell -> None
    | Normal ->
        let last =
          Session.history state.session
          |> List.rev
          |> List.find_map (function
               | Message.Assistant { tokens = Some t; _ } -> Some t
               | _ -> None)
        in
        (match last with
         | None -> None
         | Some t ->
             let tokens =
               int_of_float
                 (t.Message.input +. t.output +. t.reasoning
                +. t.cache_read +. t.cache_write)
             in
             if tokens <= 0 then None
             else
               let percent =
                 match state.context_limit with
                 | Some limit when limit > 0 ->
                     Some
                       (int_of_float
                          (Float.round
                             (float_of_int tokens
                             /. float_of_int limit *. 100.)))
                 | _ -> None
               in
               Some (Tui_util.format_context_usage tokens percent))
  in
  let hints_visible =
    match (state.mode, usage) with
    | Normal, Some usage ->
        if width >= 44 then usage ^ "  ctrl+p commands" else usage
    | Normal, None -> if width >= 44 then footer_hints else ""
    | Shell, _ -> shell_footer_hints width
  in
  (* footer.tsx: shortcut keys text.base, labels text.muted *)
  let hints =
    match state.mode with
    | Normal -> (
        match usage with
        | Some usage ->
            styled ?color state ~fg:theme.text_muted usage
            ^ if width < 44 then ""
              else
                "  " ^ styled ?color state ~fg:theme.text_base "ctrl+p"
                ^ " "
                ^ styled ?color state ~fg:theme.text_muted "commands"
        | None ->
            if width < 44 then ""
            else
              styled ?color state ~fg:theme.text_base "shift+tab"
              ^ " " ^ styled ?color state ~fg:theme.text_muted "agents"
              ^ "  " ^ styled ?color state ~fg:theme.text_base "ctrl+p"
              ^ " " ^ styled ?color state ~fg:theme.text_muted "commands")
    | Shell ->
        styled ?color state ~fg:theme.text_base "esc"
        ^ " "
        ^ styled ?color state ~fg:theme.text_muted
            (if width < 44 then "shell" else "exit shell mode")
  in
  (* prompt footer: location left, hints right *)
  let directory = state.directory in
  let location =
    if directory = "" then ""
    else
      let shown =
        Tui_util.abbreviate_home
          ~home:(Option.value (Sys.getenv_opt "HOME") ~default:"")
          directory
      in
      match git_branch directory with
      | Some branch -> shown ^ ":" ^ branch
      | None -> shown
  in
  if location = "" then
    String.make (max 0 (width - text_width hints_visible)) ' ' ^ hints
  else begin
    let gap = width - text_width hints_visible - text_width location in
    if gap < 2 then
      styled ?color state ~fg:theme.text_muted (truncate width location)
    else
      styled ?color state ~fg:theme.text_muted location
      ^ String.make gap ' ' ^ hints
  end

let message_lines ?color ~width state =
  Session.history state.session
  |> List.concat_map (fun m ->
         let is_user = Message.type_name m = "user" in
         let prefix_visible = if is_user then "┃ " else "  " in
         let prefix =
           if is_user then
             styled ?color state ~fg:state.theme.border_base "┃" ^ " "
           else prefix_visible
         in
         String.split_on_char '\n' (Message.text_of m)
         |> List.map (fun line ->
                let visible = truncate (width - 2) line in
                prefix
                ^ styled ?color state ~fg:state.theme.text_base visible
                ^ String.make
                    (max 0 (width - 2 - text_width visible))
                    ' '))

let render_lines ?color ~width ~height state =
  let width, height = Tui_util.clamp_terminal_size width height in
  let prompt = prompt_lines ?color ~width state in
  let footer = footer_line ?color ~width state in
  let bottom = prompt @ [ footer ] in
  let body_height = max 0 (height - List.length bottom) in
  let body =
    if Session.count state.session = 0 then begin
      (* routes/home.tsx: logo centered, prompt max width 75 centered *)
      let logo = logo_block ?color ~width ~height state in
      let top = max 0 ((body_height - List.length logo) / 2) in
      List.init top (fun _ -> pad width "") @ logo
    end
    else message_lines ?color ~width state
  in
  let body =
    let len = List.length body in
    if len > body_height then
      List.filteri (fun i _ -> i >= len - body_height) body
    else body @ List.init (body_height - len) (fun _ -> pad width "")
  in
  body @ bottom

let render ?color ~width ~height state =
  String.concat "\r\n" (render_lines ?color ~width ~height state)

(* --- key handling (pure step) --- *)

type key =
  | Char of string
  | Enter
  | Backspace
  | Ctrl_c
  | Ctrl_d
  | Ctrl_l
  | Escape
  | Other

type action = Continue | Exit | Submit of string

let drop_last_char s =
  match List.rev (Tui_util.graphemes s) with
  | [] -> s
  | last :: _ -> String.sub s 0 (String.length s - String.length last)

let step state key =
  match key with
  | Ctrl_c | Ctrl_d -> (state, Exit)
  | Escape ->
      if state.mode = Shell then ({ state with mode = Normal; input = "" }, Continue)
      else (state, Continue)
  | Enter ->
      let text = String.trim state.input in
      if text = "" then (state, Continue)
      else begin
        Session.add_user state.session text;
        ( { state with input = ""; placeholder_index = state.placeholder_index + 1 },
          Submit text )
      end
  | Backspace -> ({ state with input = drop_last_char state.input }, Continue)
  | Ctrl_l -> (state, Continue)
  | Char "!" when state.input = "" && state.mode = Normal ->
      (* only a ! typed into an empty prompt enters shell mode *)
      ({ state with mode = Shell }, Continue)
  | Char text -> ({ state with input = state.input ^ text }, Continue)
  | Other -> (state, Continue)

(* --- raw terminal loop --- *)

let terminal_size () =
  (* Live winsize first: COLUMNS/LINES are set once by the shell
     and never track a window resize, so mini painted at the
     startup width forever. Env stays as the non-tty fallback. *)
  match Notty_unix.winsize Unix.stdout with
  | Some (width, height) when width > 0 && height > 0 ->
      Tui_util.clamp_terminal_size width height
  | _ ->
      let env_int name fallback =
        match Sys.getenv_opt name with
        | Some value -> (try int_of_string value with _ -> fallback)
        | None -> fallback
      in
      Tui_util.clamp_terminal_size (env_int "COLUMNS" 80)
        (env_int "LINES" 24)

let read_key fd =
  let buf = Bytes.create 1 in
  match Unix.read fd buf 0 1 with
  | 0 -> Ctrl_d
  | _ -> (
      match Bytes.get buf 0 with
      | '\003' -> Ctrl_c
      | '\004' -> Ctrl_d
      | '\012' -> Ctrl_l
      | '\r' | '\n' -> Enter
      | '\127' | '\008' -> Backspace
      | '\027' -> Escape
      | c when Char.code c < 0x80 -> Char (String.make 1 c)
      | c ->
          let need =
            if Char.code c < 0xE0 then 1 else if Char.code c < 0xF0 then 2 else 3
          in
          let rest = Bytes.create need in
          let got = Unix.read fd rest 0 need in
          Char (String.make 1 c ^ Bytes.sub_string rest 0 got))

let run ?agent ?model ?provider ?variant ?directory ?theme ?color_enabled session =
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  let state = ref (create ?agent ?model ?provider ?variant ~directory ?theme ?color_enabled session) in
  if not (Unix.isatty Unix.stdin) then begin
    (* Non-terminal stdin: accept lines as submissions, no screen control. *)
    let rec lines () =
      match input_line stdin with
      | exception End_of_file -> 0
      | line ->
          let text = String.trim line in
          if text <> "" then Session.add_user session text;
          lines ()
    in
    lines ()
  end
  else begin
    let original = Unix.tcgetattr Unix.stdin in
    let raw =
      {
        original with
        Unix.c_icanon = false;
        c_echo = false;
        c_isig = false;
        c_ixon = false;
        c_icrnl = false;
        c_opost = false;
        c_vmin = 1;
        c_vtime = 0;
      }
    in
    let restore () =
      Unix.tcsetattr Unix.stdin Unix.TCSANOW original;
      print_string "\027[?1049l\027[?25h";
      flush stdout
    in
    Unix.tcsetattr Unix.stdin Unix.TCSANOW raw;
    print_string "\027[?1049h";
    let exit_code = ref 0 in
    (try
       let rec loop () =
         let width, height = terminal_size () in
         print_string "\027[H";
         print_string (render ~width ~height !state);
         (* cursor back into the prompt input line *)
         let prompt_row = height - 3 in
         let padding = if width < 44 then 1 else 2 in
         let col =
           1 + padding
           + (if !state.input = "" then 0 else text_width !state.input)
           + 1
         in
         Printf.printf "\027[%d;%dH" prompt_row col;
         flush stdout;
         let next, action = step !state (read_key Unix.stdin) in
         state := next;
         match action with Exit -> () | Continue | Submit _ -> loop ()
       in
       loop ()
     with e ->
       restore ();
       raise e);
    restore ();
    !exit_code
  end
