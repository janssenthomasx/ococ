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
  variant : string option;
  directory : string;
  placeholder_index : int;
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

(* component/prompt/metadata.tsx: agent · model provider · variant *)
let metadata_line state =
  match state.mode with
  | Shell -> "Shell"
  | Normal ->
      let base =
        if state.model = "" then state.agent
        else if state.provider = "" then
          Printf.sprintf "%s · %s" state.agent state.model
        else Printf.sprintf "%s · %s %s" state.agent state.model state.provider
      in
      (match state.variant with
       | None -> base
       | Some variant -> base ^ " · " ^ variant)

let create ?(agent = "build") ?(model = "") ?(provider = "") ?variant
    ?(directory = "") session =
  {
    session;
    input = "";
    mode = Normal;
    agent;
    model;
    provider;
    variant;
    directory;
    placeholder_index = 0;
  }

(* --- pure rendering --- *)

(* Width in code points; block/logo characters are single width. *)
let text_width s =
  let rec go i acc =
    if i >= String.length s then acc
    else
      let c = Char.code s.[i] in
      let step =
        if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4
      in
      go (i + step) (acc + 1)
  in
  go 0 0

let truncate width s =
  if text_width s <= width then s
  else begin
    let buf = Buffer.create width in
    let rec go i col =
      if i < String.length s && col < width then begin
        let c = Char.code s.[i] in
        let step =
          if c < 0x80 then 1 else if c < 0xE0 then 2 else if c < 0xF0 then 3 else 4
        in
        Buffer.add_substring buf s i (min step (String.length s - i));
        go (i + step) (col + 1)
      end
    in
    go 0 0;
    Buffer.contents buf
  end

let pad width s =
  let s = truncate width s in
  s ^ String.make (max 0 (width - text_width s)) ' '

let center width s =
  let left = max 0 ((width - text_width s) / 2) in
  pad width (String.make left ' ' ^ s)

(* logo.ts, rendered as in component/logo.tsx *)
let logo_lines =
  [
    "                   ▄     ";
    "█▀▀█ █▀▀█ █▀▀█ █▀▀▄ █▀▀▀ █▀▀█ █▀▀█ █▀▀█";
    "█  █ █  █ █▀▀▀ █  █ █    █  █ █  █ █▀▀▀";
    "▀▀▀▀ █▀▀▀ ▀▀▀▀ ▀  ▀ ▀▀▀▀ ▀▀▀▀ ▀▀▀▀ ▀▀▀▀";
  ]

(* Prompt box: left border, padding 2 (1 under width 44), input line,
   metadata line, bottom-left ╹. See component/prompt/index.tsx. *)
let prompt_lines ~width state =
  let padding = if width < 44 then 1 else 2 in
  let inner = max 0 (width - 1 - padding) in
  let shown =
    if state.input = "" then placeholder_text state else state.input
  in
  [
    pad width ("┃" ^ String.make padding ' ' ^ truncate inner shown);
    pad width ("┃" ^ String.make padding ' ' ^ truncate inner (metadata_line state));
    pad width "╹";
  ]

let footer_line ~width state =
  let hints =
    match state.mode with
    | Normal -> if width >= 44 then footer_hints else ""
    | Shell -> shell_footer_hints width
  in
  let directory = state.directory in
  if directory = "" then pad width hints
  else begin
    let gap = width - text_width hints - text_width directory in
    if gap < 2 then pad width hints
    else pad width (hints ^ String.make gap ' ' ^ directory)
  end

let message_lines ~width state =
  Session.history state.session
  |> List.concat_map (fun m ->
         let prefix =
           match Message.type_name m with "user" -> "┃ " | _ -> "  "
         in
         String.split_on_char '\n' (Message.text_of m)
         |> List.map (fun line -> pad width (prefix ^ truncate (width - 2) line)))

let render_lines ~width ~height state =
  let width = max 1 width and height = max 1 height in
  let prompt = prompt_lines ~width state in
  let footer = footer_line ~width state in
  let bottom = prompt @ [ footer ] in
  let body_height = max 0 (height - List.length bottom) in
  let body =
    if Session.count state.session = 0 then begin
      (* routes/home.tsx: logo centered, prompt max width 75 centered *)
      let logo =
        if height < 12 then [] else List.map (center width) logo_lines
      in
      let top = max 0 ((body_height - List.length logo) / 2) in
      List.init top (fun _ -> pad width "") @ logo
    end
    else message_lines ~width state
  in
  let body =
    let len = List.length body in
    if len > body_height then
      List.filteri (fun i _ -> i >= len - body_height) body
    else body @ List.init (body_height - len) (fun _ -> pad width "")
  in
  body @ bottom

let render ~width ~height state =
  String.concat "\r\n" (render_lines ~width ~height state)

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
  let env_int name fallback =
    match Sys.getenv_opt name with
    | Some value -> (try int_of_string value with _ -> fallback)
    | None -> fallback
  in
  (env_int "COLUMNS" 80, env_int "LINES" 24)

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

let run ?agent ?model ?provider ?variant ?directory session =
  let directory =
    match directory with Some d -> d | None -> Sys.getcwd ()
  in
  let state = ref (create ?agent ?model ?provider ?variant ~directory session) in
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
