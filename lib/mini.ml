(* Mini (direct interactive mode) mirroring opencode's mini frontend.
   See docs/MINI.md for original-source evidence. The original is a
   split-footer UI: immutable append-only scrollback above, a repainting
   footer (prompt + statusline) below. Rendering and key stepping are
   pure so they can be tested without a terminal; [run] is the loop. *)

type mode = Normal | Shell

type phase = Idle | Running

type entry_kind =
  | User
  | Assistant
  | Reasoning
  | Tool
  | System
  | Error_entry
  | Summary

type entry = { kind : entry_kind; text : string }

(* packages/cli/src/mini.ts MiniCommandInput + handler defaults:
   replay defaults true (config mini.replay, then true), replay-limit
   defaults to config mini.replay_limit, else 200 at the transport. *)
type options = {
  continue_ : bool;
  session_id : string option;
  fork : bool;
  replay : bool;
  replay_limit : int option;
  model : string option;
  agent : string option;
  prompt : string option;
  directory : string;
  version : string;
  mono : bool;
  footer_show : bool;
  splash_show : bool;
  show_timing : bool;
  demo : bool;
  (* footer settings: shell_output hide (default) / show,
     turn_summary show (default) / hide *)
  shell_output_show : bool;
  turn_summary_show : bool;
  (* runtime.boot.ts resolveMiniSettings: thinking show, tools hide *)
  thinking_show : bool;
  tools_show : bool;
}

let default_options =
  {
    continue_ = false;
    session_id = None;
    fork = false;
    replay = true;
    replay_limit = None;
    model = None;
    agent = None;
    prompt = None;
    directory = "";
    version = "";
    mono = false;
    footer_show = true;
    splash_show = true;
    show_timing = false;
    demo = false;
    shell_output_show = false;
    turn_summary_show = true;
    thinking_show = true;
    tools_show = false;
  }

let default_replay_limit = 200

(* cli config mini section (tui/src/config/index.tsx Info.mini +
   cli/src/config/config.ts merge): cli.json deep-merged with
   OPENCODE_CLI_CONFIG_CONTENT (content wins per key, records merge
   recursively). A document whose mini section fails the schema
   (wrong literal/bool, replay_limit not a positive int) fails the
   whole Info decode in the original, so that document drops out
   and the other one stands. Unknown keys are ignored here (the
   schema decode is the boundary for the fields mini reads). *)
type mini_config = {
  cfg_replay : bool option;
  cfg_replay_limit : int option;
  cfg_mono : bool option;
  cfg_footer_show : bool option;
  cfg_splash_show : bool option;
  cfg_shell_output_show : bool option;
  cfg_turn_summary_show : bool option;
  cfg_thinking_show : bool option;
  cfg_tools_show : bool option;
}

let empty_mini_config =
  {
    cfg_replay = None;
    cfg_replay_limit = None;
    cfg_mono = None;
    cfg_footer_show = None;
    cfg_splash_show = None;
    cfg_shell_output_show = None;
    cfg_turn_summary_show = None;
    cfg_thinking_show = None;
    cfg_tools_show = None;
  }

(* Some config when the document is a record whose mini section
   (if present) is schema-valid; None when it drops out. *)
let mini_config_of_json = function
  | Json.Object fields -> (
      match List.assoc_opt "mini" fields with
      | None -> Some empty_mini_config
      | Some (Json.Object mini) ->
          let valid = ref true in
          let show_hide key =
            match List.assoc_opt key mini with
            | None -> None
            | Some (Json.String "show") -> Some true
            | Some (Json.String "hide") -> Some false
            | Some _ ->
                valid := false;
                None
          in
          let bool_field key =
            match List.assoc_opt key mini with
            | None -> None
            | Some (Json.Bool value) -> Some value
            | Some _ ->
                valid := false;
                None
          in
          let replay_limit =
            match List.assoc_opt "replay_limit" mini with
            | None -> None
            | Some (Json.Number text) -> (
                match int_of_string_opt text with
                | Some n when n > 0 -> Some n
                | _ ->
                    valid := false;
                    None)
            | Some _ ->
                valid := false;
                None
          in
          (* work_spinner is schema-checked even though the pure
             renderer does not animate it yet *)
          (match List.assoc_opt "work_spinner" mini with
           | None -> ()
           | Some (Json.String value)
             when List.mem value
                    [
                      "block-soft-slide"; "block-soft-sweep";
                      "block-low-comet"; "block-low-duet"; "block-shuttle";
                      "block-bridge"; "block-squeeze"; "small-toggle";
                      "square-toggle"; "grow-shrink"; "quadrant-orbit";
                      "crosshatch"; "density-wave"; "seed";
                    ] ->
               ()
           | Some _ -> valid := false);
          let config =
            {
              cfg_replay = bool_field "replay";
              cfg_replay_limit = replay_limit;
              cfg_mono = bool_field "mono";
              cfg_footer_show = show_hide "footer";
              cfg_splash_show = show_hide "splash";
              cfg_shell_output_show = show_hide "shell_output";
              cfg_turn_summary_show = show_hide "turn_summary";
              cfg_thinking_show = show_hide "thinking";
              cfg_tools_show = show_hide "tools";
            }
          in
          if !valid then Some config else None
      | Some _ -> None)
  | _ -> None

let mini_config_of_text text =
  match Json.parse text with
  | Ok json -> mini_config_of_json json
  | Error _ -> None

(* mergeRecords(file, content) restricted to the mini section:
   content keys win, absent keys keep the file value. A dropped
   (invalid) document contributes nothing. *)
let merge_mini_config file content =
  let pick a b = match b with Some _ -> b | None -> a in
  let file = Option.value file ~default:empty_mini_config in
  let content = Option.value content ~default:empty_mini_config in
  {
    cfg_replay = pick file.cfg_replay content.cfg_replay;
    cfg_replay_limit = pick file.cfg_replay_limit content.cfg_replay_limit;
    cfg_mono = pick file.cfg_mono content.cfg_mono;
    cfg_footer_show = pick file.cfg_footer_show content.cfg_footer_show;
    cfg_splash_show = pick file.cfg_splash_show content.cfg_splash_show;
    cfg_shell_output_show =
      pick file.cfg_shell_output_show content.cfg_shell_output_show;
    cfg_turn_summary_show =
      pick file.cfg_turn_summary_show content.cfg_turn_summary_show;
    cfg_thinking_show = pick file.cfg_thinking_show content.cfg_thinking_show;
    cfg_tools_show = pick file.cfg_tools_show content.cfg_tools_show;
  }

(* handlers/mini.ts: replay = flag ?? config.mini.replay ?? true,
   replayLimit = flag ?? config.mini.replay_limit; the remaining
   settings resolve through resolveMiniSettings defaults, already
   in [options]. *)
let apply_mini_config options config ~flag_replay ~flag_replay_limit =
  let or_default value current = Option.value value ~default:current in
  {
    options with
    replay =
      (match flag_replay with
       | Some value -> value
       | None -> or_default config.cfg_replay true);
    replay_limit =
      (match flag_replay_limit with
       | Some _ -> flag_replay_limit
       | None -> config.cfg_replay_limit);
    mono = or_default config.cfg_mono options.mono;
    footer_show = or_default config.cfg_footer_show options.footer_show;
    splash_show = or_default config.cfg_splash_show options.splash_show;
    shell_output_show =
      or_default config.cfg_shell_output_show options.shell_output_show;
    turn_summary_show =
      or_default config.cfg_turn_summary_show options.turn_summary_show;
    thinking_show = or_default config.cfg_thinking_show options.thinking_show;
    tools_show = or_default config.cfg_tools_show options.tools_show;
  }
let history_limit = 200
let textarea_max_rows = 6
let footer_menu_rows = 8

(* packages/cli/src/mini.ts validate() + parseModel() error messages. *)
let validate_options options =
  match options.replay_limit with
  | Some limit when limit <= 0 ->
      Error "--replay-limit must be a positive integer"
  | _ ->
      if options.fork && not options.continue_ && options.session_id = None
      then Error "--fork requires --continue or --session"
      else
        match options.model with
        | None -> Ok ()
        | Some model -> (
            match Model_ref.parse model with
            | Ok _ -> Ok ()
            | Error _ ->
                Error "--model must use the format provider/model[#variant]")

(* packages/cli/src/mini.ts mergeInput: piped stdin, then --prompt. *)
let merge_input piped prompt =
  match (prompt, piped) with
  | None, piped -> (match piped with Some "" -> None | other -> other)
  | Some prompt, None -> Some prompt
  | Some prompt, Some "" -> Some prompt
  | Some prompt, Some piped -> Some (piped ^ "\n" ^ prompt)

type state = {
  session : Session.t;
  options : options;
  input : string;
  cursor : int; (* code-point offset into input *)
  mode : mode;
  phase : phase;
  first : bool;
  agent : string;
  model : string;
  provider : string;
  variant : string option;
  status : string;
  notice : string;
  interrupt_armed : bool;
  exit_armed : bool;
  entries : entry list; (* scrollback, chronological *)
  history : string list; (* prompt history, chronological *)
  history_index : int option;
  history_draft : string;
  (* Pasted file attachments (footer.prompt.tsx draftParts file
     parts): chips whose label text sits in [input]; synced against
     the input text at submit (syncParts drops a chip whose label
     was edited away). *)
  attachments : Tui_input.file_chip list;
}

let trim = String.trim
let lower = String.lowercase_ascii

(* mini/theme.ts RunTheme tones over the default theme: splash
   label text.base + metadata text.muted, prompt rail agent
   categorical[400], input text.base, placeholder text.muted,
   statusline agent colored / model+keys text.base / separators
   and labels text.muted. Mono or NO_COLOR disables color. *)
let mini_theme = Tui_theme.default

let color_enabled state =
  (not state.options.mono) && Sys.getenv_opt "NO_COLOR" = None

let styled state fg text =
  Tui_theme.style ~enabled:(color_enabled state) ~fg text

let agent_color state =
  let index = match state.agent with "plan" -> 1 | _ -> 0 in
  let scales = mini_theme.categorical in
  Tui_theme.hue_get (List.nth scales (index mod List.length scales)) 400

(* footer.view labels are display names (Build · Big Pickle ·
   OpenCode), not ids; ids arriving here are titlecased per word,
   with the opencode provider spelled OpenCode. *)
let display_label id =
  match id with
  | "opencode" -> "OpenCode"
  | "big-pickle" -> "Big Pickle"
  | "openai" -> "OpenAI"
  | _ ->
      if String.contains id '-' || String.contains id '_' then id
      else if id = "" then id
      else
        String.make 1 (Char.uppercase_ascii id.[0])
        ^ String.sub id 1 (String.length id - 1)

(* prompt.shared.ts EXIT_COMMANDS / isExitCommand / isNewCommand /
   isCompactCommand *)
let is_exit_command input =
  let text = lower (trim input) in
  text = ":q" || List.mem text [ "/exit"; "/quit"; "/q" ]

let is_new_command input = lower (trim input) = "/new"
let is_compact_command input = lower (trim input) = "/compact"
let is_settings_command input = lower (trim input) = "/settings"
let is_editor_command input = lower (trim input) = "/editor"

(* /goal server command (parseSlashHead, case-sensitive) *)
let is_goal_command input =
  let text = trim input in
  text = "/goal"
  || (String.length text > 6
      && String.sub text 0 5 = "/goal"
      && (text.[5] = ' ' || text.[5] = '\t' || text.[5] = '\n'
         || text.[5] = '\r'))

let take_last limit list =
  let len = List.length list in
  if len <= limit then list
  else List.filteri (fun i _ -> i >= len - limit) list

(* stream-v2.transport.ts renderMessage over the projected
   messages: only user/assistant/compaction/skill/shell replay
   (bookkeeping rows render nothing and do not count toward the
   limit); user text renders when non-blank, then one image entry
   per visible image attachment (stream-v2.image.ts
   userImageCommits, deduplicated by mime+name+mention+data);
   skill rows only with tools shown; assistant text is suppressed
   when the message has tools and tools are hidden, reasoning only
   with thinking shown, tool rows only with tools shown, and the
   settled error last. *)
let file_json_string files key =
  match files with
  | Message.Object fields -> (
      match List.assoc_opt key fields with
      | Some (Message.String value) -> Some value
      | _ -> None)
  | _ -> None

let user_image_entries files =
  let images =
    Option.value files ~default:[]
    |> List.filter_map (fun file ->
           match file_json_string file "uri" with
           | Some uri
             when String.length uri > 11
                  && String.sub uri 0 11 = "data:image/" ->
               let mime =
                 match String.index_opt uri ';' with
                 | Some i -> String.sub uri 5 (i - 5)
                 | None -> "image/png"
               in
               let mention =
                 match file with
                 | Message.Object fields -> (
                     match List.assoc_opt "mention" fields with
                     | Some mention -> file_json_string mention "text"
                     | None -> None)
                 | _ -> None
               in
               Some (mime, file_json_string file "name", mention, uri)
           | _ -> None)
  in
  let deduped =
    List.fold_left
      (fun acc ((mime, name, mention, uri) as image) ->
        (* deduplicateVisibleImages: only mention-carrying inline
           images dedupe, on mime+name+mention+payload *)
        if
          mention <> None
          && List.exists
               (fun (m, n, t, u) -> m = mime && n = name && t = mention && u = uri)
               acc
        then acc
        else acc @ [ image ])
      [] images
  in
  List.mapi
    (fun index (_mime, name, mention, _uri) ->
      {
        kind = User;
        text =
          (match (name, mention) with
           | Some name, _ -> name
           | None, Some mention -> mention
           | None, None -> Printf.sprintf "[Image %d]" (index + 1));
      })
    deduped

let entries_of_message options message =
  match message with
  | Message.User { text; files; _ } ->
      (if trim text = "" then [] else [ { kind = User; text } ])
      @ user_image_entries files
  | Message.Skill { name; _ } ->
      if options.tools_show then
        [ { kind = System; text = Printf.sprintf "\xe2\x86\x92 Skill \"%s\"" name } ]
      else []
  | Message.Shell { command; status; exit; output; _ } ->
      let start = [ { kind = System; text = "$ " ^ command } ] in
      let body =
        match output with
        | Some output when options.shell_output_show && output.output <> "" ->
            [ { kind = System; text = String.trim output.output } ]
        | _ -> []
      in
      let terminal =
        if status = "exited" && exit = Some 0. then []
        else if status = "exited" then
          [
            {
              kind = Error_entry;
              text =
                Printf.sprintf "Shell exited with code %s"
                  (match exit with
                   | Some code -> string_of_int (int_of_float code)
                   | None -> "unknown");
            };
          ]
        else if status = "running" then []
        else [ { kind = Error_entry; text = "Shell " ^ status } ]
      in
      start @ body @ terminal
  | Message.Compaction { status; _ } -> (
      let header = { kind = System; text = "Compaction" } in
      match status with
      | Message.Compaction_failed { error; _ } ->
          if error.Message.type_ = "aborted" then []
          else [ header; { kind = Error_entry; text = error.message } ]
      | Message.Compaction_running { summary }
      | Message.Compaction_completed { summary; _ } ->
          header
          :: (if summary = "" then []
              else [ { kind = Assistant; text = summary } ]))
  | Message.Assistant { content; error; _ } ->
      let has_tools =
        List.exists
          (function Message.Tool _ -> true | _ -> false)
          content
      in
      let entries =
        List.filter_map
          (function
            | Message.Text { text; _ } ->
                if text = "" || (has_tools && not options.tools_show) then
                  None
                else Some { kind = Assistant; text }
            | Message.Reasoning { text; _ } ->
                if trim text = "" || not options.thinking_show then None
                else
                  Some
                    {
                      kind = Reasoning;
                      text =
                        (if
                           String.length text >= 9
                           && String.sub text 0 9 = "Thinking:"
                         then text
                         else "Thinking: " ^ text);
                    }
            | Message.Tool { name; _ } ->
                if options.tools_show then Some { kind = Tool; text = name }
                else None
            | Message.Compaction_part _ -> None)
          content
      in
      entries
      @ (match error with
         | Some error -> [ { kind = Error_entry; text = error.message } ]
         | None -> [])
  | _ -> []

let entry_of_message message =
  match entries_of_message default_options message with
  | entry :: _ -> entry
  | [] -> { kind = System; text = Message.text_of message }

(* projectedMessages: newest replay-limit replayed-type messages;
   the paging loop only changes how many pages are fetched, never
   which messages land. With --no-replay scrollback starts empty
   (history is still hydrated silently in the original, so prompt
   history and first-turn state are unaffected). *)
let replayed_type = function
  | "user" | "assistant" | "compaction" | "skill" | "shell" -> true
  | _ -> false

let replay_entries options session =
  if not options.replay then []
  else
    let limit =
      Option.value options.replay_limit ~default:default_replay_limit
    in
    Session.history session
    |> List.filter (fun message -> replayed_type (Message.type_name message))
    |> take_last limit
    |> List.concat_map (entries_of_message options)

(* session.shared.ts sessionHistory: user prompts with text or a
   file part, adjacent duplicates (text+parts) dropped, newest 200.
   The ring stores text here; attachment chips do not restore. *)
let prompt_history_of_session session =
  Session.history session
  |> List.filter_map (function
       | Message.User { text; files; _ } ->
           let has_file =
             match files with Some (_ :: _) -> true | _ -> false
           in
           if trim text = "" && not has_file then None
           else
             Some
               ( text,
                 Option.value files ~default:[]
                 |> List.filter_map (fun file -> file_json_string file "uri") )
       | _ -> None)
  |> List.fold_left
       (fun acc item ->
         match List.rev acc with
         | last :: _ when last = item -> acc
         | _ -> acc @ [ item ])
       []
  |> take_last history_limit
  |> List.map fst

let create ?(options = default_options) session =
  let model, provider, variant =
    match options.model with
    | Some value -> (
        match Model_ref.parse value with
        | Ok ref -> (ref.Model_ref.model_id, ref.provider_id, ref.variant)
        | Error _ -> ("", "", None))
    | None -> ("", "", None)
  in
  {
    session;
    options;
    input = "";
    cursor = 0;
    mode = Normal;
    phase = Idle;
    first = Session.count session = 0;
    agent = Option.value options.agent ~default:Session.default_agent;
    model;
    provider;
    variant;
    status = "";
    notice = "";
    interrupt_armed = false;
    exit_armed = false;
    entries = replay_entries options session;
    history = prompt_history_of_session session;
    history_index = None;
    history_draft = "";
    attachments = [];
  }

(* --- pure rendering --- *)

let text_width = Tui.text_width
let truncate = Tui.truncate
let pad = Tui.pad

let clean_text text =
  let buf = Buffer.create (String.length text) in
  let rec go i =
    if i < String.length text then begin
      if text.[i] = '\r' then begin
        Buffer.add_char buf '\n';
        go (if i + 1 < String.length text && text.[i + 1] = '\n' then i + 2 else i + 1)
      end
      else begin
        Buffer.add_char buf text.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

(* splash.ts entrySplashLayout: stages label -> leaf -> version ->
   progressively longer paths (…/b/c) -> full detail, stopping at
   the first stage that does not fit (no backfilling). Label in
   splash right (text.base), metadata in splash left (text.muted).
   Height 2 with paddingTop 1. *)
let entry_splash_layout ~width ~version ~detail ~mono =
  let segments =
    String.split_on_char '/' detail
    |> List.concat_map (String.split_on_char '\\')
    |> List.filter (fun seg -> seg <> "")
  in
  let leaf =
    match List.rev segments with last :: _ -> last | [] -> detail
  in
  let separator = if mono then " - " else " \xc2\xb7 " in
  let ellipsis = if mono then "..." else "\xe2\x80\xa6" in
  let slash = if String.contains detail '\\' then "\\" else "/" in
  let paths =
    let rec suffixes index acc =
      if index >= List.length segments then acc
      else
        let path =
          ellipsis ^ slash
          ^ String.concat slash
              (List.filteri (fun i _ -> i >= index) segments)
        in
        suffixes (index + 1) (path :: acc)
    in
    (* segments.slice(1) mapped, reversed: shortest suffix first *)
    suffixes 1 []
    |> List.filter (fun path -> text_width path < text_width detail)
  in
  let label0 = truncate width "oc mini" in
  let stages =
    [ (Some (if mono then "[O] oc mini" else "\xe2\x96\xaa oc mini"), None, None) ]
    @ (if leaf <> "" then [ (None, None, Some leaf) ] else [])
    @ (if version <> "" then [ (None, Some version, None) ] else [])
    @ List.map
        (fun path -> (None, None, Some path))
        (paths @ if detail <> "" then [ detail ] else [])
  in
  let layout = ref (label0, "", "") in
  let metadata_of (_, version, path) =
    (if version <> "" then " v" ^ version else "")
    ^ if path <> "" then separator ^ path else ""
  in
  (try
     List.iter
       (fun (label, version, path) ->
         let cur_label, cur_version, cur_path = !layout in
         let next =
           ( Option.value label ~default:cur_label,
             Option.value version ~default:cur_version,
             Option.value path ~default:cur_path )
         in
         if text_width (let l, _, _ = next in l ^ metadata_of next) <= width
         then layout := next
         else raise Exit)
       stages
   with Exit -> ());
  let label, _, _ = !layout in
  (label, metadata_of !layout)

let entry_splash_lines ~width state =
  if not state.options.splash_show then []
  else
    let label, metadata =
      entry_splash_layout ~width ~version:state.options.version
        ~detail:state.options.directory ~mono:state.options.mono
    in
    let colored =
      styled state mini_theme.text_base label
      ^ styled state mini_theme.text_muted metadata
    in
    [ pad width ""; pad width colored ]

(* splash.ts title(): collapse whitespace, fallback, truncate 50. *)
let splash_title text mono =
  let buf = Buffer.create 64 in
  let gap = ref false in
  let trimmed = trim text in
  String.iter
    (fun c ->
      if c = ' ' || c = '\n' || c = '\r' || c = '\t' then gap := true
      else begin
        if !gap && Buffer.length buf > 0 then Buffer.add_char buf ' ';
        Buffer.add_char buf c;
        gap := false
      end)
    trimmed;
  let value = Buffer.contents buf in
  if value = "" then "Untitled session"
  else if mono then truncate 50 value
  else if text_width value <= 50 then value
  else truncate 49 value ^ "\xe2\x80\xa6"

(* splash.ts exitSplash: go.right logo rows (slice 1) at left,
   Session/Continue beside them; narrow drops to the wrapped
   command only. *)
let exit_splash_lines ~width state =
  let raw_title =
    match state.session.Session.title with
    | Some title -> title
    | None -> (
        match List.find_opt (fun text -> trim text <> "") state.history with
        | Some text -> text
        | None -> "")
  in
  let title = splash_title raw_title state.options.mono in
  let command = "opencode mini -s " ^ Session.id state.session in
  let mark =
    if state.options.mono then [ "[O]" ]
    else [ "\xe2\x96\x88\xe2\x96\x80\xe2\x96\x80\xe2\x96\x88";
           "\xe2\x96\x88__\xe2\x96\x88";
           "\xe2\x96\x80\xe2\x96\x80\xe2\x96\x80\xe2\x96\x80" ]
  in
  let body_left = text_width (List.hd mark) + 2 in
  let label = "Continue " in
  let wide = body_left + text_width (label ^ command) <= width in
  if not wide then
    (* command wraps by char at full width, bold right tone *)
    let rec wrap text acc =
      if text_width text <= width then List.rev (text :: acc)
      else
        let head = truncate width text in
        wrap
          (String.sub text (String.length head)
             (String.length text - String.length head))
          (head :: acc)
    in
    pad width ""
    :: List.map
         (fun line ->
           pad width
             (Tui_theme.style ~enabled:(color_enabled state)
                ~fg:mini_theme.text_base ~bold:true line))
         (wrap command [])
  else
    let draw row =
      (* cells(): _ full shadow bg, ^ mix, ~ top shadow fg *)
      let buf = Buffer.create 64 in
      let rec go i =
        if i < String.length row then
          let c = row.[i] in
          if c = '_' then begin
            Buffer.add_string buf
              (Tui_theme.style ~enabled:(color_enabled state)
                 ~fg:mini_theme.text_muted
                 ~bg:mini_theme.background_raised_base " ");
            go (i + 1)
          end
          else if c = '^' then begin
            Buffer.add_string buf
              (Tui_theme.style ~enabled:(color_enabled state)
                 ~fg:mini_theme.text_muted
                 ~bg:mini_theme.background_raised_base "\xe2\x96\x80");
            go (i + 1)
          end
          else if c = '~' then begin
            Buffer.add_string buf
              (Tui_theme.style ~enabled:(color_enabled state)
                 ~fg:mini_theme.background_raised_base "\xe2\x96\x80");
            go (i + 1)
          end
          else begin
            let step =
              let code = Char.code c in
              if code < 0x80 then 1
              else if code < 0xE0 then 2
              else if code < 0xF0 then 3
              else 4
            in
            Buffer.add_string buf
              (styled state mini_theme.text_muted
                 (String.sub row i step));
            go (i + step)
          end
      in
      go 0;
      Buffer.contents buf
    in
    let rows =
      List.mapi
        (fun index row ->
          let side =
            if index = 0 then
              styled state mini_theme.text_muted "Session  "
              ^ Tui_theme.style ~enabled:(color_enabled state)
                  ~fg:mini_theme.text_base ~bold:true title
            else if index = 1 then
              styled state mini_theme.text_muted label
              ^ Tui_theme.style ~enabled:(color_enabled state)
                  ~fg:mini_theme.text_base ~bold:true command
            else ""
          in
          pad width (draw row ^ "  " ^ side))
        mark
    in
    (* height = top(1) + max(mark rows, 2) *)
    pad width "" :: rows

(* entry.body.ts: user "› text" (mono "> text"), assistant markdown
   as-is, reasoning "Thinking:" mark, system trimmed. *)
let entry_lines ~width ~mono entry =
  let raw = clean_text entry.text in
  let body =
    match entry.kind with
    | User ->
        if trim raw = "" then ""
        else (if mono then "> " else "› ") ^ raw
    | Reasoning ->
        let clean =
          let needle = "[REDACTED]" in
          let rec strip s =
            let h = String.length s and n = String.length needle in
            let rec find i =
              if i + n > h then None
              else if String.sub s i n = needle then Some i
              else find (i + 1)
            in
            match find 0 with
            | None -> s
            | Some i ->
                strip (String.sub s 0 i ^ String.sub s (i + n) (h - i - n))
          in
          strip raw
        in
        if clean = "" then ""
        else if String.length clean >= 9 && String.sub clean 0 9 = "Thinking:"
        then clean
        else clean
    | System | Summary -> trim raw
    | Assistant | Tool | Error_entry -> raw
  in
  if body = "" then []
  else
    let enabled = (not mono) && Sys.getenv_opt "NO_COLOR" = None in
    let fg =
      match entry.kind with
      | Error_entry -> mini_theme.text_feedback_error.base
      | Reasoning | System | Summary -> mini_theme.text_muted
      | User | Assistant | Tool -> mini_theme.text_base
    in
    (* scrollback word-wraps long lines instead of truncating
       them (split-footer scrollback reflows at terminal width) *)
    String.split_on_char '\n' body
    |> List.concat_map (fun line ->
           if line = "" then [ "" ]
           else
             Tui_util.wrap_rows (max 1 width) line
             |> List.map (fun (a, b) -> String.sub line a (b - a)))
    |> List.map (fun line ->
           pad width (Tui_theme.style ~enabled ~fg line))

let scrollback_lines ~width state =
  entry_splash_lines ~width state
  @ List.concat_map
      (entry_lines ~width ~mono:state.options.mono)
      state.entries

(* footer.prompt.tsx placeholder *)
let placeholder_text state =
  match state.mode with
  | Shell -> "Run a command… \"git status\""
  | Normal ->
      if not state.first then ""
      else
        "Ask anything, / for commands, @ for context"
        ^ if state.options.mono then "..." else "…"

(* footerPromptLayout: padding 1 when height >= max rows + 4,
   textarea 1..6 rows. *)
let prompt_padding ~height =
  if height >= textarea_max_rows + footer_menu_rows + 4 then 1 else 0

let prompt_lines ~width ~height state =
  let padding = prompt_padding ~height in
  let rail = if state.options.mono then "|" else "┃" in
  let shown =
    if state.input = "" then placeholder_text state else state.input
  in
  let lines =
    if state.input = "" then [ shown ]
    else
      (* textarea soft wrap within the footer prompt *)
      Tui_util.wrap_rows (max 1 (width - 2)) shown
      |> List.map (fun (a, b) -> String.sub shown a (b - a))
  in
  let lines = take_last textarea_max_rows lines in
  let body =
    List.map
      (fun line ->
        let fg =
          if state.input = "" then mini_theme.text_muted
          else mini_theme.text_base
        in
        pad width
          (styled state (agent_color state) rail
          ^ " "
          ^ styled state fg line))
      lines
  in
  let blank = pad width "" in
  (if padding = 1 then [ blank ] else [])
  @ body
  @ if padding = 1 then [ blank ] else []

(* footer.view.tsx statusText + footer.width.ts statusline policy:
   status, esc escape, agent, model [variant], provider, ctrl+p menu,
   lower-priority groups dropped when they do not fit. *)
let status_text state =
  if state.exit_armed then "Press ctrl+c again to exit"
  else if state.phase = Running && state.interrupt_armed then
    "Press esc again to interrupt"
  else if trim state.notice <> "" then trim state.notice
  else if not state.options.footer_show then
    if state.mode = Shell then "Shell" else ""
  else if state.phase = Running then "esc stop"
  else if trim state.status <> "" then trim state.status
  else if state.mode = Shell then "Shell"
  else ""

let statusline ~width state =
  let separator = if state.options.mono then " - " else " · " in
  let status = status_text state in
  let takeover =
    state.exit_armed
    || (state.phase = Running && state.interrupt_armed)
    || trim state.notice <> ""
  in
  let details = state.options.footer_show && not takeover in
  let groups =
    (if status = "" then [] else [ (status, mini_theme.text_muted) ])
    @ (if state.mode = Shell && not takeover then
         [ ("esc normal", mini_theme.text_muted) ]
       else [])
    @ (if details && state.mode = Normal then
         [ (display_label state.agent, agent_color state) ]
       else [])
    @ (if details && state.mode = Normal && state.model <> "" then
         [
           ( display_label state.model
             ^ (match state.variant with
                | Some variant -> " [" ^ variant ^ "]"
                | None -> ""),
             mini_theme.text_base );
         ]
       else [])
    @ (if details && state.mode = Normal && state.provider <> "" then
         [ (display_label state.provider, mini_theme.text_muted) ]
       else [])
    @ if (not takeover) && state.mode = Normal then
        [ ("ctrl+p menu", mini_theme.text_base) ]
      else []
  in
  let plain groups = String.concat separator (List.map fst groups) in
  let rec fit groups =
    if text_width (plain groups) <= width || List.length groups <= 1 then
      groups
    else fit (List.rev (List.tl (List.rev groups)))
  in
  let groups = fit groups in
  let colored =
    groups
    |> List.map (fun (text, fg) -> styled state fg text)
    |> String.concat (styled state mini_theme.text_muted separator)
  in
  pad width colored

let footer_lines ~width ~height state =
  prompt_lines ~width ~height state @ [ statusline ~width state ]

(* (row, col) of the input insertion point within footer_lines,
   so paint can park the terminal cursor there instead of at the
   end of the statusline. *)
let prompt_cursor ~width ~height state =
  let padding = prompt_padding ~height in
  let inner = max 1 (width - 2) in
  if state.input = "" then (padding, 2)
  else
    let byte_cursor =
      List.map snd (Tui_util.codepoints state.input)
      |> List.filteri (fun i _ -> i < state.cursor)
      |> List.fold_left (fun acc c -> acc + String.length c) 0
    in
    let row, col = Tui_util.wrap_cursor inner state.input byte_cursor in
    let rows = List.length (Tui_util.wrap_rows inner state.input) in
    let shown = min textarea_max_rows rows in
    let row = max 0 (min (shown - 1) (row - (rows - shown))) in
    (padding + row, 2 + col)

let render_lines ~width ~height state =
  let width = max 1 width and height = max 1 height in
  let footer = footer_lines ~width ~height state in
  let body_height = max 0 (height - List.length footer) in
  let body = take_last body_height (scrollback_lines ~width state) in
  let blanks =
    List.init (body_height - List.length body) (fun _ -> pad width "")
  in
  blanks @ body @ footer

let render ~width ~height state =
  String.concat "\r\n" (render_lines ~width ~height state)

(* Resize replay: with replay on, scrollback is repainted from the
   newest replay-limit entries; with --no-replay it is left as-is. *)
let replay_on_resize state =
  if not state.options.replay then state
  else
    let limit =
      Option.value state.options.replay_limit ~default:default_replay_limit
    in
    { state with entries = take_last limit state.entries }

(* --- key handling (pure step) --- *)

type key =
  | Char of string
  | Paste of string
  | Enter
  | Newline
  | Backspace
  | Delete
  | Ctrl_a
  | Ctrl_c
  | Ctrl_d
  | Ctrl_e
  | Ctrl_k
  | Ctrl_l
  | Ctrl_p
  | Ctrl_t
  | Ctrl_u
  | Ctrl_w
  | Ctrl_x (* leader: leader+return queues the prompt *)
  | Escape
  | Up
  | Down
  | Left
  | Right
  | Word_left
  | Word_right
  | Home
  | End
  | Tab
  | Shift_tab
  | Eof
  | Other

type action =
  | Continue
  | Exit
  | Submit of string
  | Shell_submit of string
  | New_session
  | Compact
  | Settings
  | Editor
  | Interrupt
  | Clear_screen
  | Command_palette
  | Agent_cycle
  | Variant_cycle
  | Status of string

(* Strict decode via Tui_util: invalid bytes become U+FFFD
   instead of a lone lead byte reaching the renderer. *)
let codepoints s = List.map snd (Tui_util.codepoints s)

let insert_at_cursor state text =
  let chars = codepoints state.input in
  let before = List.filteri (fun i _ -> i < state.cursor) chars in
  let after = List.filteri (fun i _ -> i >= state.cursor) chars in
  {
    state with
    input = String.concat "" before ^ text ^ String.concat "" after;
    cursor = state.cursor + List.length (codepoints text);
    exit_armed = false;
    interrupt_armed = false;
  }

let push_history state text =
  if trim text = "" then state
  else
    match List.rev state.history with
    | last :: _ when last = text ->
        { state with history_index = None; history_draft = "" }
    | _ ->
        {
          state with
          history = take_last history_limit (state.history @ [ text ]);
          history_index = None;
          history_draft = "";
        }


(* --- prompt attachments (footer.prompt.tsx paste/pasteAttachment) --- *)

(* promptAttachmentLabel: an identical image (same uri+name) reuses
   its existing label; otherwise [Image/PDF/Video N] past the
   highest existing number. *)
let attachment_label state uri name =
  match
    List.find_opt
      (fun (chip : Tui_input.file_chip) -> chip.uri = uri && chip.name = name)
      state.attachments
  with
  | Some chip -> Some chip.label
  | None -> Prompt_attach.label_for state.attachments uri

let attach_file state ~uri ~name ~path =
  match attachment_label state uri name with
  | None -> state
  | Some label ->
      let start = state.cursor in
      let state = insert_at_cursor state (label ^ " ") in
      {
        state with
        attachments =
          state.attachments
          @ [
              {
                Tui_input.uri;
                name;
                path;
                label;
                start;
                stop = start + String.length label;
              };
            ];
      }

(* syncParts: a chip survives only while its label text is still in
   the input; surviving mention offsets are the label's current
   position (codepoint offsets, as the textarea extmarks report). *)
let sync_attachments input attachments =
  let codepoint_offset byte =
    List.length (codepoints (String.sub input 0 byte))
  in
  let find_from from label =
    let n = String.length input and m = String.length label in
    let rec go i =
      if i + m > n then None
      else if String.sub input i m = label then Some i
      else go (i + 1)
    in
    go from
  in
  let _, kept =
    List.fold_left
      (fun (from, acc) (chip : Tui_input.file_chip) ->
        match find_from from chip.label with
        | None -> (from, acc)
        | Some byte ->
            let start = codepoint_offset byte in
            ( byte + String.length chip.label,
              acc
              @ [
                  {
                    chip with
                    Tui_input.start;
                    stop = start + String.length chip.label;
                  };
                ] ))
      (0, []) attachments
  in
  kept

(* footer.prompt.tsx paste(): shell pastes stay text; otherwise a
   pasted local image/PDF path becomes a chip, SVG folds in as its
   text content, anything else inserts as text. Mini never enables
   the video branch (resolvePastedAttachments default). *)
let paste_text state text =
  let text = clean_text text in
  if text = "" then state
  else if state.mode = Shell then insert_at_cursor state text
  else
    match Prompt_attach.resolve_pasted text with
    | None -> insert_at_cursor state text
    | Some attachments ->
        List.fold_left
          (fun state attachment ->
            match attachment with
            | Prompt_attach.Svg_text { content; _ } ->
                insert_at_cursor state content
            | Prompt_attach.File_data { uri; filename; path } ->
                attach_file state ~uri ~name:(Some filename)
                  ~path:(Some path))
          state attachments

(* Empty bracketed paste reads the clipboard (onPaste with no
   bytes): an image becomes a "clipboard" chip, unavailable in
   shell mode with the original status wording. *)
let paste_clipboard state =
  match Prompt_attach.read_clipboard () with
  | Some (Prompt_attach.Image (mime, data)) ->
      if state.mode = Shell then
        { state with notice = "image attachments are unavailable in shell mode" }
      else
        attach_file state
          ~uri:("data:" ^ mime ^ ";base64," ^ data)
          ~name:(Some "clipboard") ~path:None
  | Some (Prompt_attach.Text text) -> paste_text state text
  | None -> state

let submit ?message_id ?admitted_at state =
  let text = state.input in
  if trim text = "" then
    let message =
      if state.phase = Running then "waiting for current response"
      else "empty prompt ignored"
    in
    ({ state with notice = message }, Status message)
  else if state.mode <> Shell && is_exit_command text then (state, Exit)
  else if state.mode <> Shell && is_settings_command text then
    ({ state with input = ""; cursor = 0; attachments = [] }, Settings)
  else if state.mode <> Shell && is_editor_command text then
    ({ state with input = ""; cursor = 0; attachments = [] }, Editor)
  else if state.mode <> Shell && is_new_command text then begin
    (* /new creates a fresh session (new id, empty history); the
       old session keeps its history in the store. Clearing the
       same object reused the id and destroyed the old transcript,
       so later turns/persistence conflated the two conversations.
       Project/location and the agent/model selection carry over. *)
    let old = state.session in
    let fresh =
      Session.create_new ~projectID:old.Session.projectID
        ~location:old.Session.location ?agent:old.Session.agent
        ?model:old.Session.model ()
    in
    ( {
        state with
        session = fresh;
        input = "";
        cursor = 0;
        first = true;
        entries = [];
        history = [];
        history_index = None;
        history_draft = "";
        notice = "";
        attachments = [];
      },
      New_session )
  end
  else if state.mode <> Shell && is_compact_command text then
    ( push_history { state with input = ""; cursor = 0; attachments = [] } text,
      Compact )
  else if state.mode <> Shell && is_goal_command text then
    (* server command: no user message; transport executes the
       goal command, kickoff synthetic drives the turn *)
    let state =
      push_history
        {
          state with
          input = "";
          cursor = 0;
          first = false;
          notice = "";
          attachments = [];
        }
        text
    in
    (state, Submit text)
  else if state.mode = Shell then
    (* Shell turns are not user prompts: no add_user (the command
       must never reach the model as a prompt); scrollback shows
       "$ cmd" (tool.ts shell start body), output stays in the
       Shell message (shell_output defaults to hide). *)
    let state =
      push_history
        {
          state with
          input = "";
          cursor = 0;
          first = false;
          notice = "";
          mode = Normal;
          attachments = [];
          entries = state.entries @ [ { kind = System; text = "$ " ^ text } ];
        }
        text
    in
    (state, Shell_submit text)
  else begin
    let files = sync_attachments text state.attachments in
    ignore
      (Session.add_message state.session
         (Message.user ?id:message_id ?time_created:admitted_at
            ?files:(Prompt_attach.files_json files) text));
    let state =
      push_history
        {
          state with
          input = "";
          cursor = 0;
          first = false;
          notice = "";
          attachments = [];
          entries =
            state.entries @ [ { kind = User; text } ]
            @ user_image_entries (Prompt_attach.files_json files);
        }
        text
    in
    (state, Submit text)
  end

let request_exit state =
  (* prompt.clear: ctrl+c clears a live draft first; otherwise the
     two-press exit pattern (5s window in the terminal loop). *)
  if state.input <> "" then
    ( { state with input = ""; cursor = 0; exit_armed = false; attachments = [] },
      Continue )
  else if state.exit_armed then (state, Exit)
  else ({ state with exit_armed = true; interrupt_armed = false }, Continue)

let delete_word_before state =
  let chars = codepoints state.input in
  let before = List.filteri (fun i _ -> i < state.cursor) chars in
  let after = List.filteri (fun i _ -> i >= state.cursor) chars in
  let rec drop_spaces = function
    | " " :: rest -> drop_spaces rest
    | other -> other
  in
  let rec drop_word = function
    | [] -> []
    | " " :: _ as other -> other
    | _ :: rest -> drop_word rest
  in
  let kept = before |> List.rev |> drop_spaces |> drop_word |> List.rev in
  {
    state with
    input = String.concat "" (kept @ after);
    cursor = List.length kept;
  }

let step state key =
  match key with
  | Eof -> (state, Exit)
  | Paste text ->
      (* bracketed paste inserts whole, never submits per line;
         attachment paths become chips, empty paste reads the
         clipboard (footer.prompt.tsx onPaste) *)
      if text = "" then (paste_clipboard state, Continue)
      else (paste_text state text, Continue)
  | Tab -> (state, Continue)
  | Ctrl_x -> (state, Continue)
  | Ctrl_a -> ({ state with cursor = 0 }, Continue)
  | Ctrl_e ->
      ({ state with cursor = List.length (codepoints state.input) }, Continue)
  | Ctrl_k ->
      let chars = codepoints state.input in
      let kept = List.filteri (fun i _ -> i < state.cursor) chars in
      ({ state with input = String.concat "" kept }, Continue)
  | Ctrl_u ->
      let chars = codepoints state.input in
      let kept = List.filteri (fun i _ -> i >= state.cursor) chars in
      ({ state with input = String.concat "" kept; cursor = 0 }, Continue)
  | Ctrl_w -> (delete_word_before state, Continue)
  | Word_left ->
      let chars = codepoints state.input in
      let before = List.filteri (fun i _ -> i < state.cursor) chars in
      let rec skip_spaces i =
        if i > 0 && List.nth before (i - 1) = " " then skip_spaces (i - 1)
        else i
      in
      let rec skip_word i =
        if i > 0 && List.nth before (i - 1) <> " " then skip_word (i - 1)
        else i
      in
      ({ state with cursor = skip_word (skip_spaces state.cursor) }, Continue)
  | Word_right ->
      let chars = codepoints state.input in
      let len = List.length chars in
      let rec skip_spaces i =
        if i < len && List.nth chars i = " " then skip_spaces (i + 1) else i
      in
      let rec skip_word i =
        if i < len && List.nth chars i <> " " then skip_word (i + 1) else i
      in
      ({ state with cursor = skip_word (skip_spaces state.cursor) }, Continue)
  | Ctrl_c -> request_exit state
  | Ctrl_d ->
      if state.input <> "" && state.cursor < List.length (codepoints state.input)
      then
        let chars = codepoints state.input in
        let kept = List.filteri (fun i _ -> i <> state.cursor) chars in
        ({ state with input = String.concat "" kept }, Continue)
      else (state, Continue)
  | Ctrl_l -> (state, Clear_screen)
  | Ctrl_p -> (state, Command_palette)
  | Ctrl_t -> (state, Variant_cycle)
  | Shift_tab -> (state, Agent_cycle)
  | Escape ->
      if state.mode = Shell then
        ({ state with mode = Normal; exit_armed = false }, Continue)
      else if state.phase = Running then
        if state.interrupt_armed then
          ( { state with interrupt_armed = false; notice = "interrupting" },
            Interrupt )
        else ({ state with interrupt_armed = true }, Continue)
      else
        (* idle escape clears armed interrupt/exit hints *)
        ({ state with interrupt_armed = false; exit_armed = false }, Continue)
  | Enter -> submit state
  | Newline -> (insert_at_cursor state "\n", Continue)
  | Backspace ->
      if state.mode = Shell && state.cursor = 0 then
        ({ state with mode = Normal }, Continue)
      else if state.cursor = 0 then (state, Continue)
      else
        let chars = codepoints state.input in
        let kept =
          List.filteri (fun i _ -> i <> state.cursor - 1) chars
        in
        ( { state with input = String.concat "" kept; cursor = state.cursor - 1 },
          Continue )
  | Delete ->
      let chars = codepoints state.input in
      if state.cursor >= List.length chars then (state, Continue)
      else
        let kept = List.filteri (fun i _ -> i <> state.cursor) chars in
        ({ state with input = String.concat "" kept }, Continue)
  | Left -> ({ state with cursor = max 0 (state.cursor - 1) }, Continue)
  | Right ->
      ( {
          state with
          cursor =
            min (List.length (codepoints state.input)) (state.cursor + 1);
        },
        Continue )
  | Home -> ({ state with cursor = 0 }, Continue)
  | End ->
      ({ state with cursor = List.length (codepoints state.input) }, Continue)
  | Up ->
      (* prompt.history.previous: only from cursor offset 0 *)
      if state.cursor <> 0 || state.history = [] then
        ({ state with cursor = 0 }, Continue)
      else
        let index =
          match state.history_index with
          | None -> List.length state.history - 1
          | Some i -> max 0 (i - 1)
        in
        let draft =
          match state.history_index with
          | None -> state.input
          | Some _ -> state.history_draft
        in
        ( {
            state with
            input = List.nth state.history index;
            attachments = [];
            cursor = 0;
            history_index = Some index;
            history_draft = draft;
          },
          Continue )
  | Down ->
      let len = List.length (codepoints state.input) in
      if state.cursor <> len then ({ state with cursor = len }, Continue)
      else
        (match state.history_index with
         | None -> (state, Continue)
         | Some i when i + 1 >= List.length state.history ->
             ( {
                 state with
                 input = state.history_draft;
                 cursor = List.length (codepoints state.history_draft);
                 history_index = None;
               },
               Continue )
         | Some i ->
             let text = List.nth state.history (i + 1) in
             ( {
                 state with
                 input = text;
                 cursor = List.length (codepoints text);
                 history_index = Some (i + 1);
               },
               Continue ))
  | Char "!" when state.mode = Normal && state.cursor = 0 ->
      ({ state with mode = Shell }, Continue)
  | Char text -> (insert_at_cursor state text, Continue)
  | Other -> (state, Continue)

(* --- terminal loop --- *)

let terminal_size = Tui.terminal_size

(* --- input decoding ---
   Streaming decoder: bytes may arrive in any chunking (fast
   typing, bracketed paste split across reads, CSI sequences with
   modifiers). [feed_decoder] returns every complete key and
   keeps an incomplete tail buffered; [flush_decoder] resolves a
   lone ESC / partial sequence after a short idle timeout so the
   esc key itself never waits for a following byte forever.
   Unknown CSI/SS3/alt sequences decode to Other and are consumed
   whole: no residual parameter bytes fall into the input. *)
type decoder = { mutable pending : string }

let create_decoder () = { pending = "" }

let ctrl_key_of_letter = function
  | 'a' -> Ctrl_a
  | 'c' -> Ctrl_c
  | 'd' -> Ctrl_d
  | 'e' -> Ctrl_e
  | 'k' -> Ctrl_k
  | 'l' -> Ctrl_l
  | 'p' -> Ctrl_p
  | 't' -> Ctrl_t
  | 'u' -> Ctrl_u
  | 'w' -> Ctrl_w
  | 'x' -> Ctrl_x
  | _ -> Other

let key_of_control code =
  match code with
  | 1 -> Ctrl_a
  | 3 -> Ctrl_c
  | 4 -> Ctrl_d
  | 5 -> Ctrl_e
  | 9 -> Tab
  | 10 -> Newline (* ctrl+j *)
  | 11 -> Ctrl_k
  | 12 -> Ctrl_l
  | 13 -> Enter
  | 16 -> Ctrl_p
  | 20 -> Ctrl_t
  | 21 -> Ctrl_u
  | 23 -> Ctrl_w
  | 24 -> Ctrl_x
  | 8 | 127 -> Backspace
  | _ -> Other

let csi_key params final =
  let nums =
    String.split_on_char ';' params
    |> List.map (fun part ->
           if part = "" then 1 else Option.value (int_of_string_opt part) ~default:0)
  in
  let first = match nums with n :: _ -> n | [] -> 1 in
  let modifier = match nums with _ :: m :: _ -> m | _ -> 1 in
  let ctrl = (modifier - 1) land 4 <> 0 in
  let shift = (modifier - 1) land 1 <> 0 in
  match final with
  | 'A' -> Up
  | 'B' -> Down
  | 'C' -> if ctrl then Word_right else Right
  | 'D' -> if ctrl then Word_left else Left
  | 'H' -> Home
  | 'F' -> End
  | 'Z' -> Shift_tab
  | '~' -> (
      match first with
      | 1 | 7 -> Home
      | 2 -> Other (* insert *)
      | 3 -> Delete
      | 4 | 8 -> End
      | 5 | 6 -> Other (* page up/down *)
      | 27 ->
          (* modifyOtherKeys: ESC[27;mod;code~ *)
          let code = match nums with _ :: _ :: c :: _ -> c | _ -> 0 in
          if ctrl && code >= 97 && code <= 122 then
            ctrl_key_of_letter (Char.chr code)
          else if code = 13 then if shift then Newline else Enter
          else Other
      | _ -> Other)
  | 'u' ->
      (* kitty keyboard: ESC[code;mod u *)
      if ctrl && first >= 97 && first <= 122 then
        ctrl_key_of_letter (Char.chr first)
      else if first = 13 then if shift then Newline else Enter
      else if first = 9 then if shift then Shift_tab else Tab
      else if first = 27 then Escape
      else if first = 127 then Backspace
      else if first >= 32 && first < 127 then Char (String.make 1 (Char.chr first))
      else Other
  | _ -> Other

(* Parse one key from the head of [s]. [None] = need more bytes. *)
let parse_key s =
  let n = String.length s in
  if n = 0 then None
  else
    let c = s.[0] in
    if c = '\027' then
      if n = 1 then None
      else if s.[1] = '[' then
        if n >= 6 && String.sub s 0 6 = "\027[200~" then
          (* bracketed paste: whole segment, no per-line submit *)
          let close = "\027[201~" in
          let rec find i =
            if i + 6 > n then None
            else if String.sub s i 6 = close then Some i
            else find (i + 1)
          in
          (match find 6 with
           | None -> None
           | Some i ->
               Some (Paste (String.sub s 6 (i - 6)), i + 6))
        else
          let rec scan i =
            if i >= n then None
            else
              let code = Char.code s.[i] in
              if code >= 0x40 && code <= 0x7e then
                Some
                  ( csi_key (String.sub s 2 (i - 2)) s.[i],
                    i + 1 )
              else if code >= 0x20 && code <= 0x3f then scan (i + 1)
              else Some (Other, i)
          in
          scan 2
      else if s.[1] = 'O' then
        if n < 3 then None
        else
          Some
            ( (match s.[2] with
               | 'A' -> Up
               | 'B' -> Down
               | 'C' -> Right
               | 'D' -> Left
               | 'H' -> Home
               | 'F' -> End
               | _ -> Other),
              3 )
      else if s.[1] = '\r' || s.[1] = '\n' then Some (Newline, 2)
      else if s.[1] = '\027' then Some (Other, 2) (* alt+escape: one event *)
      else Some (Other, 2) (* alt+key: consumed, nothing inserted *)
    else if Char.code c < 0x20 || c = '\127' then
      Some (key_of_control (Char.code c), 1)
    else if Char.code c < 0x80 then Some (Char (String.make 1 c), 1)
    else
      let need =
        if Char.code c < 0xE0 then 2
        else if Char.code c < 0xF0 then 3
        else 4
      in
      if n < need then
        (* incomplete only if the tail could still complete it *)
        let rec cont i =
          i >= n || (Char.code s.[i] land 0xC0 = 0x80 && cont (i + 1))
        in
        if cont 1 then None else Some (Char "\xef\xbf\xbd", 1)
      else Some (Char (String.sub s 0 need), need)

let feed_decoder decoder chunk =
  decoder.pending <- decoder.pending ^ chunk;
  let rec go acc =
    match parse_key decoder.pending with
    | None -> List.rev acc
    | Some (key, consumed) ->
        decoder.pending <-
          String.sub decoder.pending consumed
            (String.length decoder.pending - consumed);
        go (key :: acc)
  in
  go []

let flush_decoder decoder =
  let pending = decoder.pending in
  decoder.pending <- "";
  if pending = "" then []
  else if pending = "\027" then [ Escape ]
  else if
    String.length pending >= 6 && String.sub pending 0 6 = "\027[200~"
  then
    (* unterminated paste at EOF/timeout: insert what arrived *)
    [ Paste (String.sub pending 6 (String.length pending - 6)) ]
  else [ Other ]

let decode_keys chunk =
  let decoder = create_decoder () in
  let keys = feed_decoder decoder chunk in
  keys @ flush_decoder decoder

(* One decoder + key queue per process: read_key is only ever
   driven from the mini main thread. *)
let input_decoder = create_decoder ()
let input_queue : key list ref = ref []

(* Wait for one key. [timeout] bounds the wait (None = the next
   key or a resize, surfaced as Other so loops repaint); a
   timeout returns None so the caller can tick/drain events.
   EOF surfaces as Eof once the queue drains, never a busy loop. *)
let read_key_timeout fd timeout =
  let start_size = terminal_size () in
  let deadline =
    Option.map (fun seconds -> Unix.gettimeofday () +. seconds) timeout
  in
  let rec loop () =
    match !input_queue with
    | key :: rest ->
        input_queue := rest;
        Some key
    | [] ->
        let now = Unix.gettimeofday () in
        let wait =
          match deadline with
          | None -> 0.25
          | Some deadline -> min 0.25 (max 0. (deadline -. now))
        in
        if wait <= 0. then None
        else
          (match Unix.select [ fd ] [] [] wait with
           | [], _, _ ->
               if terminal_size () <> start_size then Some Other
               else if input_decoder.pending <> "" then begin
                 (* partial sequence went idle: lone esc etc. *)
                 input_queue := flush_decoder input_decoder;
                 loop ()
               end
               else loop ()
           | _ -> (
               let buf = Bytes.create 8192 in
               match Unix.read fd buf 0 (Bytes.length buf) with
               | 0 ->
                   if input_decoder.pending <> "" then begin
                     input_queue := flush_decoder input_decoder @ [ Eof ];
                     loop ()
                   end
                   else Some Eof
               | got ->
                   input_queue :=
                     feed_decoder input_decoder (Bytes.sub_string buf 0 got);
                   if !input_queue = [] then
                     (* incomplete sequence: brief grace for the rest *)
                     match Unix.select [ fd ] [] [] 0.025 with
                     | [], _, _ ->
                         input_queue := flush_decoder input_decoder;
                         loop ()
                     | _ -> loop ()
                     | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
                   else loop ()
               | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ())
           | exception Unix.Unix_error (Unix.EINTR, _, _) ->
               if terminal_size () <> start_size then Some Other else loop ())
  in
  loop ()

let read_key fd =
  match read_key_timeout fd None with Some key -> key | None -> Other

let fail message =
  Printf.eprintf "\027[91m\027[1mError: \027[0m%s\n" message;
  1

let read_all_stdin () =
  let buf = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buf stdin 256
     done
   with End_of_file -> ());
  Buffer.contents buf

(* Split-footer loop skeleton: scrollback is printed once and only
   appended to; the footer region is repainted in place. No alternate
   screen, so terminal scrollback keeps the transcript. *)
let run ?(options = default_options) session =
  match validate_options options with
  | Error message -> fail message
  | Ok () ->
      if not (Unix.isatty Unix.stdout) then
        fail "opencode mini requires a TTY stdout"
      else
        let piped =
          if Unix.isatty Unix.stdin then None else Some (read_all_stdin ())
        in
        let initial = merge_input piped options.prompt in
        let input_fd, close_input =
          if Unix.isatty Unix.stdin then (Unix.stdin, fun () -> ())
          else
            try
              let fd = Unix.openfile "/dev/tty" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
              (fd, fun () -> Unix.close fd)
            with Unix.Unix_error _ -> (Unix.stdin, fun () -> ())
        in
        if (not (Unix.isatty Unix.stdin)) && input_fd = Unix.stdin then
          fail "opencode mini requires a controlling terminal for input"
        else begin
          let options =
            if options.directory = "" then
              { options with directory = Sys.getcwd () }
            else options
          in
          let state = ref (create ~options session) in
          (match initial with
           | Some text when trim text <> "" ->
               state := { !state with input = text; cursor = 0 };
               let next, _ = submit !state in
               state := next
           | _ -> ());
          let original = Unix.tcgetattr input_fd in
          let raw =
            {
              original with
              Unix.c_icanon = false;
              c_echo = false;
              c_isig = false;
              c_ixon = false;
              c_icrnl = false;
              c_vmin = 1;
              c_vtime = 0;
            }
          in
          let footer_height = ref 0 in
          let parked_row = ref 0 in
          let to_frame_top () =
            if !footer_height > 0 then
              Printf.printf "\r\027[%dA" !parked_row
          in
          let paint_footer () =
            let width, height = terminal_size () in
            to_frame_top ();
            let lines = footer_lines ~width ~height !state in
            List.iter
              (fun line -> print_string ("\r\027[2K" ^ line ^ "\r\n"))
              lines;
            footer_height := List.length lines;
            let row, col = prompt_cursor ~width ~height !state in
            parked_row := row;
            Printf.printf "\027[%dA\r" (List.length lines - row);
            if col > 0 then Printf.printf "\027[%dC" col;
            flush stdout
          in
          let append_scrollback lines =
            to_frame_top ();
            List.iter
              (fun line -> print_string ("\r\027[2K" ^ line ^ "\r\n"))
              lines;
            footer_height := 0;
            paint_footer ()
          in
          Unix.tcsetattr input_fd Unix.TCSANOW raw;
          print_string "\027[?2004h";
          flush stdout;
          let restore () =
            print_string "\027[?2004l";
            flush stdout;
            Unix.tcsetattr input_fd Unix.TCSANOW original;
            close_input ()
          in
          (try
             let width, _ = terminal_size () in
             List.iter print_endline (scrollback_lines ~width !state);
             paint_footer ();
             let rec loop () =
               let next, action = step !state (read_key input_fd) in
               let submitted =
                 match action with
                 | Submit text | Shell_submit text -> Some text
                 | _ -> None
               in
               state := next;
               match action with
               | Exit -> ()
               | Clear_screen ->
                   print_string "\027[H\027[2J";
                   footer_height := 0;
                   parked_row := 0;
                   let width, _ = terminal_size () in
                   List.iter print_endline (scrollback_lines ~width !state);
                   paint_footer ();
                   loop ()
               | _ ->
                   (match submitted with
                    | Some text ->
                        let width, _ = terminal_size () in
                        append_scrollback
                          (entry_lines ~width ~mono:options.mono
                             { kind = User; text })
                    | None -> paint_footer ());
                   loop ()
             in
             loop ()
           with e ->
             restore ();
             raise e);
          restore ();
          if (not !state.first) && options.splash_show then begin
            let width, _ = terminal_size () in
            List.iter print_endline (exit_splash_lines ~width !state)
          end;
          0
        end
