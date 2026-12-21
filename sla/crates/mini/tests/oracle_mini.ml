(* Differential oracle for the mini SLA crate: runs the real
   lib/mini.ml (oracle_src/mini.ml verbatim) over verbatim
   json/model_ref/message/session/tui_theme/tui_util and scripted
   Tui/Tui_input/Prompt_attach faces, printing canonical lines the
   SLA harness mirrors case for case.
   Modes: default | nocolor (NO_COLOR set by runner env). *)
let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code <= 126 && c <> '\\' then Buffer.add_char buf c
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let out name value = Printf.printf "%s=%s\n" name (esc value)
let out_raw name value = Printf.printf "%s=%s\n" name value
let bool_s b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s
let opt_i = function None -> "-" | Some n -> string_of_int n
let opt_b = function None -> "-" | Some b -> bool_s b

let kind_s = function
  | Mini.User -> "user"
  | Mini.Assistant -> "assistant"
  | Mini.Reasoning -> "reasoning"
  | Mini.Tool -> "tool"
  | Mini.System -> "system"
  | Mini.Error_entry -> "error"
  | Mini.Summary -> "summary"

let entries_s entries =
  String.concat ";"
    (List.map (fun (e : Mini.entry) -> kind_s e.kind ^ ":" ^ esc e.text) entries)

let lines_out name lines =
  List.iteri (fun i line -> out (Printf.sprintf "%s[%d]" name i) line) lines;
  out_raw (name ^ ".count") (string_of_int (List.length lines))

let rec msg_json_s = function
  | Message.Null -> "null"
  | Message.Bool b -> "bool:" ^ bool_s b
  | Message.Int n -> "int:" ^ string_of_int n
  | Message.Float f -> "float:" ^ Printf.sprintf "%g" f
  | Message.String s -> "str:" ^ esc s
  | Message.Array items ->
      "arr[" ^ String.concat "," (List.map msg_json_s items) ^ "]"
  | Message.Object fields ->
      "obj{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ msg_json_s v) fields)
      ^ "}"

let files_s = function
  | None -> "-"
  | Some files -> String.concat "," (List.map msg_json_s files)

let chip_s (c : Tui_input.file_chip) =
  String.concat ","
    [
      esc c.uri;
      opt_s c.name;
      opt_s c.path;
      esc c.label;
      string_of_int c.start;
      string_of_int c.stop;
    ]

let action_s = function
  | Mini.Continue -> "continue"
  | Mini.Exit -> "exit"
  | Mini.Submit text -> "submit:" ^ esc text
  | Mini.Shell_submit text -> "shell_submit:" ^ esc text
  | Mini.New_session -> "new_session"
  | Mini.Compact -> "compact"
  | Mini.Settings -> "settings"
  | Mini.Editor -> "editor"
  | Mini.Interrupt -> "interrupt"
  | Mini.Clear_screen -> "clear_screen"
  | Mini.Command_palette -> "command_palette"
  | Mini.Agent_cycle -> "agent_cycle"
  | Mini.Variant_cycle -> "variant_cycle"
  | Mini.Status text -> "status:" ^ esc text

let key_s = function
  | Mini.Char s -> "char:" ^ esc s
  | Mini.Paste s -> "paste:" ^ esc s
  | Mini.Enter -> "enter"
  | Mini.Newline -> "newline"
  | Mini.Backspace -> "backspace"
  | Mini.Delete -> "delete"
  | Mini.Ctrl_a -> "ctrl_a"
  | Mini.Ctrl_c -> "ctrl_c"
  | Mini.Ctrl_d -> "ctrl_d"
  | Mini.Ctrl_e -> "ctrl_e"
  | Mini.Ctrl_k -> "ctrl_k"
  | Mini.Ctrl_l -> "ctrl_l"
  | Mini.Ctrl_p -> "ctrl_p"
  | Mini.Ctrl_t -> "ctrl_t"
  | Mini.Ctrl_u -> "ctrl_u"
  | Mini.Ctrl_w -> "ctrl_w"
  | Mini.Ctrl_x -> "ctrl_x"
  | Mini.Escape -> "escape"
  | Mini.Up -> "up"
  | Mini.Down -> "down"
  | Mini.Left -> "left"
  | Mini.Right -> "right"
  | Mini.Word_left -> "word_left"
  | Mini.Word_right -> "word_right"
  | Mini.Home -> "home"
  | Mini.End -> "end"
  | Mini.Tab -> "tab"
  | Mini.Shift_tab -> "shift_tab"
  | Mini.Eof -> "eof"
  | Mini.Other -> "other"

let keys_s keys = String.concat ";" (List.map key_s keys)

let config_s (c : Mini.mini_config) =
  String.concat ","
    [
      opt_b c.cfg_replay;
      opt_i c.cfg_replay_limit;
      opt_b c.cfg_mono;
      opt_b c.cfg_footer_show;
      opt_b c.cfg_splash_show;
      opt_b c.cfg_shell_output_show;
      opt_b c.cfg_turn_summary_show;
      opt_b c.cfg_thinking_show;
      opt_b c.cfg_tools_show;
    ]

let config_opt_s = function None -> "none" | Some c -> config_s c

let options_s (o : Mini.options) =
  String.concat ","
    [
      bool_s o.continue_;
      opt_s o.session_id;
      bool_s o.fork;
      bool_s o.replay;
      opt_i o.replay_limit;
      opt_s o.model;
      opt_s o.agent;
      opt_s o.prompt;
      esc o.directory;
      esc o.version;
      bool_s o.mono;
      bool_s o.footer_show;
      bool_s o.splash_show;
      bool_s o.show_timing;
      bool_s o.demo;
      bool_s o.shell_output_show;
      bool_s o.turn_summary_show;
      bool_s o.thinking_show;
      bool_s o.tools_show;
    ]

(* session id may be freshly minted by /new: normalize prefix+len *)
let session_id_s id =
  let prefix =
    if String.length id >= 4 then String.sub id 0 4 else id
  in
  prefix ^ ":" ^ string_of_int (String.length id)

let state_s (st : Mini.state) =
  let last_user =
    Session.history st.session
    |> List.rev
    |> List.find_opt (function Message.User _ -> true | _ -> false)
  in
  let last_user_s =
    match last_user with
    | Some (Message.User m) ->
        String.concat ","
          [
            session_id_s m.base.id;
            esc m.text;
            files_s m.files;
          ]
    | _ -> "-"
  in
  String.concat "|"
    [
      "in=" ^ esc st.input;
      "cur=" ^ string_of_int st.cursor;
      "mode=" ^ (match st.mode with Mini.Normal -> "normal" | Mini.Shell -> "shell");
      "phase=" ^ (match st.phase with Mini.Idle -> "idle" | Mini.Running -> "running");
      "first=" ^ bool_s st.first;
      "agent=" ^ esc st.agent;
      "model=" ^ esc st.model;
      "provider=" ^ esc st.provider;
      "variant=" ^ opt_s st.variant;
      "status=" ^ esc st.status;
      "notice=" ^ esc st.notice;
      "intarm=" ^ bool_s st.interrupt_armed;
      "exitarm=" ^ bool_s st.exit_armed;
      "entries=" ^ entries_s st.entries;
      "history=" ^ String.concat ";" (List.map esc st.history);
      "histidx=" ^ opt_i st.history_index;
      "draft=" ^ esc st.history_draft;
      "attach=" ^ String.concat ";" (List.map chip_s st.attachments);
      "sess=" ^ session_id_s (Session.id st.session);
      "sesscount=" ^ string_of_int (Session.count st.session);
      "lastuser=" ^ last_user_s;
    ]

let step_out name st key =
  let next, action = Mini.step st key in
  out_raw name (action_s action ^ " " ^ state_s next);
  next

let base id = { Message.id; metadata = None; time_created = 1000L }

let err type_ message =
  { Message.type_; message; status = None; retryAfterMs = None }

let user_msg id text files =
  Message.User { base = base id; text; files; agents = None; skills = None }

let image_file uri name mention =
  Message.Object
    ([
       ("uri", Message.String uri);
     ]
    @ (match name with Some n -> [ ("name", Message.String n) ] | None -> [])
    @
    match mention with
    | Some t ->
        [
          ( "mention",
            Message.Object
              [
                ("start", Message.Int 0);
                ("end", Message.Int 9);
                ("text", Message.String t);
              ] );
        ]
    | None -> [])

let assistant_msg id content error =
  Message.Assistant
    {
      base = base id;
      agent = "build";
      model = { Message.id = "m1"; providerID = "p1"; variant = None };
      credentialID = None;
      content;
      snapshot = None;
      finish = None;
      rawFinish = None;
      native = None;
      cost = None;
      tokens = None;
      error;
      retry = None;
      time_first_token = None;
      time_streamed = None;
      time_completed = None;
    }

let text_part text = Message.Text { text; native = None }
let reasoning_part text =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }
let tool_part name =
  Message.Tool
    {
      id = "t1";
      name;
      executed = None;
      native = None;
      state = Message.Streaming { input = "" };
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let shell_msg id command status exit output =
  Message.Shell
    {
      base = base id;
      shellID = "sh1";
      command;
      status;
      exit;
      output =
        Option.map
          (fun o ->
            { Message.output = o; cursor = 0; size = String.length o; truncated = false })
          output;
      time_completed = None;
    }

let compaction_msg id status =
  Message.Compaction { base = base id; reason = "auto"; status }

let skill_msg id name text =
  Message.Skill { base = base id; skill = "sk"; name; text }

let system_msg id text =
  Message.System { base = base id; text; description = None }

let make_session id messages =
  let session =
    Session.create ~projectID:"proj1" ~agent:"build"
      ~location:{ Session.directory = "/work"; workspaceID = None }
      id
  in
  List.iter (fun m -> ignore (Session.add_message session m)) messages;
  session

let capture_stderr f =
  flush stdout;
  let read_fd, write_fd = Unix.pipe () in
  let saved = Unix.dup Unix.stderr in
  Unix.dup2 write_fd Unix.stderr;
  Unix.close write_fd;
  let result = f () in
  flush stderr;
  Unix.dup2 saved Unix.stderr;
  Unix.close saved;
  let buf = Buffer.create 128 in
  let chunk = Bytes.create 256 in
  let rec drain () =
    match Unix.read read_fd chunk 0 256 with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        drain ()
  in
  drain ();
  Unix.close read_fd;
  (result, Buffer.contents buf)

let config_cases () =
  out_raw "default_options" (options_s Mini.default_options);
  out_raw "constants"
    (Printf.sprintf "%d,%d,%d,%d" Mini.default_replay_limit Mini.history_limit
       Mini.textarea_max_rows Mini.footer_menu_rows);
  let texts =
    [
      "{}";
      "{\"mini\":{}}";
      "{\"mini\":{\"replay\":false,\"replay_limit\":50,\"mono\":true}}";
      "{\"mini\":{\"footer\":\"hide\",\"splash\":\"show\",\"shell_output\":\"show\",\"turn_summary\":\"hide\",\"thinking\":\"hide\",\"tools\":\"show\"}}";
      "{\"mini\":{\"footer\":\"bogus\"}}";
      "{\"mini\":{\"replay\":\"yes\"}}";
      "{\"mini\":{\"replay_limit\":0}}";
      "{\"mini\":{\"replay_limit\":-3}}";
      "{\"mini\":{\"replay_limit\":2.5}}";
      "{\"mini\":{\"replay_limit\":\"10\"}}";
      "{\"mini\":{\"work_spinner\":\"seed\"}}";
      "{\"mini\":{\"work_spinner\":\"nope\"}}";
      "{\"mini\":{\"work_spinner\":3}}";
      "{\"mini\":5}";
      "{\"other\":1,\"mini\":{\"mono\":false,\"unknown\":[1,2]}}";
      "[]";
      "\"str\"";
      "not json";
      "";
      "{\"mini\":{\"replay_limit\":0x10}}";
      "{\"mini\":{\"replay_limit\":1_000}}";
    ]
  in
  List.iteri
    (fun i text ->
      out_raw (Printf.sprintf "cfg_text[%d]" i)
        (config_opt_s (Mini.mini_config_of_text text)))
    texts;
  let file =
    Mini.mini_config_of_text
      "{\"mini\":{\"replay\":false,\"mono\":true,\"footer\":\"hide\",\"replay_limit\":10}}"
  in
  let content =
    Mini.mini_config_of_text "{\"mini\":{\"mono\":false,\"tools\":\"show\"}}"
  in
  out_raw "cfg_merge" (config_s (Mini.merge_mini_config file content));
  out_raw "cfg_merge_none_file"
    (config_s (Mini.merge_mini_config None content));
  out_raw "cfg_merge_none_content"
    (config_s (Mini.merge_mini_config file None));
  out_raw "cfg_merge_none_none"
    (config_s (Mini.merge_mini_config None None));
  let merged = Mini.merge_mini_config file content in
  out_raw "apply_plain"
    (options_s
       (Mini.apply_mini_config Mini.default_options merged ~flag_replay:None
          ~flag_replay_limit:None));
  out_raw "apply_flags"
    (options_s
       (Mini.apply_mini_config Mini.default_options merged
          ~flag_replay:(Some true) ~flag_replay_limit:(Some 7)));
  out_raw "apply_empty_cfg"
    (options_s
       (Mini.apply_mini_config
          { Mini.default_options with replay = false; mono = true }
          Mini.empty_mini_config ~flag_replay:None ~flag_replay_limit:None));
  let validate name options =
    out_raw name
      (match Mini.validate_options options with
       | Ok () -> "ok"
       | Error msg -> "err:" ^ esc msg)
  in
  validate "validate_default" Mini.default_options;
  validate "validate_limit0"
    { Mini.default_options with replay_limit = Some 0 };
  validate "validate_limit_neg"
    { Mini.default_options with replay_limit = Some (-1) };
  validate "validate_fork"
    { Mini.default_options with fork = true };
  validate "validate_fork_continue"
    { Mini.default_options with fork = true; continue_ = true };
  validate "validate_fork_session"
    { Mini.default_options with fork = true; session_id = Some "ses_x" };
  validate "validate_model_ok"
    { Mini.default_options with model = Some "prov/model#var" };
  validate "validate_model_bad"
    { Mini.default_options with model = Some "noslash" };
  validate "validate_model_bad2"
    { Mini.default_options with model = Some "/model" };
  validate "validate_limit_and_fork"
    { Mini.default_options with fork = true; replay_limit = Some 0 };
  let merge_cases =
    [
      (None, None);
      (Some "", None);
      (Some "piped", None);
      (None, Some "prompt");
      (Some "", Some "prompt");
      (Some "piped", Some "prompt");
      (Some "a\nb", Some "c");
    ]
  in
  List.iteri
    (fun i (piped, prompt) ->
      out_raw (Printf.sprintf "merge_input[%d]" i)
        (opt_s (Mini.merge_input piped prompt)))
    merge_cases

let label_cases () =
  List.iteri
    (fun i id -> out (Printf.sprintf "label[%d]" i) (Mini.display_label id))
    [ "opencode"; "big-pickle"; "openai"; "build"; "plan"; "my-agent";
      "my_agent"; ""; "a"; "GPT"; "x1" ];
  let cmds =
    [ ":q"; " :Q "; "/exit"; "/QUIT"; "/q"; "/new"; " /New\t"; "/compact";
      "/settings"; "/editor"; "/goal"; "/goal do it"; "/goal\tx";
      "/goalx"; "/goals"; "hello"; ""; "  " ]
  in
  List.iteri
    (fun i input ->
      out_raw (Printf.sprintf "cmd[%d]" i)
        (String.concat ","
           (List.map bool_s
              [
                Mini.is_exit_command input;
                Mini.is_new_command input;
                Mini.is_compact_command input;
                Mini.is_settings_command input;
                Mini.is_editor_command input;
                Mini.is_goal_command input;
              ])))
    cmds;
  List.iteri
    (fun i text -> out (Printf.sprintf "clean[%d]" i) (Mini.clean_text text))
    [ "a\r\nb"; "a\rb"; "a\nb"; "\r\r\n"; "plain"; "" ];
  let titles =
    [
      ("", false); ("  hello   world \n again ", false);
      ("one", true);
      (String.make 60 'x', false);
      (String.make 60 'x', true);
      ("short title", false);
      ("\xe4\xb8\xad\xe6\x96\x87\xe6\xa0\x87\xe9\xa2\x98\xe5\xbe\x88\xe9\x95\xbf\xe7\x9a\x84\xe4\xb8\x80\xe4\xb8\xaa\xe4\xbc\x9a\xe8\xaf\x9d\xe6\xa0\x87\xe9\xa2\x98\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80\xe5\x91\x80", false);
    ]
  in
  List.iteri
    (fun i (text, mono) ->
      out (Printf.sprintf "splash_title[%d]" i) (Mini.splash_title text mono))
    titles;
  let layouts =
    [
      (80, "1.2.3", "/home/user/project", false);
      (80, "1.2.3", "/home/user/project", true);
      (20, "1.2.3", "/home/user/project", false);
      (10, "", "", false);
      (40, "", "/a/b", false);
      (30, "2.0", "C:\\Users\\dev\\proj", false);
      (100, "0.1.0", "/very/long/path/to/some/deep/project/dir", false);
      (25, "0.1.0", "/very/long/path/to/some/deep/project/dir", true);
      (5, "1", "/x", false);
      (60, "", "relative", false);
    ]
  in
  List.iteri
    (fun i (width, version, detail, mono) ->
      let label, metadata =
        Mini.entry_splash_layout ~width ~version ~detail ~mono
      in
      out_raw (Printf.sprintf "splash_layout[%d]" i)
        (esc label ^ "|" ^ esc metadata))
    layouts

let message_cases () =
  let opts = Mini.default_options in
  let opts_tools = { opts with tools_show = true } in
  let opts_quiet =
    { opts with thinking_show = false; shell_output_show = true }
  in
  let img1 = image_file "data:image/png;base64,AAA" (Some "a.png") (Some "[Image 1]") in
  let img2 = image_file "data:image/jpeg;base64,BBB" None (Some "[Image 2]") in
  let img3 = image_file "data:image/gif;base64,CCC" None None in
  let img_dup = image_file "data:image/png;base64,AAA" (Some "a.png") (Some "[Image 1]") in
  let img_nomention_dup = image_file "data:image/gif;base64,CCC" None None in
  let not_img = image_file "file:///tmp/x.png" (Some "x.png") None in
  let no_uri = Message.Object [ ("name", Message.String "n") ] in
  let messages =
    [
      user_msg "m1" "hello" None;
      user_msg "m2" "  " None;
      user_msg "m3" "" (Some [ img1; img2; img3 ]);
      user_msg "m4" "with imgs" (Some [ img1; img_dup; img3; img_nomention_dup; not_img; no_uri ]);
      skill_msg "m5" "review" "skill text";
      shell_msg "m6" "ls -la" "exited" (Some 0.) (Some "out\n");
      shell_msg "m7" "false" "exited" (Some 3.) (Some "  err out  ");
      shell_msg "m8" "sleep" "running" None None;
      shell_msg "m9" "kill" "killed" None (Some "");
      shell_msg "m10" "x" "exited" None None;
      compaction_msg "m11" (Message.Compaction_running { summary = "" });
      compaction_msg "m12"
        (Message.Compaction_completed
           {
             model = None;
             credentialID = None;
             native_messages = None;
             native_extra = [];
             summary = "sum text";
             cost = None;
             tokens = None;
           });
      compaction_msg "m13"
        (Message.Compaction_failed
           { error = err "aborted" "stop"; cost = None; tokens = None });
      compaction_msg "m14"
        (Message.Compaction_failed
           { error = err "boom" "it broke"; cost = None; tokens = None });
      assistant_msg "m15" [ text_part "answer" ] None;
      assistant_msg "m16"
        [ reasoning_part "thinking hard"; text_part "ans"; tool_part "bash" ]
        None;
      assistant_msg "m17"
        [ reasoning_part "Thinking: already"; text_part "" ]
        (Some (err "provider.x" "failed hard"));
      assistant_msg "m18" [ reasoning_part "  " ] None;
      system_msg "m19" "sys note";
      Message.Synthetic { base = base "m20"; text = "syn"; description = None };
      Message.Idle { base = base "m21"; outcome = "done"; error = None };
    ]
  in
  List.iteri
    (fun i message ->
      out_raw (Printf.sprintf "entries[%d]" i)
        (entries_s (Mini.entries_of_message opts message));
      out_raw (Printf.sprintf "entries_tools[%d]" i)
        (entries_s (Mini.entries_of_message opts_tools message));
      out_raw (Printf.sprintf "entries_quiet[%d]" i)
        (entries_s (Mini.entries_of_message opts_quiet message));
      let entry = Mini.entry_of_message message in
      out_raw (Printf.sprintf "entry_of[%d]" i)
        (kind_s entry.kind ^ ":" ^ esc entry.text);
      out_raw (Printf.sprintf "replayed[%d]" i)
        (bool_s (Mini.replayed_type (Message.type_name message))))
    messages;
  out_raw "image_entries_none" (entries_s (Mini.user_image_entries None));
  out_raw "image_entries_empty" (entries_s (Mini.user_image_entries (Some [])));
  (* replay + history over a session *)
  let history_messages =
    [
      user_msg "h1" "first" None;
      assistant_msg "h2" [ text_part "reply1" ] None;
      system_msg "h3" "sys";
      user_msg "h4" "first" None;
      user_msg "h5" "first" None;
      user_msg "h6" "" (Some [ img1 ]);
      user_msg "h7" "  " None;
      shell_msg "h8" "ls" "exited" (Some 0.) None;
      skill_msg "h9" "sk" "t";
      assistant_msg "h10" [ text_part "reply2" ] None;
    ]
  in
  let session = make_session "ses_hist" history_messages in
  out_raw "replay_all" (entries_s (Mini.replay_entries opts session));
  out_raw "replay_limit2"
    (entries_s (Mini.replay_entries { opts with replay_limit = Some 2 } session));
  out_raw "replay_off"
    (entries_s (Mini.replay_entries { opts with replay = false } session));
  out_raw "replay_tools"
    (entries_s (Mini.replay_entries opts_tools session));
  out_raw "prompt_history"
    (String.concat ";" (List.map esc (Mini.prompt_history_of_session session)));
  let empty_session = make_session "ses_empty" [] in
  out_raw "prompt_history_empty"
    (String.concat ";" (List.map esc (Mini.prompt_history_of_session empty_session)));
  out_raw "replay_empty" (entries_s (Mini.replay_entries opts empty_session));
  (* create *)
  let created = Mini.create session in
  out_raw "create_default" (state_s created);
  let created2 =
    Mini.create
      ~options:
        {
          opts with
          model = Some "prov/model#var";
          agent = Some "plan";
          replay_limit = Some 1;
        }
      session
  in
  out_raw "create_model" (state_s created2);
  let created3 =
    Mini.create ~options:{ opts with model = Some "bad model" } empty_session
  in
  out_raw "create_bad_model" (state_s created3);
  let resized =
    Mini.replay_on_resize
      { created with options = { opts with replay_limit = Some 2 } }
  in
  out_raw "replay_on_resize" (entries_s resized.entries);
  let resized_off =
    Mini.replay_on_resize
      { created with options = { opts with replay = false } }
  in
  out_raw "replay_on_resize_off" (entries_s resized_off.entries)

let render_state () =
  let session =
    make_session "ses_render"
      [
        user_msg "r1" "hello there" None;
        assistant_msg "r2" [ text_part "hi! how can I help?" ] None;
      ]
  in
  let options =
    {
      Mini.default_options with
      directory = "/home/user/project";
      version = "1.2.3";
      model = Some "opencode/big-pickle";
      agent = Some "build";
    }
  in
  Mini.create ~options session

let render_cases () =
  let st = render_state () in
  let mono_st = { st with options = { st.options with mono = true } } in
  lines_out "entry_splash" (Mini.entry_splash_lines ~width:60 st);
  lines_out "entry_splash_mono" (Mini.entry_splash_lines ~width:60 mono_st);
  lines_out "entry_splash_off"
    (Mini.entry_splash_lines ~width:60
       { st with options = { st.options with splash_show = false } });
  lines_out "entry_splash_narrow" (Mini.entry_splash_lines ~width:18 st);
  let entries =
    [
      { Mini.kind = Mini.User; text = "hello world this is a long user message that wraps" };
      { Mini.kind = Mini.User; text = "  " };
      { Mini.kind = Mini.Assistant; text = "line one\nline two\n\nline four" };
      { Mini.kind = Mini.Reasoning; text = "Thinking: [REDACTED] secret [REDACTED]end" };
      { Mini.kind = Mini.Reasoning; text = "[REDACTED]" };
      { Mini.kind = Mini.System; text = "  trimmed system  " };
      { Mini.kind = Mini.Summary; text = " summary " };
      { Mini.kind = Mini.Tool; text = "bash" };
      { Mini.kind = Mini.Error_entry; text = "it broke\r\nbadly" };
      { Mini.kind = Mini.Assistant; text = "" };
    ]
  in
  List.iteri
    (fun i entry ->
      lines_out (Printf.sprintf "entry_lines[%d]" i)
        (Mini.entry_lines ~width:24 ~mono:false entry);
      lines_out (Printf.sprintf "entry_lines_mono[%d]" i)
        (Mini.entry_lines ~width:24 ~mono:true entry))
    entries;
  lines_out "scrollback" (Mini.scrollback_lines ~width:40 st);
  out "placeholder_first" (Mini.placeholder_text { st with first = true });
  out "placeholder_first_mono"
    (Mini.placeholder_text { mono_st with first = true });
  out "placeholder_not_first" (Mini.placeholder_text st);
  out "placeholder_shell"
    (Mini.placeholder_text { st with mode = Mini.Shell; first = true });
  out_raw "prompt_padding"
    (String.concat ","
       (List.map
          (fun h -> string_of_int (Mini.prompt_padding ~height:h))
          [ 0; 10; 17; 18; 24; 100 ]));
  lines_out "prompt_empty" (Mini.prompt_lines ~width:40 ~height:24 { st with first = true });
  lines_out "prompt_empty_short" (Mini.prompt_lines ~width:40 ~height:10 { st with first = true });
  lines_out "prompt_text"
    (Mini.prompt_lines ~width:20 ~height:24
       { st with input = "hello world this wraps around"; cursor = 5 });
  lines_out "prompt_multiline"
    (Mini.prompt_lines ~width:30 ~height:24
       { st with input = "one\ntwo\nthree\nfour\nfive\nsix\nseven"; cursor = 0 });
  lines_out "prompt_mono"
    (Mini.prompt_lines ~width:30 ~height:24 { mono_st with input = "ls" });
  let cursor_cases =
    [
      ("", 0, 40, 24);
      ("hello", 5, 40, 24);
      ("hello world wrap", 8, 12, 24);
      ("one\ntwo\nthree", 9, 30, 10);
      (String.make 100 'a', 100, 20, 24);
      ("hello", 0, 40, 10);
    ]
  in
  List.iteri
    (fun i (input, cursor, width, height) ->
      let row, col =
        Mini.prompt_cursor ~width ~height { st with input; cursor }
      in
      out_raw (Printf.sprintf "prompt_cursor[%d]" i)
        (Printf.sprintf "%d,%d" row col))
    cursor_cases;
  let status_states =
    [
      st;
      { st with exit_armed = true };
      { st with phase = Mini.Running; interrupt_armed = true };
      { st with notice = "  heads up " };
      { st with options = { st.options with footer_show = false } };
      { st with options = { st.options with footer_show = false }; mode = Mini.Shell };
      { st with phase = Mini.Running };
      { st with status = " working " };
      { st with mode = Mini.Shell };
      { st with agent = "plan"; variant = Some "high" };
      { st with model = ""; provider = "" };
    ]
  in
  List.iteri
    (fun i s ->
      out (Printf.sprintf "status_text[%d]" i) (Mini.status_text s);
      out (Printf.sprintf "statusline60[%d]" i) (Mini.statusline ~width:60 s);
      out (Printf.sprintf "statusline24[%d]" i) (Mini.statusline ~width:24 s);
      out (Printf.sprintf "statusline_mono[%d]" i)
        (Mini.statusline ~width:60 { s with options = { s.options with mono = true } }))
    status_states;
  lines_out "footer" (Mini.footer_lines ~width:40 ~height:24 st);
  lines_out "render_lines" (Mini.render_lines ~width:40 ~height:12 st);
  lines_out "render_lines_small" (Mini.render_lines ~width:20 ~height:5 st);
  lines_out "render_lines_tiny" (Mini.render_lines ~width:0 ~height:0 st);
  out "render" (Mini.render ~width:40 ~height:8 st);
  (* exit splash *)
  let titled =
    let session = make_session "ses_exit" [ user_msg "e1" "do the thing" None ] in
    session.Session.title <- Some "My Session Title";
    Mini.create ~options:st.options session
  in
  lines_out "exit_splash" (Mini.exit_splash_lines ~width:70 titled);
  lines_out "exit_splash_mono"
    (Mini.exit_splash_lines ~width:70
       { titled with options = { titled.options with mono = true } });
  lines_out "exit_splash_narrow" (Mini.exit_splash_lines ~width:24 titled);
  let untitled =
    Mini.create ~options:st.options
      (make_session "ses_exit2" [ user_msg "e2" "history title here" None ])
  in
  lines_out "exit_splash_history" (Mini.exit_splash_lines ~width:70 untitled);
  let blank =
    Mini.create ~options:st.options (make_session "ses_exit3" [])
  in
  lines_out "exit_splash_blank" (Mini.exit_splash_lines ~width:70 blank)

let step_cases () =
  let session = make_session "ses_step" [] in
  let st0 = Mini.create session in
  (* typing + editing sequence *)
  let st = st0 in
  let st = step_out "step_type_h" st (Mini.Char "h") in
  let st = step_out "step_type_i" st (Mini.Char "i") in
  let st = step_out "step_bang_mid" st (Mini.Char "!") in
  let st = step_out "step_left" st Mini.Left in
  let st = step_out "step_insert_x" st (Mini.Char "x") in
  let st = step_out "step_backspace" st Mini.Backspace in
  let st = step_out "step_delete" st Mini.Delete in
  let st = step_out "step_home" st Mini.Home in
  let st = step_out "step_ctrl_e" st Mini.Ctrl_e in
  let st = step_out "step_ctrl_a" st Mini.Ctrl_a in
  let st = step_out "step_ctrl_k" st Mini.Ctrl_k in
  let st = step_out "step_type_words" st (Mini.Paste "hello brave new world") in
  let st = step_out "step_word_left" st Mini.Word_left in
  let st = step_out "step_word_left2" st Mini.Word_left in
  let st = step_out "step_word_right" st Mini.Word_right in
  let st = step_out "step_ctrl_w" st Mini.Ctrl_w in
  let st = step_out "step_ctrl_u" st Mini.Ctrl_u in
  let st = step_out "step_newline" st Mini.Newline in
  let st = step_out "step_tab" st Mini.Tab in
  let st = step_out "step_ctrl_x" st Mini.Ctrl_x in
  let st = step_out "step_ctrl_l" st Mini.Ctrl_l in
  let st = step_out "step_ctrl_p" st Mini.Ctrl_p in
  let st = step_out "step_ctrl_t" st Mini.Ctrl_t in
  let st = step_out "step_shift_tab" st Mini.Shift_tab in
  let st = step_out "step_other" st Mini.Other in
  let st = step_out "step_ctrl_d_empty" st Mini.Ctrl_d in
  ignore st;
  (* shell mode via ! *)
  let st = step_out "shell_bang" st0 (Mini.Char "!") in
  let st = step_out "shell_type" st (Mini.Paste "ls -la") in
  let st = step_out "shell_submit" st Mini.Enter in
  let st = step_out "shell_bang2" st (Mini.Char "!") in
  let st = step_out "shell_backspace_exit" st Mini.Backspace in
  let st = step_out "shell_bang3" st (Mini.Char "!") in
  let st = step_out "shell_escape" st Mini.Escape in
  ignore st;
  (* submit variants *)
  let submit_case name input =
    let fresh = Mini.create (make_session "ses_step" []) in
    let st = { fresh with input; cursor = String.length input } in
    ignore (step_out name st Mini.Enter)
  in
  submit_case "submit_empty" "";
  submit_case "submit_blank" "   ";
  submit_case "submit_exit" "/exit";
  submit_case "submit_quit" " :q ";
  submit_case "submit_settings" "/settings";
  submit_case "submit_editor" "/editor";
  submit_case "submit_new" "/new";
  submit_case "submit_compact" "/compact";
  submit_case "submit_goal" "/goal ship it";
  submit_case "submit_normal" "hello model";
  let running = { st0 with phase = Mini.Running } in
  ignore (step_out "submit_empty_running" running Mini.Enter);
  (* direct submit with ids *)
  let st =
    { (Mini.create (make_session "ses_step" [])) with
      input = "direct prompt"; cursor = 13 }
  in
  let next, action =
    Mini.submit ~message_id:"msg_direct" ~admitted_at:4242L st
  in
  out_raw "submit_direct" (action_s action ^ " " ^ state_s next);
  (* ctrl+c / escape arming *)
  let st = { st0 with input = "draft"; cursor = 5 } in
  let st = step_out "ctrlc_clears" st Mini.Ctrl_c in
  let st = step_out "ctrlc_arm" st Mini.Ctrl_c in
  let st = step_out "ctrlc_exit" st Mini.Ctrl_c in
  ignore st;
  let st = { st0 with phase = Mini.Running } in
  let st = step_out "esc_arm" st Mini.Escape in
  let st = step_out "esc_interrupt" st Mini.Escape in
  let st = step_out "esc_idle" { st0 with exit_armed = true } Mini.Escape in
  ignore st;
  ignore (step_out "eof" st0 Mini.Eof);
  (* history navigation *)
  let hist_session =
    make_session "ses_histnav"
      [
        user_msg "hn1" "first prompt" None;
        user_msg "hn2" "second prompt" None;
        user_msg "hn3" "third" None;
      ]
  in
  let st = Mini.create hist_session in
  let st = step_out "hist_up1" st Mini.Up in
  let st = step_out "hist_up2" st Mini.Up in
  let st = step_out "hist_up3" st Mini.Up in
  let st = step_out "hist_up4" st Mini.Up in
  let st = step_out "hist_down_end" st Mini.End in
  let st = step_out "hist_down1" st Mini.Down in
  let st = step_out "hist_down2" st Mini.Down in
  let st = step_out "hist_down3" st Mini.Down in
  let st = step_out "hist_down4" st Mini.Down in
  ignore st;
  let st = { (Mini.create hist_session) with input = "draft text"; cursor = 0 } in
  let st = step_out "hist_draft_up" st Mini.Up in
  let st = step_out "hist_draft_end" st Mini.End in
  let st = step_out "hist_draft_down" st Mini.Down in
  ignore st;
  (* push_history dedupe + cap via submits *)
  let st = st0 in
  let st =
    List.fold_left
      (fun st i ->
        let input = Printf.sprintf "prompt %d" (i mod 3) in
        fst (Mini.submit { st with input; cursor = String.length input }))
      st
      [ 0; 1; 2; 2; 1; 0 ]
  in
  out_raw "history_dedupe" (state_s st)

let attach_cases () =
  let fresh () = Mini.create (make_session "ses_attach" []) in
  let st = fresh () in
  let st =
    Mini.attach_file st ~uri:"data:image/png;base64,UE5HREFUQQ=="
      ~name:(Some "a.png") ~path:(Some "/work/img/a.png")
  in
  out_raw "attach_image" (state_s st);
  let st =
    Mini.attach_file st ~uri:"data:image/png;base64,UE5HREFUQQ=="
      ~name:(Some "a.png") ~path:(Some "/work/img/a.png")
  in
  out_raw "attach_image_again" (state_s st);
  let st =
    Mini.attach_file st ~uri:"data:application/pdf;base64,UERG"
      ~name:(Some "doc.pdf") ~path:(Some "/work/doc.pdf")
  in
  out_raw "attach_pdf" (state_s st);
  let st2 =
    Mini.attach_file (fresh ()) ~uri:"https://example.com/x.png"
      ~name:(Some "x.png") ~path:None
  in
  out_raw "attach_unsupported" (state_s st2);
  let st3 =
    Mini.attach_file (fresh ()) ~uri:"file:///work/clip.mp4"
      ~name:(Some "clip.mp4") ~path:(Some "/work/clip.mp4")
  in
  out_raw "attach_video" (state_s st3);
  out_raw "attachment_label"
    (opt_s (Mini.attachment_label st "data:image/png;base64,ZZZ" (Some "b.png")));
  (* sync_attachments *)
  let chips = st.attachments in
  out_raw "sync_kept"
    (String.concat ";" (List.map chip_s (Mini.sync_attachments st.input chips)));
  out_raw "sync_edited_away"
    (String.concat ";" (List.map chip_s (Mini.sync_attachments "hello" chips)));
  out_raw "sync_shifted"
    (String.concat ";"
       (List.map chip_s (Mini.sync_attachments ("xx " ^ st.input) chips)));
  (* submit with attachment: files_json payload + image entry *)
  let st = { st with input = st.input ^ "look at this"; cursor = 0 } in
  let next, action = Mini.submit ~message_id:"msg_attach" ~admitted_at:99L st in
  out_raw "submit_attach" (action_s action ^ " " ^ state_s next);
  (* paste_text: scripted resolve *)
  Prompt_attach.scripted_resolve :=
    [
      ( "/work/img/a.png",
        Some
          [
            Prompt_attach.File_data
              {
                uri = "data:image/png;base64,UE5HREFUQQ==";
                filename = "a.png";
                path = "/work/img/a.png";
              };
          ] );
      ( "/work/img/b.svg",
        Some
          [
            Prompt_attach.Svg_text
              { content = "<svg>hi</svg>"; filename = "b.svg" };
          ] );
      ( "/work/img/a.png /work/img/b.svg",
        Some
          [
            Prompt_attach.File_data
              {
                uri = "data:image/png;base64,UE5HREFUQQ==";
                filename = "a.png";
                path = "/work/img/a.png";
              };
            Prompt_attach.Svg_text
              { content = "<svg>hi</svg>"; filename = "b.svg" };
          ] );
    ];
  let st = Mini.paste_text (fresh ()) "/work/img/a.png" in
  out_raw "paste_file" (state_s st);
  let st = Mini.paste_text (fresh ()) "/work/img/b.svg" in
  out_raw "paste_svg" (state_s st);
  let st = Mini.paste_text (fresh ()) "/work/img/a.png /work/img/b.svg" in
  out_raw "paste_multi" (state_s st);
  let st = Mini.paste_text (fresh ()) "just some words" in
  out_raw "paste_text_plain" (state_s st);
  let st = Mini.paste_text (fresh ()) "line1\r\nline2" in
  out_raw "paste_crlf" (state_s st);
  let st = Mini.paste_text (fresh ()) "" in
  out_raw "paste_empty" (state_s st);
  let shell_st = { (fresh ()) with mode = Mini.Shell } in
  let st = Mini.paste_text shell_st "/work/img/a.png" in
  out_raw "paste_shell" (state_s st);
  (* paste_clipboard *)
  Prompt_attach.scripted_clipboard :=
    Some (Prompt_attach.Image ("image/png", "iVBORw0KGgo="));
  let st = Mini.paste_clipboard (fresh ()) in
  out_raw "clipboard_image" (state_s st);
  let st = Mini.paste_clipboard shell_st in
  out_raw "clipboard_image_shell" (state_s st);
  Prompt_attach.scripted_clipboard := Some (Prompt_attach.Text "clip text");
  let st = Mini.paste_clipboard (fresh ()) in
  out_raw "clipboard_text" (state_s st);
  Prompt_attach.scripted_clipboard := None;
  let st = Mini.paste_clipboard (fresh ()) in
  out_raw "clipboard_none" (state_s st);
  (* empty paste step reads clipboard *)
  Prompt_attach.scripted_clipboard :=
    Some (Prompt_attach.Image ("image/png", "iVBORw0KGgo="));
  ignore (step_out "step_empty_paste_clip" (fresh ()) (Mini.Paste ""));
  Prompt_attach.scripted_clipboard := None;
  ignore (step_out "step_paste_text" (fresh ()) (Mini.Paste "pasted words"))

let decoder_cases () =
  let chunks =
    [
      "hello";
      "a\027[Ab";
      "\027[A\027[B\027[C\027[D\027[H\027[F\027[Z";
      "\027[1;5C\027[1;5D\027[1;2C";
      "\027[3~\027[5~\027[6~\027[2~\027[7~\027[8~";
      "\027[27;5;97~\027[27;2;13~\027[27;5;13~";
      "\027[97;5u\027[13u\027[13;2u\027[9u\027[9;2u\027[27u\027[127u\027[65u";
      "\027OA\027OB\027OC\027OD\027OH\027OF\027OP";
      "\027\r\027\n";
      "\027x\027\027";
      "\001\003\004\005\009\010\011\012\013\016\020\021\023\024\008\127";
      "\002\031";
      "\027[200~pasted\ntext\027[201~after";
      "\027[200~unterminated";
      "\027";
      "\027[";
      "\027[1;";
      "\xe4\xb8\xad\xe6\x96\x87";
      "\xc3";
      "\xc3x";
      "\xff";
      "a\xe2\x82";
      "";
    ]
  in
  List.iteri
    (fun i chunk ->
      out_raw (Printf.sprintf "decode[%d]" i) (keys_s (Mini.decode_keys chunk)))
    chunks;
  (* streaming feed/flush *)
  let decoder = Mini.create_decoder () in
  out_raw "feed1" (keys_s (Mini.feed_decoder decoder "ab\027["));
  out_raw "feed2" (keys_s (Mini.feed_decoder decoder "Acd"));
  out_raw "feed3" (keys_s (Mini.feed_decoder decoder "\027"));
  out_raw "flush1" (keys_s (Mini.flush_decoder decoder));
  out_raw "feed4" (keys_s (Mini.feed_decoder decoder "\027[200~part"));
  out_raw "feed5" (keys_s (Mini.feed_decoder decoder "ial\027[201~x"));
  out_raw "flush2" (keys_s (Mini.flush_decoder decoder));
  out_raw "feed6" (keys_s (Mini.feed_decoder decoder "\xe4\xb8"));
  out_raw "feed7" (keys_s (Mini.feed_decoder decoder "\xad"));
  out_raw "flush3" (keys_s (Mini.flush_decoder decoder))

let read_key_cases () =
  let pipe_with data =
    let read_fd, write_fd = Unix.pipe () in
    if data <> "" then
      ignore (Unix.write write_fd (Bytes.of_string data) 0 (String.length data));
    (read_fd, write_fd)
  in
  (* queued keys from one chunk *)
  let read_fd, write_fd = pipe_with "ab\027[A" in
  out_raw "readkey1"
    (match Mini.read_key_timeout read_fd (Some 1.0) with
     | Some k -> key_s k
     | None -> "none");
  out_raw "readkey2"
    (match Mini.read_key_timeout read_fd (Some 1.0) with
     | Some k -> key_s k
     | None -> "none");
  out_raw "readkey3" (key_s (Mini.read_key read_fd));
  Unix.close write_fd;
  out_raw "readkey_eof"
    (match Mini.read_key_timeout read_fd (Some 1.0) with
     | Some k -> key_s k
     | None -> "none");
  Unix.close read_fd;
  (* timeout with no data *)
  let read_fd, write_fd = pipe_with "" in
  out_raw "readkey_timeout"
    (match Mini.read_key_timeout read_fd (Some 0.05) with
     | Some k -> key_s k
     | None -> "none");
  (* partial sequence then EOF: flush + Eof *)
  ignore (Unix.write write_fd (Bytes.of_string "\027") 0 1);
  Unix.close write_fd;
  out_raw "readkey_partial1"
    (match Mini.read_key_timeout read_fd (Some 1.0) with
     | Some k -> key_s k
     | None -> "none");
  out_raw "readkey_partial2"
    (match Mini.read_key_timeout read_fd (Some 1.0) with
     | Some k -> key_s k
     | None -> "none");
  Unix.close read_fd;
  (* lone ESC idle flush *)
  let read_fd, write_fd = pipe_with "\027" in
  out_raw "readkey_esc_idle"
    (match Mini.read_key_timeout read_fd (Some 2.0) with
     | Some k -> key_s k
     | None -> "none");
  Unix.close write_fd;
  Unix.close read_fd;
  out_raw "terminal_size"
    (let w, h = Mini.terminal_size () in Printf.sprintf "%d,%d" w h)

let run_cases () =
  let session = make_session "ses_run" [] in
  let code, stderr =
    capture_stderr (fun () ->
        Mini.run
          ~options:{ Mini.default_options with replay_limit = Some 0 }
          session)
  in
  out_raw "run_validate_code" (string_of_int code);
  out "run_validate_stderr" stderr;
  (* stdout is redirected to a file by the runner: not a TTY *)
  let code, stderr = capture_stderr (fun () -> Mini.run session) in
  out_raw "run_notty_code" (string_of_int code);
  out "run_notty_stderr" stderr;
  out "read_all_stdin_note" "covered-by-merge-input";
  let code, stderr = capture_stderr (fun () -> Mini.fail "boom message") in
  out_raw "fail_code" (string_of_int code);
  out "fail_stderr" stderr

let nocolor_cases () =
  let st = render_state () in
  lines_out "nocolor_entry_splash" (Mini.entry_splash_lines ~width:60 st);
  lines_out "nocolor_scrollback" (Mini.scrollback_lines ~width:40 st);
  out "nocolor_statusline" (Mini.statusline ~width:60 st);
  lines_out "nocolor_prompt"
    (Mini.prompt_lines ~width:40 ~height:24 { st with input = "hi" });
  lines_out "nocolor_entry"
    (Mini.entry_lines ~width:24 ~mono:false
       { Mini.kind = Mini.Error_entry; text = "bad" });
  let titled =
    let session = make_session "ses_exit" [ user_msg "e1" "do the thing" None ] in
    session.Session.title <- Some "My Session Title";
    Mini.create ~options:st.options session
  in
  lines_out "nocolor_exit_splash" (Mini.exit_splash_lines ~width:70 titled)

let () =
  match Sys.argv with
  | [| _; "nocolor" |] -> nocolor_cases ()
  | _ ->
      config_cases ();
      label_cases ();
      message_cases ();
      render_cases ();
      step_cases ();
      attach_cases ();
      decoder_cases ();
      read_key_cases ();
      run_cases ()
