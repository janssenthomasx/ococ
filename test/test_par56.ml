open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec loop index =
    index + len <= String.length haystack
    && (String.sub haystack index len = needle || loop (index + 1))
  in
  loop 0

let () =
  (* --- run headless validation (run.ts order) --- *)
  let worktree_continue =
    {
      Run_cmd.default_options with
      Run_cmd.worktree = Some Run_cmd.Unnamed;
      continue_ = true;
      message = [ "hi" ];
    }
  in
  check "run worktree+continue rejected"
    (Run_cmd.validate worktree_continue
     = Error
         "--worktree starts a new session and cannot be combined with \
          --continue or --session");
  let worktree_session =
    {
      Run_cmd.default_options with
      Run_cmd.worktree = Some (Run_cmd.Named "x");
      session = Some "ses_abc";
      message = [ "hi" ];
    }
  in
  check "run worktree+session rejected"
    (match Run_cmd.validate worktree_session with
     | Error message -> contains message "--worktree starts a new session"
     | Ok () -> false);
  (* fork validation precedes worktree combination (run.ts:59-61) *)
  let fork_worktree =
    {
      Run_cmd.default_options with
      Run_cmd.fork = true;
      worktree = Some Run_cmd.Unnamed;
      message = [ "hi" ];
    }
  in
  check "run fork checked first"
    (Run_cmd.validate fork_worktree
     = Error "--fork requires --continue or --session");
  (* reportRunError json shape for preflight/worktree failures *)
  let out = ref [] in
  let sink =
    {
      Run_cmd.stdout = (fun text -> out := text :: !out);
      stderr = (fun _ -> ());
      is_tty = false;
    }
  in
  Run_cmd.report_error ~sink ~format:Run_cmd.Json
    "--worktree starts a new session and cannot be combined with \
     --continue or --session";
  check "run json error shape"
    (match !out with
     | [ line ] ->
         contains line "\"type\":\"error\""
         && contains line "\"sessionID\":\"\""
         && contains line "\"type\":\"unknown\""
     | _ -> false);

  (* --- mini shell / slash local actions --- *)
  let session = Session.create_new () in
  let mini = Mini.create session in
  let shell_state =
    {
      mini with
      Mini.mode = Mini.Shell;
      input = "git status";
      cursor = String.length "git status";
    }
  in
  let after_shell, shell_action = Mini.submit shell_state in
  check "mini shell action" (shell_action = Mini.Shell_submit "git status");
  check "mini shell not a user message" (Session.history session = []);
  check "mini shell scrollback dollar entry"
    (List.exists
       (fun (entry : Mini.entry) -> entry.text = "$ git status")
       after_shell.Mini.entries);
  check "mini shell returns to normal" (after_shell.Mini.mode = Mini.Normal);

  let live = Mini_live.create (Session.create_new ()) in
  let live_settings, settings_action =
    Mini_live.submit_text live "/settings"
  in
  check "mini /settings local" (settings_action = Mini_live.Settings);
  check "mini /settings not queued"
    (live_settings.Mini_live.queue.Mini_service.active = None
     && live_settings.Mini_live.queue.Mini_service.queued = []);
  let live_editor, editor_action = Mini_live.submit_text live "/editor" in
  check "mini /editor local" (editor_action = Mini_live.Editor);
  check "mini /editor not queued"
    (live_editor.Mini_live.queue.Mini_service.active = None
     && live_editor.Mini_live.queue.Mini_service.queued = []);

  (* ctrl+d is input.delete only, never exit (keybind.ts) *)
  let empty = Mini.create (Session.create_new ()) in
  let _after, ctrl_d_action = Mini.step empty Mini.Ctrl_d in
  check "mini ctrl+d does not exit" (ctrl_d_action = Mini.Continue);
  check "mini demo default off" (not Mini.default_options.Mini.demo);

  (* --- acp headless protocol surface --- *)
  let catalog () =
    {
      Acp.models = [];
      modes = [];
      default_model = None;
      default_mode = None;
      commands = [];
      skills = [];
    }
  in
  let turn ~session_id:_ ~prompt:_ ~emit:_ =
    Ok (Acp.prompt_response ~terminal:Acp.Succeeded ())
  in
  let server = Acp.create_server ~turn ~catalog () in
  let rpc line =
    Acp.handle_line server line |> List.map Json.to_string
    |> String.concat "\n"
  in
  let parse_error = rpc "not json" in
  check "acp parse error shape"
    (contains parse_error "\"code\":-32700"
     && contains parse_error "\"id\":null");
  let blank = rpc "   " in
  check "acp blank line ignored" (blank = "");
  let steering =
    rpc
      {|{"jsonrpc":"2.0","id":9,"method":"_session/steering","params":{"sessionId":"ses_nope","prompt":[]}}|}
  in
  check "acp steering method registered"
    (not (contains steering "Method not found"));
  let cancel_notification =
    rpc
      {|{"jsonrpc":"2.0","method":"session/cancel","params":{"sessionId":"ses_nope"}}|}
  in
  check "acp cancel notification silent" (cancel_notification = "");
  (* --auto/--yolo are independent flags, ORed (handlers/run.ts) *)
  (match Run_cmd.parse [ "--auto"; "--yolo"; "hi" ] with
   | Ok options -> check "run auto+yolo" options.Run_cmd.auto
   | Error message -> failwith ("run auto+yolo parse: " ^ message));
  (* -s '' is falsy for the fork requirement (session-target.ts) *)
  check "run fork empty session"
    (Run_cmd.validate
       {
         Run_cmd.default_options with
         Run_cmd.fork = true;
         session = Some "";
         message = [ "hi" ];
       }
     = Error "--fork requires --continue or --session");
  (* attach sends available_commands_update only (sessions.ts) *)
  let created =
    rpc
      {|{"jsonrpc":"2.0","id":10,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|}
  in
  check "acp attach available commands"
    (contains created "available_commands_update");
  check "acp attach no config update"
    (not (contains created "config_option_update"));
  print_endline "test_par56 ok"
