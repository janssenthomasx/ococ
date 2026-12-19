open Ocaml_opencode_lib
module S = Mini_service

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let info id directory updated =
  {
    S.id;
    title = Some ("title " ^ id);
    directory;
    parent_id = None;
    archived = false;
    agent = Some "plan";
    model = Some (Model_ref.make ~provider_id:"anthropic" ~model_id:"claude" ());
    time_updated = updated;
  }

let () =
  (* session target: explicit resume/fork, missing id, continue *)
  let sessions = [ info "ses_a" "/work" 10L; info "ses_b" "/work" 20L ] in
  let target =
    Result.get_ok
      (S.resolve_target ~sessions ~directory:"/work" ~session_id:"ses_a" ())
  in
  assert (target.session_id = Some "ses_a" && target.resume);
  assert (target.agent = Some "plan");
  assert (
    match target.model with
    | Some ref -> ref.provider_id = "anthropic"
    | None -> false);
  let forked =
    Result.get_ok
      (S.resolve_target ~sessions ~directory:"/work" ~session_id:"ses_a"
         ~fork:true ~agent:"build" ())
  in
  assert (forked.fork_from = Some "ses_a" && forked.agent = Some "build");
  assert (
    S.resolve_target ~sessions ~directory:"/work" ~session_id:"ses_x"
      ~fork:true ()
    = Error "Session not found");
  let created =
    Result.get_ok
      (S.resolve_target ~sessions ~directory:"/work" ~session_id:"ses_x" ())
  in
  assert (created.session_id = None && created.create_id = Some "ses_x");
  assert (not created.resume);
  let continued =
    Result.get_ok
      (S.resolve_target ~sessions ~directory:"/work" ~continue_:true ())
  in
  assert (continued.session_id = Some "ses_b");
  let fresh =
    Result.get_ok
      (S.resolve_target ~sessions ~directory:"/elsewhere" ~continue_:true ())
  in
  assert (fresh.session_id = None && fresh.create_id = None);
  (* replay data *)
  let session = Session.create "ses_replay" in
  Session.add_user session "hello";
  Session.add_assistant session "hi";
  Session.add_user session "hello";
  let replay = S.replay_data ~options:Mini.default_options session in
  assert (not replay.first);
  assert (List.length replay.entries = 3);
  assert (replay.history = [ "hello" ]);
  let no_replay =
    S.replay_data
      ~options:{ Mini.default_options with replay = false }
      session
  in
  assert (no_replay.entries = []);
  (* queued prompts *)
  let idle = S.empty_queue in
  assert (S.submit_decision idle (S.prompt "") = S.Ignore);
  assert (S.submit_decision idle (S.prompt "/exit") = S.Close);
  assert (S.submit_decision idle (S.prompt "hi") = S.Enqueue);
  let running = { idle with active = Some (S.prompt "turn") } in
  assert (S.submit_decision running (S.prompt "next") = S.Admit S.Steer);
  assert (
    S.submit_decision running (S.prompt ~delivery:S.Steer "next")
    = S.Admit S.Steer);
  assert (S.submit_decision running (S.prompt "/compact") = S.Enqueue);
  assert (S.submit_decision running (S.prompt ~shell:true "ls") = S.Enqueue);
  assert (
    S.submit_decision running (S.prompt ~skill_command:true "x") = S.Enqueue);
  let shell_running = { idle with active = Some (S.prompt ~shell:true "ls") } in
  assert (S.submit_decision shell_running (S.prompt "hi") = S.Enqueue);
  let queued_local =
    { running with queued = [ S.prompt "/new" ] }
  in
  assert (S.submit_decision queued_local (S.prompt "hi") = S.Enqueue);
  assert (not (S.can_queue (S.prompt ~shell:true "ls")));
  assert (not (S.can_queue (S.prompt "/settings")));
  assert (S.can_queue (S.prompt "hi"));
  assert (S.cannot_queue_status = "this prompt cannot be queued");
  let state, decision = S.submit idle (S.prompt "/new") in
  assert (decision = S.Enqueue);
  let state, drained = S.drain_next state in
  assert (
    match drained with
    | Some (prompt, status) ->
        prompt.text = "/new" && status = "starting new session"
    | None -> false);
  assert (state.active <> None);
  let closed, abort = S.close_queue state in
  assert (closed.closed && not abort && closed.queued = []);
  let _, abort_shell = S.close_queue shell_running in
  assert abort_shell;
  let pending =
    [
      { S.message_id = "msg_1"; text = "a"; delivery = S.Queue; admitted_at = 1L; files = [] };
      { S.message_id = "msg_2"; text = "b"; delivery = S.Queue; admitted_at = 2L; files = [] };
    ]
  in
  assert (S.pending_label pending = Some "2 pending");
  assert (S.pending_label [] = None);
  let steered = S.queued_action pending S.Steer_prompt "msg_1" in
  assert ((List.hd steered).delivery = S.Steer);
  assert (List.length (S.queued_action pending S.Cancel_prompt "msg_1") = 1);
  (* permission footer *)
  let request =
    Permission.make_request ~id:"per_1" ~session_id:"ses_a" ~action:"edit"
      ~resources:[ "src/main.ml" ] ~save:[ "*" ] ()
  in
  let perm = S.permission_create request in
  assert (perm.stage = S.Permission && perm.selected = S.Once);
  assert (S.permission_label S.Once = "Allow once");
  assert (S.permission_label S.Always_option = "Always allow");
  assert (
    S.permission_always_lines ~action:"edit" ~save:[ "*" ]
    = [ "This will always allow edit for this project." ]);
  assert (
    S.permission_always_lines ~action:"edit" ~save:[ "src/*" ]
    = [
        "This will always allow the following patterns for this project.";
        "- src/*";
      ]);
  assert ((S.permission_shift perm 1).selected = S.Always_option);
  assert ((S.permission_shift perm (-1)).selected = S.Reject_option);
  let perm_always, reply = S.permission_run perm S.Always_option in
  assert (reply = None && perm_always.stage = S.Always);
  let _, reply = S.permission_run perm_always S.Confirm in
  assert (
    match reply with
    | Some reply -> reply.decision = Permission.Always
    | None -> false);
  let back, _ = S.permission_run perm_always S.Cancel in
  assert (back.stage = S.Permission && back.selected = S.Always_option);
  let _, reply = S.permission_run perm S.Once in
  assert (
    match reply with
    | Some reply ->
        reply.decision = Permission.Once && reply.request_id = "per_1"
    | None -> false);
  let perm_reject, _ = S.permission_run perm S.Reject_option in
  assert (perm_reject.stage = S.Reject_stage);
  let reply =
    S.permission_reject { perm_reject with message = "  no thanks " }
  in
  assert (
    match reply with
    | Some reply ->
        reply.decision = Permission.Reject
        && reply.message = Some "no thanks"
    | None -> false);
  assert ((S.permission_escape perm_always).stage = S.Permission);
  assert ((S.permission_escape perm).stage = S.Reject_stage);
  (* form footer *)
  let form =
    {
      S.id = "frm_1";
      session_id = "ses_a";
      fields =
        [
          S.form_field ~key:"name" ~required:true S.F_string;
          S.form_field ~key:"ok" S.F_boolean;
        ];
    }
  in
  let form_state = S.form_create form in
  assert (form_state.editing);
  assert (S.form_validate form form_state = Some "name: Answer required");
  let form_state = S.form_commit_input form_state form " lion " in
  assert (form_state.error = "");
  let form_state = S.form_set_field form_state form 1 in
  assert (not form_state.editing);
  assert (List.length (S.form_rows (S.form_current form form_state)) = 2);
  let form_state = S.form_pick form_state form in
  assert (S.form_confirm form form_state);
  (match S.form_reply form form_state with
   | Some reply ->
       assert (reply.form_id = "frm_1");
       assert (List.assoc_opt "name" reply.answer = Some (S.Str "lion"));
       assert (List.assoc_opt "ok" reply.answer = Some (S.Bool true))
   | None -> assert false);
  let unsupported =
    {
      form with
      fields = [ S.form_field ~key:"x" (S.F_unknown "date") ];
    }
  in
  assert (
    S.form_unsupported unsupported
    = Some "Field type date is not supported in Mini yet.");
  assert (
    S.form_unsupported { form with fields = [] }
    = Some "This form has no supported fields.");
  assert (S.form_placeholder None = "Enter a number");
  (* blocker priority *)
  assert (
    S.blocker_status (S.pick_blocker_view ~permission:perm ~form:form_state ())
    = "awaiting permission");
  assert (S.blocker_status (S.pick_blocker_view ~form:form_state ()) = "awaiting form");
  assert (S.blocker_status (S.pick_blocker_view ()) = "");
  (* menus *)
  let agents = Agent.builtins ~home:"/home/test" () in
  let agent_items = S.agent_menu ~current:(Some "build") agents in
  assert (List.exists (fun (item : S.menu_item) -> item.value = "build" && item.current) agent_items);
  assert (
    List.map (fun (item : S.menu_item) -> item.value) agent_items
    = [ "build"; "plan" ]);
  let providers =
    [
      {
        S.id = "anthropic";
        name = "Anthropic";
        models =
          [
            {
              S.id = "claude";
              name = "Claude";
              cost_input = Some 3.;
              status = "active";
              variants = [ "high" ];
            };
            {
              S.id = "old";
              name = "Old";
              cost_input = None;
              status = "deprecated";
              variants = [];
            };
          ];
      };
      {
        S.id = "opencode";
        name = "OpenCode";
        models =
          [
            {
              S.id = "free-1";
              name = "Free One";
              cost_input = Some 0.;
              status = "active";
              variants = [];
            };
          ];
      };
    ]
  in
  let model_items =
    S.model_menu
      ~current:
        (Some (Model_ref.make ~provider_id:"anthropic" ~model_id:"claude" ()))
      providers
  in
  assert (List.length model_items = 2);
  assert ((List.hd model_items).category = "OpenCode");
  assert ((List.hd model_items).footer = Some "Free");
  assert ((List.nth model_items 1).footer = Some "current");
  assert (S.model_menu_empty ~loaded:false = "Models loading");
  let variant_items = S.variant_menu ~current:None [ "high"; "max" ] in
  assert ((List.hd variant_items).display = "Default");
  assert ((List.hd variant_items).current);
  assert (S.cycle_variant None [ "high"; "max" ] = Some "high");
  assert (S.cycle_variant (Some "high") [ "high"; "max" ] = Some "max");
  assert (S.cycle_variant (Some "max") [ "high"; "max" ] = None);
  assert (S.normalize_variant (Some "default") = None);
  assert (
    S.resolve_variant ~input:None ~session:(Some "gone")
      ~saved:(Some "high") ~variants:[ "high" ]
    = Some "high");
  assert (
    S.format_model_label ~providers
      (Model_ref.make ~provider_id:"anthropic" ~model_id:"claude" ())
      (Some "high")
    = "Claude · Anthropic · high");
  let menu = S.menu_create () in
  let menu = S.menu_move menu 20 1 in
  assert (menu.selected = 1 && menu.offset = 0);
  let menu =
    List.fold_left (fun state _ -> S.menu_move state 20 1) menu
      (List.init 15 (fun i -> i))
  in
  assert (menu.selected = 16 && menu.offset = 9);
  assert (List.length (S.menu_visible menu (List.init 20 (fun i -> i))) = 8);
  (* @ completion *)
  assert (S.mention_query "hi @src/ma" 10 = Some (3, "src/ma"));
  assert (S.mention_query "hi@src" 6 = None);
  assert (S.mention_query "hi @src x" 9 = None);
  let candidates =
    S.mention_candidates ~query:"" ~agents
      ~files:[ "src/main.ml"; "src/" ]
      ~references:
        [ { S.name = "docs"; description = None; source = "/docs" } ]
  in
  assert (
    List.exists
      (fun (c : S.mention_candidate) ->
        c.kind = S.Mention_file && c.display = "@src/main.ml")
      candidates);
  assert (
    List.exists
      (fun (c : S.mention_candidate) ->
        c.kind = S.Mention_file && c.directory
        && c.mime = Some "application/x-directory")
      candidates);
  assert (
    List.exists
      (fun (c : S.mention_candidate) ->
        c.kind = S.Mention_reference && c.description = Some "/docs")
      candidates);
  let filtered =
    S.mention_candidates ~query:"main" ~agents ~files:[ "src/main.ml" ]
      ~references:[]
  in
  assert (
    List.exists
      (fun (c : S.mention_candidate) -> c.kind = S.Mention_file)
      filtered);
  let text, cursor =
    S.apply_mention "hi @ma" 6 (List.hd (S.file_mentions [ "src/main.ml" ]))
  in
  assert (text = "hi @src/main.ml" && cursor = 15);
  (* theme application *)
  let theme = S.theme_of_tui Tui_theme.opencode_dark in
  assert (theme.text = Tui_theme.opencode_dark.text_base);
  assert (theme.muted = Tui_theme.opencode_dark.text_muted);
  assert (theme.entry_assistant = Tui_theme.opencode_dark.markdown.text);
  assert (theme.permission_color = theme.question);
  assert (theme.categorical <> []);
  let mono = S.mono_theme Tui_theme.Dark in
  assert (mono.text = Tui_theme.rgb 255 255 255);
  assert (mono.background = Tui_theme.rgb 0 0 0);
  let entry = { Mini.kind = Mini.User; text = "hi" } in
  assert (S.paint_entry ~enabled:false theme entry "hi" = "hi");
  assert (contains (S.paint_entry theme entry "hi") "hi");
  assert (contains (S.paint_entry theme entry "hi") "\027[");
  assert (S.paint_menu_item ~enabled:false theme ~selected:true "x" = "x");
  assert (
    contains
      (S.paint_status theme (S.Permission_view perm) "awaiting permission")
      "awaiting permission");
  print_endline "test_mini_service ok"
