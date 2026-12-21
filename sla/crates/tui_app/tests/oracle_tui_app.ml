(* AJ2 S1 oracle: Tui_app construction + setters differential. *)
let p fmt = Printf.printf (fmt ^^ "\n%!")

let b01 = function true -> 1 | false -> 0
let sopt = function Some s -> s | None -> "-"
let iopt = function Some i -> string_of_int i | None -> "-"

let mode_name = function Tui_theme.Light -> "light" | Tui_theme.Dark -> "dark"

let tab_id_name = function
  | Tui_sidebar.Subagents -> "subagents"
  | Tui_sidebar.Shell -> "shell"
  | Tui_sidebar.Scripts -> "scripts"
  | Tui_sidebar.Terminals -> "terminals"

let dump_layout st =
  let l = Tui_app.layout st in
  p "layout.content %d" l.Tui_app.content_width;
  p "layout.sidebar %d" l.Tui_app.sidebar_width;
  p "layout.tabs_width %d" l.Tui_app.tabs_width;
  p "layout.tabs_horizontal %d" (b01 l.Tui_app.tabs_horizontal)

let dump_common st =
  p "width %d" (Tui_app.width st);
  p "height %d" (Tui_app.height st);
  dump_layout st;
  p "input.width %d" st.Tui_app.input.Tui_input.width;
  p "input.text %s" st.Tui_app.input.Tui_input.text;
  p "sidebar.title %s" st.Tui_app.sidebar.Tui_sidebar.title;
  p "sidebar.visible %d" (b01 st.Tui_app.sidebar.Tui_sidebar.visible);
  p "tabs.active %s" st.Tui_app.tabs.Tui_sidebar.active;
  p "tabs.count %d" (List.length st.Tui_app.tabs.Tui_sidebar.tabs);
  p "composer.open %d" (b01 st.Tui_app.composer.Tui_sidebar.open_);
  p "composer.registered %s"
    (String.concat ","
       (List.map tab_id_name st.Tui_app.composer.Tui_sidebar.registered));
  p "composer.active %s" (tab_id_name st.Tui_app.composer.Tui_sidebar.active_tab);
  p "theme_name %s" st.Tui_app.theme_name;
  p "theme_mode %s" (mode_name st.Tui_app.theme_mode);
  p "theme_error %s" (sopt st.Tui_app.theme_error);
  p "diff_view %s" st.Tui_app.diff_view;
  p "plugin_disabled %s" (String.concat "," st.Tui_app.plugin_disabled);
  let t = Tui_app.tui st in
  p "tui.agent %s" t.Tui.agent;
  p "tui.model %s" t.Tui.model;
  p "tui.provider %s" t.Tui.provider;
  p "tui.model_label %s" t.Tui.model_label;
  p "tui.provider_label %s" t.Tui.provider_label;
  p "tui.context_limit %s" (iopt t.Tui.context_limit);
  p "tui.agent_color %s" (sopt t.Tui.agent_color_override);
  p "tui.agent_index %d" t.Tui.agent_index;
  p "tui.thinking %d" (b01 t.Tui.thinking_show);
  p "tui.verbosity %s" t.Tui.session_verbosity

let mk_session id title agent model msgs =
  let s =
    Session.create ?title ?agent ?model
      ~location:{ Session.directory = "/work"; workspaceID = None }
      id
  in
  s.Session.messages_rev <- List.rev msgs;
  s

let () =
  let ses1 = mk_session "ses_aaa" (Some "First") (Some "build") None [] in
  let tui = Tui.create ~agent:"build" ~directory:"/work" ses1 in
  let st = ref (Tui_app.create ~width:80 ~height:24 tui) in
  let upd f = st := f !st in
  p "case create_default";
  dump_common !st;
  p "candidates %d"
    (List.length (Tui_app.candidates_for !st).Tui_input.commands);
  (* theme ops *)
  p "case theme_ops";
  upd (fun s -> fst (Tui_app.set_theme s "opencode"));
  dump_common !st;
  upd (fun s -> fst (Tui_app.set_theme s "nope-theme"));
  p "theme_error %s" (sopt !st.Tui_app.theme_error);
  p "theme_name %s" !st.Tui_app.theme_name;
  upd (fun s -> fst (Tui_app.set_theme_mode s Tui_theme.Light));
  p "theme_mode %s" (mode_name !st.Tui_app.theme_mode);
  p "theme_name %s" !st.Tui_app.theme_name;
  upd (fun s -> fst (Tui_app.toggle_theme_mode s));
  p "theme_mode %s" (mode_name !st.Tui_app.theme_mode);
  (* model labels *)
  p "case model_labels";
  upd (fun s ->
      Tui_app.set_model_labels s ~provider:"prov" ~model:"mod1"
        ~model_label:"Model One" ~provider_label:"Provider"
        ~context_limit:(Some 200000));
  dump_common !st;
  upd (fun s ->
      Tui_app.set_model_labels s ~provider:"prov" ~model:"mod1"
        ~model_label:"mod1" ~provider_label:"" ~context_limit:None);
  dump_common !st;
  upd (fun s ->
      Tui_app.set_model_labels s ~provider:"prov2" ~model:"mod2"
        ~model_label:"" ~provider_label:"prov2" ~context_limit:None);
  dump_common !st;
  (* agent colors *)
  p "case agent_color";
  upd (fun s ->
      Tui_app.set_agent_colors s [ ("build", Some "#ff0000"); ("plan", None) ]);
  dump_common !st;
  (* candidates home filter *)
  p "case candidates_home";
  let cmd value queueable command_id =
    {
      Tui_input.display = value;
      value;
      description = None;
      kind = Tui_input.OCommand;
      is_directory = false;
      aliases = [];
      queueable;
      takes_arguments = false;
      command_id;
    }
  in
  let cands =
    {
      Tui_input.commands =
        [
          cmd "help" false None;
          cmd "sessions" false None;
          cmd "compact" false (Some "session.compact");
          cmd "share" true None;
        ];
      files = [];
      agents = [];
      references = [];
      skills = [];
    }
  in
  upd (fun s -> Tui_app.set_candidates s cands);
  p "home %d" (b01 (Tui_app.is_home !st));
  p "filtered %s"
    (String.concat ","
       (List.map
          (fun (o : Tui_input.completion_option) -> o.value)
          (Tui_app.candidates_for !st).Tui_input.commands));
  (* screens sync *)
  p "case screens_sync";
  let screens =
    {
      Tui_screens.default_data with
      session_thinking_show = true;
      session_verbosity = "high";
      session_markdown_source = true;
      session_grouping_auto = false;
    }
  in
  upd (fun s -> Tui_app.set_screens s screens);
  dump_common !st;
  (* toast *)
  p "case toast";
  let dump_toast () =
    let tq = !st.Tui_app.toast_queue in
    p "toast.current %s"
      (match tq.Tui_screens.current with
       | Some t -> t.Tui_screens.message
       | None -> "-");
    p "toast.remaining %d" tq.Tui_screens.remaining_ms;
    p "toast.queue %d" (List.length tq.Tui_screens.queue)
  in
  let toast1 =
    Tui_screens.toast_make ~duration_ms:4000 ~variant:Tui_screens.Toast_info "hello"
  in
  upd (fun s -> Tui_app.show_toast ~now:1000. s toast1);
  dump_toast ();
  p "toast.started %d"
    (int_of_float !st.Tui_app.toast_queue.Tui_screens.started_at_ms);
  let toast2 =
    Tui_screens.toast_make ~duration_ms:2000 ~variant:Tui_screens.Toast_error "boom"
  in
  upd (fun s -> Tui_app.show_toast ~now:1500. s toast2);
  dump_toast ();
  upd (fun s -> Tui_app.show_toast ~now:2000. s toast1);
  dump_toast ();
  p "toast.started %d"
    (int_of_float !st.Tui_app.toast_queue.Tui_screens.started_at_ms);
  upd (fun s -> Tui_app.set_toast s None);
  dump_toast ();
  (* switch session *)
  p "case switch_session";
  upd (fun s ->
      { s with Tui_app.input = { s.Tui_app.input with Tui_input.text = "draft1" } });
  let model_ref : Message.model_ref =
    { providerID = "prov"; id = "mod1"; variant = Some "high" }
  in
  let msg1 =
    Message.user ~id:"msg_1" ~time_created:1700000000000L "hello\nworld"
  in
  let msg2 =
    Message.user ~id:"msg_2" ~time_created:1700003600000L "second prompt"
  in
  let ses2 =
    mk_session "ses_bbb" (Some "Second") (Some "plan") (Some model_ref)
      [ msg1; msg2 ]
  in
  upd (fun s -> Tui_app.switch_session s ses2);
  dump_common !st;
  p "home %d" (b01 (Tui_app.is_home !st));
  p "filtered %s"
    (String.concat ","
       (List.map
          (fun (o : Tui_input.completion_option) -> o.value)
          (Tui_app.candidates_for !st).Tui_input.commands));
  upd (fun s ->
      { s with Tui_app.input = { s.Tui_app.input with Tui_input.text = "draft2" } });
  upd (fun s -> Tui_app.switch_session s ses1);
  p "input.text %s" !st.Tui_app.input.Tui_input.text;
  p "tabs.active %s" !st.Tui_app.tabs.Tui_sidebar.active;
  p "tabs.count %d" (List.length !st.Tui_app.tabs.Tui_sidebar.tabs);
  upd (fun s -> Tui_app.switch_session s ses2);
  p "input.text %s" !st.Tui_app.input.Tui_input.text;
  p "tabs.active %s" !st.Tui_app.tabs.Tui_sidebar.active;
  (* user message options *)
  p "case user_options";
  List.iter
    (fun (it : Tui_dialog.item) ->
      p "item %s|%s|%s" it.value it.title (sopt it.footer))
    (Tui_app.user_message_options !st);
  (* diff base *)
  p "case diff_base";
  List.iter
    (fun (it : Tui_dialog.item) -> p "item %s current %d" it.value (b01 it.current))
    (Tui_app.diff_base_items !st [ "main"; "dev"; "feature/x" ]);
  let d = Tui_app.diff_base_dialog !st ~status:`Loading [ "main" ] in
  p "dialog.title %s" d.Tui_dialog.title;
  p "dialog.empty %s" (sopt d.Tui_dialog.empty_view);
  p "dialog.footer %s" (sopt d.Tui_dialog.footer_text);
  p "dialog.items %d" (List.length d.Tui_dialog.options);
  let d2 = Tui_app.diff_base_dialog !st ~status:`Error [] in
  p "dialog.empty %s" (sopt d2.Tui_dialog.empty_view);
  p "dialog.empty_error %d" (b01 d2.Tui_dialog.empty_error);
  (* pending *)
  p "case pending";
  let pend id delivery =
    {
      Tui_app.pending_id = id;
      pending_session_id = "ses_bbb";
      pending_text = "t-" ^ id;
      pending_files = [];
      pending_mentions = [];
      pending_delivery = delivery;
      pending_admitted_at = 0L;
    }
  in
  upd (fun s ->
      {
        s with
        Tui_app.queued =
          [ pend "msg_1" Tui_app.Queue; pend "p2" Tui_app.Queue; pend "p3" Tui_app.Steer ];
      });
  p "pending %s"
    (String.concat ","
       (List.map
          (fun (i, e) -> string_of_int i ^ ":" ^ e.Tui_app.pending_id)
          (Tui_app.pending_for_current !st)));
  p "queued %s"
    (String.concat ","
       (List.map
          (fun (i, e) -> string_of_int i ^ ":" ^ e.Tui_app.pending_id)
          (Tui_app.queued_for_current !st)));
  (* tab menu *)
  p "case tab_menu";
  upd (fun s ->
      { s with Tui_app.tab_menu = Some (10, 1, Some "ses_aaa", None, Some 1) });
  List.iter
    (fun (a : Tui_app.tab_menu_action) ->
      p "action %s run %d" a.menu_title (b01 a.menu_run))
    (Tui_app.tab_menu_actions !st);
  (match Tui_app.tab_menu_geometry !st with
   | Some (left, top, w, h, _, _) -> p "geometry %d %d %d %d" left top w h
   | None -> p "geometry none");
  upd (fun s -> { s with Tui_app.tab_menu = Some (70, 1, None, None, None) });
  List.iter
    (fun (a : Tui_app.tab_menu_action) ->
      p "action %s run %d" a.menu_title (b01 a.menu_run))
    (Tui_app.tab_menu_actions !st);
  (match Tui_app.tab_menu_geometry !st with
   | Some (left, top, w, h, _, _) -> p "geometry %d %d %d %d" left top w h
   | None -> p "geometry none");
  (* composer jobs *)
  p "case composer_jobs";
  ignore
    (Background_jobs.register ~session_id:"ses_bbb" ~kind:Background_jobs.Shell
       ~command:"sleep 10\necho hi" ~id:"job_1" ());
  upd (fun s ->
      { s with Tui_app.composer = { s.Tui_app.composer with Tui_sidebar.open_ = true } });
  let comp = Tui_app.composer_with_live_jobs !st in
  p "registered %s"
    (String.concat "," (List.map tab_id_name comp.Tui_sidebar.registered));
  p "active %s" (tab_id_name comp.Tui_sidebar.active_tab);
  List.iter
    (fun (tab, entries) ->
      p "entries %s %s" (tab_id_name tab) (String.concat "|" entries))
    comp.Tui_sidebar.entries;
  List.iter
    (fun (tab, entries) ->
      p "ids %s %s" (tab_id_name tab) (String.concat "|" entries))
    comp.Tui_sidebar.entry_ids
