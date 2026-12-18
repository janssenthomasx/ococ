open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let decode_one bytes =
  let filter = Notty.Unescape.create () in
  let b = Bytes.of_string bytes in
  Notty.Unescape.input filter b 0 (Bytes.length b);
  Notty.Unescape.input filter b 0 0;
  match Notty.Unescape.next filter with
  | #Notty.Unescape.event as event -> event
  | _ -> assert false

let esc = decode_one "\027"
let enter = decode_one "\r"
let ctrl letter = `Key (`ASCII (Char.uppercase_ascii letter), [ `Ctrl ])
let shift_tab = `Key (`Tab, [ `Shift ])

let type_text state text =
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next)
    text;
  !state

let make_state ?(width = 160) ?(height = 30) () =
  let session = Session.create_new ~title:"Fix the parser" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:false session
  in
  let candidates =
    {
      Tui_input.no_candidates with
      files =
        [
          Tui_input.completion_option ~kind:Tui_input.OFile
            ~display:"src/main.ml" "src/main.ml";
          Tui_input.completion_option ~kind:Tui_input.OFile
            ~display:"README.md" "README.md";
        ];
    }
  in
  let models =
    [
      {
        Tui_dialog.provider_id = "test";
        provider_name = "Test";
        model_id = "test-model";
        name = "Test Model";
        favorite = false;
        free = false; detail_text = None; recent_rank = None; favorite_rank = None;
      };
      {
        Tui_dialog.provider_id = "other";
        provider_name = "Other";
        model_id = "big-1";
        name = "Big One";
        favorite = true;
        free = false; detail_text = None; recent_rank = None; favorite_rank = None;
      };
    ]
  in
  let agents = [ ("build", Some "default"); ("plan", Some "planning") ] in
  let tabs =
    Tui_sidebar.create_tabs ~color_enabled:false
      [
        Tui_sidebar.make_tab ~title:"Fix the parser" (Session.id session);
        Tui_sidebar.make_tab ~title:"Other session" "ses_other";
      ]
      (Session.id session)
  in
  let state =
    Tui_app.create ~width ~height ~candidates ~models ~agents ~tabs tui
  in
  let state =
    Tui_app.set_usage state ~tokens:123456 ~percent:42 ~cost:1.25 ()
  in
  (session, state)

let () =
  (* layout: tabs | content | sidebar at wide width, compact tabs
     and no sidebar column when narrow (ui/layout.ts widths) *)
  let _, state = make_state () in
  let layout = Tui_app.layout state in
  assert (layout.tabs_width = 0);
  assert layout.tabs_horizontal;
  assert (layout.sidebar_width = 42);
  assert (layout.content_width = 118);
  let lines =
    Tui_app.render_lines ~color:false ~width:160 ~height:30 state
  in
  assert (List.length lines = 30);
  List.iter (fun line -> assert (Tui.text_width line = 160)) lines;
  let text = render state in
  assert (contains text "Fix the parser");
  assert (contains text "Other session");
  assert (contains text "123,456 tokens");
  assert (contains text "42% used");
  assert (not (contains text "Ask anything"));
  assert (contains text "shift+tab agents");
  assert (contains text "ctrl+p commands");
  let _, narrow = make_state ~width:80 ~height:24 () in
  let layout = Tui_app.layout narrow in
  assert (layout.tabs_width = 0);
  assert layout.tabs_horizontal;
  assert (layout.sidebar_width = 0);
  assert (layout.content_width = 80);
  assert (
    List.length
      (Tui_app.render_lines ~color:false ~width:80 ~height:24 narrow)
    = 24);
  (* resize reflows layout and input width *)
  let state, action =
    Tui_app.step_term_event state (`Resize (80, 24))
  in
  assert (action = Tui_app.Continue);
  assert ((Tui_app.layout state).content_width = 80);
  let state, _ = Tui_app.step_term_event state (`Resize (160, 30)) in

  (* typing + @ autocomplete: ctrl+p is autocomplete-prev while the
     popup is open, not the palette; enter inserts the mention *)
  let state = type_text state "see @main" in
  assert (state.input.autocomplete <> None);
  assert (contains (render state) "src/main.ml");
  let state, action = Tui_app.step_term_event state (ctrl 'p') in
  assert (action = Tui_app.Continue);
  assert (not (Tui_app.dialog_open state));
  let state, _ = Tui_app.step_term_event state (ctrl 'n') in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Continue);
  assert (contains state.input.text "@src/main.ml");
  assert (state.input.autocomplete = None);
  (* ctrl+c clears a non-empty prompt instead of exiting *)
  let state, action = Tui_app.step_term_event state (ctrl 'c') in
  assert (action = Tui_app.Continue);
  assert (state.input.text = "");

  (* ctrl+p palette, esc closes *)
  let state, _ = Tui_app.step_term_event state (ctrl 'p') in
  assert (Tui_app.dialog_open state);
  assert (contains (render state) "Search commands");
  assert (contains (render state) "Switch model");
  let state, _ = Tui_app.step_term_event state esc in
  assert (not (Tui_app.dialog_open state));

  (* model dialog selection updates the shell model/provider *)
  let state, _ = Tui_app.dispatch_command state "model.list" in
  assert (contains (render state) "Search models");
  assert (contains (render state) "Big One");
  let state, _ = Tui_app.step_term_event state (`Key (`Arrow `Down, [])) in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Model_selected "other/big-1");
  assert ((Tui_app.tui state).Tui.model = "big-1");
  assert ((Tui_app.tui state).Tui.provider = "other");

  (* shift+tab cycles agents; leader+a opens the agent dialog *)
  let state, action = Tui_app.step_term_event state shift_tab in
  assert (action = Tui_app.Agent_selected "plan");
  assert ((Tui_app.tui state).Tui.agent = "plan");
  let state, _ = Tui_app.step_term_event state (ctrl 'x') in
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'a', [])) in
  assert (Tui_app.dialog_open state);
  assert (contains (render state) "Search agents");
  let state, _ = Tui_app.step_term_event state esc in

  (* leader+b toggles the sidebar column *)
  assert (state.sidebar.visible);
  let state, _ = Tui_app.step_term_event state (ctrl 'x') in
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'b', [])) in
  assert (not state.sidebar.visible);
  assert ((Tui_app.layout state).sidebar_width = 0);
  let state, _ = Tui_app.step_term_event state (ctrl 'x') in
  let state, _ = Tui_app.step_term_event state (`Key (`ASCII 'b', [])) in
  assert (state.sidebar.visible);

  (* leader+digit activates a session tab *)
  let state, _ = Tui_app.step_term_event state (ctrl 'x') in
  let state, action =
    Tui_app.step_term_event state (`Key (`ASCII '2', []))
  in
  assert (action = Tui_app.Activate_session "ses_other");
  assert (state.tabs.active = "ses_other");

  (* theme dialog: selection fans the resolved theme out to every
     component *)
  let state, _ = Tui_app.dispatch_command state "theme.switch" in
  assert (contains (render state) "Search themes");
  let state, _ = Tui_app.step_term_event state (`Key (`Arrow `Down, [])) in
  let state, action = Tui_app.step_term_event state enter in
  (match action with
   | Tui_app.Theme_selected name ->
       assert (state.theme_name = name);
       assert (state.sidebar.theme.Tui_theme.name = name);
       assert (state.tabs.theme.Tui_theme.name = name);
       assert (state.composer.theme.Tui_theme.name = name);
       assert ((Tui_app.tui state).Tui.theme.Tui_theme.name = name)
   | _ -> assert false);
  assert (not (Tui_app.dialog_open state));
  (* unknown theme keeps the current one and records the error *)
  let state, action = Tui_app.set_theme state "no-such-theme" in
  assert (action = Tui_app.Continue);
  assert (state.theme_error <> None);

  (* composer layer claims keys while open *)
  let composer =
    Tui_sidebar.create_composer ~open_:true
      ~entries:[ (Tui_sidebar.Subagents, [ "explore: scan" ]) ]
      ~color_enabled:false ()
  in
  let state = Tui_app.set_composer state composer in
  assert (contains (render state) "Subagents");
  assert (contains (render state) "explore: scan");
  let state, _ =
    Tui_app.step_term_event state (`Key (`Arrow `Right, []))
  in
  assert (state.composer.active_tab = Tui_sidebar.Shell);
  let state, _ = Tui_app.step_term_event state esc in
  assert (not state.composer.open_);

  (* bracketed paste lands literally in the prompt *)
  let state, _ = Tui_app.step_term_event state (`Paste `Start) in
  let state = type_text state "pasted text" in
  let state, _ = Tui_app.step_term_event state (`Paste `End) in
  assert (contains state.input.text "pasted text");
  let state, _ = Tui_app.step_term_event state (ctrl 'c') in
  assert (state.input.text = "");

  (* shell mode submit is a shell command, not a model turn *)
  let state = type_text state "!ls" in
  assert (state.input.mode = Tui_input.Shell);
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Shell_command "ls");
  assert (not (Tui_app.is_running state));

  (* submit starts a turn; a second submit queues; esc esc
     interrupts *)
  let session, state = make_state () in
  let state = type_text state "hi" in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Submit "hi");
  assert (Tui_app.is_running state);
  let state = type_text state "again" in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Continue);
  assert
    (match state.queued with
     | [ entry ] ->
         entry.Tui_app.pending_session_id = Session.id session
         && entry.pending_text = "again"
         && entry.pending_delivery = Tui_app.Steer
     | _ -> false);
  let state, action = Tui_app.step_term_event state esc in
  assert (action = Tui_app.Continue);
  assert (contains (render state) "esc again to interrupt");
  let state, action = Tui_app.step_term_event state esc in
  assert (action = Tui_app.Interrupt);
  let state, _ = Tui_app.interrupt_turn state in
  assert (contains (render state) "interrupted");
  ignore session;

  (* mock transport drive drains the queue *)
  let session, state = make_state () in
  let state = type_text state "hi" in
  let state, _ = Tui_app.step_term_event state enter in
  let state = type_text state "again" in
  let state, _ = Tui_app.step_term_event state enter in
  assert
    (match state.queued with
     | [ entry ] ->
         entry.Tui_app.pending_session_id = Session.id session
         && entry.pending_text = "again"
         && entry.pending_delivery = Tui_app.Steer
     | _ -> false);
  let calls = ref 0 in
  let transport _request on_event _ask =
    incr calls;
    on_event
      (Turn.Text_delta
         { id = "t1"; text = "reply " ^ string_of_int !calls; native = None });
    on_event
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let renders = ref 0 in
  let state, result =
    Tui_app.drive ~on_render:(fun _ -> incr renders) ~transport state "hi"
  in
  assert (result = Ok ());
  assert (!calls = 2);
  assert (!renders > 0);
  assert (state.queued = []);
  assert (not (Tui_app.is_running state));
  let text = render state in
  assert (contains text "reply 1");
  assert (contains text "reply 2");
  assert (Session.count session = 4);

  (* permission footer claims keys above everything else *)
  let request =
    Permission.make_request
      ~session_id:(Session.id session) ~action:"edit"
      ~resources:[ "src/main.ml" ] ~save:[ "src/*" ] ()
  in
  let state = Tui_app.request_permission state request in
  assert (contains (render state) "Permission required");
  assert (contains (render state) "Edit src/main.ml");
  let state, action = Tui_app.step_term_event state enter in
  (match action with
   | Tui_app.Permission_reply reply ->
       assert (reply.decision = Permission.Once)
   | _ -> assert false);
  assert (not (Tui_live.awaiting_permission state.live));

  (* cursor inside the content column; in the dialog search
     input while a select dialog is open *)
  (match Tui_app.cursor_of_state state with
   | Some (x, y) ->
       assert (x >= 0 && x < 160);
       assert (y >= 0 && y < 30)
   | None -> assert false);
  let state, _ = Tui_app.dispatch_command state "model.list" in
  (match Tui_app.cursor_of_state state with
   | Some (x, y) -> assert (x > 0 && x < 160 && y >= 0 && y < 30)
   | None -> assert false);
  let state, _ = Tui_app.step_term_event state esc in

  (* ctrl+c on an empty prompt exits *)
  let _, action = Tui_app.step_term_event state (ctrl 'c') in
  assert (action = Tui_app.Exit);
  print_endline "test_tui_app ok"
