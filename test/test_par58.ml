open Ocaml_opencode_lib
module L = Mini_live

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let render state =
  String.concat "\n" (L.render_lines ~width:80 ~height:24 state)

let entries_text state =
  state.L.mini.Mini.entries
  |> List.map (fun (entry : Mini.entry) -> entry.text)
  |> String.concat "\n"

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = None;
      native = None;
    }

let text_delta text = Turn.Text_delta { id = "t1"; text; native = None }

let options =
  {
    Mini.default_options with
    model = Some "anthropic/claude";
    directory = "/work";
    version = "2.5.1";
  }

let wait_until name condition =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec go () =
    if condition () then ()
    else if Unix.gettimeofday () > deadline then
      failwith ("timeout waiting: " ^ name)
    else begin
      Thread.delay 0.01;
      go ()
    end
  in
  go ()

let type_text engine text =
  String.iter
    (fun c -> ignore (L.engine_step_key engine (Mini.Char (String.make 1 c))))
    text

let () =
  (* --- input decoding --- *)
  check "ctrl+l decodes" (Mini.decode_keys "\012" = [ Mini.Ctrl_l ]);
  check "ctrl+a/e/k/u/w/x decode"
    (Mini.decode_keys "\001\005\011\021\023\024"
    = [ Mini.Ctrl_a; Mini.Ctrl_e; Mini.Ctrl_k; Mini.Ctrl_u; Mini.Ctrl_w;
        Mini.Ctrl_x ]);
  check "tab and shift-tab"
    (Mini.decode_keys "\009\027[Z" = [ Mini.Tab; Mini.Shift_tab ]);
  check "csi modifiers leave no residual"
    (Mini.decode_keys "\027[1;5C\027[3;5~\027[1;2H"
    = [ Mini.Word_right; Mini.Delete; Mini.Home ]);
  check "kitty ctrl+l" (Mini.decode_keys "\027[108;5u" = [ Mini.Ctrl_l ]);
  check "unknown csi consumed whole"
    (Mini.decode_keys "\027[?25lx" = [ Mini.Other; Mini.Char "x" ]);
  check "alt key consumed" (Mini.decode_keys "\027x" = [ Mini.Other ]);
  check "lone esc flushes" (Mini.decode_keys "\027" = [ Mini.Escape ]);
  check "bracketed paste one key"
    (Mini.decode_keys "\027[200~line one\rline two\027[201~"
    = [ Mini.Paste "line one\rline two" ]);
  (* paste split across reads *)
  let decoder = Mini.create_decoder () in
  check "paste chunk 1 pending"
    (Mini.feed_decoder decoder "\027[200~hel" = []);
  check "paste chunk 2 completes"
    (Mini.feed_decoder decoder "lo\027[201~!"
    = [ Mini.Paste "hello"; Mini.Char "!" ]);
  (* EOF surfaces once, no busy loop *)
  let read_fd, write_fd = Unix.pipe () in
  Unix.close write_fd;
  check "eof key" (Mini.read_key_timeout read_fd (Some 1.) = Some Mini.Eof);
  Unix.close read_fd;
  (* editing keys *)
  let session = Session.create "ses_edit" in
  let state = Mini.create ~options session in
  let state = { state with Mini.input = "hello world"; cursor = 5 } in
  let state, _ = Mini.step state Mini.Ctrl_k in
  check "ctrl+k kills to end" (state.Mini.input = "hello");
  let state, _ = Mini.step state Mini.Ctrl_a in
  check "ctrl+a home" (state.Mini.cursor = 0);
  let state, _ = Mini.step state Mini.Ctrl_e in
  check "ctrl+e end" (state.Mini.cursor = 5);
  let state = { state with Mini.input = "hello world"; cursor = 11 } in
  let state, _ = Mini.step state Mini.Ctrl_w in
  check "ctrl+w deletes word" (state.Mini.input = "hello ");
  let state, _ = Mini.step state Mini.Ctrl_u in
  check "ctrl+u kills to start" (state.Mini.input = "" && state.cursor = 0);
  let state = { state with Mini.input = "ab"; cursor = 1 } in
  let state, action = Mini.step state (Mini.Paste "x\ny") in
  check "paste inserts, never submits"
    (state.Mini.input = "ax\nyb" && action = Mini.Continue);
  let state, action = Mini.step state Mini.Ctrl_l in
  check "ctrl+l clears screen" (action = Mini.Clear_screen);
  let _, action = Mini.step state Mini.Eof in
  check "eof exits" (action = Mini.Exit);
  (* cursor parks at the insertion point *)
  let state =
    { (Mini.create ~options session) with Mini.input = "hello"; cursor = 2 }
  in
  let row, col = Mini.prompt_cursor ~width:80 ~height:24 state in
  check "prompt cursor" (row = 1 && col = 4);

  (* --- scrollback wrap, no truncation --- *)
  let long =
    "alpha bravo charlie delta echo foxtrot golf hotel india juliet kilo"
  in
  let lines =
    Mini.entry_lines ~width:20 ~mono:true
      { Mini.kind = Mini.Assistant; text = long }
  in
  check "long line wraps" (List.length lines > 1);
  check "wrapped lines fit"
    (List.for_all (fun line -> Mini.text_width line <= 20) lines);
  let joined = String.concat " " (List.map String.trim lines) in
  List.iter
    (fun word -> check ("wrap keeps " ^ word) (contains joined word))
    (String.split_on_char ' ' long);

  (* --- turn summary --- *)
  let session = Session.create "ses_summary" in
  let state = L.create ~options session in
  let state =
    L.begin_prompt ~now:1000. state (Mini_service.prompt "hi")
  in
  let state = L.on_turn_event state (text_delta "answer") in
  let state = L.on_turn_event state finish_event in
  let state = L.settle ~now:1001.5 state () in
  let summaries =
    List.filter
      (fun (entry : Mini.entry) -> entry.kind = Mini.Summary)
      state.L.mini.Mini.entries
  in
  check "one summary entry" (List.length summaries = 1);
  let summary = (List.hd summaries).text in
  check "summary agent model duration"
    (contains summary "Build" && contains summary "Claude"
   && contains summary "1.5s");

  (* --- async turn: type/steer/queue while running --- *)
  let session = Session.create "ses_async" in
  let release = ref false in
  let prompts = ref [] in
  let transport (request : L.request) emit _ask =
    prompts := !prompts @ [ request.prompt ];
    if request.prompt = "first" then begin
      emit (text_delta "working");
      wait_until "release first" (fun () -> !release)
    end;
    emit (text_delta ("done " ^ request.prompt));
    emit finish_event;
    Ok ()
  in
  let engine = L.create_engine transport (L.create ~options session) in
  let action = L.engine_submit engine "first" in
  check "async submit starts" (action = L.Submit "first");
  wait_until "first running" (fun () ->
      L.is_running (L.engine_state engine) && !prompts = [ "first" ]);
  (* footer stays editable while the turn runs *)
  type_text engine "draft";
  check "typing while running"
    ((L.engine_state engine).L.mini.Mini.input = "draft");
  let state, _ =
    let s = L.engine_state engine in
    (s, ())
  in
  ignore state;
  (* leader+return queues *)
  ignore (L.engine_step_key engine Mini.Ctrl_x);
  let action = L.engine_step_key engine Mini.Enter in
  check "leader enter queues" (action = L.Queued Mini_service.Queue);
  (* plain Enter steers by default *)
  type_text engine "second";
  let action = L.engine_step_key engine Mini.Enter in
  check "enter steers by default" (action = L.Queued Mini_service.Steer);
  let pending = (L.engine_state engine).L.pending in
  check "pending shown"
    (List.length pending = 2
    && contains (render (L.engine_state engine)) "2 pending");
  check "queued delivery kept"
    ((List.hd pending).Mini_service.delivery = Mini_service.Queue);
  (* empty Enter steers the first queued prompt *)
  let action = L.engine_step_key engine Mini.Enter in
  check "empty enter steers first queued"
    (action = L.Queued Mini_service.Steer
    && (List.hd (L.engine_state engine).L.pending).delivery
       = Mini_service.Steer);
  release := true;
  check "async drains" (L.engine_wait_idle engine ~timeout:10.);
  check "promoted in order" (!prompts = [ "first"; "draft"; "second" ]);
  let final = L.engine_state engine in
  check "async settled idle"
    (not (L.is_running final) && L.pending_count final = 0);
  check "answers in scrollback"
    (contains (entries_text final) "done first"
    && contains (entries_text final) "done draft"
    && contains (entries_text final) "done second");
  check "turn summaries appended"
    (List.length
       (List.filter
          (fun (entry : Mini.entry) -> entry.kind = Mini.Summary)
          final.L.mini.Mini.entries)
    = 3);

  (* --- esc two-stage interrupt --- *)
  let session = Session.create "ses_interrupt" in
  let transport _request emit _ask =
    emit (text_delta "partial");
    let rec wait n =
      if Session_execution.is_interrupted "ses_interrupt" || n <= 0 then ()
      else begin
        Thread.delay 0.01;
        wait (n - 1)
      end
    in
    wait 500;
    Error "aborted"
  in
  let engine = L.create_engine transport (L.create ~options session) in
  ignore (L.engine_submit engine "long task");
  wait_until "interrupt target running" (fun () ->
      Session_execution.is_active "ses_interrupt");
  let action = L.engine_step_key engine Mini.Escape in
  check "first esc arms" (action = L.Continue);
  check "still running after first esc"
    (L.is_running (L.engine_state engine));
  let action = L.engine_step_key engine Mini.Escape in
  check "second esc interrupts" (action = L.Interrupt);
  check "interrupt settles" (L.engine_wait_idle engine ~timeout:10.);
  let final = L.engine_state engine in
  check "interrupted state"
    (not (L.is_running final)
    && final.L.last_error = Some "Step interrupted"
    && contains (entries_text final) "partial");

  (* --- permission footer blocks turn thread, main replies --- *)
  let session = Session.create "ses_perm_async" in
  let transport _request emit ask =
    let request =
      Permission.make_request ~session_id:"ses_perm_async" ~action:"edit"
        ~resources:[ "src/main.ml" ] ()
    in
    let reply, _ = ask request in
    emit (text_delta (if reply = Permission.Once then "allowed" else "denied"));
    emit finish_event;
    Ok ()
  in
  let engine = L.create_engine transport (L.create ~options session) in
  ignore (L.engine_submit engine "edit it");
  wait_until "permission footer up" (fun () ->
      L.awaiting_blocker (L.engine_state engine));
  check "permission footer renders"
    (contains (render (L.engine_state engine)) "Permission required: edit");
  (* typing goes to the blocker, not the prompt *)
  type_text engine "xyz";
  check "blocker swallows typing"
    ((L.engine_state engine).L.mini.Mini.input = "");
  ignore (L.engine_step_key engine Mini.Enter);
  check "permission turn settles" (L.engine_wait_idle engine ~timeout:10.);
  check "permission allowed"
    (contains (entries_text (L.engine_state engine)) "allowed");

  (* --- form footer: answer and cancel --- *)
  let form_fields : Form_present.field list =
    [
      {
        key = "color";
        title = Some "Pick a color";
        description = None;
        type_ = "string";
        required = true;
        custom = false;
        default = None;
        options = [ ("red", "Red", None); ("blue", "Blue", None) ];
      };
    ]
  in
  let run_form answer_it =
    let session = Session.create "ses_form_async" in
    let outcome_seen = ref "" in
    let transport _request emit _ask =
      (match
         Form_present.present ~session_id:(Some "ses_form_async")
           ~title:"Question" ~fields:form_fields ~timeout_ms:None
       with
       | Some (Form_present.Answered [ ("color", Json.String value) ]) ->
           outcome_seen := "answered " ^ value
       | Some Form_present.Cancelled -> outcome_seen := "cancelled"
       | _ -> outcome_seen := "unexpected");
      emit (text_delta !outcome_seen);
      emit finish_event;
      Ok ()
    in
    let engine = L.create_engine transport (L.create ~options session) in
    Form_present.presenter := Some (L.engine_present_form engine);
    ignore (L.engine_submit engine "ask me");
    wait_until "form footer up" (fun () ->
        L.awaiting_blocker (L.engine_state engine));
    let frame = render (L.engine_state engine) in
    check "form footer renders"
      (contains frame "awaiting form" && contains frame "Red"
     && contains frame "Blue");
    answer_it engine;
    check "form turn settles" (L.engine_wait_idle engine ~timeout:10.);
    Form_present.presenter := None;
    !outcome_seen
  in
  check "form answered in footer"
    (run_form (fun engine ->
         ignore (L.engine_step_key engine Mini.Down);
         ignore (L.engine_step_key engine Mini.Enter))
    = "answered blue");
  check "form esc cancels"
    (run_form (fun engine ->
         ignore (L.engine_step_key engine Mini.Escape))
    = "cancelled");
  (* permission wins over form in the footer *)
  let session = Session.create "ses_priority" in
  let state = L.create ~options session in
  let state =
    {
      state with
      L.form_view =
        Some (Form_present.create_view ~title:"Q" ~fields:form_fields);
    }
  in
  let request =
    Permission.make_request ~session_id:"ses_priority" ~action:"shell"
      ~resources:[ "ls" ] ()
  in
  let state = L.request_permission state request in
  check "permission priority"
    (L.footer_view state = L.Permission_blocker
    && contains (render state) "Permission required: shell");

  (* --- shell: async, no stderr deadlock, output hidden --- *)
  let session = Session.create "ses_shell" in
  let transport _request _emit _ask = Ok () in
  let engine = L.create_engine transport (L.create ~options session) in
  let action =
    L.engine_submit engine ~shell:true
      "i=0; while [ $i -lt 5000 ]; do echo out$i; echo err$i >&2; \
       i=$((i+1)); done"
  in
  check "shell starts async"
    (match action with L.Shell_submit _ -> true | _ -> false);
  type_text engine "while shell";
  check "shell drains" (L.engine_wait_idle engine ~timeout:15.);
  let final = L.engine_state engine in
  check "shell output hidden by default"
    (contains (entries_text final) "$ i=0"
    && not (contains (entries_text final) "out4999"));
  check "draft kept during shell"
    (final.L.mini.Mini.input = "while shell");
  check "no shell turn summary"
    (List.for_all
       (fun (entry : Mini.entry) -> entry.kind <> Mini.Summary)
       final.L.mini.Mini.entries);
  (* shell_output=show displays output *)
  let session = Session.create "ses_shell_show" in
  let show_options = { options with Mini.shell_output_show = true } in
  let engine =
    L.create_engine transport (L.create ~options:show_options session)
  in
  ignore (L.engine_submit engine ~shell:true "echo visible-output");
  check "shell show drains" (L.engine_wait_idle engine ~timeout:10.);
  check "shell output shown"
    (contains (entries_text (L.engine_state engine)) "visible-output");
  (* esc interrupts a running shell *)
  let session = Session.create "ses_shell_kill" in
  let engine = L.create_engine transport (L.create ~options session) in
  ignore (L.engine_submit engine ~shell:true "sleep 30");
  wait_until "shell running" (fun () ->
      L.is_running (L.engine_state engine));
  Thread.delay 0.2;
  ignore (L.engine_step_key engine Mini.Escape);
  ignore (L.engine_step_key engine Mini.Escape);
  check "shell killed by esc" (L.engine_wait_idle engine ~timeout:10.);
  check "shell idle after kill"
    (not (L.is_running (L.engine_state engine)));
  print_endline "test_par58 ok"
