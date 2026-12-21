(* Oracle for mini_live: real lib/mini_live.ml + real
   lib/json.ml + real lib/form_present.ml, heavy dependencies
   replaced by tests/oracle_* host faces (Mini/Mini_service/
   Message/Session/Turn/Permission/Tui_input/Session_runner/
   Runner_routing/Session_execution/Tui_util) mirroring the SLA
   port's host faces. Mirrors mini_live_harness.sla scenario
   for scenario; canonical label|value lines.
   Determinism: Message id/now counters and Session new counter
   reset per scenario; turn_summary_show=false in lifecycle
   scenarios (wall-clock settle), summary/duration tested
   directly with explicit now. *)

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\r' -> Buffer.add_string b "\\r"
      | '\000' -> Buffer.add_string b "\\0"
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let line label value = Printf.printf "%s|%s\n" label (esc value)
let lines label values =
  line (label ^ ".count") (string_of_int (List.length values));
  List.iteri (fun i v -> line (Printf.sprintf "%s.%d" label i) v) values

let bool_s = function true -> "true" | false -> "false"
let opt_s = function None -> "<none>" | Some v -> v
let delivery_s = function
  | Mini_service.Queue -> "queue"
  | Mini_service.Steer -> "steer"

let chip_s (c : Tui_input.file_chip) =
  Printf.sprintf "%s@%d-%d:%s" c.label c.start c.stop c.uri

let prompt_s (p : Mini_service.prompt) =
  Printf.sprintf "%s|shell=%s|file=%s|files=[%s]|delivery=%s|skill=%s|mid=%s|admitted=%s"
    p.text (bool_s p.shell) (bool_s p.has_file)
    (String.concat "," (List.map chip_s p.files))
    (match p.delivery with None -> "<none>" | Some d -> delivery_s d)
    (bool_s p.skill_command) (opt_s p.message_id)
    (match p.admitted_at with
     | None -> "<none>"
     | Some n -> Int64.to_string n)

let entry_kind_s = function
  | Mini.User -> "user"
  | Mini.Assistant -> "assistant"
  | Mini.Reasoning -> "reasoning"
  | Mini.Tool -> "tool"
  | Mini.System -> "system"
  | Mini.Error_entry -> "error"
  | Mini.Summary -> "summary"

let content_s = function
  | Message.Text { text; _ } -> "text:" ^ text
  | Message.Reasoning { text; _ } -> "reasoning:" ^ text
  | Message.Compaction_part { provider; text; _ } ->
      "compaction:" ^ provider ^ ":" ^ opt_s text
  | Message.Tool { name; state; _ } -> (
      match state with
      | Message.Streaming _ -> "tool:" ^ name ^ ":streaming"
      | Message.Running _ -> "tool:" ^ name ^ ":running"
      | Message.Completed { content; _ } ->
          "tool:" ^ name ^ ":completed:["
          ^ String.concat ","
              (List.map
                 (function
                   | Message.ToolText { text } -> "text:" ^ text
                   | Message.ToolFile { uri; name; _ } ->
                       "file:" ^ opt_s name ^ ":" ^ uri)
                 content)
          ^ "]"
      | Message.Error { error; _ } ->
          "tool:" ^ name ^ ":error:" ^ error.Message.message)

let msg_s = function
  | Message.User m ->
      Printf.sprintf "user|%s|%Ld|%s" m.base.id m.base.time_created m.text
  | Message.Assistant m ->
      Printf.sprintf "assistant|%s|%Ld|%s|%s/%s|err=%s|completed=%s|[%s]"
        m.base.id m.base.time_created m.agent m.model.providerID m.model.id
        (match m.error with
         | None -> "<none>"
         | Some e -> e.type_ ^ ":" ^ e.message)
        (match m.time_completed with
         | None -> "<none>"
         | Some n -> Int64.to_string n)
        (String.concat "," (List.map content_s m.content))
  | Message.Other m ->
      Printf.sprintf "other|%s|%Ld|%s" m.base.id m.base.time_created m.text

let form_value_s = function
  | Mini_service.Str s -> "str:" ^ s
  | Mini_service.Num n -> "num:" ^ string_of_float n
  | Mini_service.Bool b -> "bool:" ^ bool_s b
  | Mini_service.Str_list xs -> "list:[" ^ String.concat "," xs ^ "]"

let answers_s answers =
  String.concat ","
    (List.map (fun (k, v) -> k ^ "=" ^ form_value_s v) answers)

let json_answers_s answers =
  String.concat ","
    (List.map (fun (k, v) -> k ^ "=" ^ Json.to_string v) answers)

let action_s = function
  | Mini_live.Continue -> "continue"
  | Mini_live.Exit -> "exit"
  | Mini_live.Submit t -> "submit:" ^ t
  | Mini_live.Shell_submit t -> "shell_submit:" ^ t
  | Mini_live.New_session -> "new_session"
  | Mini_live.Compact -> "compact"
  | Mini_live.Settings -> "settings"
  | Mini_live.Editor -> "editor"
  | Mini_live.Interrupt -> "interrupt"
  | Mini_live.Clear_screen -> "clear_screen"
  | Mini_live.Command_palette -> "command_palette"
  | Mini_live.Agent_cycle -> "agent_cycle"
  | Mini_live.Variant_cycle -> "variant_cycle"
  | Mini_live.Status m -> "status:" ^ m
  | Mini_live.Queued d -> "queued:" ^ delivery_s d
  | Mini_live.Enqueued -> "enqueued"
  | Mini_live.Permission_reply r ->
      Printf.sprintf "permission_reply:%s:%s:%s:%s" r.session_id
        r.request_id
        (match r.decision with
         | Permission.Once -> "once"
         | Permission.Always -> "always"
         | Permission.Reject -> "reject")
        (opt_s r.message)
  | Mini_live.Form_reply r ->
      Printf.sprintf "form_reply:%s:%s:[%s]" r.session_id r.form_id
        (answers_s r.answer)
  | Mini_live.Form_outcome outcome -> (
      match outcome with
      | Form_present.Answered answers ->
          "form_outcome:answered:[" ^ json_answers_s answers ^ "]"
      | Form_present.Cancelled -> "form_outcome:cancelled")
  | Mini_live.Form_cancelled -> "form_cancelled"

let dump_state label (s : Mini_live.state) =
  let m = s.mini in
  line (label ^ ".running") (bool_s (Mini_live.is_running s));
  line (label ^ ".pending_count")
    (string_of_int (Mini_live.pending_count s));
  line (label ^ ".footer_view")
    (match Mini_live.footer_view s with
     | Mini_live.Prompt_blocker -> "prompt"
     | Mini_live.Permission_blocker -> "permission"
     | Mini_live.Form_blocker -> "form");
  line (label ^ ".awaiting") (bool_s (Mini_live.awaiting_blocker s));
  line (label ^ ".leader") (bool_s s.leader);
  line (label ^ ".frame") (string_of_int s.frame);
  line (label ^ ".next_id") (string_of_int s.next_id);
  line (label ^ ".last_error") (opt_s s.last_error);
  line (label ^ ".session") m.session.id;
  line (label ^ ".input") m.input;
  line (label ^ ".cursor") (string_of_int m.cursor);
  line (label ^ ".mode")
    (match m.mode with Mini.Normal -> "normal" | Mini.Shell -> "shell");
  line (label ^ ".phase")
    (match m.phase with Mini.Idle -> "idle" | Mini.Running -> "running");
  line (label ^ ".first") (bool_s m.first);
  line (label ^ ".agent") m.agent;
  line (label ^ ".model") (m.provider ^ "/" ^ m.model);
  line (label ^ ".variant") (opt_s m.variant);
  line (label ^ ".status") m.status;
  line (label ^ ".notice") m.notice;
  line (label ^ ".interrupt_armed") (bool_s m.interrupt_armed);
  line (label ^ ".exit_armed") (bool_s m.exit_armed);
  lines (label ^ ".entries")
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       m.entries);
  lines (label ^ ".history") m.history;
  lines (label ^ ".attachments") (List.map chip_s m.attachments);
  line (label ^ ".queue.active")
    (match s.queue.active with None -> "<none>" | Some p -> prompt_s p);
  lines (label ^ ".queue.queued") (List.map prompt_s s.queue.queued);
  line (label ^ ".queue.closed") (bool_s s.queue.closed);
  lines (label ^ ".pending")
    (List.map
       (fun (q : Mini_service.queued_prompt) ->
         Printf.sprintf "%s|%s|%s|%Ld|[%s]" q.message_id q.text
           (delivery_s q.delivery) q.admitted_at
           (String.concat "," (List.map chip_s q.files)))
       s.pending);
  line (label ^ ".turn")
    (match s.turn with
     | None -> "<none>"
     | Some turn ->
         "[" ^ String.concat "," (List.map content_s (Turn.content turn))
         ^ "]");
  line (label ^ ".permission")
    (match s.permission with
     | None -> "<none>"
     | Some (req, footer) ->
         Printf.sprintf "%s|%s|stage=%s|selected=%s|message=%s|can_always=%s"
           req.id req.action
           (match footer.stage with
            | Mini_service.Permission -> "permission"
            | Mini_service.Always -> "always"
            | Mini_service.Reject_stage -> "reject")
           (Mini_service.permission_label footer.selected)
           footer.message (bool_s footer.can_always));
  line (label ^ ".form")
    (match s.form with
     | None -> "<none>"
     | Some (form, footer) ->
         Printf.sprintf "%s|field=%d|selected=%d|editing=%s|error=%s|answers=[%s]|custom=[%s]"
           form.id footer.field footer.selected (bool_s footer.editing)
           footer.error (answers_s footer.answers)
           (String.concat ","
              (List.map (fun (k, v) -> k ^ "=" ^ v) footer.custom_text)));
  line (label ^ ".form_view")
    (match s.form_view with
     | None -> "<none>"
     | Some view ->
         Printf.sprintf "%s|tab=%d|selected=%d|editing=%s|text=%s|error=%s|answers=[%s]"
           view.view_title view.tab view.selected (bool_s view.editing)
           view.text view.error (json_answers_s view.answers));
  lines (label ^ ".messages") (List.map msg_s (Session.history m.session))

let reset () =
  Message.reset_counters ();
  Session.reset_counters ();
  Session_execution.reset ();
  Mini_live.set_structured_error None

let options ?(mono = false) ?(shell_output_show = false)
    ?(turn_summary_show = false) ?(thinking_show = true)
    ?(tools_show = false) ?agent ?model () =
  {
    Mini.default_options with
    mono;
    shell_output_show;
    turn_summary_show;
    thinking_show;
    tools_show;
    agent;
    model;
  }

let fresh ?opts () =
  reset ();
  let session = Session.create "ses_1" in
  Mini_live.create ?options:opts session

let chip label uri =
  { Tui_input.uri; name = None; path = None; label; start = 0; stop = 0 }

let perm_req ?(save = Some [ "src/*"; "docs/*" ]) ?(message = Some "needs it")
    () : Permission.request =
  {
    id = "perm_1";
    session_id = "ses_1";
    action = "edit";
    resources = [ "src/a.ml"; "src/b.ml" ];
    save;
    source = None;
    message;
    required = true;
    metadata = [];
  }

let () =
  (* A: pure helpers *)
  List.iteri
    (fun i seconds ->
      line (Printf.sprintf "a.duration.%d" i)
        (Mini_live.format_duration seconds))
    [ 0.; 0.0004; 0.5; 0.9999; 1.; 1.25; 59.95; 60.; 61.; 125.9; 3600. ];
  line "a.blocker.permission"
    (Mini_live.blocker_status Mini_live.Permission_blocker);
  line "a.blocker.form" (Mini_live.blocker_status Mini_live.Form_blocker);
  line "a.blocker.prompt" (Mini_live.blocker_status Mini_live.Prompt_blocker);
  let reply, message = Mini_live.default_ask (perm_req ()) in
  line "a.default_ask"
    ((match reply with
      | Permission.Once -> "once"
      | Permission.Always -> "always"
      | Permission.Reject -> "reject")
    ^ ":" ^ opt_s message);
  reset ();
  Mini_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.auth";
         message = "boom";
         status = Some 401;
         retryAfterMs = None;
       });
  line "a.structured.mismatch"
    (match Mini_live.take_structured_error "other" with
     | None -> "<none>"
     | Some e -> e.type_);
  Mini_live.set_structured_error
    (Some
       {
         Message.type_ = "provider.auth";
         message = "boom";
         status = Some 401;
         retryAfterMs = None;
       });
  line "a.structured.match"
    (match Mini_live.take_structured_error "boom" with
     | None -> "<none>"
     | Some e -> e.type_ ^ ":" ^ e.message);
  line "a.structured.consumed"
    (match Mini_live.take_structured_error "boom" with
     | None -> "<none>"
     | Some e -> e.type_);

  (* B: create / of_mini / request_of_prompt / summary *)
  let s = fresh ~opts:(options ~agent:"plan" ~model:"openai/gpt-x" ()) () in
  dump_state "b.create" s;
  let prompt =
    Mini_service.prompt ~delivery:Mini_service.Queue
      ~files:[ chip "@a.ml" "file:///a.ml" ] "hello @a.ml"
  in
  let request = Mini_live.request_of_prompt s prompt in
  line "b.request"
    (Printf.sprintf "%s|%s|shell=%s|%s|%s/%s|%s|files=[%s]" request.session_id
       request.prompt (bool_s request.shell) request.agent
       request.model.providerID request.model.id
       (delivery_s request.delivery)
       (String.concat "," (List.map chip_s request.files)));
  let s2 = Mini_live.of_mini s.mini in
  line "b.of_mini.next_id" (string_of_int s2.next_id);
  line "b.of_mini.footer"
    (match Mini_live.footer_view s2 with
     | Mini_live.Prompt_blocker -> "prompt"
     | _ -> "blocker");
  (* summary with explicit now, mono + non-mono, shell, hidden *)
  let summary_state opts =
    reset ();
    let session = Session.create "ses_1" in
    let st = Mini_live.create ~options:opts session in
    Mini_live.begin_prompt ~now:100. st (Mini_service.prompt "hi")
  in
  let st =
    summary_state
      (options ~turn_summary_show:true ~agent:"build" ~model:"openai/gpt-x" ())
  in
  lines "b.summary"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.turn_summary_entry st ~now:102.5));
  let st =
    summary_state
      (options ~turn_summary_show:true ~mono:true ~agent:"opencode" ())
  in
  lines "b.summary.mono"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.turn_summary_entry st ~now:100.));
  let st = summary_state (options ~turn_summary_show:true ()) in
  let st =
    {
      st with
      queue =
        {
          st.queue with
          active = Some (Mini_service.prompt ~shell:true "ls");
        };
    }
  in
  lines "b.summary.shell"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.turn_summary_entry st ~now:200.));
  let st = summary_state (options ~turn_summary_show:false ()) in
  lines "b.summary.hidden"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.turn_summary_entry st ~now:200.));

  (* C: entries_of_content / tool_entry_text / live *)
  let tool_completed =
    Message.Tool
      {
        id = "t1";
        name = "edit";
        executed = None;
        native = None;
        state =
          Message.Completed
            {
              input = [];
              content =
                [
                  Message.ToolText { text = "done" };
                  Message.ToolFile
                    { uri = "file:///x"; mime = "text/plain"; name = None };
                  Message.ToolFile
                    {
                      uri = "file:///y";
                      mime = "text/plain";
                      name = Some "y.txt";
                    };
                ];
              metadata = None;
            };
        time_created = 1L;
        time_ran = None;
        time_completed = None;
      }
  in
  let tool_error =
    Message.Tool
      {
        id = "t2";
        name = "bash";
        executed = None;
        native = None;
        state =
          Message.Error
            {
              input = [];
              error =
                {
                  Message.type_ = "tool";
                  message = "failed hard";
                  status = None;
                  retryAfterMs = None;
                };
              content = None;
              metadata = None;
            };
        time_created = 1L;
        time_ran = None;
        time_completed = None;
      }
  in
  let tool_streaming =
    Message.Tool
      {
        id = "t3";
        name = "read";
        executed = None;
        native = None;
        state = Message.Streaming { input = "" };
        time_created = 1L;
        time_ran = None;
        time_completed = None;
      }
  in
  let content =
    [
      Message.Text { text = "hello"; native = None };
      Message.Text { text = ""; native = None };
      Message.Reasoning
        {
          text = "pondering";
          native = None;
          time_created = None;
          time_completed = None;
        };
      Message.Reasoning
        {
          text = "Thinking: already";
          native = None;
          time_created = None;
          time_completed = None;
        };
      Message.Reasoning
        {
          text = "  ";
          native = None;
          time_created = None;
          time_completed = None;
        };
      tool_completed;
      tool_error;
      tool_streaming;
      Message.Compaction_part
        { provider = "openai"; id = None; encrypted = None; text = Some "sum" };
    ]
  in
  let dump_entries label opts =
    lines label
      (List.map
         (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
         (Mini_live.entries_of_content opts content))
  in
  dump_entries "c.entries.default" (options ());
  dump_entries "c.entries.tools" (options ~tools_show:true ());
  dump_entries "c.entries.nothink" (options ~thinking_show:false ());
  line "c.tool_text.streaming"
    (Mini_live.tool_entry_text "read" (Message.Streaming { input = "" }));
  line "c.tool_text.running"
    (Mini_live.tool_entry_text "read"
       (Message.Running { input = []; metadata = []; data = None }));
  let s = fresh () in
  lines "c.live_entries.none"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.live_entries s));
  line "c.live_message.none"
    (match Mini_live.live_message s with None -> "<none>" | Some m -> msg_s m);

  (* D: submit lifecycle: admit/queue/promote/finish/fail/interrupt *)
  let s = fresh ~opts:(options ~model:"openai/gpt-x" ()) () in
  let s, action = Mini_live.submit_text s "first prompt" in
  line "d.submit.action" (action_s action);
  dump_state "d.submit" s;
  let s = Mini_live.on_turn_event s (Turn.Text_ev "partial ") in
  let s = Mini_live.on_turn_event s (Turn.Text_ev "answer") in
  let s =
    Mini_live.on_turn_event s (Turn.Finish_ev (Turn.Stop, None))
  in
  lines "d.live_entries"
    (List.map
       (fun (e : Mini.entry) -> entry_kind_s e.kind ^ ":" ^ e.text)
       (Mini_live.live_entries s));
  (* while running: admit steer + queue, enqueue shell + local *)
  let s, action = Mini_live.submit_text s "second" in
  line "d.admit.action" (action_s action);
  let s, action =
    Mini_live.submit_text s ~delivery:Mini_service.Queue "third"
  in
  line "d.admit_queue.action" (action_s action);
  let s, action = Mini_live.submit_text s ~shell:true "ls -la" in
  line "d.enqueue_shell.action" (action_s action);
  let s, action = Mini_live.submit_text s "/compact" in
  line "d.enqueue_compact.action" (action_s action);
  dump_state "d.running" s;
  lines "d.footer" (Mini_live.footer_lines ~width:40 ~height:10 s);
  line "d.footer_cursor"
    (match Mini_live.footer_cursor ~width:40 ~height:10 s with
     | None -> "<none>"
     | Some (r, c) -> Printf.sprintf "%d,%d" r c);
  (* steer/queue/cancel pending *)
  let pending_id = (List.hd s.pending).message_id in
  let s = Mini_live.queue_pending s pending_id in
  dump_state "d.queue_pending" s;
  let s = Mini_live.steer_pending s pending_id in
  let s = Mini_live.cancel_pending s "msg_missing" in
  dump_state "d.steer_pending" s;
  (* finish promotes durable pending first *)
  let s, next, error = Mini_live.finish_turn s in
  line "d.finish.next"
    (match next with None -> "<none>" | Some p -> prompt_s p);
  line "d.finish.error" (opt_s error);
  dump_state "d.finish" s;
  (* fail promotes next pending *)
  let s, next, error = Mini_live.fail_turn s "provider exploded" in
  line "d.fail.next" (match next with None -> "<none>" | Some p -> prompt_s p);
  line "d.fail.error" (opt_s error);
  dump_state "d.fail" s;
  (* interrupt promotes shell enqueue *)
  let s, next = Mini_live.interrupt_turn s in
  line "d.interrupt.next"
    (match next with None -> "<none>" | Some p -> prompt_s p);
  dump_state "d.interrupt" s;
  (* finish shell turn (no finish event) then local compact applied *)
  let s, next, error = Mini_live.finish_turn s in
  line "d.finish2.next"
    (match next with None -> "<none>" | Some p -> prompt_s p);
  line "d.finish2.error" (opt_s error);
  dump_state "d.finish2" s;
  let s, next, error = Mini_live.finish_turn s in
  line "d.finish3.next"
    (match next with None -> "<none>" | Some p -> prompt_s p);
  line "d.finish3.error" (opt_s error);
  dump_state "d.finish3" s;
  (* idle finish/fail/interrupt *)
  let s, next, error = Mini_live.finish_turn s in
  line "d.idle_finish"
    ((match next with None -> "<none>" | Some p -> p.text) ^ ":" ^ opt_s error);
  let s, next, error = Mini_live.fail_turn s "idle fail" in
  line "d.idle_fail"
    ((match next with None -> "<none>" | Some p -> p.text) ^ ":" ^ opt_s error);
  dump_state "d.idle_fail_state" s;
  let s, next = Mini_live.interrupt_turn s in
  line "d.idle_interrupt"
    (match next with None -> "<none>" | Some p -> p.text);

  (* E: submit variants idle *)
  let submit_case label ?delivery ?shell ?files text =
    let s = fresh () in
    let s, action = Mini_live.submit_text s ?delivery ?shell ?files text in
    line (label ^ ".action") (action_s action);
    dump_state label s
  in
  submit_case "e.empty" "";
  submit_case "e.spaces" "   ";
  submit_case "e.settings" "/settings";
  submit_case "e.editor" " /editor ";
  submit_case "e.exit" "/exit";
  submit_case "e.new" "/new";
  submit_case "e.compact" "/compact";
  submit_case "e.goal" "/goal ship it";
  submit_case "e.shell" ~shell:true "echo hi";
  submit_case "e.files" ~files:[ chip "@a.ml" "file:///a.ml" ] "see @a.ml";
  (* attachments sync path *)
  let s = fresh () in
  let s =
    {
      s with
      mini =
        {
          s.mini with
          attachments =
            [ chip "@a.ml" "file:///a.ml"; chip "@gone" "file:///gone" ];
        };
    }
  in
  let s, action = Mini_live.submit_text s "see @a.ml please" in
  line "e.attach.action" (action_s action);
  dump_state "e.attach" s;
  (* close then submit *)
  let s = fresh () in
  let s, action = Mini_live.submit_text s "work" in
  line "e.close_submit.action" (action_s action);
  let s, abort = Mini_live.close s in
  line "e.close.abort" (bool_s abort);
  dump_state "e.close" s;
  let s, action = Mini_live.submit_text s "again" in
  line "e.closed_submit.action" (action_s action);
  dump_state "e.closed_submit" s;
  (* close with shell active *)
  let s = fresh () in
  let s, _ = Mini_live.submit_text s ~shell:true "sleep 9" in
  let _s, abort = Mini_live.close s in
  line "e.close_shell.abort" (bool_s abort)

let () =
  (* F: permission blocker *)
  let s = fresh () in
  lines "f.lines.none" (Mini_live.permission_lines ~width:40 s);
  let s = Mini_live.request_permission s (perm_req ()) in
  dump_state "f.request" s;
  lines "f.lines" (Mini_live.permission_lines ~width:40 s);
  lines "f.footer" (Mini_live.footer_lines ~width:40 ~height:10 s);
  line "f.footer_cursor"
    (match Mini_live.footer_cursor ~width:40 ~height:10 s with
     | None -> "<none>"
     | Some (r, c) -> Printf.sprintf "%d,%d" r c);
  let step label s key =
    let s, action = Mini_live.step_key s key in
    line (label ^ ".action") (action_s action);
    dump_state label s;
    s
  in
  let s = step "f.right" s Mini.Right in
  lines "f.right.lines" (Mini_live.permission_lines ~width:40 s);
  let s = step "f.enter_always" s Mini.Enter in
  lines "f.always.lines" (Mini_live.permission_lines ~width:40 s);
  let s = step "f.right_cancel" s Mini.Right in
  let s = step "f.enter_cancel" s Mini.Enter in
  let s = step "f.escape" s Mini.Escape in
  lines "f.reject.lines" (Mini_live.permission_lines ~width:40 s);
  let s = step "f.type_no" s (Mini.Char "no") in
  let s = step "f.backspace" s Mini.Backspace in
  let _s = step "f.enter_reject" s Mini.Enter in
  (* once path *)
  let s = fresh () in
  let s = Mini_live.request_permission s (perm_req ~save:None ~message:None ()) in
  lines "f.once.lines" (Mini_live.permission_lines ~width:32 s);
  let _s = step "f.once_enter" s Mini.Enter in
  (* always confirm path, save = ["*"] *)
  let s = fresh () in
  let s = Mini_live.request_permission s (perm_req ~save:(Some [ "*" ]) ()) in
  let s = step "f.star_right" s Mini.Right in
  let s = step "f.star_enter" s Mini.Enter in
  lines "f.star.lines" (Mini_live.permission_lines ~width:48 s);
  let _s = step "f.star_confirm" s Mini.Enter in
  (* ctrl-c reject, left wrap *)
  let s = fresh () in
  let s = Mini_live.request_permission s (perm_req ()) in
  let s = step "f.left_wrap" s Mini.Left in
  let _s = step "f.ctrl_c" s Mini.Ctrl_c in

  (* G: Mini_service form blocker *)
  let field ?title ?required ?default ?options ?custom ?placeholder
      ?min_length ?max_length ?pattern ?url ?conditional key field_type =
    Mini_service.form_field ?title ?required ?default ?options ?custom
      ?placeholder ?min_length ?max_length ?pattern ?url ?conditional ~key
      field_type
  in
  let opt value label : Mini_service.form_option =
    { value; label; description = None }
  in
  let form1 : Mini_service.form =
    {
      id = "form_1";
      session_id = "ses_1";
      fields =
        [
          field ~title:"Color" ~required:true
            ~options:[ opt "red" "Red"; opt "blue" "Blue" ]
            ~custom:true "color" Mini_service.F_string;
          field ~title:"Count" "count" Mini_service.F_integer;
          field ~title:"Ok?" ~default:(Mini_service.Bool true) "ok"
            Mini_service.F_boolean;
        ];
    }
  in
  let s = fresh () in
  lines "g.lines.none" (Mini_live.form_lines ~width:40 s);
  let s, message = Mini_live.request_form s form1 in
  line "g.request.message" (opt_s message);
  dump_state "g.request" s;
  lines "g.lines" (Mini_live.form_lines ~width:40 s);
  lines "g.footer" (Mini_live.footer_lines ~width:40 ~height:10 s);
  let s = step "g.down" s Mini.Down in
  let s = step "g.enter_blue" s Mini.Enter in
  lines "g.count.lines" (Mini_live.form_lines ~width:40 s);
  dump_state "g.count" s;
  let s = step "g.type_42" s (Mini.Char "42") in
  let s = step "g.enter_count" s Mini.Enter in
  lines "g.ok.lines" (Mini_live.form_lines ~width:40 s);
  let s = step "g.enter_ok" s Mini.Enter in
  dump_state "g.after_ok" s;
  let _s = step "g.enter_confirm" s Mini.Enter in
  (* escape cancels *)
  let s = fresh () in
  let s, _ = Mini_live.request_form s form1 in
  let _s = step "g.escape" s Mini.Escape in
  (* unsupported forms *)
  let unsupported label form =
    let s = fresh () in
    let s, message = Mini_live.request_form s form in
    line (label ^ ".message") (opt_s message);
    dump_state label s
  in
  unsupported "g.unsupported.empty"
    { Mini_service.id = "f0"; session_id = "ses_1"; fields = [] };
  unsupported "g.unsupported.unknown"
    {
      Mini_service.id = "f1";
      session_id = "ses_1";
      fields = [ field "x" (Mini_service.F_unknown "widget") ];
    };
  unsupported "g.unsupported.conditional"
    {
      Mini_service.id = "f2";
      session_id = "ses_1";
      fields = [ field ~conditional:true "x" Mini_service.F_string ];
    };
  unsupported "g.unsupported.pattern"
    {
      Mini_service.id = "f3";
      session_id = "ses_1";
      fields = [ field ~pattern:"^a" "x" Mini_service.F_string ];
    };
  (* single boolean form replies immediately on pick *)
  let single : Mini_service.form =
    {
      id = "form_single";
      session_id = "ses_1";
      fields = [ field ~title:"Proceed?" "proceed" Mini_service.F_boolean ];
    }
  in
  let s = fresh () in
  let s, _ = Mini_live.request_form s single in
  let s = step "g.single_down" s Mini.Down in
  let _s = step "g.single_enter" s Mini.Enter in
  (* multiselect + textual string *)
  let multi : Mini_service.form =
    {
      id = "form_multi";
      session_id = "ses_1";
      fields =
        [
          field ~title:"Tags"
            ~options:[ opt "a" "A"; opt "b" "B" ]
            "tags" Mini_service.F_multiselect;
          field ~title:"Name" ~required:true "name" Mini_service.F_string;
        ];
    }
  in
  let s = fresh () in
  let s, _ = Mini_live.request_form s multi in
  lines "g.multi.lines" (Mini_live.form_lines ~width:40 s);
  let s = step "g.multi_enter_a" s Mini.Enter in
  dump_state "g.multi_after_a" s;
  let s = step "g.multi_down" s Mini.Down in
  let s = step "g.multi_enter_b" s Mini.Enter in
  dump_state "g.multi_after_b" s

let () =
  (* H: Form_present view blocker *)
  let fp_field ?title ?description ?(required = false) ?(custom = false)
      ?default ?(options = []) key type_ : Form_present.field =
    {
      key;
      title;
      description;
      type_;
      required;
      custom;
      default;
      options;
    }
  in
  let view =
    Form_present.create_view ~title:"Pick things"
      ~fields:
        [
          fp_field ~title:"Color" ~required:true ~custom:true
            ~options:[ ("red", "Red", Some "warm"); ("blue", "Blue", None) ]
            "color" "string";
          fp_field ~title:"Count" ~default:"3" "count" "integer";
          fp_field ~title:"Tags"
            ~options:[ ("a", "A", None); ("b", "B", None) ]
            "tags" "multiselect";
        ]
  in
  lines "h.view_lines" (Mini_live.form_view_lines ~width:40 view);
  let s = fresh () in
  let s = { s with form_view = Some view } in
  dump_state "h.state" s;
  lines "h.footer" (Mini_live.footer_lines ~width:40 ~height:12 s);
  line "h.cursor"
    (match Mini_live.footer_cursor ~width:40 ~height:12 s with
     | None -> "<none>"
     | Some (r, c) -> Printf.sprintf "%d,%d" r c);
  let step label s key =
    let s, action = Mini_live.step_key s key in
    line (label ^ ".action") (action_s action);
    dump_state label s;
    s
  in
  let s = step "h.down" s Mini.Down in
  let s = step "h.enter_blue" s Mini.Enter in
  lines "h.count_lines"
    (match s.form_view with
     | None -> []
     | Some v -> Mini_live.form_view_lines ~width:40 v);
  line "h.count_cursor"
    (match Mini_live.footer_cursor ~width:40 ~height:12 s with
     | None -> "<none>"
     | Some (r, c) -> Printf.sprintf "%d,%d" r c);
  let s = step "h.backspace" s Mini.Backspace in
  let s = step "h.type_7" s (Mini.Char "7") in
  let s = step "h.tab" s Mini.Tab in
  lines "h.tags_lines"
    (match s.form_view with
     | None -> []
     | Some v -> Mini_live.form_view_lines ~width:40 v);
  let s = step "h.space_a" s (Mini.Char " ") in
  let s = step "h.down_b" s Mini.Down in
  let s = step "h.space_b" s (Mini.Char " ") in
  let s = step "h.enter_tags" s Mini.Enter in
  lines "h.review_lines"
    (match s.form_view with
     | None -> []
     | Some v -> Mini_live.form_view_lines ~width:40 v);
  let _s = step "h.enter_submit" s Mini.Enter in
  (* escape cancels view *)
  let s = fresh () in
  let s = { s with form_view = Some view } in
  let _s = step "h.escape" s Mini.Escape in
  (* permission wins over form_view *)
  let s = fresh () in
  let s = { s with form_view = Some view } in
  let s =
    Mini_live.request_permission s
      {
        id = "perm_9";
        session_id = "ses_1";
        action = "bash";
        resources = [];
        save = None;
        source = None;
        message = None;
        required = false;
        metadata = [];
      }
  in
  line "h.perm_wins.footer"
    (match Mini_live.footer_view s with
     | Mini_live.Permission_blocker -> "permission"
     | Mini_live.Form_blocker -> "form"
     | Mini_live.Prompt_blocker -> "prompt");
  lines "h.perm_wins.footer_lines"
    (Mini_live.footer_lines ~width:40 ~height:12 s)

let () =
  (* I: step_key prompt path *)
  let step label s key =
    let s, action = Mini_live.step_key s key in
    line (label ^ ".action") (action_s action);
    dump_state label s;
    s
  in
  let s = fresh () in
  let s = step "i.type_h" s (Mini.Char "h") in
  let s = step "i.type_i" s (Mini.Char "i") in
  let s = step "i.left" s Mini.Left in
  let s = step "i.type_X" s (Mini.Char "X") in
  let s = step "i.backspace" s Mini.Backspace in
  let s = step "i.ctrl_a" s Mini.Ctrl_a in
  let s = step "i.ctrl_e" s Mini.Ctrl_e in
  let s = step "i.ctrl_w" s Mini.Ctrl_w in
  let s = step "i.paste" s (Mini.Paste "hello world") in
  let s = step "i.ctrl_x" s Mini.Ctrl_x in
  let s = step "i.enter_leader" s Mini.Enter in
  dump_state "i.after_leader_enter" s;
  (* empty enter steers pending while running *)
  let s = fresh () in
  let s, _ = Mini_live.submit_text s "run me" in
  let s, _ = Mini_live.submit_text s "queued one" in
  let s = step "i.empty_enter_steer" s Mini.Enter in
  dump_state "i.steered" s;
  (* interrupt sync vs async *)
  let s = fresh () in
  let s, _ = Mini_live.submit_text s "run me" in
  let s =
    Mini_live.on_turn_event s (Turn.Text_ev "partial")
  in
  let _s = step "i.ctrl_c_sync" s Mini.Ctrl_c in
  let s = fresh () in
  let s, _ = Mini_live.submit_text s "run me" in
  let s, action = Mini_live.step_key ~async:true s Mini.Escape in
  line "i.escape_async.action" (action_s action);
  dump_state "i.escape_async" s;
  (* misc keys idle *)
  let s = fresh () in
  let s = step "i.tab" s Mini.Tab in
  let s = step "i.shift_tab" s Mini.Shift_tab in
  let s = step "i.ctrl_l" s Mini.Ctrl_l in
  let s = step "i.ctrl_p" s Mini.Ctrl_p in
  let s = step "i.ctrl_t" s Mini.Ctrl_t in
  let s = step "i.ctrl_c_idle" s Mini.Ctrl_c in
  let s = step "i.ctrl_c_exit" s Mini.Ctrl_c in
  dump_state "i.after_exit" s;
  let s = fresh () in
  let _s = step "i.eof" s Mini.Eof in
  (* enter on settings via keys *)
  let s = fresh () in
  let s = step "i.type_settings" s (Mini.Paste "/settings") in
  let _s = step "i.enter_settings" s Mini.Enter in

  (* J: render / scrollback / tick *)
  let s = fresh () in
  let s, _ = Mini_live.submit_text s "hello there" in
  let s = Mini_live.on_turn_event s (Turn.Text_ev "streaming\nanswer") in
  lines "j.scrollback" (Mini_live.scrollback_lines ~width:24 s);
  lines "j.render_lines" (Mini_live.render_lines ~width:24 ~height:8 s);
  line "j.render" (Mini_live.render ~width:24 ~height:8 s);
  lines "j.render_tiny" (Mini_live.render_lines ~width:1 ~height:1 s);
  let s = Mini_live.tick s in
  line "j.tick.frame" (string_of_int s.frame);
  let s = Mini_live.tick s in
  line "j.tick2.frame" (string_of_int s.frame);
  let s, _, _ = Mini_live.finish_turn s in
  let s = Mini_live.tick s in
  line "j.tick_idle.frame" (string_of_int s.frame);
  dump_state "j.final" s

(* K: synchronous run loop with scripted transport. Ask steps
   apply scripted keys to a dummy permission footer (identical
   permission_create state) to decide the reply, mirroring the
   SLA scripted ask; a raise is modelled as Error (the real
   run loop does not catch transport exceptions). *)
type script_step =
  | Emit of Turn.event
  | Ask of Permission.request * Mini.key list

type script = { steps : script_step list; result : (unit, string) result }

let run_case label scripts text =
  let initial = fresh ~opts:(options ~model:"openai/gpt-x" ()) () in
  let scripts = ref scripts in
  let frames = ref 0 in
  let settles = ref 0 in
  let decisions = ref [] in
  let requests = ref [] in
  let pending_keys = ref [] in
  let ask request =
    let dummy = Mini_live.request_permission initial request in
    let rec go state = function
      | [] -> Mini_live.default_ask request
      | key :: rest -> (
          let state, action = Mini_live.step_permission state key in
          match action with
          | Mini_live.Permission_reply reply ->
              (reply.decision, reply.message)
          | _ -> go state rest)
    in
    let reply = go dummy !pending_keys in
    decisions := !decisions @ [ reply ];
    reply
  in
  let transport (request : Mini_live.request) emit ask_with_footer =
    requests := !requests @ [ request ];
    let script =
      match !scripts with
      | [] -> { steps = []; result = Ok () }
      | script :: rest ->
          scripts := rest;
          script
    in
    List.iter
      (fun step ->
        match step with
        | Emit event -> emit event
        | Ask (req, keys) ->
            pending_keys := keys;
            ignore (ask_with_footer req))
      script.steps;
    script.result
  in
  let s, action =
    Mini_live.run ~ask
      ~on_frame:(fun _ -> incr frames)
      ~on_settle:(fun _ -> incr settles)
      initial transport text
  in
  line (label ^ ".action") (action_s action);
  line (label ^ ".frames") (string_of_int !frames);
  line (label ^ ".settles") (string_of_int !settles);
  line (label ^ ".scripts_left") (string_of_int (List.length !scripts));
  lines (label ^ ".requests")
    (List.map
       (fun (r : Mini_live.request) ->
         Printf.sprintf "%s|%s|shell=%s|%s|%s/%s|%s" r.session_id r.prompt
           (bool_s r.shell) r.agent r.model.providerID r.model.id
           (delivery_s r.delivery))
       !requests);
  lines (label ^ ".ask_decisions")
    (List.map
       (fun (decision, message) ->
         (match decision with
          | Permission.Once -> "once"
          | Permission.Always -> "always"
          | Permission.Reject -> "reject")
         ^ ":" ^ opt_s message)
       !decisions);
  dump_state label s

let () =
  run_case "k.simple"
    [
      {
        steps =
          [
            Emit (Turn.Text_ev "hello ");
            Emit (Turn.Text_ev "world");
            Emit (Turn.Finish_ev (Turn.Stop, None));
          ];
        result = Ok ();
      };
    ]
    "say hi";
  run_case "k.ask_once"
    [
      {
        steps =
          [
            Emit (Turn.Text_ev "working");
            Ask (perm_req (), [ Mini.Enter ]);
            Emit (Turn.Finish_ev (Turn.Stop, None));
          ];
        result = Ok ();
      };
    ]
    "do edit";
  run_case "k.ask_default"
    [
      {
        steps =
          [
            Ask (perm_req (), [ Mini.Right ]);
            Emit (Turn.Finish_ev (Turn.Stop, None));
          ];
        result = Ok ();
      };
    ]
    "do edit";
  run_case "k.error"
    [
      {
        steps = [ Emit (Turn.Text_ev "partial") ];
        result = Error "Free usage limit reached";
      };
    ]
    "say hi";
  run_case "k.no_finish"
    [ { steps = [ Emit (Turn.Text_ev "partial") ]; result = Ok () } ]
    "say hi";
  run_case "k.finish_error"
    [
      {
        steps =
          [ Emit (Turn.Finish_ev (Turn.Error, Some "model blew up")) ];
        result = Ok ();
      };
    ]
    "say hi";
  run_case "k.settings" [] "/settings";
  run_case "k.empty" [] ""

let () =
  (* L: engine faces present in the SLA port (create/snapshot/
     drain/wait_idle/tick/interrupt/close). engine_submit/
     step_key/ask/present_form/run_loop are GAPs. *)
  let transport _request _emit _ask = Ok () in
  let s = fresh () in
  let engine = Mini_live.create_engine transport s in
  let seq, state = Mini_live.engine_snapshot engine in
  line "l.create.seq" (string_of_int seq);
  dump_state "l.create" state;
  lines "l.drain" (List.map action_s (Mini_live.engine_drain_events engine));
  line "l.wait_idle"
    (bool_s (Mini_live.engine_wait_idle engine ~timeout:0.));
  Mini_live.engine_tick engine;
  let seq, _ = Mini_live.engine_snapshot engine in
  line "l.tick_idle.seq" (string_of_int seq);
  line "l.interrupt_idle" (bool_s (Mini_live.engine_interrupt engine));
  let seq, state = Mini_live.engine_snapshot engine in
  line "l.interrupt_idle.seq" (string_of_int seq);
  dump_state "l.interrupt_idle" state;
  Mini_live.engine_close engine;
  Mini_live.engine_close engine;
  let seq, _ = Mini_live.engine_snapshot engine in
  line "l.close.seq" (string_of_int seq);
  (* running engine *)
  let s = fresh () in
  let s, _ = Mini_live.submit_text s "run me" in
  let engine = Mini_live.create_engine transport s in
  Mini_live.engine_tick engine;
  let seq, state = Mini_live.engine_snapshot engine in
  line "l.tick_running.seq" (string_of_int seq);
  line "l.tick_running.frame" (string_of_int state.frame);
  line "l.interrupt_running" (bool_s (Mini_live.engine_interrupt engine));
  let seq, state = Mini_live.engine_snapshot engine in
  line "l.interrupt_running.seq" (string_of_int seq);
  dump_state "l.interrupt_running" state

let () =
  (* M: transport_of_runner *)
  let s = fresh ~opts:(options ~model:"openai/gpt-x" ()) () in
  let s, _ = Mini_live.submit_text s "hello runner" in
  let config : Runner_routing.config =
    {
      script =
        Ok
          [
            Turn.Text_ev "streamed";
            Turn.Finish_ev (Turn.Stop, None);
          ];
      last_request = None;
    }
  in
  let transport =
    Mini_live.transport_of_runner ~config ~agent:"build"
      ~system:[ "sys prompt" ] ()
  in
  let request =
    Mini_live.request_of_prompt s (Mini_service.prompt "hello runner")
  in
  let events = ref [] in
  let result =
    transport request
      (fun event -> events := !events @ [ event ])
      Mini_live.default_ask
  in
  line "m.ok.result"
    (match result with Ok () -> "ok" | Error e -> "error:" ^ e);
  lines "m.ok.events"
    (List.map
       (function
         | Turn.Text_ev t -> "text:" ^ t
         | Turn.Reasoning_ev t -> "reasoning:" ^ t
         | Turn.Content_ev c -> "content:" ^ content_s c
         | Turn.Finish_ev (reason, detail) ->
             "finish:"
             ^ (match reason with
                | Turn.Stop -> "stop"
                | Turn.Length -> "length"
                | Turn.Tool_calls -> "tool_calls"
                | Turn.Content_filter -> "content_filter"
                | Turn.Error -> "error"
                | Turn.Unknown -> "unknown")
             ^ ":" ^ opt_s detail)
       !events);
  line "m.ok.last_request"
    (match config.last_request with
     | None -> "<none>"
     | Some r ->
         Printf.sprintf "%s|%s|%s/%s|step=%d|attempt=%d|last=%s|system=[%s]|history=%d"
           r.session_id r.agent r.model.providerID r.model.id r.step
           r.attempt (bool_s r.last_step)
           (String.concat "," r.system)
           (List.length r.history));
  line "m.ok.structured"
    (match Mini_live.take_structured_error "anything" with
     | None -> "<none>"
     | Some e -> e.type_);
  config.script <-
    Error
      {
        Message.type_ = "auth";
        message = "bad key";
        status = Some 401;
        retryAfterMs = None;
      };
  let result =
    transport request (fun _ -> ()) Mini_live.default_ask
  in
  line "m.error.result"
    (match result with Ok () -> "ok" | Error e -> "error:" ^ e);
  line "m.error.structured"
    (match Mini_live.take_structured_error "bad key" with
     | None -> "<none>"
     | Some e -> e.type_ ^ ":" ^ e.message)
