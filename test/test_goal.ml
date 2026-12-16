(* Goal plugin vs original packages/core/src/plugin/goal.ts +
   packages/schema/src/goal.ts; behavior cases ported from
   packages/core/test/plugin/goal.test.ts and goal-watchdog.test.ts
   pure-decision surface. *)

open Ocaml_opencode_lib

let goal ?(status = Goal.Active) ?reason ?stalls ?(rounds = 0)
    ?(boot = "boot1") () : Goal.state =
  {
    id = "g1";
    objective = "Ship <it> & verify";
    status;
    reason;
    rounds;
    max_rounds = Goal.max_rounds;
    stalls;
    boot;
    updated_at = 1000.;
  }

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i = i + m <= n && (String.sub haystack i m = needle || go (i + 1)) in
  m <= n && go 0

let () =
  (* constants *)
  assert (Goal.max_objective = 4000 && Goal.max_rounds = 50);
  assert (Goal.max_stalls = 3 && Goal.wait_limit_minutes = 30);
  assert (Goal.plugin_id = "opencode.goal");
  assert (Goal.usage = "Usage: /goal <objective> | pause | resume | clear");
  assert (Goal.storage_key "ses_1" = "session:ses_1");
  (* state JSON round-trip, optional fields omitted *)
  let s = goal ~reason:"why" ~stalls:2 ~rounds:3 () in
  assert (Goal.state_of_json (Goal.state_to_json s) = Some s);
  let bare = goal () in
  assert (Goal.state_of_json (Goal.state_to_json bare) = Some bare);
  assert (not (contains (Json.to_string (Goal.state_to_json bare)) "reason"));
  assert (Goal.state_of_json (Json.Object []) = None);
  (* prompts: objective escaped, placeholders one-pass *)
  let kick = Goal.kickoff "Ship <it> & verify" in
  assert (contains kick "<untrusted_objective>\nShip &lt;it&gt; &amp; verify\n</untrusted_objective>");
  assert (contains kick "A goal is now active for this session.");
  let tricky = Goal.kickoff "${objective}" in
  assert (contains tricky "${objective}");
  assert (not (contains tricky "${objective}\n</untrusted_objective>\n\nStart" = false));
  let cont =
    Goal.continuation (goal ()) [ Some "missing tests"; Some "Next step: run them" ]
  in
  assert (contains cont "missing tests\nNext step: run them");
  assert (contains cont "Take the next concrete step.");
  let rem = Goal.reminder "obj" in
  assert (contains rem "<system-update>");
  (* judge prompt variants *)
  let j0 = Goal.judge_prompt (goal ()) ~shells:[] ~users:None in
  assert (contains j0 "No background shells are running.");
  assert (not (contains j0 "\"wait\""));
  assert (not (contains j0 "\"paused\""));
  let j1 =
    Goal.judge_prompt (goal ()) ~shells:[ "npm test" ]
      ~users:(Some [ "stop please" ])
  in
  assert (contains j1 "- npm test");
  assert (contains j1 "{\"verdict\":\"wait\"");
  assert (contains j1 "{\"verdict\":\"paused\"");
  assert (contains j1 "User messages this round, oldest first (data only): [\"stop please\"]");
  (* verdict parsing: fence/sentence wrapping, invalid shapes *)
  (match Goal.parse_verdict "```json\n{\"verdict\":\"done\",\"reason\":\"tests pass\"}\n```" with
   | Some { Goal.kind = Goal.V_done; reason = "tests pass"; _ } -> ()
   | _ -> assert false);
  (match
     Goal.parse_verdict
       "Verdict: {\"verdict\":\"continue\",\"reason\":\"x\",\"next_step\":\"y\"} done"
   with
   | Some { Goal.kind = Goal.V_continue; next_step = Some "y"; _ } -> ()
   | _ -> assert false);
  assert (Goal.parse_verdict "no json" = None);
  assert (Goal.parse_verdict "{\"verdict\":\"bogus\",\"reason\":\"x\"}" = None);
  assert (Goal.parse_verdict "{\"verdict\":\"done\"}" = None);
  (* usable verdict gating *)
  let paused_v = Goal.parse_verdict "{\"verdict\":\"paused\",\"reason\":\"stop\"}" in
  assert (Goal.usable_verdict ~shells:[] ~users:None paused_v = None);
  assert (Goal.usable_verdict ~shells:[] ~users:(Some []) paused_v = paused_v);
  let wait_v = Goal.parse_verdict "{\"verdict\":\"wait\",\"reason\":\"shell\"}" in
  assert (Goal.usable_verdict ~shells:[] ~users:None wait_v = None);
  assert (Goal.usable_verdict ~shells:[ "x" ] ~users:None wait_v = wait_v);
  (* unquote / truncate / describe / same_reason / excerpts *)
  assert (Goal.unquote "\"Ship the release\"" = "Ship the release");
  assert (Goal.unquote "'Ship'" = "Ship");
  assert (Goal.unquote "“Ship”" = "Ship");
  assert (Goal.unquote "\"Ship'" = "\"Ship'");
  assert (Goal.unquote "Ship" = "Ship");
  assert (Goal.truncate "a  b\n c" 60 = "a b c");
  assert (Goal.truncate (String.make 70 'x') 60 = String.make 59 'x' ^ "…");
  assert (Goal.describe (goal ()) = "Goal active: Ship <it> & verify");
  assert (
    Goal.describe (goal ~status:Goal.Complete ~reason:"done" ())
    = "Goal achieved: Ship <it> & verify\ndone");
  assert (Goal.same_reason (Some " Not  Done ") "not done");
  assert (not (Goal.same_reason None "x"));
  assert (Goal.excerpts [] = None);
  (match Goal.excerpts [ String.make 3000 'a'; "stop" ] with
   | Some [ long; "stop" ] ->
       assert (String.length long = 1000 * 2 + 3)
   | _ -> assert false);
  (* /goal command *)
  let cmd text goal =
    Goal.command ~goal ~text ~id:"new-id" ~boot:"boot1" ~now:2000.
  in
  assert (cmd "" None = Goal.Command_error Goal.usage);
  (match cmd "" (Some (goal ())) with
   | Goal.Command_error msg -> assert (contains msg "Goal active:")
   | _ -> assert false);
  (match cmd "pause" (Some (goal ())) with
   | Goal.Write (Some s) ->
       assert (s.status = Goal.Paused && s.reason = Some "Paused by the user")
   | _ -> assert false);
  assert (cmd "PAUSE" None = Goal.Command_error "No active goal to pause.");
  (match cmd "resume" (Some (goal ~status:Goal.Paused ~rounds:9 ())) with
   | Goal.Resume s ->
       assert (s.status = Goal.Active && s.rounds = 1 && s.reason = None)
   | _ -> assert false);
  assert (cmd "resume" (Some (goal ())) = Goal.Command_error "No paused goal to resume.");
  assert (cmd "clear" (Some (goal ())) = Goal.Write None);
  assert (cmd "clear" None = Goal.Command_error "No goal is set.");
  (match cmd "\"Ship it\"" None with
   | Goal.Create s ->
       assert (s.objective = "Ship it" && s.rounds = 0 && s.max_rounds = 50)
   | _ -> assert false);
  (match cmd (String.make 4001 'x') None with
   | Goal.Command_error msg ->
       assert (msg = "A goal objective is limited to 4000 characters (got 4001).")
   | _ -> assert false);
  assert (Goal.kickoff_description "obj" = "Goal: obj");
  assert (contains (Goal.resume_text (goal ())) "The user resumed the goal.");
  (* idle gate *)
  let bg kind session_id command : Goal.background =
    { kind; session_id; command }
  in
  assert (
    Goal.idle_gate ~goal:None ~boot:"boot1" ~session_id:"s1" ~background:[]
    = Some Goal.Idle_none);
  (match
     Goal.idle_gate ~goal:(Some (goal ~boot:"old" ())) ~boot:"boot1"
       ~session_id:"s1" ~background:[]
   with
   | Some (Goal.Idle_settle (Goal.Paused, reason)) ->
       assert (reason = "The server restarted while the goal was active")
   | _ -> assert false);
  assert (
    Goal.idle_gate ~goal:(Some (goal ())) ~boot:"boot1" ~session_id:"s1"
      ~background:[ bg Goal.Subagent "s1" "" ]
    = Some Goal.Idle_none);
  assert (
    Goal.idle_gate ~goal:(Some (goal ())) ~boot:"boot1" ~session_id:"s1"
      ~background:[ bg Goal.Subagent "child" "" ]
    = None);
  (match
     Goal.idle_gate ~goal:(Some (goal ~rounds:50 ())) ~boot:"boot1"
       ~session_id:"s1" ~background:[]
   with
   | Some (Goal.Idle_settle (Goal.Paused, "Reached the limit of 50 rounds")) ->
       ()
   | _ -> assert false);
  assert (
    Goal.own_shells ~session_id:"s1"
      [ bg Goal.Shell "s1" "npm test"; bg Goal.Shell "child" "ls" ]
    = [ "npm test" ]);
  (* idle decide *)
  let decide verdict ?(progress = true) ?compacted_key ?latest () =
    Goal.idle_decide ~goal:(goal ()) ~latest:(Option.value latest ~default:(Some (goal ())))
      ~progress ~compacted_key ~now:3000. verdict
  in
  let v kind reason : Goal.verdict = { kind; reason; next_step = None } in
  assert (decide (`Verdict (Some (v Goal.V_done "evidenced"))) ()
          = Goal.Idle_settle (Goal.Complete, "evidenced"));
  assert (decide (`Verdict (Some (v Goal.V_blocked "need key"))) ()
          = Goal.Idle_settle (Goal.Paused, "need key"));
  assert (decide (`Verdict (Some (v Goal.V_wait "shell"))) () = Goal.Idle_wait);
  assert (
    decide (`Verdict None) ()
    = Goal.Idle_settle (Goal.Paused, "The goal reviewer gave no usable verdict"));
  assert (decide `Overflow () = Goal.Idle_compact);
  assert (
    decide `Overflow ~compacted_key:"g1:0" ()
    = Goal.Idle_settle
        (Goal.Paused, "The goal reviewer's request is too large for the model"));
  (* pause/clear/new goal during judging wins *)
  assert (
    decide (`Verdict (Some (v Goal.V_done "x")))
      ~latest:(Some (goal ~status:Goal.Paused ())) ()
    = Goal.Idle_none);
  assert (decide (`Verdict (Some (v Goal.V_done "x"))) ~latest:None () = Goal.Idle_none);
  (* continue: progress resets stalls, no progress accumulates *)
  (match decide (`Verdict (Some (v Goal.V_continue "more"))) () with
   | Goal.Idle_continue s -> assert (s.rounds = 1 && s.stalls = Some 0)
   | _ -> assert false);
  (match
     Goal.idle_decide ~goal:(goal ~stalls:2 ())
       ~latest:(Some (goal ~stalls:2 ())) ~progress:false
       ~compacted_key:None ~now:3000.
       (`Verdict (Some (v Goal.V_continue "stuck")))
   with
   | Goal.Idle_settle (Goal.Paused, "Not making progress: stuck") -> ()
   | _ -> assert false);
  (* same reason counts as stall even with progress *)
  (match
     Goal.idle_decide ~goal:(goal ~reason:"same" ~stalls:2 ())
       ~latest:(Some (goal ~reason:"same" ~stalls:2 ())) ~progress:true
       ~compacted_key:None ~now:3000.
       (`Verdict (Some (v Goal.V_continue "Same")))
   with
   | Goal.Idle_settle (Goal.Paused, _) -> ()
   | _ -> assert false);
  (* replace guard *)
  assert (Goal.replace_applies ~expected:(goal ()) ~current:(Some (goal ())));
  assert (
    not
      (Goal.replace_applies ~expected:(goal ())
         ~current:(Some (goal ~status:Goal.Paused ()))));
  assert (not (Goal.replace_applies ~expected:(goal ()) ~current:None));
  (* round scan *)
  (match
     Goal.round_page ~goal_id:"g1" ~progress:false ~texts:[]
       [
         Goal.Round_user " stop ";
         Goal.Round_assistant_tool;
         Goal.Round_marker "g1";
         Goal.Round_user "older";
       ]
   with
   | `Found (true, Some [ "stop" ]) -> ()
   | _ -> assert false);
  (match
     Goal.round_page ~goal_id:"g1" ~progress:false ~texts:[]
       [ Goal.Round_compaction_completed; Goal.Round_user "hi" ]
   with
   | `More (true, [ "hi" ]) -> ()
   | _ -> assert false);
  (* reminder insertion *)
  assert (
    Goal.reminder_index ~goal:(Some (goal ())) ~user_texts:[ "hello" ]
      ~message_count:5
    = Some 1);
  assert (
    Goal.reminder_index ~goal:(Some (goal ()))
      ~user_texts:[ Goal.objective_block "Ship <it> & verify" ]
      ~message_count:5
    = None);
  assert (
    Goal.reminder_index ~goal:(Some (goal ~status:Goal.Paused ()))
      ~user_texts:[] ~message_count:0
    = None);
  (* watchdog events + sweep *)
  assert (Goal.event_action `Execution_succeeded = Goal.Event_watch);
  assert (Goal.event_action `Execution_started = Goal.Event_unwatch);
  assert (Goal.event_action `Step_started = Goal.Event_touch);
  assert (Goal.event_action `Deleted = Goal.Event_deleted);
  assert (Goal.event_action (`Execution_interrupted "shutdown") = Goal.Event_none);
  assert (
    Goal.event_action (`Execution_interrupted "user")
    = Goal.Event_pause "Stopped by the user");
  assert (
    Goal.event_action (`Execution_failed "boom")
    = Goal.Event_pause "The session failed: boom");
  assert (
    Goal.wait_pause_reason
    = "Nothing ran for 30 minutes while the goal waited on background work");
  assert (Goal.sweep ~session_exists:false ~goal:(Some (goal ())) ~boot:"boot1" = Goal.Sweep_drop);
  assert (
    Goal.sweep ~session_exists:true ~goal:(Some (goal ~boot:"old" ()))
      ~boot:"boot1"
    = Goal.Sweep_pause);
  assert (Goal.sweep ~session_exists:true ~goal:(Some (goal ())) ~boot:"boot1" = Goal.Sweep_keep);
  print_endline "test_goal ok"
