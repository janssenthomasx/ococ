(* goal differential oracle: drives lib/goal.ml through the same
   case list as goal_harness.sla and prints canonical escaped
   lines. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code < 32 || code > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" code)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let p label value = Printf.printf "%s=%s\n" label (esc value)
let pi label value = Printf.printf "%s=%d\n" label value
let pb label value = Printf.printf "%s=%s\n" label (if value then "true" else "false")

let st id objective status reason rounds max_rounds stalls boot updated_at : Goal.state =
  { id; objective; status; reason; rounds; max_rounds; stalls; boot; updated_at }

let state_json s = Json.to_string (Goal.state_to_json s)

let pstate label s = p label (state_json s)

let popt_state label = function
  | None -> p label "none"
  | Some s -> p label (state_json s)

let pcmd label (action : Goal.command_action) =
  match action with
  | Goal.Command_error msg -> p label ("error:" ^ msg)
  | Goal.Write None -> p label "write:none"
  | Goal.Write (Some s) -> p label ("write:" ^ state_json s)
  | Goal.Resume s -> p label ("resume:" ^ state_json s)
  | Goal.Create s -> p label ("create:" ^ state_json s)

let pverdict label = function
  | None -> p label "none"
  | Some (v : Goal.verdict) ->
      let kind =
        match v.kind with
        | Goal.V_done -> "done"
        | Goal.V_continue -> "continue"
        | Goal.V_blocked -> "blocked"
        | Goal.V_paused -> "paused"
        | Goal.V_wait -> "wait"
      in
      p label
        (kind ^ "|" ^ v.reason ^ "|"
        ^ (match v.next_step with Some s -> s | None -> "-"))

let pidle label (action : Goal.idle_action) =
  match action with
  | Goal.Idle_none -> p label "none"
  | Goal.Idle_settle (status, reason) ->
      p label ("settle:" ^ Goal.status_to_string status ^ ":" ^ reason)
  | Goal.Idle_wait -> p label "wait"
  | Goal.Idle_compact -> p label "compact"
  | Goal.Idle_continue s -> p label ("continue:" ^ state_json s)

let () =
  pi "max_objective" Goal.max_objective;
  pi "max_rounds" Goal.max_rounds;
  pi "max_stalls" Goal.max_stalls;
  pi "wait_limit_ms" Goal.wait_limit_ms;
  p "plugin_id" Goal.plugin_id;
  p "command_name" Goal.command_name;
  p "command_description" Goal.command_description;
  p "usage" Goal.usage;
  p "storage_key" (Goal.storage_key "sess-1");
  p "status_active" (Goal.status_to_string Goal.Active);
  p "status_paused" (Goal.status_to_string Goal.Paused);
  p "status_complete" (Goal.status_to_string Goal.Complete);
  p "status_of_bad"
    (match Goal.status_of_string "weird" with Some _ -> "some" | None -> "none");
  (* state json *)
  let s1 = st "g1" "Ship it" Goal.Active None 0 50 None "boot1" 1700000000.5 in
  pstate "state1" s1;
  let s2 = st "g2" "Fix <bug> & test" Goal.Paused (Some "Paused by the user") 3 50 (Some 2) "boot1" 2.5 in
  pstate "state2" s2;
  let s3 = st "g3" "Done" Goal.Complete (Some "evidence") 50 50 (Some 0) "b2" 0.4 in
  pstate "state3" s3;
  popt_state "of_json1" (Goal.state_of_json (Goal.state_to_json s2));
  popt_state "of_json_missing"
    (Goal.state_of_json (Json.Object [ ("id", Json.String "x") ]));
  popt_state "of_json_badstatus"
    (Goal.state_of_json
       (Json.Object
          [
            ("id", Json.String "x"); ("objective", Json.String "y");
            ("status", Json.String "weird"); ("rounds", Json.Number "1");
            ("maxRounds", Json.Number "50"); ("boot", Json.String "b");
            ("updatedAt", Json.Number "5");
          ]));
  popt_state "of_json_fracrounds"
    (Goal.state_of_json
       (Json.Object
          [
            ("id", Json.String "x"); ("objective", Json.String "y");
            ("status", Json.String "active"); ("rounds", Json.Number "1.5");
            ("maxRounds", Json.Number "50"); ("boot", Json.String "b");
            ("updatedAt", Json.Number "5");
          ]));
  popt_state "of_json_nonobj" (Goal.state_of_json (Json.Array []));
  (* render *)
  p "render1" (Goal.render "a ${x} b ${y} c" [ ("x", "1") ]);
  p "render2" (Goal.render "${x}${x}" [ ("x", "${y}") ]);
  p "render3" (Goal.render "$ ${} ${ x} $x ${x" [ ("x", "1") ]);
  p "render4" (Goal.render "no placeholders" []);
  p "escape1" (Goal.escape "a<b>&\"c\"");
  p "block1" (Goal.objective_block "do <x> & y");
  (* prompts *)
  p "kickoff1" (Goal.kickoff "Ship the release");
  p "kickoff_esc" (Goal.kickoff "a <b> & c");
  p "reminder1" (Goal.reminder "Keep going");
  p "continuation1"
    (Goal.continuation s1 [ Some "missing tests"; None; Some "Next step: run CI" ]);
  p "continuation_none" (Goal.continuation s1 [ None ]);
  p "judge_noshell_nouser" (Goal.judge_prompt s1 ~shells:[] ~users:None);
  p "judge_shells" (Goal.judge_prompt s1 ~shells:[ "make test"; "sleep 5" ] ~users:None);
  p "judge_users" (Goal.judge_prompt s1 ~shells:[] ~users:(Some [ "stop please"; "why?" ]));
  p "judge_both" (Goal.judge_prompt s1 ~shells:[ "make" ] ~users:(Some []));
  (* verdicts *)
  pverdict "verdict_done" (Goal.parse_verdict "{\"verdict\":\"done\",\"reason\":\"tests pass\"}");
  pverdict "verdict_cont"
    (Goal.parse_verdict "```json\n{\"verdict\":\"continue\",\"reason\":\"no tests\",\"next_step\":\"write tests\"}\n```");
  pverdict "verdict_prose"
    (Goal.parse_verdict "Here is my verdict: {\"verdict\":\"blocked\",\"reason\":\"need creds\"} thanks");
  pverdict "verdict_badkind" (Goal.parse_verdict "{\"verdict\":\"meh\",\"reason\":\"x\"}");
  pverdict "verdict_noreason" (Goal.parse_verdict "{\"verdict\":\"done\"}");
  pverdict "verdict_braces"
    (Goal.parse_verdict "{\"verdict\":\"continue\",\"reason\":\"a {nested} brace\",\"next_step\":\"go\"}");
  pverdict "verdict_none" (Goal.parse_verdict "no json here");
  pverdict "verdict_badjson" (Goal.parse_verdict "{not json}");
  pverdict "verdict_wait" (Goal.parse_verdict "{\"verdict\":\"wait\",\"reason\":\"make running\"}");
  pverdict "usable_paused_nouser"
    (Goal.usable_verdict ~shells:[] ~users:None
       (Goal.parse_verdict "{\"verdict\":\"paused\",\"reason\":\"user said stop\"}"));
  pverdict "usable_paused_user"
    (Goal.usable_verdict ~shells:[] ~users:(Some [ "stop" ])
       (Goal.parse_verdict "{\"verdict\":\"paused\",\"reason\":\"user said stop\"}"));
  pverdict "usable_wait_noshell"
    (Goal.usable_verdict ~shells:[] ~users:None
       (Goal.parse_verdict "{\"verdict\":\"wait\",\"reason\":\"x\"}"));
  pverdict "usable_wait_shell"
    (Goal.usable_verdict ~shells:[ "make" ] ~users:None
       (Goal.parse_verdict "{\"verdict\":\"wait\",\"reason\":\"x\"}"));
  (* text helpers *)
  p "collapse1" (Goal.collapse_ws "  a \t b\n\n c  ");
  p "collapse2" (Goal.collapse_ws "");
  pi "utf16_ascii" (Goal.utf16_length "hello");
  pi "utf16_accent" (Goal.utf16_length "caf\xc3\xa9");
  pi "utf16_emoji" (Goal.utf16_length "a\xf0\x9f\x98\x80b");
  pi "utf16_invalid" (Goal.utf16_length "a\xffb");
  pi "utf16_trunc" (Goal.utf16_length "a\xe2\x82");
  p "take1" (Goal.take_units "a\xf0\x9f\x98\x80bc" 3);
  p "take2" (Goal.take_units "abc" 10);
  p "take3" (Goal.take_units "a\xf0\x9f\x98\x80b" 2);
  p "drop1" (Goal.drop_units "a\xf0\x9f\x98\x80bc" 2);
  p "drop2" (Goal.drop_units "abc" 10);
  p "truncate1" (Goal.truncate "a  long   objective here" 10);
  p "truncate2" (Goal.truncate "short" 60);
  p "truncate3" (Goal.truncate "\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80\xf0\x9f\x98\x80" 5);
  p "unquote1" (Goal.unquote "\"Ship it\"");
  p "unquote2" (Goal.unquote "'Ship it'");
  p "unquote3" (Goal.unquote "\xe2\x80\x9cShip\xe2\x80\x9d");
  p "unquote_mismatch" (Goal.unquote "\"Ship'");
  p "unquote_plain" (Goal.unquote "Ship it");
  p "unquote_empty" (Goal.unquote "\"\"");
  p "describe1" (Goal.describe s1);
  p "describe2" (Goal.describe s2);
  p "describe3" (Goal.describe s3);
  pb "same_reason1" (Goal.same_reason (Some "  No  Tests ") "no tests");
  pb "same_reason2" (Goal.same_reason (Some "a") "b");
  pb "same_reason3" (Goal.same_reason None "b");
  let long = String.make 3000 'x' in
  p "excerpts_none"
    (match Goal.excerpts [] with None -> "none" | Some _ -> "some");
  p "excerpts_long"
    (match Goal.excerpts [ long ] with
     | None -> "none"
     | Some xs -> String.concat "," (List.map (fun s -> string_of_int (String.length s)) xs));
  p "excerpts_mix"
    (match Goal.excerpts [ "short"; long; "also short" ] with
     | None -> "none"
     | Some xs -> String.concat "|" xs);
  (* command *)
  pcmd "cmd_empty_none" (Goal.command ~goal:None ~text:"" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_empty_goal" (Goal.command ~goal:(Some s1) ~text:"  " ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_pause" (Goal.command ~goal:(Some s1) ~text:"pause" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_pause_paused" (Goal.command ~goal:(Some s2) ~text:"PAUSE" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_pause_none" (Goal.command ~goal:None ~text:"pause" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_resume" (Goal.command ~goal:(Some s2) ~text:"resume" ~id:"n1" ~boot:"b9" ~now:200.0);
  pcmd "cmd_resume_active" (Goal.command ~goal:(Some s1) ~text:"resume" ~id:"n1" ~boot:"b9" ~now:200.0);
  pcmd "cmd_clear" (Goal.command ~goal:(Some s1) ~text:"clear" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_clear_none" (Goal.command ~goal:None ~text:"clear" ~id:"n1" ~boot:"b1" ~now:100.0);
  pcmd "cmd_create" (Goal.command ~goal:None ~text:"\"Ship the release\"" ~id:"n7" ~boot:"b1" ~now:300.0);
  pcmd "cmd_create_replace" (Goal.command ~goal:(Some s1) ~text:"New objective" ~id:"n8" ~boot:"b1" ~now:300.0);
  pcmd "cmd_toolong"
    (Goal.command ~goal:None ~text:(String.make 4001 'a') ~id:"n1" ~boot:"b1" ~now:100.0);
  p "resume_text" (Goal.resume_text s2);
  p "kickoff_desc" (Goal.kickoff_description "  Ship   the  release now please  ");
  p "kickoff_title" (Goal.kickoff_title (String.make 100 'y'));
  (* background / idle *)
  let bg : Goal.background list =
    [
      { kind = Goal.Shell; session_id = "s1"; command = "make" };
      { kind = Goal.Subagent; session_id = "s1"; command = "" };
      { kind = Goal.Shell; session_id = "s2"; command = "sleep" };
      { kind = Goal.Image; session_id = "s2"; command = "" };
    ]
  in
  pb "waits_own" (Goal.waits_on_own_work ~session_id:"s1" bg);
  pb "waits_other" (Goal.waits_on_own_work ~session_id:"s3" bg);
  p "own_shells" (String.concat "," (Goal.own_shells ~session_id:"s1" bg));
  let gate label goal boot bg =
    match Goal.idle_gate ~goal ~boot ~session_id:"s1" ~background:bg with
    | None -> p label "judge"
    | Some action -> pidle label action
  in
  gate "gate_boot" (Some s1) "other" [];
  gate "gate_ownwork" (Some s1) "boot1" bg;
  gate "gate_rounds" (Some (st "g1" "x" Goal.Active None 50 50 None "boot1" 1.0)) "boot1" [];
  gate "gate_ok" (Some s1) "boot1" [];
  gate "gate_paused" (Some s2) "boot1" [];
  gate "gate_none" None "boot1" [];
  let vdone : Goal.verdict = { kind = Goal.V_done; reason = "tests pass"; next_step = None } in
  let vcont : Goal.verdict =
    { kind = Goal.V_continue; reason = "no tests"; next_step = Some "write tests" }
  in
  let vwait : Goal.verdict = { kind = Goal.V_wait; reason = "make"; next_step = None } in
  let vblocked : Goal.verdict = { kind = Goal.V_blocked; reason = "need creds"; next_step = None } in
  let decide label latest progress compacted verdict =
    pidle label
      (Goal.idle_decide ~goal:s1 ~latest ~progress ~compacted_key:compacted ~now:999.0 verdict)
  in
  decide "decide_overflow" (Some s1) true None `Overflow;
  decide "decide_overflow_again" (Some s1) true (Some "g1:0") `Overflow;
  decide "decide_noverdict" (Some s1) true None (`Verdict None);
  decide "decide_wait" (Some s1) true None (`Verdict (Some vwait));
  decide "decide_done" (Some s1) true None (`Verdict (Some vdone));
  decide "decide_blocked" (Some s1) true None (`Verdict (Some vblocked));
  decide "decide_cont_progress" (Some s1) true None (`Verdict (Some vcont));
  decide "decide_cont_noprogress" (Some s1) false None (`Verdict (Some vcont));
  decide "decide_cont_samereason"
    (Some (st "g1" "Ship it" Goal.Active (Some "No tests") 1 50 (Some 1) "boot1" 5.0))
    true None (`Verdict (Some vcont));
  decide "decide_cont_stallmax"
    (Some (st "g1" "Ship it" Goal.Active (Some "no tests") 2 50 (Some 2) "boot1" 5.0))
    true None (`Verdict (Some vcont));
  decide "decide_latest_changed" (Some s2) true None (`Verdict (Some vdone));
  decide "decide_latest_none" None true None (`Verdict (Some vdone));
  p "cont_feedback" (String.concat "|" (List.filter_map Fun.id (Goal.continuation_feedback vcont)));
  p "cont_feedback_none" (String.concat "|" (List.filter_map Fun.id (Goal.continuation_feedback vdone)));
  pb "replace_applies" (Goal.replace_applies ~expected:s1 ~current:(Some s1));
  pb "replace_stale"
    (Goal.replace_applies ~expected:s1
       ~current:(Some (st "g1" "Ship it" Goal.Active None 1 50 None "boot1" 6.0)));
  pb "replace_none" (Goal.replace_applies ~expected:s1 ~current:None);
  pstate "settle1" (Goal.settle s1 Goal.Complete "done" 42.0);
  (* round page *)
  let page label progress texts msgs =
    match Goal.round_page ~goal_id:"g1" ~progress ~texts msgs with
    | `Found (progress, users) ->
        p label
          ("found:" ^ (if progress then "1" else "0") ^ ":"
          ^ (match users with None -> "none" | Some xs -> String.concat "|" xs))
    | `More (progress, texts) ->
        p label ("more:" ^ (if progress then "1" else "0") ^ ":" ^ String.concat "|" texts)
    | `Exhausted -> p label "exhausted"
  in
  page "page_found" false [] [ Goal.Round_user "hello"; Goal.Round_marker "g1" ];
  page "page_tool" false []
    [ Goal.Round_assistant_tool; Goal.Round_user "  hi  "; Goal.Round_marker "g1" ];
  page "page_more" false [] [ Goal.Round_user "hi"; Goal.Round_assistant ];
  page "page_wrongmarker" false []
    [ Goal.Round_marker "other"; Goal.Round_compaction_completed; Goal.Round_user "" ];
  page "page_texts_in" true [ "earlier" ] [ Goal.Round_marker "g1" ];
  (* reminder index *)
  let ridx label goal texts count =
    match Goal.reminder_index ~goal ~user_texts:texts ~message_count:count with
    | None -> p label "none"
    | Some i -> pi label i
  in
  ridx "ridx_plain" (Some s1) [ "hello" ] 5;
  ridx "ridx_present" (Some s1) [ "prefix <untrusted_objective>\nShip it\n</untrusted_objective> suffix" ] 5;
  ridx "ridx_zero" (Some s1) [] 0;
  ridx "ridx_paused" (Some s2) [] 5;
  ridx "ridx_none" None [] 5;
  (* events / sweep *)
  let ev label action =
    match action with
    | Goal.Event_none -> p label "none"
    | Goal.Event_watch -> p label "watch"
    | Goal.Event_unwatch -> p label "unwatch"
    | Goal.Event_touch -> p label "touch"
    | Goal.Event_pause reason -> p label ("pause:" ^ reason)
    | Goal.Event_deleted -> p label "deleted"
  in
  ev "ev_deleted" (Goal.event_action `Deleted);
  ev "ev_step_started" (Goal.event_action `Step_started);
  ev "ev_step_ended" (Goal.event_action `Step_ended);
  ev "ev_exec_started" (Goal.event_action `Execution_started);
  ev "ev_exec_succeeded" (Goal.event_action `Execution_succeeded);
  ev "ev_interrupted_user" (Goal.event_action (`Execution_interrupted "user"));
  ev "ev_interrupted_shutdown" (Goal.event_action (`Execution_interrupted "shutdown"));
  ev "ev_failed" (Goal.event_action (`Execution_failed "boom"));
  p "wait_pause_reason" Goal.wait_pause_reason;
  p "error_pause_reason" Goal.error_pause_reason;
  p "restart_pause_reason" Goal.restart_pause_reason;
  let sweep label exists goal boot =
    match Goal.sweep ~session_exists:exists ~goal ~boot with
    | Goal.Sweep_keep -> p label "keep"
    | Goal.Sweep_drop -> p label "drop"
    | Goal.Sweep_pause -> p label "pause"
  in
  sweep "sweep_gone" false (Some s1) "boot1";
  sweep "sweep_oldboot" true (Some s1) "other";
  sweep "sweep_sameboot" true (Some s1) "boot1";
  sweep "sweep_paused_oldboot" true (Some s2) "other";
  sweep "sweep_nogoal" true None "boot1"
