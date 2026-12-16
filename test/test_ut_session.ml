open Ocaml_opencode_lib

(* Ported unit tests: session / message / runner / compaction.
   Each group names the original file and case in
   packages/core/test. Effect-harness, recorded-fixture and
   live cases are not ported; see commit notes. *)

let contains haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

(* ---------- session-inbox-plan.test.ts: SessionInbox.plan ---------- *)

let item name kind delivery =
  { Session_runner.plan_id = "msg_" ^ name; kind; delivery }

let prompt name delivery = item name Session_runner.User delivery
let synthetic name delivery = item name Session_runner.Synthetic delivery
let compaction_item name delivery = item name Session_runner.Compaction delivery
let move name delivery = item name Session_runner.Move delivery

let reaches =
  [
    Session_runner.Steer_reach;
    Session_runner.Control_reach;
    Session_runner.Input_reach;
  ]

let ids items = List.map (fun i -> i.Session_runner.plan_id) items

let () =
  (* "nothing pending is empty at every reach" *)
  List.iter
    (fun reach -> assert (Session_runner.plan [] reach = Session_runner.Empty))
    reaches;
  (* "promotes every steered prompt together, at every reach" *)
  let steers = [ prompt "a" Steer; synthetic "b" Steer ] in
  List.iter
    (fun reach ->
      match Session_runner.plan steers reach with
      | Session_runner.Promote items -> assert (ids items = [ "msg_a"; "msg_b" ])
      | _ -> assert false)
    reaches;
  (* "a steered compaction goes ahead of earlier steered prompts" *)
  let pending =
    [ prompt "a" Steer; compaction_item "c" Steer; prompt "b" Steer ]
  in
  List.iter
    (fun reach ->
      match Session_runner.plan pending reach with
      | Session_runner.Control control ->
          assert (control.plan_id = "msg_c")
      | _ -> assert false)
    reaches;
  (* "a steered compaction is never pulled across a steered move" *)
  List.iter
    (fun reach ->
      (match
         Session_runner.plan
           [ prompt "a" Steer; move "m" Steer; compaction_item "c" Steer ]
           reach
       with
       | Session_runner.Promote items -> assert (ids items = [ "msg_a" ])
       | _ -> assert false);
      (match
         Session_runner.plan
           [ move "m" Steer; compaction_item "c" Steer ] reach
       with
       | Session_runner.Control control -> assert (control.plan_id = "msg_m")
       | _ -> assert false);
      match
        Session_runner.plan
          [ prompt "a" Steer; compaction_item "c" Steer; move "m" Steer ]
          reach
      with
      | Session_runner.Control control -> assert (control.plan_id = "msg_c")
      | _ -> assert false)
    reaches;
  (* "steered prompts stop at a steered move" *)
  (match
     Session_runner.plan
       [ prompt "a" Steer; prompt "b" Steer; move "m" Steer; prompt "d" Steer ]
       Steer_reach
   with
   | Session_runner.Promote items -> assert (ids items = [ "msg_a"; "msg_b" ])
   | _ -> assert false);
  (* "steers go ahead of earlier queued input" *)
  let pending =
    [ prompt "q" Queue; compaction_item "qc" Queue; prompt "s" Steer ]
  in
  List.iter
    (fun reach ->
      match Session_runner.plan pending reach with
      | Session_runner.Promote items -> assert (ids items = [ "msg_s" ])
      | _ -> assert false)
    reaches;
  (match
     Session_runner.plan
       [ prompt "q" Queue; compaction_item "c" Steer ] Steer_reach
   with
   | Session_runner.Control control -> assert (control.plan_id = "msg_c")
   | _ -> assert false);
  (* "an input boundary promotes exactly one queued prompt" *)
  (match
     Session_runner.plan
       [ prompt "q1" Queue; synthetic "q2" Queue ] Input_reach
   with
   | Session_runner.Promote items -> assert (ids items = [ "msg_q1" ])
   | _ -> assert false);
  (* "queued prompts stay parked under steer and control reach" *)
  let pending = [ prompt "q1" Queue; compaction_item "qc" Queue ] in
  assert (Session_runner.plan pending Steer_reach = Session_runner.Parked);
  assert (Session_runner.plan pending Control_reach = Session_runner.Parked);
  (* "a queued control at the queue head needs control or input reach" *)
  List.iter
    (fun control ->
      let pending = [ control; prompt "q" Queue ] in
      assert (Session_runner.plan pending Steer_reach = Session_runner.Parked);
      List.iter
        (fun reach ->
          match Session_runner.plan pending reach with
          | Session_runner.Control item ->
              assert (item.plan_id = control.plan_id)
          | _ -> assert false)
        [ Session_runner.Control_reach; Session_runner.Input_reach ])
    [ compaction_item "qc" Queue; move "qm" Queue ]

(* ---------- session-inbox-plan.test.ts: SessionRunner.reach ---------- *)

let () =
  (* "follows position, entry and the drain's promotable input" *)
  List.iter
    (fun at ->
      List.iter
        (fun entering ->
          assert (
            Session_runner.reach_of at entering Promotable_input
            = Session_runner.Input_reach);
          assert (
            Session_runner.reach_of at entering Promotable_steer
            = Session_runner.Control_reach))
        [ true; false ])
    [
      Session_runner.Fresh false;
      Session_runner.Fresh true;
      Session_runner.Between_turns;
    ];
  List.iter
    (fun promotable ->
      assert (
        Session_runner.reach_of (Session_runner.Continue 2) true promotable
        = Session_runner.Control_reach);
      assert (
        Session_runner.reach_of (Session_runner.Continue 2) false promotable
        = Session_runner.Steer_reach))
    [ Session_runner.Promotable_input; Session_runner.Promotable_steer ]

(* ---------- session-usage.test.ts ---------- *)

let cost ?tier ~input ~output ~cache_read ~cache_write () =
  {
    Session_usage.tier_context_size = tier;
    input;
    output;
    cache_read;
    cache_write;
  }

let () =
  (* "idle compaction uses the shorter OpenAI write lifetime for
     mixed prefixes and ignores zero writes" *)
  let usage ttl_30m ttl_12h =
    {
      Session_usage.empty_usage with
      native =
        [
          ( "gateway",
            Message.Object
              [
                ( "prompt_tokens_details",
                  Message.Object
                    [
                      ( "cache_write_tokens_details",
                        Message.Object
                          [
                            ("ttl_30m_tokens", Message.Float ttl_30m);
                            ("ttl_12h_tokens", Message.Float ttl_12h);
                          ] );
                    ] );
              ] );
        ];
    }
  in
  assert (Session_usage.cache_ttl (usage 1_000. 20_000.) "gateway" = Some "30m");
  assert (Session_usage.cache_ttl (usage 0. 0.) "gateway" = None);
  (* $1 per million fresh input tokens *)
  let costs = [ cost ~input:1. ~output:2. ~cache_read:0. ~cache_write:0. () ] in
  (* "prices the tokens from the catalog when the endpoint reports no cost" *)
  let recorded =
    Session_usage.record
      { Session_usage.empty_usage with non_cached_input_tokens = Some 1_000_000. }
      costs
  in
  assert (recorded.cost = 1.);
  (* "keeps a reported zero cost, as for a request a subscription covered" *)
  let recorded =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 1_000_000.;
        cost_usd = Some 0.;
        cost_source = Some "provider";
      }
      costs
  in
  assert (recorded.cost = 0.);
  assert (recorded.tokens.input = 1_000_000.);
  assert (recorded.tokens.output = 0.);
  (* "records billed-accurate cost while storing context-sized
     tokens for fallback, compaction, and raw_prompt_token" *)
  let tiered =
    [
      cost ~input:3. ~output:15. ~cache_read:0.3 ~cache_write:3.75 ();
      cost ~tier:200_000. ~input:6. ~output:22.5 ~cache_read:0.6
        ~cache_write:7.5 ();
    ]
  in
  let fallback =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 40_000.;
        cache_read_input_tokens = Some 200_000.;
        output_tokens = Some 1_000.;
        context_tokens = Some 120_000.;
      }
      tiered
  in
  assert (fallback.tokens.input = 20_000.);
  assert (fallback.tokens.output = 1_000.);
  assert (fallback.tokens.cache_read = 100_000.);
  assert (Float.abs (fallback.cost -. 0.195) < 1e-10);
  let google =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 10_000.;
        cache_read_input_tokens = Some 50_000.;
        output_tokens = Some 1_000.;
        context_tokens = Some 250_000.;
      }
      tiered
  in
  assert (google.tokens.input = 200_000.);
  assert (google.tokens.cache_read = 50_000.);
  assert (Float.abs (google.cost -. 0.1125) < 1e-10);
  let long_context =
    Session_usage.record
      {
        Session_usage.empty_usage with
        non_cached_input_tokens = Some 40_000.;
        cache_read_input_tokens = Some 200_000.;
        output_tokens = Some 1_000.;
      }
      tiered
  in
  assert (long_context.tokens.input = 40_000.);
  assert (long_context.tokens.cache_read = 200_000.);
  assert (Float.abs (long_context.cost -. 0.3825) < 1e-10)

(* ---------- session-runner-retry.test.ts: SessionRunnerRetry.policy ---------- *)

let provider_error ~type_ ~message ?code () =
  Session_runner.provider_error ?code ~retryable:true
    { Message.type_; message; status = None; retryAfterMs = None }

let decisions error count =
  let state =
    {
      Session_runner.general = 0;
      timeouts = 0;
      unreachable_waited_ms = 0;
    }
  in
  List.init count (fun _ ->
      Option.is_some (Session_runner.retry_decision state error))

let () =
  let timeout = provider_error ~type_:"timeout" ~message:"Timed out" () in
  let internal = provider_error ~type_:"provider.internal" ~message:"internal" () in
  let dns =
    provider_error ~type_:"network"
      ~message:"getaddrinfo ENOTFOUND opencode.ai" ~code:"ENOTFOUND" ()
  in
  let refused =
    provider_error ~type_:"network" ~message:"Unable to connect"
      ~code:"ECONNREFUSED" ()
  in
  let certificate =
    provider_error ~type_:"network"
      ~message:"DEPTH_ZERO_SELF_SIGNED_CERT: self signed certificate"
      ~code:"DEPTH_ZERO_SELF_SIGNED_CERT" ()
  in
  (* "stops retrying transport timeouts after three attempts" *)
  assert (decisions timeout 4 = [ true; true; true; false ]);
  (* "keeps the general allowance for other transient failures" *)
  assert (decisions internal 11 = List.init 10 (fun _ -> true) @ [ false ]);
  (* "keeps retrying an unreachable host for an hour with gaps of
     at most 30 seconds" *)
  let state =
    { Session_runner.general = 0; timeouts = 0; unreachable_waited_ms = 0 }
  in
  let rec collect acc =
    match Session_runner.retry_decision state dns with
    | None -> List.rev acc
    | Some delay -> collect (delay :: acc)
  in
  let delays = collect [] in
  assert (List.length delays > 100);
  assert (List.for_all (fun delay -> delay <= 30_000) delays);
  let waited = List.fold_left ( + ) 0 delays in
  assert (waited >= Session_runner.unreachable_window_ms);
  assert (waited <= Session_runner.unreachable_window_ms + 30_000);
  (* "keeps a refused connection on the general allowance" *)
  assert (not (Session_runner.is_unreachable refused));
  assert (decisions refused 11 = List.init 10 (fun _ -> true) @ [ false ]);
  (* "doesn't retry a certificate failure even when the transport
     marks it retryable" *)
  assert (decisions certificate 1 = [ false ]);
  (* "doesn't spend the general allowance on an unreachable host" *)
  let state =
    { Session_runner.general = 0; timeouts = 0; unreachable_waited_ms = 0 }
  in
  for _ = 1 to 20 do
    assert (Option.is_some (Session_runner.retry_decision state dns))
  done;
  let results =
    List.init 11 (fun _ ->
        Option.is_some (Session_runner.retry_decision state internal))
  in
  assert (results = List.init 10 (fun _ -> true) @ [ false ])

(* ---------- session-compaction.test.ts: compaction prompt ---------- *)

let headings prompt =
  String.split_on_char '\n' prompt
  |> List.filter (fun line ->
         (String.length line >= 3 && String.sub line 0 3 = "## ")
         || (String.length line >= 4 && String.sub line 0 4 = "### "))

let () =
  (* "compaction prompt requires the checkpoint headings in order" *)
  assert (
    headings (Compaction.build_prompt ~update:false ())
    = [
        "## Objective";
        "## Requirements";
        "## Decisions";
        "## Work State";
        "### Completed";
        "### Active";
        "### Blocked";
        "## Next Move";
        "## Relevant Files";
        "## Important Context";
      ]);
  (* "compaction update prompt rewrites legacy checkpoints only when asked" *)
  let rewrite = "The existing checkpoint was written with an earlier format" in
  assert (contains (Compaction.build_prompt ~legacy:true ~update:true ()) rewrite);
  assert (not (contains (Compaction.build_prompt ~update:true ()) rewrite));
  assert (
    not (contains (Compaction.build_prompt ~legacy:true ~update:false ()) rewrite));
  (* "compaction prompts prohibit task execution" *)
  List.iter
    (fun update ->
      assert (
        contains
          (Compaction.build_prompt ~update ())
          "Do not continue the task or call tools"))
    [ false; true ];
  (* "compaction prompt mentions subagents only under the
     compaction_jobs flag" *)
  assert (contains (Compaction.build_prompt ~jobs:true ~update:true ()) "<subagents>");
  assert (not (contains (Compaction.build_prompt ~update:true ()) "<subagents>"))

(* ---------- config/compaction.test.ts (pure settings part) ----------
   The original cases run the compaction service under Effect;
   the settings decisions they rely on are ported here. *)

let () =
  (* "a local buffer replaces Console's compaction settings":
     buffer 10_000 with auto unset keeps auto on *)
  let settings =
    Compaction.settings_of_json
      (Json.Object [ ("buffer", Json.Number "10000") ])
  in
  assert settings.auto;
  assert (settings.buffer = Some (Compaction.Tokens 10_000));
  (* "merges settings and reloads changed config": auto false +
     buffer, keep tokens 0 retains nothing *)
  let settings =
    Compaction.settings_of_json
      (Json.Object
         [
           ("auto", Json.Bool false);
           ("buffer", Json.Number "10000");
           ("keep", Json.Object [ ("tokens", Json.Number "0") ]);
         ])
  in
  assert (not settings.auto);
  assert (settings.keep = 0)

let () = print_endline "test_ut_session ok"
