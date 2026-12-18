open Ocaml_opencode_lib

(* Agent-loop timing parity (runner/llm.ts, step.ts, inbox.ts,
   compaction.ts, shell.ts):
   - a newest user larger than keep is summarized, not retained
   - inbox admit/promote are serialized under concurrency
   - a settled background shell notifies without a wait poll
   - ACP steering admits through the host handler, idle refuses *)

let assert_ cond msg = if not cond then failwith msg

let () =
  (* compaction recentStart: newest > keep -> tail empty *)
  let big = String.make 4000 'x' in
  let entries =
    [
      Compaction.Message (Message.user "old");
      Compaction.Message (Message.user big);
    ]
  in
  let retained = Compaction.recent_user_messages entries 10 in
  assert_ (retained = []) "oversized latest user must not be retained";
  let retained = Compaction.recent_user_messages entries 100000 in
  assert_ (List.length retained = 2) "both retained within budget";

  (* inbox serialized: concurrent admits lose nothing *)
  let deep = Session_deep.make_state () in
  let threads =
    List.init 8 (fun t ->
        Thread.create
          (fun () ->
            for i = 1 to 50 do
              ignore
                (Session_deep.admit deep ~session_id:"ses_par44"
                   ~id:(Printf.sprintf "msg_%d_%d" t i) ~kind:"user"
                   ~payload:
                     (Json.Object [ ("text", Json.String "hi") ])
                   ~delivery:"steer" ~admitted_after:0)
            done)
          ())
  in
  List.iter Thread.join threads;
  assert_
    (List.length (Session_deep.inbox_list deep "ses_par44") = 400)
    "concurrent admits must all land";

  (* background shell watch: settle notifies, claimed once *)
  let notified = ref [] in
  Background_jobs.notify_hook :=
    Some (fun job -> notified := job.id :: !notified);
  let job =
    Background_jobs.register ~session_id:"ses_par44"
      ~kind:Background_jobs.Shell ~id:"sh_par44" ~command:"true"
      ~poll:(fun () -> Some (Background_jobs.Completed, "done"))
      ()
  in
  Background_jobs.watch job;
  let deadline = Unix.gettimeofday () +. 3. in
  while !notified = [] && Unix.gettimeofday () < deadline do
    Thread.delay 0.05
  done;
  assert_ (!notified = [ "sh_par44" ]) "shell settle must notify once";
  assert_ job.claimed "notice claims the job";
  Background_jobs.notify_hook := None;

  (* ACP steering: handler decides injected vs promptRequired *)
  let server =
    Acp.create_server
      ~turn:(fun ~session_id:_ ~prompt:_ ~emit:_ ->
        Ok (Acp.prompt_response ~terminal:Acp.Succeeded ()))
      ()
  in
  let params =
    Json.Object
      [
        ("sessionId", Json.String "ses_par44");
        ( "prompt",
          Json.Array
            [
              Json.Object
                [
                  ("type", Json.String "text");
                  ("text", Json.String "steer me");
                ];
            ] );
      ]
  in
  (match Acp.steer server params with
   | Ok json ->
       assert_
         (Json.find "outcome" json = Some (Json.String "promptRequired"))
         "idle steer must be promptRequired"
   | Error _ -> failwith "idle steer errored");
  let got = ref "" in
  server.Acp.steer_handler <-
    Some
      (fun _session_id prepared ->
        got := prepared.Acp.text;
        true);
  (match Acp.steer server params with
   | Ok json ->
       assert_
         (Json.find "outcome" json = Some (Json.String "injected"))
         "running steer must inject"
   | Error _ -> failwith "running steer errored");
  assert_ (!got = "steer me") "steer text must reach the handler";

  assert_
    (Tool_loop.max_steps_prompt
     = "This is your last step: tools won't run. Reply with what you \
        did, what's left, and what to do next.")
    "max steps prompt verbatim";
  print_endline "test_par44 ok"
