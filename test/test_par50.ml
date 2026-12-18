open Ocaml_opencode_lib

(* Concurrent drive (original per-session executions + step.ts
   forked tool fibers):
   - one step's tool calls run concurrently, settle in call
     order, a decline interrupts unfinished siblings and queued
     asks never present;
   - switching session mid-turn applies at once and submitting
     there starts that session's turn while the first keeps
     running; esc interrupts only the current session. *)

let assert_ cond msg = if not cond then failwith msg

let obj fields = Message.Object fields
let str s = Message.String s

let completed_text (settled : Tool_loop.settled) =
  match settled.outcome with
  | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
      text
  | _ -> failwith "expected completed text"

let () =
  (* --- parallel tools: wall time, order --- *)
  let calls =
    List.init 3 (fun i ->
        Tool_loop.call ~id:("c" ^ string_of_int i) ~name:"read"
          (obj [ ("path", str "a.txt") ]))
  in
  let started = Unix.gettimeofday () in
  let settled =
    Tool_loop.execute_calls_with
      (fun call ->
        Thread.delay 0.3;
        Tool_loop.settle call
          (Tool_loop.Completed
             {
               content = [ Message.ToolText { text = call.id } ];
               metadata = None;
               output = None;
             }))
      calls
  in
  let elapsed = Unix.gettimeofday () -. started in
  assert_ (elapsed < 0.65)
    (Printf.sprintf "tools concurrent (%.2fs for 3x0.3s)" elapsed);
  assert_
    (List.map completed_text settled = [ "c0"; "c1"; "c2" ])
    "settlement order is call order";

  (* decline interrupts a slow sibling; a sibling that finished
     before the decline keeps its outcome *)
  let settled =
    Tool_loop.execute_calls_with
      (fun call ->
        match call.id with
        | "fast" ->
            Tool_loop.settle call
              (Tool_loop.Completed
                 {
                   content = [ Message.ToolText { text = "done" } ];
                   metadata = None;
                   output = None;
                 })
        | "decline" ->
            Thread.delay 0.1;
            Tool_loop.settle call Tool_loop.Declined
        | _ ->
            Thread.delay 0.4;
            Tool_loop.settle call
              (Tool_loop.Completed
                 {
                   content = [ Message.ToolText { text = "late" } ];
                   metadata = None;
                   output = None;
                 }))
      [
        Tool_loop.call ~id:"fast" ~name:"read" (obj []);
        Tool_loop.call ~id:"decline" ~name:"read" (obj []);
        Tool_loop.call ~id:"slow" ~name:"read" (obj []);
      ]
  in
  (match settled with
   | [ fast; declined; slow ] ->
       assert_ (completed_text fast = "done") "finished sibling kept";
       assert_ (declined.outcome = Tool_loop.Declined) "decline kept";
       (match slow.outcome with
        | Tool_loop.Failed error ->
            assert_ (error.type_ = "aborted") "slow sibling interrupted";
            assert_
              (error.message = "Tool execution interrupted")
              "interrupted wording"
        | _ -> assert_ false "slow sibling interrupted")
   | _ -> assert_ false "three settled");

  (* asks serialize and a decline suppresses queued asks *)
  let dir = Filename.temp_file "par50" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let oc = open_out (dir ^ "/a.txt") in
  output_string oc "hello";
  close_out oc;
  let asks = ref 0 in
  let in_ask = ref 0 in
  let max_in_ask = ref 0 in
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_par50"
      ~ask:(fun _ ->
        incr asks;
        incr in_ask;
        max_in_ask := max !max_in_ask !in_ask;
        Thread.delay 0.05;
        decr in_ask;
        (Permission.Reject, None))
      ()
  in
  let batch =
    Tool_loop.execute_calls context
      [
        Tool_loop.call ~id:"r1" ~name:"read"
          (obj [ ("path", str "a.txt") ]);
        Tool_loop.call ~id:"w1" ~name:"write"
          (obj [ ("path", str "c.txt"); ("content", str "x") ]);
      ]
  in
  assert_ (!asks = 1) "decline suppresses the queued ask";
  assert_ (!max_in_ask = 1) "asks serialize";
  assert_ (not (Sys.file_exists (dir ^ "/c.txt"))) "write never ran";
  (* concurrent asks queue in arrival order, so either call may
     be the declined one; the other settles interrupted *)
  (match batch with
   | [ first; second ] ->
       let outcomes = [ first.outcome; second.outcome ] in
       assert_
         (List.exists (fun o -> o = Tool_loop.Declined) outcomes)
         "one declined";
       assert_
         (List.exists
            (function
              | Tool_loop.Failed error -> error.type_ = "aborted"
              | _ -> false)
            outcomes)
         "other interrupted"
   | _ -> assert_ false "batch shape");

  (* --- concurrent session drive --- *)
  let session_a = Session.create_new ~title:"A" () in
  let session_b = Session.create_new ~title:"B" () in
  Session.add_user session_a "first a";
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false session_a
  in
  let state = Tui_app.create ~width:120 ~height:36 tui in
  let state, action = Tui_app.submit_prompt state "work a" in
  assert_ (action = Tui_app.Submit "work a") "a submits";
  (* transport: A blocks until released; B completes at once.
     Record start/finish order to prove overlap. *)
  let events = ref [] in
  let events_mutex = Mutex.create () in
  let record event =
    Mutex.lock events_mutex;
    events := event :: !events;
    Mutex.unlock events_mutex
  in
  let release_a = ref false in
  let transport (request : Tui_live.request) emit _ask =
    record ("start:" ^ request.prompt);
    if request.prompt = "work a" then
      while not !release_a do
        Thread.delay 0.01
      done;
    emit
      (Turn.Text_delta
         { id = "t"; text = "ok " ^ request.prompt; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    record ("finish:" ^ request.prompt);
    Ok ()
  in
  (* poll events: first switch to B, then type+enter "work b",
     then release A once B has finished *)
  let step = ref 0 in
  let poll_event state =
    incr step;
    match !step with
    | 1 ->
        (* tab switch applies immediately *)
        (Tui_app.switch_session state session_b, Tui_app.Continue)
    | 2 ->
        let state, action = Tui_app.submit_prompt state "work b" in
        assert_ (action = Tui_app.Submit "work b")
          "b submits while a runs";
        (state, action)
    | _ ->
        if List.mem "finish:work b" !events then release_a := true;
        (state, Tui_app.Continue)
  in
  let started = Unix.gettimeofday () in
  let state, result =
    Tui_app.drive ~transport ~poll_event state "work a"
  in
  let elapsed = Unix.gettimeofday () -. started in
  assert_ (result = Ok ()) "drive ok";
  assert_ (elapsed < 5.) "no deadlock";
  let order = List.rev !events in
  assert_
    (order
     = [ "start:work a"; "start:work b"; "finish:work b"; "finish:work a" ])
    ("b ran concurrently inside a: " ^ String.concat "," order);
  (* both histories settled on their own sessions *)
  let texts session = Session.history session |> List.map Message.text_of in
  assert_ (List.mem "ok work a" (texts session_a)) "a answer in a";
  assert_ (List.mem "ok work b" (texts session_b)) "b answer in b";
  assert_ (not (List.mem "ok work b" (texts session_a))) "no cross-talk";
  (* user is on B; A live stashed settled, B live idle *)
  assert_
    (Session.id (Tui_app.tui state).Tui.session = Session.id session_b)
    "switch applied, not deferred";
  assert_ (not (Tui_app.is_running state)) "b idle after settle";
  let state = Tui_app.switch_session state session_a in
  assert_ (not (Tui_app.is_running state)) "a idle on return";

  print_endline "test_par50 ok"
