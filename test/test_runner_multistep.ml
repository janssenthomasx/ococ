open Ocaml_opencode_lib

let text_turn text =
  [
    Turn.Text_start { id = "t1"; native = None };
    Turn.Text_delta { id = "t1"; text; native = None };
    Turn.Text_end { id = "t1"; text = Some text; native = None };
    Turn.Finish
      {
        finish = { reason = Turn.Stop; detail = None; raw = None };
        usage = None;
        native = None;
      };
  ]

let tool_turn =
  [
    Turn.Tool_call
      {
        id = "call1";
        name = "read";
        namespace = None;
        input = Message.Object [ ("path", Message.String "hello.txt") ];
        providerExecuted = None;
        native = None;
      };
    Turn.Finish
      {
        finish = { reason = Turn.Tool_calls; detail = None; raw = None };
        usage = None;
        native = None;
      };
  ]

let make ?compaction ?title_provider ~surface ~permission_mode provider =
  let store = Session_store.create_store () in
  let agents = Agent.registry_of (Agent.builtins ~home:"/home/test" ()) in
  let events = ref [] in
  let t =
    Runner_multistep.create ~surface ~store ~agents ~cwd:(Sys.getcwd ())
      ~provider ?title_provider ?compaction
      ~on_event:(fun event -> events := event :: !events)
      ~sleep_ms:(fun _ -> ()) ~permission_mode ()
  in
  (store, t, events)

let new_session store =
  match Session_store.create store () with
  | Ok session -> session
  | Error _ -> assert false

let () =
  (* multi-step: tool call continues to a second provider step *)
  let provider (request : Session_runner.request) =
    if request.step = 1 then Ok tool_turn else Ok (text_turn "done")
  in
  let store, t, _ =
    make ~surface:Runner_multistep.Run
      ~permission_mode:(Runner_multistep.Noninteractive { auto = true })
      provider
  in
  let session = new_session store in
  let sid = Session.id session in
  let code, outcome = Runner_multistep.run_prompt t ~session_id:sid "read it" in
  assert (code = 0);
  (match outcome with Ok Session_runner.Succeeded -> () | _ -> assert false);
  assert ((Runner_multistep.stats t).steps = 2);
  let types = List.map Message.type_name (Session.history session) in
  assert (types = [ "user"; "assistant"; "assistant"; "idle" ]);
  (* unknown session: exit 1 with original wording *)
  let code, outcome =
    Runner_multistep.run_prompt t ~session_id:"ses_missing" "x"
  in
  assert (code = 1);
  (match outcome with
  | Error message -> assert (message = "Session not found: ses_missing")
  | Ok _ -> assert false);
  (* retry: retryable failure then success; title generated once *)
  let attempts = ref 0 in
  let provider _ =
    incr attempts;
    if !attempts = 1 then
      Error
        (Session_runner.provider_error ~retryable:true
           {
             Message.type_ = "network";
             message = "boom";
             status = Some 503;
             retryAfterMs = None;
           })
    else Ok (text_turn "recovered")
  in
  let store, t, _ =
    make ~surface:Runner_multistep.Tui
      ~title_provider:(fun _ -> Some "My Title")
      ~permission_mode:
        (Runner_multistep.Interactive (fun _ -> (Permission.Once, None)))
      provider
  in
  let session = new_session store in
  (match Runner_multistep.tui_submit t ~session_id:(Session.id session) "hi" with
  | Ok Session_runner.Succeeded -> ()
  | _ -> assert false);
  assert ((Runner_multistep.stats t).retries = 1);
  assert ((Runner_multistep.stats t).titles = 1);
  assert (session.Session.title = Some "My Title");
  (* noninteractive without --auto: ask auto-rejects, model continues *)
  let provider (request : Session_runner.request) =
    if request.step = 1 then Ok tool_turn else Ok (text_turn "without")
  in
  let store, t, events =
    make ~surface:Runner_multistep.Run
      ~permission_mode:(Runner_multistep.Noninteractive { auto = false })
      provider
  in
  let session = new_session store in
  let code, _ =
    Runner_multistep.run_prompt t ~session_id:(Session.id session) "read"
  in
  assert (code = 0);
  (* read is allowed by default agent permissions, so no ask fires *)
  assert ((Runner_multistep.stats t).permission_asks = 0);
  ignore events;
  (* compaction: manual proceeds with summarizer; auto skips when small *)
  let compaction : Runner_multistep.compaction_config =
    {
      settings = Compaction.default_settings;
      limit = { Compaction.context = 200_000; input = 0; output = 32_000 };
      summarize = (fun ~prompt:_ -> Some "summary text");
    }
  in
  let store, t, _ =
    make ~surface:Runner_multistep.Acp ~compaction
      ~permission_mode:
        (Runner_multistep.Interactive (fun _ -> (Permission.Once, None)))
      (fun _ -> Ok (text_turn "ok"))
  in
  let session = new_session store in
  let sid = Session.id session in
  (match Runner_multistep.acp_prompt t ~session_id:sid "hello" with
  | Ok (Session_runner.Succeeded, "end_turn") -> ()
  | _ -> assert false);
  assert ((Runner_multistep.stats t).compactions = 0);
  (match Runner_multistep.compact_now t ~session_id:sid with
  | `Compacted "summary text" -> ()
  | _ -> assert false);
  assert ((Runner_multistep.stats t).compactions = 1);
  assert (Runner_multistep.last_compaction t = Some (sid, "summary text"));
  (* ACP stop reason mapping *)
  assert (
    Runner_multistep.acp_stop_reason Session_runner.Interrupted ()
    = "cancelled");
  assert (
    Runner_multistep.acp_stop_reason Session_runner.Succeeded
      ~finish:"length" ()
    = "max_tokens");
  print_endline "test_runner_multistep ok"
