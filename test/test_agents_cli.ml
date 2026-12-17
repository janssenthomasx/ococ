(* codemode agents real wiring: child sessions, structured output,
   worker lifecycle, llm low variant + schema attempts, job notice
   delivery + resume, execute background notice end to end. *)
open Ocaml_opencode_lib

let get_ok = function Ok value -> value | Error _ -> assert false

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  go 0

let assistant session text =
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"general"
          ~model:{ Message.id = "m"; providerID = "p"; variant = None }
          text))

let structured session input =
  ignore
    (Session.add_message session
       (Message.assistant ~agent:"general"
          ~model:{ Message.id = "m"; providerID = "p"; variant = None }
          [
            Message.Tool
              {
                id = "call_1";
                name = "structured_output";
                executed = None;
                native = None;
                state =
                  Message.Completed
                    { input; content = []; metadata = None };
                time_created = Message.now_ms ();
                time_ran = None;
                time_completed = None;
              };
          ]))

let () =
  let store = Session_store.create_store () in
  let parent =
    get_ok
      (Session_store.create store ~agent:"build"
         ~model:{ Message.id = "m1"; providerID = "prov"; variant = None }
         ~title:"parent" ())
  in
  let agents = Agent.registry_of (Agent.builtins ~home:"/tmp" ()) in
  let turns = ref 0 in
  let env : Codemode_agents_wire.env =
    {
      store;
      agents;
      catalog = [];
      parent_id = parent.id;
      depth_limit = 2;
      authorize = (fun _ -> true);
      run_turn =
        (fun child ->
          incr turns;
          let last_user =
            Session.history child |> List.rev
            |> List.find_map (function
                 | Message.User { text; _ } -> Some text
                 | _ -> None)
            |> Option.value ~default:""
          in
          if contains last_user "structured_output" then
            structured child [ ("answer", Message.Int 42) ]
          else assistant child ("did: " ^ last_user);
          Ok ());
      generate =
        (fun ~model:_ ~system:_ ~prompt ~output ->
          match output with
          | None -> Ok (Message.String ("llm: " ^ prompt))
          | Some _ ->
              if contains prompt "previous answer" then
                Ok (Message.Object [ ("ok", Message.Bool true) ])
              else Ok (Message.Object [ ("ok", Message.String "no") ]));
      persist = (fun _ -> ());
      stop = (fun _ -> ());
    }
  in
  let handler = Codemode_agents_wire.handler env in
  (* agent(): real child, framed prompt, final text, closed marker *)
  (match handler.agent [ Message.String "summarize the repo" ] with
   | Ok (Message.String text) ->
       assert (contains text "You are a subagent started by a Code Mode script");
       assert (contains text "Task:\nsummarize the repo")
   | _ -> assert false);
  let children = Session_store.children store parent.id in
  assert (List.length children = 1);
  let child = List.hd children in
  assert (child.agent = Some "general");
  assert (Codemode_agents_wire.is_closed_worker child);
  assert (not (Codemode_agents_wire.is_worker_session child));
  (* unknown / primary agent wording *)
  (match
     handler.agent
       [
         Message.String "x";
         Message.Object [ ("agent", Message.String "nope") ];
       ]
   with
   | Error message -> assert (message = "Unknown agent: nope")
   | Ok _ -> assert false);
  (match
     handler.agent
       [
         Message.String "x";
         Message.Object [ ("agent", Message.String "build") ];
       ]
   with
   | Error message ->
       assert (message = "Agent build cannot run as a subagent")
   | Ok _ -> assert false);
  (* structured agent(): recorded structured_output value *)
  (match
     handler.agent
       [
         Message.String "compute";
         Message.Object
           [
             ( "schema",
               Message.Object
                 [
                   ("type", Message.String "object");
                   ( "properties",
                     Message.Object
                       [
                         ( "answer",
                           Message.Object
                             [ ("type", Message.String "integer") ] );
                       ] );
                   ("required", Message.Array [ Message.String "answer" ]);
                 ] );
           ];
       ]
   with
   | Ok (Message.Object fields) ->
       assert (List.assoc_opt "answer" fields = Some (Message.Int 42))
   | _ -> assert false);
  (* worker: start/ask/jobs/stop/close, closed ask wording *)
  let worker_id =
    match handler.agent_start [] with
    | Ok (Message.Object fields) -> (
        match List.assoc_opt "id" fields with
        | Some (Message.String id) -> id
        | _ -> assert false)
    | _ -> assert false
  in
  assert (Codemode_agents_wire.is_open_worker worker_id);
  (match
     handler.worker "ask"
       [ Message.String worker_id; Message.String "first question" ]
   with
   | Ok (Message.String text) -> assert (contains text "first question")
   | _ -> assert false);
  (match handler.worker "jobs" [ Message.String worker_id ] with
   | Ok (Message.Array []) -> ()
   | _ -> assert false);
  ignore (handler.worker "close" [ Message.String worker_id ]);
  assert (not (Codemode_agents_wire.is_open_worker worker_id));
  (match
     handler.worker "ask"
       [ Message.String worker_id; Message.String "again" ]
   with
   | Error message ->
       assert (message = Printf.sprintf "Worker %s is closed." worker_id)
   | Ok _ -> assert false);
  (* llm(): plain + schema retry with issues feedback *)
  (match handler.llm [ Message.String "classify" ] with
   | Ok (Message.String "llm: classify") -> ()
   | _ -> assert false);
  (match
     handler.llm
       [
         Message.String "check";
         Message.Object
           [
             ( "schema",
               Message.Object
                 [
                   ("type", Message.String "object");
                   ( "properties",
                     Message.Object
                       [
                         ( "ok",
                           Message.Object
                             [ ("type", Message.String "boolean") ] );
                       ] );
                   ("required", Message.Array [ Message.String "ok" ]);
                 ] );
           ];
       ]
   with
   | Ok (Message.Object fields) ->
       assert (List.assoc_opt "ok" fields = Some (Message.Bool true))
   | _ -> assert false);
  (* notice delivery: synthetic admitted once + resume; worker no resume *)
  let resumed = ref 0 in
  let deliver session_id job_id =
    Codemode_agents_wire.deliver_notice ~store ~persist:(fun _ -> ())
      ~resume:(fun _ -> incr resumed)
      ~session_id ~job_id ~status:"completed" ~output:"script done" ()
  in
  assert (deliver parent.id "cm_notice1");
  assert (!resumed = 1);
  assert (not (deliver parent.id "cm_notice1"));
  assert (!resumed = 1);
  let notice =
    Session.history parent |> List.rev |> List.hd
  in
  assert (Message.id notice = "msg_notice1");
  assert (contains (Message.text_of notice) "<background-result kind=\"codemode\" id=\"cm_notice1\" state=\"completed\">");
  assert (contains (Message.text_of notice) "script done");
  (* execute background job -> notice handler delivers + resumes *)
  let host =
    Codemode_exec.spawn ~entries:[]
      ~handler:
        {
          Codemode_exec.call_tool =
            (fun _ _ -> Error (Codemode_exec.diagnostic "ToolFailure" "no"));
          agents = Some handler;
        }
      ()
  in
  Codemode_exec.set_notice_handler
    (fun ~session_id ~job_id ~status ~output ~error ->
      ignore
        (Codemode_agents_wire.deliver_notice ~store ~persist:(fun _ -> ())
           ~resume:(fun _ -> incr resumed)
           ~session_id ~job_id ~status ?output ?error ()));
  let mode : Codemode.mode =
    { full = true; agents = true; repl = false; subagent = false }
  in
  let job_id =
    match
      Codemode_exec.execute_tool host ~session_id:parent.id ~mode
        (Message.Object
           [
             ("code", Message.String "let x = \"bg task\" in return x");
             ("background", Message.Bool true);
           ])
    with
    | Ok (_, Some id, _) -> id
    | _ -> assert false
  in
  (match Codemode_exec.wait_job ~timeout_ms:30_000 job_id with
   | Some (Codemode_exec.Success _) -> ()
   | _ -> assert false);
  (* notice arrives from the job thread *)
  let rec wait_notice tries =
    let found =
      Session.history parent
      |> List.exists (fun message ->
             Message.id message = Codemode_exec.notice_id job_id)
    in
    if found then true
    else if tries = 0 then false
    else (
      Thread.delay 0.05;
      wait_notice (tries - 1))
  in
  assert (wait_notice 100);
  assert (!resumed >= 2);
  Codemode_exec.shutdown host;
  print_endline "test_agents_cli ok"
