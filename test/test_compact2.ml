open Ocaml_opencode_lib

let summary_text = "## Objective\n- ship it\n\n## Next Move\n1. continue"
let model : Message.model_ref = { id = "m1"; providerID = "prov"; variant = None }

let usage cost input output : Session_usage.recorded =
  {
    cost;
    tokens =
      {
        Message.input;
        output;
        reasoning = 0.;
        cache_read = 0.;
        cache_write = 0.;
      };
  }

let tokens input : Message.tokens =
  { input; output = 0.; reasoning = 0.; cache_read = 0.; cache_write = 0. }

(* exchanges with measured prompt tokens on the first/last reply *)
let make_session store ?first_measured ?last_measured ~exchanges () =
  let session = Session.create_new ~agent:"build" ~model () in
  ignore (Session_store.put store session);
  for i = 1 to exchanges do
    Session.add_user session
      (Printf.sprintf "task %d %s" i (String.make 400 'x'));
    let measured =
      if i = 1 then first_measured
      else if i = exchanges then last_measured
      else None
    in
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            ?tokens:(Option.map tokens measured)
            (Printf.sprintf "reply %d %s" i (String.make 400 'y'))))
  done;
  session

let last_compaction session =
  Session.history session
  |> List.filter_map (function
       | Message.Compaction { base; reason; status } ->
           Some (base, reason, status)
       | _ -> None)
  |> List.rev |> List.hd

let wait_held exec session_id =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec loop () =
    match Compaction_exec.held exec session_id with
    | Some held -> (
        match !(held.result) with
        | Some _ -> held
        | None ->
            assert (Unix.gettimeofday () < deadline);
            Thread.delay 0.01;
            loop ())
    | None -> assert false
  in
  loop ()

let limit context : Compaction.limit =
  { context; input = 0; output = 32_000 }

let () =
  (* Native: session model compacts through the provider; the
     compaction agent model is ignored, summary text is empty,
     the replacement window lands in native.messages, and Ended
     carries it. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store ~exchanges:3 () in
  let session_id = Session.id session in
  let summarized = ref 0 in
  let native_seen = ref [] in
  let events = ref [] in
  let window_json =
    [
      Message.Object
        [
          ("role", Message.String "user");
          ( "content",
            Message.Array
              [
                Message.Object
                  [
                    ("type", Message.String "text");
                    ("text", Message.String "task 3");
                  ];
              ] );
        ];
      Message.Object
        [
          ("role", Message.String "assistant");
          ( "content",
            Message.Array
              [
                Message.Object
                  [
                    ("type", Message.String "compaction");
                    ("encrypted", Message.String "enc");
                  ];
              ] );
        ];
    ]
  in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr summarized;
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      publish = (fun event -> events := event :: !events);
      model_of =
        (fun _ ->
          Some { Message.id = "agent-model"; providerID = "prov"; variant = None });
      limit_of = (fun _ -> limit 200_000);
      native_of = (fun _ -> true);
      native_compact =
        (fun ~session_id:_ ~messages ~keep ~budget:_ ->
          native_seen := (List.length messages, keep) :: !native_seen;
          Ok
            {
              Compaction_exec.native_messages = window_json;
              usage = Some (usage 0.5 2000. 0.);
            });
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id ~id:"msg_n1" ());
  assert (!summarized = 0);
  assert (!native_seen = [ (6, 15_000) ]);
  (match (let _, _, status = last_compaction session in status) with
   | Message.Compaction_completed completed ->
       assert (completed.summary = "");
       assert (completed.native_messages = Some window_json);
       assert (completed.model = Some model);
       assert (completed.cost = Some 0.5)
   | _ -> assert false);
  assert
    (List.exists
       (function
         | Compaction_exec.Compaction_ended { native_messages; summary; _ } ->
             native_messages = Some window_json && summary = ""
         | _ -> false)
       !events);

  (* Native shrink: a context-overflow rejection resends the
     flattened transcript at the first shrink step. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store ~exchanges:3 () in
  let session_id = Session.id session in
  let calls = ref [] in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of = (fun _ -> limit 200_000);
      native_of = (fun _ -> true);
      native_compact =
        (fun ~session_id:_ ~messages ~keep:_ ~budget:_ ->
          calls := List.length messages :: !calls;
          if List.length !calls = 1 then
            Error
              ( Session_runner.provider_error
                  {
                    Message.type_ = "context-overflow";
                  message = "too long";
                  status = None;
                  retryAfterMs = None;
                },
                None )
          else
            Ok
              {
                Compaction_exec.native_messages = window_json;
                usage = None;
              });
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id ());
  assert (List.rev !calls = [ 6; 1 ]);
  (match (let _, _, status = last_compaction session in status) with
   | Message.Compaction_completed _ -> ()
   | _ -> assert false);

  (* Delta: foreground summary text streams as compaction.delta
     between started and ended. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store ~exchanges:3 () in
  let session_id = Session.id session in
  let events = ref [] in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      publish = (fun event -> events := event :: !events);
      limit_of = (fun _ -> limit 200_000);
      summarize_stream =
        Some
          (fun ~session_id:_ ~messages:_ ~on_delta ->
            on_delta "## Objective\n";
            on_delta "- ship it";
            Ok
              {
                Compaction_exec.text = summary_text;
                usage = Some (usage 0.1 100. 10.);
              });
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id ());
  let kinds =
    List.rev !events
    |> List.map (function
         | Compaction_exec.Inbox_delivered _ -> "delivered"
         | Compaction_exec.Compaction_started _ -> "started"
         | Compaction_exec.Compaction_delta { text; _ } -> "delta:" ^ text
         | Compaction_exec.Compaction_ended _ -> "ended"
         | Compaction_exec.Compaction_failed _ -> "failed")
  in
  assert
    (kinds
    = [
        "delivered";
        "started";
        "delta:## Objective\n";
        "delta:- ship it";
        "ended";
      ]);

  (* Precompute: near the ceiling a background summary is held
     (no deltas), then auto compaction swaps it in without a
     second model call; keepID is the anchor, usage is billed. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session =
    make_session store ~first_measured:1000. ~last_measured:90_000.
      ~exchanges:4 ()
  in
  let session_id = Session.id session in
  let anchor_id =
    Session.history session |> List.rev |> List.hd |> Message.id
  in
  let calls = ref 0 in
  let deltas = ref 0 in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           Ok
             {
               Compaction_exec.text = summary_text;
               usage = Some (usage 0.3 500. 40.);
             }))
      with
      publish =
        (function
        | Compaction_exec.Compaction_delta _ -> incr deltas
        | _ -> ());
      limit_of = (fun _ -> limit 100_000);
      summarize_stream =
        Some
          (fun ~session_id:_ ~messages:_ ~on_delta ->
            on_delta "x";
            incr calls;
            Ok { Compaction_exec.text = summary_text; usage = None });
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  Compaction_exec.precompute exec ~session_id ~estimate_total:80_000 ();
  let held = wait_held exec session_id in
  assert (held.keep_id = anchor_id);
  assert (!calls = 1);
  assert (!deltas = 0);
  (match Compaction_exec.auto exec ~session_id with
   | Compaction_exec.Completed { summary } -> assert (summary = summary_text)
   | _ -> assert false);
  assert (!calls = 1);
  let base, _, status = last_compaction session in
  (match status with
   | Message.Compaction_completed completed ->
       assert (completed.cost = Some 0.3)
   | _ -> assert false);
  assert (
    match base.metadata with
    | Some fields ->
        List.assoc_opt "keepID" fields = Some (Message.String anchor_id)
    | None -> false);

  (* A failed background summary falls through to a foreground
     summary at compaction time. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session =
    make_session store ~first_measured:1000. ~last_measured:90_000.
      ~exchanges:4 ()
  in
  let session_id = Session.id session in
  let calls = ref 0 in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           if !calls = 1 then
             Error
               ( Session_runner.provider_error
                   {
                     Message.type_ = "provider.error";
                   message = "boom";
                   status = None;
                   retryAfterMs = None;
                 },
                 None )
           else
             Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of = (fun _ -> limit 100_000);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  Compaction_exec.precompute exec ~session_id ~estimate_total:80_000 ();
  ignore (wait_held exec session_id);
  (match Compaction_exec.auto exec ~session_id with
   | Compaction_exec.Completed _ -> ()
   | _ -> assert false);
  assert (!calls = 2);

  (* Idle: armed with a cache window, resume only after expiry,
     without the due check. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session =
    make_session store ~first_measured:1000. ~last_measured:250_000.
      ~exchanges:4 ()
  in
  let session_id = Session.id session in
  let now = ref (Message.now_ms ()) in
  let calls = ref 0 in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of = (fun _ -> limit 1_000_000);
      idle_compaction = true;
      now_ms = (fun () -> !now);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  Compaction_exec.precompute exec ~session_id ~estimate_total:800_000
    ~idle:(!now, Some "1h") ();
  ignore (wait_held exec session_id);
  assert (!calls = 1);
  assert (not (Compaction_exec.resume exec ~session_id));
  now := Int64.add !now 3_600_001L;
  assert (Compaction_exec.resume exec ~session_id);
  assert (!calls = 1);
  (match (let _, _, status = last_compaction session in status) with
   | Message.Compaction_completed { summary; _ } ->
       assert (summary = summary_text)
   | _ -> assert false);

  (* compaction_jobs: lists read at publish time land in metadata
     and render into the checkpoint. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store ~exchanges:3 () in
  let session_id = Session.id session in
  let child =
    Session.create_new ~parentID:session_id ~agent:"explore"
      ~title:"  find   the bug  " ()
  in
  child.time_busy <- Some (Message.now_ms ());
  ignore (Session_store.put store child);
  let idle_child = Session.create_new ~parentID:session_id () in
  ignore (Session_store.put store idle_child);
  let automation =
    Session.create ~parentID:session_id "ses_aut_run1"
  in
  ignore (Session_store.put store automation);
  let item fields = Message.Object fields in
  let str key value = (key, Message.String value) in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of = (fun _ -> limit 200_000);
      jobs = true;
      running_background =
        (fun () ->
          [
            item
              [
                str "kind" "shell";
                str "sessionID" session_id;
                str "shellID" "sh1";
                str "command" ("make  test " ^ String.make 300 'z');
              ];
            item
              [
                str "kind" "video";
                str "sessionID" session_id;
                str "path" "/tmp/v.mp4";
                str "videoID" "vid1";
              ];
            item
              [
                str "kind" "subagent";
                str "sessionID" session_id;
                str "childSessionID" (Session.id child);
                str "agent" "explore";
                str "description" "find it";
              ];
            item
              [
                str "kind" "shell";
                str "sessionID" "ses_other";
                str "shellID" "sh2";
                str "command" "ls";
              ];
          ]);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id ());
  let base, _, _ = last_compaction session in
  let metadata = Option.value base.metadata ~default:[] in
  (match List.assoc_opt "subagents" metadata with
   | Some (Message.Array entries) ->
       assert (List.length entries = 2);
       let rendered =
         entries
         |> List.map (function
              | Message.Object fields ->
                  Option.value
                    (match List.assoc_opt "id" fields with
                     | Some (Message.String id) -> Some id
                     | _ -> None)
                    ~default:""
              | _ -> "")
       in
       assert (List.hd rendered = Session.id child)
   | _ -> assert false);
  (match List.assoc_opt "background" metadata with
   | Some (Message.Array entries) -> assert (List.length entries = 2)
   | _ -> assert false);
  let window = Compaction.window_history (Session.history session) in
  (match window with
   | Message.Synthetic { text; _ } :: _ ->
       let contains needle =
         let rec find i =
           i + String.length needle <= String.length text
           && (String.sub text i (String.length needle) = needle
              || find (i + 1))
         in
         find 0
       in
       assert (contains "<subagents>");
       assert (contains "(explore, running): find the bug");
       assert (contains "<background-work>");
       assert (contains "- shell (sh1): make test");
       assert (contains "- video (/tmp/v.mp4)");
       assert (contains "the lists are newer")
   | _ -> assert false);

  print_endline "test_compact2 ok"
