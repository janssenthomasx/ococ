open Ocaml_opencode_lib

let summary_text =
  "## Objective\n- ship it\n\n## Next Move\n1. continue"

let make_session store =
  let session =
    Session.create_new ~agent:"build"
      ~model:{ Message.id = "m1"; providerID = "prov"; variant = None }
      ()
  in
  ignore (Session_store.put store session);
  Session.add_user session "first task";
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build"
          ~model:{ Message.id = "m1"; providerID = "prov"; variant = None }
          "working on it"));
  Session.add_user session "second task";
  session

let () =
  (* Admission -> wake consumes the control, runs the summary,
     settles a completed compaction message with id = inputID. *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store in
  let session_id = Session.id session in
  let events = ref [] in
  let prompts = ref [] in
  let cleared = ref [] in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages ->
           prompts := messages :: !prompts;
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      publish = (fun event -> events := event :: !events);
      clear_media = (fun id -> cleared := id :: !cleared);
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  (match
     Compaction_exec.compact exec ~session_id ~id:"msg_compact1" ()
   with
   | Session_deep.Compaction_admitted item ->
       assert (item.id = "msg_compact1")
   | _ -> assert false);
  (* inbox consumed *)
  assert (Session_deep.inbox_list deep session_id = []);
  (* event order: delivered, started, ended *)
  (match List.rev !events with
   | [
       Compaction_exec.Inbox_delivered { inbox_id = "msg_compact1"; _ };
       Compaction_exec.Compaction_started
         { reason = "manual"; input_id = Some "msg_compact1"; _ };
       Compaction_exec.Compaction_ended { reason = "manual"; summary; _ };
     ] ->
       assert (summary = summary_text)
   | _ -> assert false);
  assert (!cleared = [ session_id ]);
  (* summarize saw the unchanged window plus the template prompt last *)
  (match !prompts with
   | [ messages ] ->
       assert (Compaction.summary_filled summary_text);
       assert (List.length messages >= 2);
       (match List.rev messages with
        | Message.User { text; _ } :: _ -> assert (String.length text > 0)
        | _ -> assert false)
   | _ -> assert false);
  (* completed compaction message in history, keepID metadata *)
  let history = Session.history session in
  (match List.rev history with
   | Message.Compaction { base; reason = "manual"; status } :: _ ->
       assert (base.id = "msg_compact1");
       (match status with
        | Message.Compaction_completed { summary; model; _ } ->
            assert (summary = summary_text);
            assert (model <> None)
        | _ -> assert false)
   | _ -> assert false);
  (* window history: checkpoint opens, pre-compaction drops *)
  let window = Compaction.window_history history in
  (match window with
   | Message.Synthetic { text; _ } :: _ ->
       assert (String.length text > String.length summary_text)
   | _ -> assert false);
  (* JSON round trip of the compaction message *)
  let compaction_message = List.hd (List.rev history) in
  (match Message_json.of_json (Message_json.to_json compaction_message) with
   | Ok (Message.Compaction { status = Message.Compaction_completed _; _ }) ->
       ()
   | _ -> assert false);

  (* A reply ignoring the template gets one nudge, then fails. *)
  let store2 = Session_store.create_store () in
  let deep2 = Session_deep.make_state () in
  let session2 = make_session store2 in
  let calls = ref 0 in
  let events2 = ref [] in
  let ops2 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           incr calls;
           Ok { Compaction_exec.text = "no template here"; usage = None }))
      with
      publish = (fun event -> events2 := event :: !events2);
    }
  in
  let exec2 = Compaction_exec.create ~deep:deep2 ~store:store2 ~ops:ops2 in
  ignore (Compaction_exec.compact exec2 ~session_id:(Session.id session2) ());
  assert (!calls = 2);
  (match List.rev !events2 with
   | _ :: _ :: [ Compaction_exec.Compaction_failed { error; _ } ] ->
       assert (error.type_ = "compaction.failed");
       assert (
         error.message
         = "Compaction summary did not match the required template")
   | _ -> assert false);
  (match List.rev (Session.history session2) with
   | Message.Compaction
       { status = Message.Compaction_failed _; _ } :: _ ->
       ()
   | _ -> assert false);

  (* Queued compaction parks at a steer-only boundary and is
     consumed at the entry boundary; steered compaction goes
     before an earlier queued prompt. *)
  let store3 = Session_store.create_store () in
  let deep3 = Session_deep.make_state () in
  let session3 = make_session store3 in
  let id3 = Session.id session3 in
  let ops3 =
    Compaction_exec.default_ops
      ~summarize:(fun ~session_id:_ ~messages:_ ->
        Ok { Compaction_exec.text = summary_text; usage = None })
  in
  let exec3 = Compaction_exec.create ~deep:deep3 ~store:store3 ~ops:ops3 in
  ignore
    (Session_deep.admit_compaction deep3 store3 ~session_id:id3
       ~delivery:"queue" ());
  (* Mid-turn step boundary (steer reach) parks a queued control. *)
  assert (
    not
      (Compaction_exec.consume_boundary exec3 ~session_id:id3
         ~reach:Session_runner.Steer_reach));
  assert (List.length (Session_deep.inbox_list deep3 id3) = 1);
  Compaction_exec.wake exec3 ~session_id:id3 ();
  assert (Session_deep.inbox_list deep3 id3 = []);

  (* Nothing to compact: empty history settles failed with the
     original wording, inbox still consumed. *)
  let store4 = Session_store.create_store () in
  let deep4 = Session_deep.make_state () in
  let session4 = Session.create_new () in
  ignore (Session_store.put store4 session4);
  let events4 = ref [] in
  let ops4 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      publish = (fun event -> events4 := event :: !events4);
    }
  in
  let exec4 = Compaction_exec.create ~deep:deep4 ~store:store4 ~ops:ops4 in
  ignore (Compaction_exec.compact exec4 ~session_id:(Session.id session4) ());
  assert (Session_deep.inbox_list deep4 (Session.id session4) = []);
  (match List.rev !events4 with
   | _ :: _ :: [ Compaction_exec.Compaction_failed { error; _ } ] ->
       assert (error.type_ = "compaction.unavailable");
       assert (error.message = "Nothing to compact yet")
   | _ -> assert false);

  (* Re-entrant wake during summarize coalesces: a second
     admission admitted mid-run is consumed by the same drain. *)
  let store5 = Session_store.create_store () in
  let deep5 = Session_deep.make_state () in
  let session5 = make_session store5 in
  let id5 = Session.id session5 in
  let exec5_ref = ref None in
  let ops5 =
    Compaction_exec.default_ops
      ~summarize:(fun ~session_id:_ ~messages:_ ->
        (match !exec5_ref with
         | Some exec ->
             ignore
               (Session_deep.admit_compaction deep5 store5 ~session_id:id5
                  ~id:"msg_second" ());
             Compaction_exec.wake exec ~session_id:id5 ()
         | None -> ());
        Ok { Compaction_exec.text = summary_text; usage = None })
  in
  let exec5 = Compaction_exec.create ~deep:deep5 ~store:store5 ~ops:ops5 in
  exec5_ref := Some exec5;
  ignore (Compaction_exec.compact exec5 ~session_id:id5 ~id:"msg_first" ());
  assert (Session_deep.inbox_list deep5 id5 = []);
  let compactions =
    Session.history session5
    |> List.filter (function Message.Compaction _ -> true | _ -> false)
  in
  assert (List.length compactions = 2);

  print_endline "test_compaction_exec ok"
