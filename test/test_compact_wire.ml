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

let make_session ?measured store ~exchanges =
  let session = Session.create_new ~agent:"build" ~model () in
  ignore (Session_store.put store session);
  for i = 1 to exchanges do
    Session.add_user session
      (Printf.sprintf "task %d %s" i (String.make 400 'x'));
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build" ~model
            ?tokens:
              (match measured with
               | Some input when i = exchanges ->
                   Some
                     {
                       Message.input;
                       output = 0.;
                       reasoning = 0.;
                       cache_read = 0.;
                       cache_write = 0.;
                     }
               | _ -> None)
            (Printf.sprintf "reply %d %s" i (String.make 400 'y'))))
  done;
  session

let last_compaction_status session =
  Session.history session
  |> List.filter_map (function
       | Message.Compaction { status; _ } -> Some status
       | _ -> None)
  |> List.rev |> List.hd

let () =
  (* Unchanged prefix: manual compaction sends the window as-is
     with the summary prompt appended last; usage lands on the
     completed message (cost + tokens). *)
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session = make_session store ~exchanges:3 in
  let session_id = Session.id session in
  let seen = ref [] in
  let ops =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages ->
           seen := messages :: !seen;
           Ok
             {
               Compaction_exec.text = summary_text;
               usage = Some (usage 0.25 1000. 50.);
             }))
      with
      limit_of =
        (fun _ ->
          { Compaction.context = 200_000; input = 0; output = 32_000 });
    }
  in
  let exec = Compaction_exec.create ~deep ~store ~ops in
  ignore (Compaction_exec.compact exec ~session_id ~id:"msg_c1" ());
  (match !seen with
   | [ messages ] ->
       (* window (6) + prompt, first message is the original user *)
       assert (List.length messages = 7);
       (match messages with
        | Message.User { text; _ } :: _ ->
            assert (String.length text > 400)
        | _ -> assert false);
       (match List.rev messages with
        | Message.User { text; _ } :: _ ->
            assert (Compaction.summary_filled summary_text);
            assert (String.length text > 100)
        | _ -> assert false)
   | _ -> assert false);
  (match last_compaction_status session with
   | Message.Compaction_completed { cost; tokens; model = stamped; _ } ->
       assert (cost = Some 0.25);
       assert (
         Option.map (fun (t : Message.tokens) -> t.input) tokens
         = Some 1000.);
       assert (stamped = Some model)
   | _ -> assert false);

  (* Session-model limit: a small session window makes auto due
     even though the default model would be roomy; model_of
     (compaction agent) stamps its model and drives the limit. *)
  let store2 = Session_store.create_store () in
  let deep2 = Session_deep.make_state () in
  let session2 = make_session ~measured:6900. store2 ~exchanges:6 in
  let id2 = Session.id session2 in
  let compaction_model : Message.model_ref =
    { id = "small"; providerID = "prov"; variant = None }
  in
  let limit_asked = ref [] in
  let ops2 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      model_of = (fun _ -> Some compaction_model);
      limit_of =
        (fun (m : Message.model_ref) ->
          limit_asked := m.id :: !limit_asked;
          if m.id = "small" then
            { Compaction.context = 8_000; input = 0; output = 500 }
          else { Compaction.context = 200_000; input = 0; output = 32_000 });
    }
  in
  let exec2 = Compaction_exec.create ~deep:deep2 ~store:store2 ~ops:ops2 in
  (match Compaction_exec.auto exec2 ~session_id:id2 with
   | Compaction_exec.Completed _ -> ()
   | _ -> assert false);
  assert (!limit_asked = [ "small" ]);
  (match last_compaction_status session2 with
   | Message.Compaction_completed { model = stamped; _ } ->
       assert (stamped = Some compaction_model)
   | _ -> assert false);
  (* Right after a completed compaction auto is not due again:
     the window estimate no longer counts covered history. *)
  (match Compaction_exec.auto exec2 ~session_id:id2 with
   | Compaction_exec.Skipped -> ()
   | _ -> assert false);

  (* Overflow shrink: first (text) request rejected context-overflow,
     retry aims smaller and succeeds; usage from both calls sums
     onto the completed message. *)
  let store3 = Session_store.create_store () in
  let deep3 = Session_deep.make_state () in
  let session3 = make_session store3 ~exchanges:8 in
  let id3 = Session.id session3 in
  let calls = ref 0 in
  let sizes = ref [] in
  let ops3 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages ->
           incr calls;
           sizes :=
             List.fold_left
               (fun sum message ->
                 sum + String.length (Message.text_of message))
               0 messages
             :: !sizes;
           if !calls = 1 then
             Error
               ( Session_runner.provider_error
                   {
                     Message.type_ = "context-overflow";
                   message = "too long";
                   status = None;
                   retryAfterMs = None;
                 },
                 Some (usage 0.1 500. 0.) )
           else
             Ok
               {
                 Compaction_exec.text = summary_text;
                 usage = Some (usage 0.2 400. 40.);
               }))
      with
      limit_of =
        (fun _ ->
          { Compaction.context = 200_000; input = 0; output = 32_000 });
    }
  in
  let exec3 = Compaction_exec.create ~deep:deep3 ~store:store3 ~ops:ops3 in
  (match Compaction_exec.overflow exec3 ~session_id:id3 with
   | Compaction_exec.Completed _ -> ()
   | _ -> assert false);
  assert (!calls = 2);
  (match List.rev !sizes with
   | [ first; second ] -> assert (second < first)
   | _ -> assert false);
  (match last_compaction_status session3 with
   | Message.Compaction_completed { cost; tokens; _ } ->
       assert (cost = Some 0.30000000000000004 || cost = Some 0.3);
       assert (
         Option.map (fun (t : Message.tokens) -> t.input) tokens
         = Some 900.)
   | _ -> assert false);

  (* Payload-too-large on the unchanged request resends as text
     without consuming a shrink step. *)
  let store4 = Session_store.create_store () in
  let deep4 = Session_deep.make_state () in
  let session4 = make_session store4 ~exchanges:3 in
  let id4 = Session.id session4 in
  let shapes = ref [] in
  let ops4 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages ->
           shapes := List.length messages :: !shapes;
           if List.length !shapes = 1 then
             Error
               ( Session_runner.provider_error
                   {
                     Message.type_ = "payload-too-large";
                   message = "413";
                   status = Some 413;
                   retryAfterMs = None;
                 },
                 None )
           else
             Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      limit_of =
        (fun _ ->
          { Compaction.context = 200_000; input = 0; output = 32_000 });
    }
  in
  let exec4 = Compaction_exec.create ~deep:deep4 ~store:store4 ~ops:ops4 in
  ignore (Compaction_exec.compact exec4 ~session_id:id4 ());
  (* unchanged window+prompt (7), then transcript+prompt (2) *)
  assert (List.rev !shapes = [ 7; 2 ]);

  (* Auto off: auto/overflow skip, manual still runs. *)
  let store5 = Session_store.create_store () in
  let deep5 = Session_deep.make_state () in
  let session5 = make_session store5 ~exchanges:6 in
  let id5 = Session.id session5 in
  let ops5 =
    {
      (Compaction_exec.default_ops
         ~summarize:(fun ~session_id:_ ~messages:_ ->
           Ok { Compaction_exec.text = summary_text; usage = None }))
      with
      settings = { Compaction.default_settings with auto = false };
      limit_of =
        (fun _ -> { Compaction.context = 8_000; input = 0; output = 500 });
    }
  in
  let exec5 = Compaction_exec.create ~deep:deep5 ~store:store5 ~ops:ops5 in
  (match Compaction_exec.auto exec5 ~session_id:id5 with
   | Compaction_exec.Skipped -> ()
   | _ -> assert false);
  (match Compaction_exec.overflow exec5 ~session_id:id5 with
   | Compaction_exec.Skipped -> ()
   | _ -> assert false);

  print_endline "test_compact_wire ok"
