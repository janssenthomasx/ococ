open Ocaml_opencode_lib

(* Regression: user prompt sent twice (0.1.57 screenshot, same
   prompt two consecutive rows after a command). The admitted
   prompt reaches history through several paths (inbox promote
   at a step boundary, dequeue admit at settle, wake drain,
   settle persist + reload); every layer must be idempotent by
   message id, and a parked submit must not re-admit. *)

let count_text session text =
  Session.history session
  |> List.filter (fun m -> Message.text_of m = text)
  |> List.length

let () =
  (* add_message: same id twice -> one row *)
  let session = Session.create_new ~title:"dup" () in
  let message = Message.user ~id:"msg_dup1" "write the report" in
  ignore (Session.add_message session message);
  ignore (Session.add_message session message);
  assert (Session.count session = 1);
  assert (count_text session "write the report" = 1);
  (* distinct ids still append (legit repeat prompt) *)
  ignore
    (Session.add_message session
       (Message.user ~id:"msg_dup2" "write the report"));
  assert (count_text session "write the report" = 2);

  (* inbox admit: same id twice -> one item, promote lands once *)
  let deep = Session_deep.make_state () in
  let session = Session.create_new ~title:"dup2" () in
  let payload =
    Json.Object [ ("text", Json.String "steer prompt") ]
  in
  let admit () =
    Session_deep.admit deep ~session_id:session.Session.id
      ~id:"msg_steer1" ~kind:"user" ~payload ~delivery:"steer"
      ~admitted_after:0
  in
  ignore (admit ());
  ignore (admit ());
  assert (List.length (Session_deep.inbox_list deep session.Session.id) = 1);
  assert (Session_deep.promote_inbox deep session = 1);
  assert (count_text session "steer prompt" = 1);
  (* re-admit + re-promote after delivery: still one row *)
  ignore (admit ());
  ignore (Session_deep.promote_inbox deep session);
  assert (count_text session "steer prompt" = 1);

  (* queue_submitted twice for the admitted prompt: one entry *)
  let session = Session.create_new ~title:"dup3" () in
  Session.add_user session "parked prompt";
  let tui =
    Tui.create ~model:"model-a" ~provider:"prov-a"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  let state = Tui_app.queue_submitted state "parked prompt" in
  let state = Tui_app.queue_submitted state "parked prompt" in
  assert (List.length state.Tui_app.queued = 1);
  assert (count_text session "parked prompt" = 1);

  (* settle persist + reload: prompt still once *)
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lion-dupsend-%d.db" (Unix.getpid ()))
  in
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  let get_ok = function
    | Ok value -> value
    | Error error -> failwith (Store_wiring.error_to_string error)
  in
  let store = get_ok (Store_wiring.open_store path) in
  let session =
    get_ok (Store_wiring.create_session store ~id:"ses_dupsend" ())
  in
  Session.add_user session "only once";
  ignore (get_ok (Store_wiring.put_session store session));
  ignore (get_ok (Store_wiring.put_session store session));
  Store_wiring.close store;
  let store = get_ok (Store_wiring.open_store path) in
  let loaded =
    match get_ok (Store_wiring.get_session store "ses_dupsend") with
    | Some session -> session
    | None -> failwith "session lost"
  in
  assert (count_text loaded "only once" = 1);
  Store_wiring.close store;

  (* incremental settle persist: long history, append one final
     message, save must not rewrite the whole history *)
  let store = get_ok (Store_wiring.open_store path) in
  let session =
    get_ok (Store_wiring.create_session store ~id:"ses_long" ())
  in
  for i = 1 to 400 do
    Session.add_user session
      (Printf.sprintf "prompt %d %s" i (String.make 2000 'x'));
    ignore
      (Session.add_message session
         (Message.assistant_text ~finish:"stop" ~agent:"build"
            ~model:
              { Message.id = "m"; providerID = "p"; variant = None }
            (Printf.sprintf "answer %d %s" i (String.make 2000 'y'))))
  done;
  let t0 = Unix.gettimeofday () in
  ignore (get_ok (Store_wiring.put_session store session));
  let first_save = Unix.gettimeofday () -. t0 in
  Session.add_user session "final prompt";
  ignore
    (Session.add_message session
       (Message.assistant_text ~finish:"stop" ~agent:"build"
          ~model:{ Message.id = "m"; providerID = "p"; variant = None }
          "final answer"));
  let t0 = Unix.gettimeofday () in
  ignore (get_ok (Store_wiring.put_session store session));
  let settle_save = Unix.gettimeofday () -. t0 in
  Printf.printf "long save first=%.3fs settle=%.3fs\n" first_save
    settle_save;
  assert (settle_save < first_save /. 3. || settle_save < 0.05);
  (* changed message (same id, new record) + deleted tail *)
  let history = Session.history session in
  let first = List.hd history in
  ignore
    (Session.replace_message session
       (Message.user ~id:(Message.id first) "edited first prompt"));
  session.Session.messages_rev <- List.tl session.Session.messages_rev;
  ignore (get_ok (Store_wiring.put_session store session));
  Store_wiring.close store;
  let store = get_ok (Store_wiring.open_store path) in
  let loaded =
    match get_ok (Store_wiring.get_session store "ses_long") with
    | Some session -> session
    | None -> failwith "long session lost"
  in
  assert (Session.count loaded = 801);
  assert (count_text loaded "edited first prompt" = 1);
  assert (count_text loaded "final answer" = 0);
  assert (count_text loaded "final prompt" = 1);
  (* settle save after reload: cache baseline from load *)
  Session.add_user loaded "after reload";
  let t0 = Unix.gettimeofday () in
  ignore (get_ok (Store_wiring.put_session store loaded));
  let reload_save = Unix.gettimeofday () -. t0 in
  Printf.printf "long save after-reload=%.3fs\n" reload_save;
  assert (reload_save < 0.05 || reload_save < first_save /. 3.);
  Store_wiring.close store;
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  print_endline "test_dupsend ok"
