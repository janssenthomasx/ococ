open Ocaml_opencode_lib

(* Regression: a completed TUI turn's final assistant message used
   to live only in memory until exit (intermediate steps persisted
   inside stream_turn, the final step settled in Tui_live). A
   refresh/restart after the answer therefore lost the latter half
   of the conversation. The settle hook must persist immediately;
   reopening the database (the refresh) must see the full reply. *)

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Store_wiring.error_to_string error)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let finish_event =
  Turn.Finish
    {
      finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
      usage = None;
      native = None;
    }

let () =
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "lion-dataloss-%d.db" (Unix.getpid ()))
  in
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  let store = get_ok (Store_wiring.open_store path) in
  let session =
    get_ok (Store_wiring.create_session store ~id:"ses_dataloss" ())
  in
  Session.add_user session "write the long answer";
  (* intermediate step, persisted inside the turn as before *)
  ignore
    (Session.add_message session
       (Message.assistant_text ~finish:"tool-calls" ~agent:"build"
          ~model:{ Message.id = "test-model"; providerID = "test"; variant = None }
          "first half"));
  ignore (get_ok (Store_wiring.put_session store session));
  (* final step: long streamed reply settling through Tui_live *)
  let tui =
    Tui.create ~model:"test-model" ~provider:"test" ~directory:"/tmp"
      ~color_enabled:false session
  in
  let state = Tui_live.create ~width:80 ~height:24 tui in
  let settled = ref 0 in
  let tail = String.make 5000 'x' ^ "END-OF-ANSWER" in
  let transport _request emit _ask =
    emit (Turn.Step_start { index = 1 });
    emit (Turn.Text_start { id = "t1"; native = None });
    emit (Turn.Text_delta { id = "t1"; text = "second half "; native = None });
    emit (Turn.Text_delta { id = "t1"; text = tail; native = None });
    emit (Turn.Text_end { id = "t1"; text = None; native = None });
    emit finish_event;
    Ok ()
  in
  let _state, result =
    Tui_live.drive
      ~on_settle:(fun settled_session ->
        incr settled;
        (* the settled message must already be in the session *)
        assert (Session.count settled_session = 3);
        ignore (get_ok (Store_wiring.put_session store settled_session)))
      ~transport state "write the long answer"
  in
  assert (result = Ok ());
  assert (!settled = 1);
  (* refresh: close without any exit persist, reopen, re-enter *)
  Store_wiring.close store;
  let store = get_ok (Store_wiring.open_store path) in
  let loaded =
    match get_ok (Store_wiring.get_session store "ses_dataloss") with
    | Some session -> session
    | None -> failwith "session lost"
  in
  let history = Session.history loaded in
  assert (List.length history = 3);
  let texts = List.map Message.text_of history in
  assert (List.exists (fun text -> contains text "first half") texts);
  assert (List.exists (fun text -> contains text "second half") texts);
  assert (List.exists (fun text -> contains text "END-OF-ANSWER") texts);
  Store_wiring.close store;
  List.iter
    (fun file -> try Sys.remove file with Sys_error _ -> ())
    [ path; path ^ "-wal"; path ^ "-shm" ];
  print_endline "test_dataloss ok"
