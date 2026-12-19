(* par94 goal/mini/ACP details: /goal attachments reach the
   kickoff prompt, goal changed mailbox, mini queued prompt
   admitted id/time, ACP usage_update + title push shapes. *)

open Ocaml_opencode_lib

let () =
  (* --- goal kickoff with attachments goes through prompt --- *)
  let store = Hashtbl.create 8 in
  let prompts = ref [] in
  let synthetics = ref 0 in
  let session = Session.create "ses_1" in
  let ops : Goal_wire.ops =
    {
      storage =
        {
          get = (fun k -> Hashtbl.find_opt store k);
          set = (fun k v -> Hashtbl.replace store k v);
          remove = (fun k -> Hashtbl.remove store k);
          scan = (fun _ -> []);
        };
      emit_changed = (fun ~session_id:_ _ -> ());
      synthetic =
        (fun ~session_id:_ ~text:_ ~description:_ ~metadata:_ ~delivery:_ ->
          incr synthetics);
      prompt =
        (fun ~session_id:_ ~input ~text ~metadata:_ ->
          prompts := (input, text) :: !prompts);
      generate = (fun ~session_id:_ ~prompt:_ -> Ok "{}");
      compact = (fun ~session_id:_ -> ());
      get_session =
        (fun id -> if id = "ses_1" then Some session else None);
      update_title = (fun ~session_id:_ ~title:_ -> ());
      history = (fun ~session_id:_ -> []);
      now_ms = (fun () -> 1000.);
      new_id = (fun () -> "goal-1");
      boot = "boot-1";
      arm_timer = (fun ~session_id:_ ~delay_ms:_ _ -> ());
      disarm_timer = (fun ~session_id:_ -> ());
      has_timer = (fun ~session_id:_ -> false);
      log_warning = (fun _ -> ());
    }
  in
  let t = Goal_wire.create ops in
  let file =
    Json.Object
      [ ("uri", Json.String "file:///tmp/a.png"); ("name", Json.String "a.png") ]
  in
  assert (
    Goal_wire.execute_outcome t ~session_id:"ses_1"
      {
        Goal_wire.text = "Ship it";
        files = [ file ];
        agents = [];
        skills = [];
        delivery = Session_runner.Queue;
      }
    = Ok true);
  assert (!synthetics = 0);
  (match !prompts with
   | [ (input, text) ] ->
       assert (input.Goal_wire.files = [ file ]);
       assert (input.delivery = Session_runner.Queue);
       assert (String.length text > 0)
   | _ -> assert false);
  (* --- TUI goal submit stash: files + delivery, taken once --- *)
  let chip : Tui_input.file_chip =
    {
      uri = "file:///tmp/a.png";
      label = "[Image 1]";
      name = Some "a.png";
      path = None;
      start = 0;
      stop = 9;
    }
  in
  Tui_app.stash_goal_submit ~session_id:"ses_1" ~files:[ chip ]
    ~delivery:`Queue;
  let files, delivery = Tui_app.take_goal_submit ~session_id:"ses_1" in
  assert (files = [ chip ] && delivery = `Queue);
  let files, delivery = Tui_app.take_goal_submit ~session_id:"ses_1" in
  assert (files = [] && delivery = `Steer);
  (* --- goal changed mailbox: latest per session wins --- *)
  let view status : Tui_screens.goal_view =
    {
      goal_objective = "Ship it";
      goal_status = status;
      goal_reason = None;
    }
  in
  ignore (Tui_app.take_goal_changed ());
  Tui_app.notify_goal_changed ~session_id:"ses_1"
    (Some (view Tui_screens.Goal_active));
  Tui_app.notify_goal_changed ~session_id:"ses_1"
    (Some (view Tui_screens.Goal_paused));
  Tui_app.notify_goal_changed ~session_id:"ses_2" None;
  let pending = Tui_app.take_goal_changed () in
  assert (List.length pending = 2);
  (match List.assoc_opt "ses_1" pending with
   | Some (Some goal) ->
       assert (goal.Tui_screens.goal_status = Tui_screens.Goal_paused)
   | _ -> assert false);
  assert (List.assoc_opt "ses_2" pending = Some None);
  assert (Tui_app.take_goal_changed () = []);
  (* --- mini queued prompt keeps admitted id + time --- *)
  let session = Session.create "ses_mini" in
  let options = Mini.default_options in
  let state, _ =
    Mini_live.submit_text (Mini_live.create ~options session) "first"
  in
  let before = Message.now_ms () in
  let state, action = Mini_live.submit_text state "second" in
  let after = Message.now_ms () in
  assert (action = Mini_live.Queued Mini_service.Steer);
  let queued = List.hd state.Mini_live.pending in
  assert (queued.Mini_service.admitted_at >= before);
  assert (queued.admitted_at <= after);
  assert (String.length queued.message_id > 4);
  assert (String.sub queued.message_id 0 4 = "msg_");
  (* promotion stamps the user message with the admitted identity,
     not the promotion time *)
  let state, next, _ = Mini_live.finish_turn state in
  assert (next <> None);
  assert (state.Mini_live.pending = []);
  let users =
    Session.history session
    |> List.filter_map (function
         | Message.User { base; text; _ } -> Some (base, text)
         | _ -> None)
  in
  (match List.rev users with
   | (base, text) :: _ ->
       assert (base.Message.id = queued.message_id);
       assert (base.time_created = queued.admitted_at);
       assert (text = "second")
   | [] -> assert false);
  (* --- ACP usage_update / title shapes --- *)
  let update = Acp.usage_update ~used:1200 ~size:200000 ~cost:0.25 in
  assert (Json.find "sessionUpdate" update = Some (Json.String "usage_update"));
  assert (Json.find "used" update = Some (Json.Number "1200"));
  assert (Json.find "size" update = Some (Json.Number "200000"));
  (match Json.find "cost" update with
   | Some cost ->
       assert (Json.find "amount" cost = Some (Json.Number "0.25"));
       assert (Json.find "currency" cost = Some (Json.String "USD"))
   | None -> assert false);
  let tokens : Message.tokens =
    {
      input = 100.;
      output = 20.;
      reasoning = 5.;
      cache_read = 50.;
      cache_write = 10.;
    }
  in
  assert (Acp.tokens_total tokens = 185.);
  let title = Acp.session_info_update ~title:"Hello" () in
  assert (
    Json.find "sessionUpdate" title
    = Some (Json.String "session_info_update"));
  assert (Json.find "title" title = Some (Json.String "Hello"));
  print_endline "test_par94 ok"
