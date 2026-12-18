open Ocaml_opencode_lib

(* Busy-submit delivery vs original v2.5.1 (component/prompt
   submit(delivery), routes/session QueuedPromptDock/UserMessage,
   core session/inbox.ts plan):
   - Enter while running = steer: admitted at once, pending row
     in the transcript, promoted before the next model call.
   - leader+return = queue: parked, "N queued · next" dock above
     the composer, delivered one at a time after the turn.
   - Blank Enter steers the next queued prompt.
   - Shell/exit/slash cannot be queued. *)

let assert_ cond msg = if not cond then failwith msg

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let render state =
  Tui_app.render_lines ~color:false ~width:(Tui_app.width state)
    ~height:(Tui_app.height state) state
  |> String.concat "\n"

let make_state () =
  let session = Session.create_new ~title:"Queue" () in
  Session.add_user session "first question";
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  (session, Tui_app.create ~width:120 ~height:36 tui)

let () =
  (* host inbox wiring, as cli installs it *)
  let deep = Session_deep.make_state () in
  let admitted = ref [] in
  Tui_app.set_pending_hooks
    ~admit:(fun (entry : Tui_app.pending_prompt) ->
      admitted := entry :: !admitted;
      ignore
        (Session_deep.admit deep ~session_id:entry.pending_session_id
           ~id:entry.pending_id ~kind:"user"
           ~payload:
             (Json.Object [ ("text", Json.String entry.pending_text) ])
           ~delivery:
             (match entry.pending_delivery with
              | Tui_app.Steer -> "steer"
              | Tui_app.Queue -> "queue")
           ~admitted_after:0))
    ~update:(fun session_id inbox_id action ->
      match action with
      | `Cancel ->
          Session_deep.cancel_inbox deep ~session_id ~inbox_id
      | `Steer ->
          ignore
            (Session_deep.change_delivery deep ~session_id ~inbox_id
               ~delivery:"steer")
      | `Queue ->
          ignore
            (Session_deep.change_delivery deep ~session_id ~inbox_id
               ~delivery:"queue"));

  (* busy Enter = steer, visible pending row *)
  let session, state = make_state () in
  let state, action = Tui_app.submit_prompt state "do the thing" in
  assert_ (action = Tui_app.Submit "do the thing") "first submits";
  assert_ (Tui_app.is_running state) "running";
  let state, action = Tui_app.submit_prompt state "also check tests" in
  assert_ (action = Tui_app.Continue) "busy enter does not parallel-submit";
  assert_
    (match state.queued with
     | [ entry ] -> entry.pending_delivery = Tui_app.Steer
     | _ -> false)
    "busy enter steers";
  assert_ (contains (render state) "also check tests")
    "steer pending row visible";
  assert_
    (List.length !admitted = 1
    && (List.hd !admitted).pending_delivery = Tui_app.Steer)
    "steer admitted to inbox at once";

  (* leader+return = queue, dock visible, parked at step boundary *)
  let state =
    { state with
      input =
        { state.input with text = "later task"; cursor = 10 };
    }
  in
  let state, action = Tui_app.dispatch_command state "prompt.queue" in
  assert_ (action = Tui_app.Continue) "queue continues";
  assert_ (contains (render state) "1 queued") "queued dock count";
  assert_ (contains (render state) "later task") "queued dock next text";
  (* step boundary promotes the steer only; queue stays parked *)
  let promoted = Session_deep.promote_inbox deep session in
  assert_ (promoted = 1) "steer promoted at boundary";
  let texts =
    Session.history session |> List.map Message.text_of
  in
  assert_ (List.mem "also check tests" texts) "steer in history";
  assert_ (not (List.mem "later task" texts)) "queue parked";
  assert_
    (not (contains (render state) "also check tests\n\n  ┃"))
    "promoted steer no longer pending row";
  assert_ (contains (render state) "1 queued") "dock survives promote";

  (* blank Enter steers the queued prompt *)
  let state, _ = Tui_app.step_input state Tui_input.Enter in
  assert_
    (List.for_all
       (fun (e : Tui_app.pending_prompt) ->
         e.pending_delivery = Tui_app.Steer)
       state.queued)
    "blank enter steers queued";
  assert_ (not (contains (render state) "1 queued")) "dock clears";
  assert_ (contains (render state) "later task") "steered row visible";

  (* drive: unconsumed steer + queued run after the turn, in
     steer-first order, one turn each *)
  let session, state = make_state () in
  let state, _ = Tui_app.submit_prompt state "first" in
  let state, _ = Tui_app.submit_prompt state "steer me" in
  let state =
    { state with
      input = { state.input with text = "queue me"; cursor = 8 };
    }
  in
  let state, _ = Tui_app.dispatch_command state "prompt.queue" in
  let prompts = ref [] in
  let transport (request : Tui_live.request) emit _ask =
    prompts := request.prompt :: !prompts;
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
    Ok ()
  in
  let state, result = Tui_app.drive ~transport state "first" in
  assert_ (result = Ok ()) "drive ok";
  assert_
    (List.rev !prompts = [ "first"; "steer me"; "queue me" ])
    "steer then queue drain";
  assert_ (state.queued = []) "pending drained";
  let texts = Session.history session |> List.map Message.text_of in
  assert_
    (List.length (List.filter (fun t -> t = "steer me") texts) = 1)
    "steer admitted once";

  (* slash cannot be queued *)
  let _session, state = make_state () in
  let state, _ = Tui_app.submit_prompt state "busy" in
  let state =
    { state with
      input = { state.input with text = "/models"; cursor = 7 };
    }
  in
  let state, _ = Tui_app.dispatch_command state "prompt.queue" in
  assert_ (state.queued = []) "slash not queued";
  assert_ (contains (render state) "This prompt cannot be queued")
    "cannot queue toast";

  (* idle queue picks up at once *)
  let _session, state = make_state () in
  let state =
    { state with
      input = { state.input with text = "run now"; cursor = 7 };
    }
  in
  let _state, action = Tui_app.dispatch_command state "prompt.queue" in
  assert_ (action = Tui_app.Submit "run now") "idle queue submits";

  print_endline "test_queue ok"
