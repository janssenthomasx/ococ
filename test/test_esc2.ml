open Ocaml_opencode_lib

(* Double-esc interrupt + unsettled tool output.
   - ESC ESC in one read is Alt+Escape (one event), matching
     the original: double-esc interrupt needs two independent
     presses.
   - Interrupting with a running tool call settles it as
     aborted "Tool execution interrupted" in history.
   - History lowering synthesizes that output for unsettled
     calls already in history (async routes excepted). *)

let drain decoder =
  let rec go acc =
    match Tui_notty.decoder_next decoder with
    | Some event -> go (event :: acc)
    | None -> List.rev acc
  in
  go []

let () =
  (* decoder: pair in one read *)
  let d = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed d "\027\027";
  (match drain d with
   | [ `Key (`Escape, mods) ] -> assert (List.mem `Meta mods)
   | _ -> assert false);
  (* decoder: separate reads *)
  let d = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed d "\027";
  assert (drain d = [ `Key (`Escape, []) ]);
  Tui_notty.decoder_feed d "\027";
  assert (drain d = [ `Key (`Escape, []) ]);
  (* decoder: alt+char still meta *)
  let d = Tui_notty.create_input_decoder () in
  Tui_notty.decoder_feed d "\027x";
  (match drain d with
   | [ `Key (`ASCII 'x', mods) ] -> assert (List.mem `Meta mods)
   | _ -> assert false);
  (* drive: tool call running, esc esc interrupts, history
     carries the aborted tool output *)
  let session = Session.create_new ~title:"Esc2" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:80 ~height:30 tui in
  let stage = ref 0 in
  let events = ref 0 in
  let poll_event state =
    if !events >= !stage then (state, Tui_app.Continue)
    else begin
      incr events;
      Tui_app.step_term_event state (`Key (`Escape, []))
    end
  in
  let transport _request emit _ask =
    emit
      (Turn.Tool_call
         {
           id = "call_1";
           name = "bash";
           input = Message.Object [ ("command", Message.String "sleep 9") ];
           providerExecuted = None;
           native = None;
           namespace = None;
         });
    stage := 1;
    Thread.delay 0.3;
    emit
      (Turn.Text_delta { id = "t1"; text = "working"; native = None });
    stage := 2;
    Thread.delay 0.3;
    emit
      (Turn.Text_delta { id = "t1"; text = " more"; native = None });
    Ok ()
  in
  let state, _ = Tui_app.submit_prompt state "hello" in
  let _state, result = Tui_app.drive ~transport ~poll_event state "hello" in
  assert (result = Error "interrupted");
  let tools =
    Session.history session
    |> List.concat_map (function
         | Message.Assistant { content; _ } ->
             List.filter_map
               (function
                 | Message.Tool { state; _ } -> Some state | _ -> None)
               content
         | _ -> [])
  in
  (match tools with
   | [ state ] -> (
       match state with
       | Message.Error { error; input; _ } ->
           assert (error.type_ = "aborted");
           assert (error.message = "Tool execution interrupted");
           assert (input <> [])
       | _ -> assert false)
   | _ -> assert false);
  (* lowering: unsettled history synthesizes output *)
  let content =
    [
      Message.Tool
        {
          id = "call_9";
          name = "bash";
          executed = None;
          native = None;
          state =
            Message.Running
              { input = [ ("command", Message.String "x") ]; metadata = []; data = None };
          time_created = 0L;
          time_ran = None;
          time_completed = None;
        };
    ]
  in
  let _text, _reasoning, _sig, calls, results =
    Runner_provider.assistant_parts content
  in
  assert (List.length calls = 1);
  assert (results = [ ("call_9", "Tool execution interrupted", true, None) ]);
  let _t, _r, _s, _c, results =
    Runner_provider.assistant_parts ~async_enabled:true content
  in
  assert (results = []);
  print_endline "test_esc2 ok"
