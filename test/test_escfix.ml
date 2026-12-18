open Ocaml_opencode_lib

(* Esc interrupt while streaming (prompt/index.tsx): first esc
   arms for 5s ("esc again to interrupt"), second esc interrupts
   and the partial answer is kept. Stream renders between the
   two presses must not clear the armed state. *)

let () =
  let session = Session.create_new ~title:"Escfix" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:80 ~height:30 tui in
  (* esc presses land during thinking gaps; tokens (renders)
     arrive between them *)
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
      (Turn.Text_delta { id = "t1"; text = "partial"; native = None });
    stage := 1;
    Thread.delay 0.3;
    (* render after first esc: must not disarm *)
    emit
      (Turn.Text_delta { id = "t1"; text = " more"; native = None });
    stage := 2;
    Thread.delay 0.3;
    (* second esc has latched by now; this event reports it *)
    emit
      (Turn.Text_delta { id = "t1"; text = " tail"; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let state, _ = Tui_app.submit_prompt state "hello" in
  let state, result =
    Tui_app.drive ~transport ~poll_event state "hello"
  in
  assert (!events = 2);
  assert (result = Error "interrupted");
  (* partial answer kept in history *)
  let history = Session.history session in
  let texts = List.map Message.text_of history in
  assert (List.exists (fun t -> String.length t >= 7) texts);
  ignore state;
  print_endline "test_escfix ok"
