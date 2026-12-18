open Ocaml_opencode_lib

(* Regression: leader+return while streaming became a steer row
   (no queued dock) in the real binary. The leader state lives
   in live.app, and drive's on_render merged the stream state's
   live wholesale, so every token frame cleared the pending
   leader before Enter arrived. Unit paths that called
   dispatch_command "prompt.queue" directly never saw it. *)

let assert_ cond msg = if not cond then failwith msg

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  let session = Session.create_new ~title:"Queue2" () in
  Session.add_user session "first task";
  let tui =
    Tui.create ~agent:"build" ~model:"m0" ~provider:"p0"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:36 tui in
  let state, _ = Tui_app.submit_prompt state "first task" in
  let state =
    { state with
      input =
        { state.input with text = "queued dock check"; cursor = 17 };
    }
  in
  let events =
    ref [ `Key (`ASCII 'X', [ `Ctrl ]); `Key (`ASCII 'M', [ `Ctrl ]) ]
  in
  let stage = ref 1 in
  let poll_event drive_state =
    match if !stage = 1 && List.length !events < 2 then [] else !events with
    | [] -> (drive_state, Tui_app.Continue)
    | event :: rest ->
        events := rest;
        Tui_app.step_term_event drive_state event
  in
  let dock_seen = ref false in
  let steer_row_seen = ref false in
  let on_render state =
    let text =
      Tui_app.render_lines ~color:false ~width:120 ~height:36 state
      |> String.concat "\n"
    in
    if contains text "1 queued" then dock_seen := true;
    if contains text "queued dock check" && not (contains text "queued")
    then steer_row_seen := true
  in
  let prompts = ref [] in
  let transport (request : Tui_live.request) emit _ask =
    prompts := request.prompt :: !prompts;
    if request.prompt = "first task" then begin
      emit (Turn.Text_delta { id = "t"; text = "tok0 "; native = None });
      Thread.delay 0.15;
      emit (Turn.Text_delta { id = "t"; text = "tok1 "; native = None });
      stage := 2;
      Thread.delay 0.15;
      emit (Turn.Text_delta { id = "t"; text = "tok2 "; native = None })
    end
    else
      emit (Turn.Text_delta { id = "t"; text = "ok"; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let _state, result =
    Tui_app.drive ~on_render ~poll_event ~transport state "first task"
  in
  assert_ (result = Ok ()) "drive ok";
  assert_ !dock_seen "queued dock displayed while streaming";
  assert_ (not !steer_row_seen) "leader+return did not become steer";
  assert_
    (List.rev !prompts = [ "first task"; "queued dock check" ])
    "queued prompt delivered after turn";
  print_endline "test_queue2 ok"
