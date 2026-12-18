open Ocaml_opencode_lib

(* Streaming scrollbar drag: while the model produces no stream
   events (thinking gap), terminal mouse events must still be
   stepped so the transcript scrollbar can be dragged away from
   the sticky bottom; later stream events must not snap it back. *)

let long_state ~width ~height pairs =
  let session = Session.create_new ~title:"Scrollfix" () in
  for i = 1 to pairs do
    Session.add_user session (Printf.sprintf "question-%02d" i);
    ignore
      (Session.add_message session
         (Message.assistant_text ~agent:"build"
            ~model:
              { Message.id = "test-model"; providerID = "test"; variant = None }
            (Printf.sprintf "answer-%02d line one\nanswer-%02d line two" i i)))
  done;
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  Tui_app.create ~width ~height tui

let thumb_top state ~width ~height =
  Tui_app.image_of_state state
  |> Tui_notty.render_to_string ~width ~height
  |> String.split_on_char '\n'
  |> List.mapi (fun y line ->
         let rec find i =
           if i + 3 > String.length line then None
           else if String.sub line i 3 = "\xe2\x96\x88" then Some (i, y)
           else find (i + 1)
         in
         find 0)
  |> List.filter_map Fun.id
  |> function
  | [] -> None
  | cells -> Some (List.hd cells)

let () =
  let state = long_state ~width:80 ~height:30 60 in
  let track_x, bottom_top =
    match thumb_top state ~width:80 ~height:30 with
    | Some cell -> cell
    | None -> assert false
  in
  assert (bottom_top > 5);
  (* mouse queue: press track top, drag, release -- all during
     the stream gap *)
  let events =
    ref
      [
        `Mouse (`Press `Left, (track_x, 1), []);
        `Mouse (`Drag, (track_x, 3), []);
        `Mouse (`Release, (track_x, 3), []);
      ]
  in
  let poll_event state =
    match !events with
    | [] -> (state, Tui_app.Continue)
    | event :: rest ->
        events := rest;
        Tui_app.step_term_event state event
  in
  let transport _request emit _ask =
    emit
      (Turn.Text_delta { id = "t1"; text = "thinking"; native = None });
    (* thinking gap: no stream events while the user drags *)
    Thread.delay 0.4;
    emit
      (Turn.Text_delta { id = "t1"; text = " more"; native = None });
    emit
      (Turn.Finish
         {
           finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
           usage = None;
           native = None;
         });
    Ok ()
  in
  let state, _ = Tui_app.submit_prompt state "next question" in
  let state, result = Tui_app.drive ~transport ~poll_event state "next question" in
  assert (result = Ok ());
  assert (!events = []);
  (* dragged away from the bottom and not snapped back by the
     stream events that followed the drag *)
  assert (state.Tui_app.transcript_offset <> None);
  (match thumb_top state ~width:80 ~height:30 with
   | Some (_, top) -> assert (top < bottom_top)
   | None -> assert false);
  print_endline "test_scrollfix ok"
