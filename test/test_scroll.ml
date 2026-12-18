open Ocaml_opencode_lib

(* Transcript waterfall scroll: long session scrolls multiple
   pages by wheel / pageup / ctrl+alt+b, scrollbar thumb tracks
   offset when config session.scrollbar is on (original default
   false, routes/session/index.tsx showScrollbar ?? false). *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let long_state () =
  let session = Session.create_new ~title:"Scroll" () in
  for i = 1 to 60 do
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
  Tui_app.create ~width:80 ~height:30 tui

let render state =
  Tui_app.render_lines ~color:false ~width:80 ~height:30 state
  |> String.concat "\n"

let step state event = fst (Tui_app.step_term_event state event)

let () =
  let state = long_state () in
  (* sticky bottom: last answer visible, first not *)
  let bottom = render state in
  assert (contains bottom "answer-60");
  assert (not (contains bottom "answer-01"));
  (* pageup repeatedly reaches the top (multiple pages) *)
  let rec page_up state n =
    if n = 0 then state
    else page_up (step state (`Key (`Page `Up, []))) (n - 1)
  in
  let top = page_up state 80 in
  let top_render = render top in
  assert (contains top_render "question-01");
  assert (not (contains top_render "answer-60"));
  (* pagedown returns toward bottom *)
  let rec page_down state n =
    if n = 0 then state
    else page_down (step state (`Key (`Page `Down, []))) (n - 1)
  in
  let back = page_down top 80 in
  assert (contains (render back) "answer-60");
  (* wheel up scrolls, wheel down re-sticks *)
  let rec wheel state dir n =
    if n = 0 then state
    else
      wheel (step state (`Mouse (`Press (`Scroll dir), (40, 10), []))) dir
        (n - 1)
  in
  let wheeled = wheel state `Up 200 in
  assert (contains (render wheeled) "question-01");
  let wheeled_back = wheel wheeled `Down 300 in
  assert (contains (render wheeled_back) "answer-60");
  (* ctrl+alt+b/f page keys *)
  let ctrl_alt =
    step state (`Key (`ASCII 'b', [ `Ctrl; `Meta ]))
  in
  assert (render ctrl_alt <> bottom);
  (* scrollbar: shown by default once content exceeds one
     page, hidden after toggle, thumb moves with offset *)
  let bar_rows state =
    Tui_app.image_of_state state
    |> Tui_notty.render_to_string ~width:80 ~height:30
    |> String.split_on_char '\n'
    |> List.filteri (fun i _ -> i < 24)
    |> List.map (fun line -> contains line "█")
  in
  (* scrollbar hidden by default (original session.scrollbar) *)
  assert (List.for_all (fun b -> not b) (bar_rows state));
  let state =
    fst (Tui_app.dispatch_command state "session.toggle.scrollbar")
  in
  assert (List.exists (fun b -> b) (bar_rows state));
  let state =
    fst (Tui_app.dispatch_command state "session.toggle.scrollbar")
  in
  assert (List.for_all (fun b -> not b) (bar_rows state));
  let state =
    fst (Tui_app.dispatch_command state "session.toggle.scrollbar")
  in
  let bottom_thumb = bar_rows state in
  assert (List.exists (fun b -> b) bottom_thumb);
  let top = page_up state 80 in
  let top_thumb = bar_rows top in
  assert (List.exists (fun b -> b) top_thumb);
  assert (bottom_thumb <> top_thumb);
  (* thumb at bottom when sticky, at top when scrolled up *)
  let first_thumb rows =
    let rec go i = function
      | [] -> -1
      | true :: _ -> i
      | false :: rest -> go (i + 1) rest
    in
    go 0 rows
  in
  assert (first_thumb top_thumb < first_thumb bottom_thumb);
  (* palette carries the session scroll commands *)
  let palette = Tui_dialog.command_palette () in
  let palette =
    fst (Tui_dialog.step palette (Tui_dialog.Char "scrollbar"))
  in
  (match Tui_dialog.selected_option palette with
  | Some item -> assert (item.value = "session.toggle.scrollbar")
  | None -> assert false);
  print_endline "test_scroll ok"
