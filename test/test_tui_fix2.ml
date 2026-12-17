open Ocaml_opencode_lib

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

let type_text state text =
  let state = ref state in
  String.iter
    (fun c ->
      let next, _ =
        Tui_app.step_term_event !state (`Key (`ASCII c, []))
      in
      state := next)
    text;
  !state

let () =
  let session = Session.create_new ~title:"Fix" () in
  let tui =
    Tui.create ~model:"big-pickle" ~provider:"opencode"
      ~directory:"/tmp" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:120 ~height:40 tui in
  (* placeholder visible while empty, with padding rows around it *)
  let text = render state in
  assert (contains text "Ask anything");
  let lines =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
  in
  assert (List.length lines = 40);
  List.iter (fun line -> assert (Tui.text_width line = 120)) lines;
  (* home prompt block vertically centered (routes/home.tsx):
     input row above the bottom, blank rows either side *)
  let input_index =
    let rec go i = function
      | [] -> -1
      | line :: rest ->
          if contains line "Ask anything" then i else go (i + 1) rest
    in
    go 0 lines
  in
  assert (input_index > 10 && input_index < 34);
  let input_row = List.nth lines input_index in
  assert (contains (List.nth lines (input_index - 1)) "┃");
  assert (contains (List.nth lines (input_index + 1)) "┃");
  assert (contains (List.nth lines (input_index + 3)) "╹▀▀");
  (* home prompt centered max 75 inside the content column:
     tabs 42 + (78-75)/2 = 43 *)
  assert (String.sub input_row 43 3 = "┃");
  (match Tui_app.cursor_of_state state with
   | Some (x, y) ->
       assert (y = input_index);
       assert (x = 43 + 1 + 2)
   | None -> assert false);
  (* typing replaces the placeholder entirely *)
  let state = type_text state "hi" in
  let text = render state in
  assert (not (contains text "Ask anything"));
  let lines =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
  in
  assert (contains (List.nth lines input_index) "┃  hi");
  (match Tui_app.cursor_of_state state with
   | Some (x, y) ->
       assert (y = input_index);
       assert (x = 43 + 1 + 2 + 2)
   | None -> assert false);
  (* submit: user message enters the transcript waterfall, input
     clears and the placeholder returns *)
  let enter =
    let filter = Notty.Unescape.create () in
    let b = Bytes.of_string "\r" in
    Notty.Unescape.input filter b 0 (Bytes.length b);
    Notty.Unescape.input filter b 0 0;
    match Notty.Unescape.next filter with
    | #Notty.Unescape.event as event -> event
    | _ -> assert false
  in
  let state, action = Tui_app.step_term_event state enter in
  assert (action = Tui_app.Submit "hi");
  assert (state.input.text = "");
  let text = render state in
  assert (contains text "┃  hi");
  assert (contains text "Ask anything");
  let lines =
    Tui_app.render_lines ~color:false ~width:120 ~height:40 state
  in
  (* session prompt spans the content column again (tabs 42) *)
  assert (contains (List.nth lines 35) "Ask anything");
  assert (String.sub (List.nth lines 35) 42 3 = "┃");
  print_endline "test_tui_fix2 ok"
