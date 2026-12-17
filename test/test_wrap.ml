open Ocaml_opencode_lib

(* Prompt textarea soft wrap: long input (URL) wraps at the
   inner width instead of truncating/overflowing, and the
   terminal cursor sits on the wrapped row/col, not clamped
   at the far right. Regression: prompt_lines truncated each
   logical line and cursor_of_state used the full logical-line
   width as the column. *)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let rows width text =
  Tui_util.wrap_rows width text
  |> List.map (fun (a, b) -> String.sub text a (b - a))

let () =
  (* long URL hard-breaks, nothing lost *)
  let url =
    "https://github.com/layola13/ococ/releases/download/v2.5.1-0.1.6/opencode-fast-linux-x64"
  in
  let wrapped = rows 20 url in
  assert (List.length wrapped > 3);
  assert (String.concat "" wrapped = url);
  List.iter (fun r -> assert (Tui.text_width r <= 20)) wrapped;
  (* cursor at end: last row, col = last row width *)
  let row, col = Tui_util.wrap_cursor 20 url (String.length url) in
  assert (row = List.length wrapped - 1);
  assert (col = Tui.text_width (List.nth wrapped row));
  (* cursor mid-URL maps inside *)
  let row, col = Tui_util.wrap_cursor 20 url 25 in
  assert (row = 1 && col = 5);

  (* word wrap: break at spaces, words intact *)
  assert (
    rows 11 "hello world foo bar" = [ "hello "; "world foo "; "bar" ]);
  let row, col = Tui_util.wrap_cursor 11 "hello world foo" 6 in
  assert (row = 1 && col = 0);

  (* CJK wide chars count 2 cells, never split *)
  let zh = "中文中文中文中文中文" in
  let wrapped = rows 10 zh in
  assert (List.length wrapped = 2);
  assert (String.concat "" wrapped = zh);
  List.iter (fun r -> assert (Tui.text_width r <= 10)) wrapped;
  let row, col = Tui_util.wrap_cursor 10 zh (String.length zh) in
  assert (row = 1 && col = 10);
  (* exactly-full final row: cursor stays at row end *)
  let row, col = Tui_util.wrap_cursor 10 "0123456789" 10 in
  assert (row = 0 && col = 10);

  (* explicit newlines preserved, empty lines kept *)
  assert (rows 10 "ab\n\ncd" = [ "ab"; ""; "cd" ]);
  let row, col = Tui_util.wrap_cursor 10 "ab\ncd" 3 in
  assert (row = 1 && col = 0);

  (* app level: session prompt wraps a pasted long URL,
     render shows the tail and cursor is on the wrapped row *)
  let session = Session.create_new ~title:"Wrap" () in
  let tui =
    Tui.create ~model:"test-model" ~provider:"test"
      ~directory:"/tmp/proj" ~color_enabled:false session
  in
  let state = Tui_app.create ~width:80 ~height:40 tui in
  let state =
    {
      state with
      input =
        { state.input with text = url; cursor = String.length url };
    }
  in
  let rendered =
    Tui_app.render_lines ~color:false ~width:80 ~height:40 state
    |> String.concat "\n"
  in
  assert (contains rendered "-linux-x64");
  assert (contains rendered "https://github.com/layola13/ococ/releases/");
  (match Tui_app.cursor_of_state state with
  | Some (x, y) ->
      (* session column pad 2, prompt width 76, border+padding 3,
         textarea inner 73; url 87 chars wraps 73+14, col 14 *)
      assert (x = 2 + 1 + 2 + 14);
      assert (y = 34)
  | None -> assert false);

  (* up/down move by visual row within one logical line *)
  let input =
    {
      (Tui_input.create ~width:10 ()) with
      text = "0123456789abcdefghij";
      cursor = 15;
    }
  in
  let up = Tui_input.history_previous input in
  assert (up.cursor = 5);
  let down = Tui_input.history_next up in
  assert (down.cursor = 15);

  (* shift/ctrl/alt+enter insert newline, plain enter submits *)
  let decoder = Tui_notty.create_input_decoder () in
  let feed bytes =
    Tui_notty.decoder_feed decoder bytes;
    Tui_notty.decoder_next decoder
  in
  (match feed "\027[13;2u" with
  | Some event ->
      assert (Tui_notty.is_newline event);
      assert (not (Tui_notty.is_return event))
  | None -> assert false);
  (match feed "\027[13;5u" with
  | Some event -> assert (Tui_notty.is_newline event)
  | None -> assert false);
  (match feed "\027[13;3u" with
  | Some event -> assert (Tui_notty.is_newline event)
  | None -> assert false);
  (match feed "\027[13u" with
  | Some event -> assert (Tui_notty.is_return event)
  | None -> assert false);
  (* app level: shift+enter inserts, does not submit *)
  let state = Tui_app.create ~width:80 ~height:40 tui in
  let state =
    {
      state with
      input = { state.input with text = "hi"; cursor = 2 };
    }
  in
  let state, action =
    Tui_app.step_term_event state (`Key (`Enter, [ `Shift ]))
  in
  assert (action = Tui_app.Continue);
  assert (state.input.text = "hi\n");
  assert (state.input.cursor = 3);

  print_endline "test_wrap ok"
