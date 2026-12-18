open Ocaml_opencode_lib

(* User screenshot: drag-select highlight crossed the transcript
   right edge into the sidebar (Context area reverse-video).
   sel2 clipped the line-level 27m position, but the notty image
   conversion resurrected reverse: 27m pushed the still-reversed
   state on the SGR nesting stack, and the styled segment's
   closing 0m popped back to it, so every following sidebar
   segment rendered reversed. Selection is transcript-only:
   neither highlight nor copied text may enter the sidebar. *)

let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

(* Terminal-level parse of rendered ANSI: (col, row) of every
   reverse-video cell. SGR 0/27 clear reverse, 7 sets it; other
   CSI sequences and CR/LF only move the cursor. *)
let reverse_cells ~width ansi =
  let n = String.length ansi in
  let col = ref 0 and row = ref 0 and reverse = ref false in
  let cells = ref [] in
  let i = ref 0 in
  while !i < n do
    let c = ansi.[!i] in
    if c = '\027' && !i + 1 < n && ansi.[!i + 1] = '[' then begin
      let j = ref (!i + 2) in
      while
        !j < n
        && not (Char.code ansi.[!j] >= 0x40 && Char.code ansi.[!j] <= 0x7e)
      do
        incr j
      done;
      if !j < n then begin
        let params =
          String.sub ansi (!i + 2) (!j - !i - 2)
          |> String.split_on_char ';'
          |> List.map (fun p ->
                 if p = "" then 0
                 else Option.value (int_of_string_opt p) ~default:(-1))
        in
        let arg k default =
          match List.nth_opt params k with
          | Some v when v > 0 -> v
          | _ -> default
        in
        match ansi.[!j] with
        | 'm' ->
            List.iter
              (function
                | 0 | 27 -> reverse := false
                | 7 -> reverse := true
                | _ -> ())
              params
        | 'H' | 'f' ->
            row := arg 0 1 - 1;
            col := arg 1 1 - 1
        | 'C' -> col := !col + arg 0 1
        | 'D' -> col := max 0 (!col - arg 0 1)
        | 'A' -> row := max 0 (!row - arg 0 1)
        | 'B' -> row := !row + arg 0 1
        | 'G' -> col := arg 0 1 - 1
        | _ -> ()
      end;
      i := min n (!j + 1)
    end
    else if c = '\027' && !i + 1 < n then begin
      (* ESC E: next line; other two-byte escapes are zero-width *)
      if ansi.[!i + 1] = 'E' then begin
        incr row;
        col := 0
      end;
      i := !i + 2
    end
    else if c = '\n' then begin
      incr row;
      col := 0;
      incr i
    end
    else if c = '\r' then begin
      col := 0;
      incr i
    end
    else begin
      let len =
        if Char.code c < 0x80 then 1
        else if Char.code c < 0xe0 then 2
        else if Char.code c < 0xf0 then 3
        else 4
      in
      let text = String.sub ansi !i (min len (n - !i)) in
      let w = max 1 (Tui_util.grapheme_width text) in
      if !col >= width then begin
        row := !row + (!col / width);
        col := !col mod width
      end;
      if !reverse then cells := (!col, !row) :: !cells;
      col := !col + w;
      i := !i + len
    end
  done;
  List.rev !cells

let render ~width ~height image =
  Tui_notty.render_to_string ~cap:Notty.Cap.ansi ~width ~height image

let () =
  (* unit: highlight ends inside a styled segment, sidebar
     segments follow; reverse must not resurrect after 0m *)
  let theme = Tui_theme.default in
  let line =
    Tui_theme.style ~fg:theme.text_base ~bg:theme.background_base
      ("aaaa" ^ "\027[7m" ^ "bbbb" ^ "\027[27m" ^ "cccc")
    ^ Tui_theme.style ~fg:theme.text_muted ~bg:theme.background_base
        "SIDEBAR"
    ^ Tui_theme.style ~fg:theme.text_base "Context"
  in
  let ansi =
    render ~width:30 ~height:1
      (Tui_notty.image_of_lines ~width:30 ~height:1 [ line ])
  in
  let cells = reverse_cells ~width:30 ansi in
  assert (cells <> []);
  List.iter (fun (col, _) -> assert (col >= 4 && col < 8)) cells;
  (* integration: wide terminal, sidebar visible, drag from the
     transcript deep into the sidebar *)
  let session = Session.create_new ~title:"Selclip" () in
  Session.add_user session "alpha bravo charlie";
  let body =
    List.init 40 (fun i ->
        Printf.sprintf "line %02d delta echo foxtrot golf hotel india" i)
    |> String.concat "\n"
  in
  ignore
    (Session.add_message session
       (Message.assistant_text ~agent:"build"
          ~model:
            { Message.id = "m"; providerID = "test"; variant = None }
          body));
  let tui =
    Tui.create ~model:"m" ~provider:"test" ~directory:"/tmp/proj"
      ~color_enabled:true session
  in
  let st = Tui_app.create ~width:200 ~height:40 tui in
  let layout = Tui_app.layout st in
  assert (layout.Tui_app.sidebar_width > 0);
  let content_hi = layout.tabs_width + layout.content_width in
  let mouse kind x y = `Mouse (kind, (x, y), []) in
  let st, _ = Tui_app.step_term_event st (mouse (`Press `Left) 2 2) in
  let st, _ = Tui_app.step_term_event st (mouse `Drag 199 35) in
  assert (st.Tui_app.text_selection <> None);
  let ansi =
    render ~width:200 ~height:40 (Tui_app.image_of_state st)
  in
  let cells = reverse_cells ~width:200 ansi in
  assert (cells <> []);
  List.iter
    (fun (col, _row) -> assert (col < content_hi))
    cells;
  (* copied text clipped to the transcript too *)
  let _st, action =
    Tui_app.step_term_event st (mouse `Release 199 35)
  in
  (match action with
   | Tui_app.Copy_selection text ->
       assert (contains text "delta echo");
       assert (not (contains text "Context"))
   | _ -> assert false);
  (* press inside the sidebar never starts a selection *)
  let st2 = Tui_app.create ~width:200 ~height:40 tui in
  let st2, _ =
    Tui_app.step_term_event st2 (mouse (`Press `Left) 190 5)
  in
  let st2, _ = Tui_app.step_term_event st2 (mouse `Drag 170 20) in
  assert (st2.Tui_app.text_selection = None);
  assert (not st2.Tui_app.text_selecting);
  print_endline "test_selclip ok"
