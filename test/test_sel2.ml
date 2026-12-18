open Ocaml_opencode_lib

let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

(* wide terminal: sidebar visible (width - tabs > 120) *)
let state () =
  let session = Session.create_new ~title:"Sel2" () in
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
  Tui_app.create ~width:200 ~height:40 tui

let mouse kind x y = `Mouse (kind, (x, y), [])
let step st ev = Tui_app.step_term_event st ev

(* visible cell width of a rendered line up to the first reverse
   video on/off, ANSI stripped *)
let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let rec go i =
    if i < n then
      if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then begin
        let j = ref (i + 2) in
        while
          !j < n
          && not (Char.code s.[!j] >= 0x40 && Char.code s.[!j] <= 0x7e)
        do
          incr j
        done;
        go (min n (!j + 1))
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let () =
  let st = state () in
  let layout = Tui_app.layout st in
  assert (layout.Tui_app.sidebar_width > 0);
  let content_hi = layout.tabs_width + layout.content_width in
  (* drag from transcript into the sidebar, large block *)
  let st, _ = step st (mouse (`Press `Left) 2 2) in
  let st, _ = step st (mouse `Drag 199 35) in
  assert (st.Tui_app.text_selection <> None);
  (* highlight clipped: no reverse video at/after content_hi *)
  let lines = Tui_app.render_lines ~width:200 ~height:40 st in
  List.iter
    (fun line ->
      (* split on reverse-on; text after the last reverse-off in
         the highlighted span must start before content_hi *)
      if contains line "\027[7m" then begin
        let plain_prefix =
          let idx =
            let rec find i =
              if i + 4 <= String.length line
                 && String.sub line i 4 = "\027[7m"
              then i
              else find (i + 1)
            in
            find 0
          in
          strip_ansi (String.sub line 0 idx)
        in
        assert (Tui.text_width plain_prefix < content_hi);
        (* highlighted span ends at/before the content column:
           plain text before the last reverse-off fits content *)
        let last_off =
          let rec find i acc =
            if i + 5 <= String.length line
               && String.sub line i 5 = "\027[27m"
            then find (i + 1) i
            else if i < String.length line then find (i + 1) acc
            else acc
          in
          find 0 (-1)
        in
        if last_off >= 0 then
          assert (
            Tui.text_width
              (strip_ansi (String.sub line 0 last_off))
            <= content_hi)
      end)
    lines;
  (* release: copy + toast + selection cleared immediately *)
  let st, action = step st (mouse `Release 199 35) in
  (match action with
   | Tui_app.Copy_selection text ->
       assert (contains text "delta echo");
       (* sidebar content not copied *)
       assert (not (contains text "Context"))
   | _ -> assert false);
  assert (st.Tui_app.text_selection = None);
  assert (not st.Tui_app.text_selecting);
  let lines = Tui_app.render_lines ~width:200 ~height:40 st in
  assert (
    not
      (List.exists (fun l -> contains l "\027[7m") lines));
  (* interface responsive: next key handled normally *)
  let _st, action = step st (`Key (`ASCII 'x', [])) in
  assert (action = Tui_app.Continue);
  print_endline "test_sel2 ok"
