open Ocaml_opencode_lib

let contains h n =
  let lh = String.length h and ln = String.length n in
  let rec go i = i + ln <= lh && (String.sub h i ln = n || go (i + 1)) in
  ln = 0 || go 0

let state () =
  let session = Session.create_new ~title:"Par21" () in
  Session.add_user session "alpha bravo charlie";
  let body =
    List.init 60 (fun i ->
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
  Tui_app.create ~width:120 ~height:40 tui

let mouse kind x y = `Mouse (kind, (x, y), [])
let step ~now st ev = Tui_app.step_term_event ~now st ev

(* find a visible cell of [word] in plain rendered lines *)
let find_word st word =
  let lines = Tui_app.render_lines ~color:false ~width:120 ~height:40 st in
  let rec go y = function
    | [] -> failwith ("word not visible: " ^ word)
    | line :: rest -> (
        let rec search i =
          if i + String.length word > String.length line then None
          else if String.sub line i (String.length word) = word then
            Some (Tui.text_width (String.sub line 0 i), y)
          else search (i + 1)
        in
        match search 0 with Some cell -> cell | None -> go (y + 1) rest)
  in
  go 0 lines

let click ~now st x y =
  let st, _ = step ~now st (mouse (`Press `Left) x y) in
  step ~now:(now +. 0.01) st (mouse `Release x y)

let () =
  (* --- double click selects word, copies on release --- *)
  let st = state () in
  let x, y = find_word st "delta" in
  let st, action = click ~now:1000. st (x + 2) y in
  assert (action = Tui_app.Continue);
  let st, action = click ~now:1000.2 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text -> assert (text = "delta")
   | _ -> assert false);
  (* --- triple click selects the whole line --- *)
  let _st, action = click ~now:1000.4 st (x + 2) y in
  (match action with
   | Tui_app.Copy_selection text ->
       assert (contains text "delta echo foxtrot");
       assert (contains text "line")
   | _ -> assert false);
  (* --- slow second click is not a double click --- *)
  let st = state () in
  let x, y = find_word st "delta" in
  let st, _ = click ~now:2000. st (x + 2) y in
  let _st, action = click ~now:2001. st (x + 2) y in
  assert (action = Tui_app.Continue);
  (* --- double-click drag extends by word --- *)
  let st = state () in
  let x, y = find_word st "delta" in
  let st, _ = click ~now:3000. st (x + 2) y in
  let st, _ = step ~now:3000.2 st (mouse (`Press `Left) (x + 2) y) in
  assert (st.Tui_app.text_selection <> None);
  let ex, _ = find_word st "foxtrot" in
  let st, _ = step ~now:3000.25 st (mouse `Drag (ex + 2) y) in
  let _st, action = step ~now:3000.3 st (mouse `Release (ex + 2) y) in
  (match action with
   | Tui_app.Copy_selection text -> assert (text = "delta echo foxtrot")
   | _ -> assert false);
  (* --- edge autoscroll: drag below viewport, tick scrolls --- *)
  let st = state () in
  let x, y = find_word st "delta" in
  let st, _ = step ~now:4000. st (mouse (`Press `Left) x y) in
  let st, _ = step ~now:4000.05 st (mouse `Drag x (y + 3)) in
  assert (st.Tui_app.text_selecting);
  let before = st.Tui_app.transcript_offset in
  (* pointer below the transcript viewport (prompt area) *)
  let st, _ = step ~now:4000.1 st (mouse `Drag x 38) in
  assert (st.Tui_app.sel_autoscroll <> None);
  assert (Tui_app.animation_active st);
  let st = Tui_app.tick ~now:4000.2 st in
  (* scrolled toward the bottom: offset changed or re-stuck *)
  assert (st.Tui_app.transcript_offset <> before || before = None);
  let st, _ = step ~now:4000.3 st (mouse `Release x 38) in
  assert (st.Tui_app.sel_autoscroll = None);
  assert (not st.Tui_app.text_selecting);
  (* hover after lost release clears autoscroll (no sticky) *)
  let st = state () in
  let x, y = find_word st "delta" in
  let st, _ = step ~now:5000. st (mouse (`Press `Left) x y) in
  let st, _ = step ~now:5000.05 st (mouse `Drag x 38) in
  let st, _ = step ~now:5000.1 st (`Hover (x, y)) in
  assert (st.Tui_app.sel_autoscroll = None);
  assert (not st.Tui_app.text_selecting);
  (* --- Esc interrupt: transport abort without stream events ---
     drive with a transport that blocks in run_source-like poll:
     here simulate via Provider_transport check directly *)
  (* silent server: accepts, never answers (thinking stream) *)
  let listener = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt listener Unix.SO_REUSEADDR true;
  Unix.bind listener (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 1;
  let port =
    match Unix.getsockname listener with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> assert false
  in
  ignore
    (Thread.create
       (fun () ->
         let client, _ = Unix.accept listener in
         Thread.delay 30.;
         Unix.close client)
       ());
  let check_calls = ref 0 in
  Provider_transport.set_interrupt_check
    (Some
       (fun () ->
         incr check_calls;
         !check_calls > 2));
  let raised =
    try
      ignore
        (Provider_transport.send_stream
           (Provider_transport.make_request
              ~url:(Printf.sprintf "http://127.0.0.1:%d/" port) ~body:"{}"
              ~timeouts:
                {
                  Provider_transport.total_ms = Some 60000;
                  headers_ms = Some 60000;
                  chunk_ms = Some 60000;
                }
              ())
           ~on_chunk:(fun _ -> ()));
      false
    with Provider_transport.Interrupted_stream -> true
  in
  Provider_transport.set_interrupt_check None;
  assert raised;
  print_endline "test_par21 ok"
