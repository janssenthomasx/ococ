open Ocaml_opencode_lib

let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then
      if s.[i] = '\027' then begin
        let rec skip j =
          if j < String.length s && s.[j] <> 'm' then skip (j + 1) else j + 1
        in
        go (skip i)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let () =
  let state = Tui.create ~directory:"/tmp" (Session.create_new ()) in
  (* logo.tsx responsive forms *)
  assert (Tui.logo_block ~color:false ~width:80 ~height:11 state = []);
  let narrow = Tui.logo_block ~color:false ~width:20 ~height:24 state in
  assert (List.length narrow = 3);
  assert (String.trim (strip_ansi (List.nth narrow 0)) = "█▀▀█");
  let stacked = Tui.logo_block ~color:false ~width:30 ~height:24 state in
  assert (List.length stacked = 7);
  assert (String.trim (strip_ansi (List.nth stacked 0)) = "█▀▀█ █▀▀█ █▀▀█ █▀▀▄");
  assert (String.trim (strip_ansi (List.nth stacked 3)) = "▄");
  let wide = Tui.logo_block ~color:false ~width:80 ~height:24 state in
  assert (List.length wide = 4);
  (* Knight Rider hold fade: at hold end the trail has shifted out,
     even the lead cell has faded out (ui/spinner.ts) *)
  let count_active line =
    let plain = strip_ansi line in
    let rec go i acc =
      if i + 3 > String.length plain then acc
      else
        go (i + 1)
          (if String.sub plain i 3 = "■" then acc + 1 else acc)
    in
    go 0 0
  in
  assert (count_active (Tui_message.knight_rider_line ~frame:7 ()) = 6);
  assert (count_active (Tui_message.knight_rider_line ~frame:16 ()) = 0);
  assert (count_active (Tui_message.knight_rider_line ~frame:53 ()) = 0);
  (* spinner frames verbatim *)
  assert (Tui_message.spinner_frame 0 = "⠋");
  assert (Tui_message.spinner_frame 9 = "⠏");
  assert (Tui_message.spinner_interval_ms = 80);
  print_endline "test_par11 ok"
