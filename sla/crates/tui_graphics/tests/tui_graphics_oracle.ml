(* Differential oracle for the tui_graphics crate: canonical lines
   from the OCaml original (lib/tui_graphics.ml). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let env_cases =
  [
    [];
    [ ("TERM", "xterm-256color") ];
    [ ("TERM", "tmux-256color"); ("KITTY_WINDOW_ID", "1") ];
    [ ("TERM", "screen-256color"); ("TERM_PROGRAM", "WezTerm") ];
    [ ("KITTY_WINDOW_ID", "7") ];
    [ ("KITTY_WINDOW_ID", "") ];
    [ ("TERM", "xterm-kitty") ];
    [ ("TERM", "XTERM-KITTY") ];
    [ ("TERM", "ghostty") ];
    [ ("TERM_PROGRAM", "ghostty") ];
    [ ("TERM_PROGRAM", "WezTerm") ];
    [ ("WEZTERM_PANE", "3") ];
    [ ("TERM", "konsole-256color") ];
    [ ("TERM_PROGRAM", "WarpTerminal") ];
    [ ("TERM", "foot") ];
    [ ("TERM", "mlterm-256color") ];
    [ ("TERM", "contour") ];
    [ ("TERM", "rio") ];
    [ ("TERM", "xterm-sixel") ];
    [ ("SIXEL", "1") ];
    [ ("TERM", "foot"); ("KITTY_WINDOW_ID", "1") ];
    [ ("TERM", "screen"); ("TERM", "xterm-kitty") ];
    [ ("TERM_PROGRAM", "Apple_Terminal"); ("TERM", "xterm-256color") ];
    [ ("TERM", "rio-256color"); ("SIXEL", "") ];
  ]

let getenv_of env name = List.assoc_opt name env

let b64_cases =
  [
    "";
    "f";
    "fo";
    "foo";
    "foob";
    "fooba";
    "foobar";
    "\x00\xff\x80\x01";
    String.make 100 'x';
  ]

let pixels_of spec =
  let buf = Buffer.create 256 in
  List.iter
    (fun (r, g, b, a) ->
      Buffer.add_char buf (Char.chr r);
      Buffer.add_char buf (Char.chr g);
      Buffer.add_char buf (Char.chr b);
      Buffer.add_char buf (Char.chr a))
    spec;
  Buffer.contents buf

let kitty_cases =
  [
    (1, 1, 1, 1, 1, pixels_of [ (255, 0, 0, 255) ]);
    (42, 2, 2, 4, 2, pixels_of [ (0, 0, 0, 0); (1, 2, 3, 4); (250, 251, 252, 253); (9, 9, 9, 9) ]);
    (7, 0, 0, 0, 0, "");
    (3, 10, 10, 5, 5, String.make 4000 '\x5a');
    (3, 10, 10, 5, 5, String.make 3072 '\x00');
    (3, 10, 10, 5, 5, String.make 3073 '\x00');
  ]

let sixel_cases =
  [
    (0, 0, "");
    (1, 1, pixels_of [ (255, 0, 0, 255) ]);
    (1, 1, pixels_of [ (255, 0, 0, 127) ]);
    (1, 1, pixels_of [ (255, 0, 0, 128) ]);
    (2, 2, pixels_of [ (255, 0, 0, 255); (0, 255, 0, 255); (0, 0, 255, 255); (255, 255, 255, 255) ]);
    (8, 1, pixels_of (List.init 8 (fun _ -> (10, 20, 30, 255))));
    (8, 1, pixels_of (List.init 8 (fun i -> if i < 4 then (10, 20, 30, 255) else (200, 100, 50, 255))));
    (3, 7, pixels_of (List.init 21 (fun i -> (i * 12 mod 256, i * 7 mod 256, i * 3 mod 256, 255))));
    (4, 13, pixels_of (List.init 52 (fun i -> (255 - i * 4, i * 4, 128, if i mod 5 = 0 then 0 else 255))));
    (5, 6, pixels_of (List.init 30 (fun i -> (26, 77, 128, 255))));
    (6, 12, "");
    (2, 3, pixels_of [ (255, 255, 0, 255) ]);
  ]

let () =
  List.iteri
    (fun i env ->
      let p = Tui_graphics.protocol_of_env (getenv_of env) in
      Printf.printf "E%d %s %d\n" i (Tui_graphics.protocol_name p)
        (Tui_graphics.thumbnail_fps p))
    env_cases;
  List.iteri
    (fun i s -> Printf.printf "B%d %s\n" i (esc (Tui_graphics.base64_encode s)))
    b64_cases;
  List.iteri
    (fun i (id, w, h, c, r, px) ->
      Printf.printf "K%d %s\n" i
        (esc (Tui_graphics.kitty_encode ~id ~width:w ~height:h ~cols:c ~rows:r px)))
    kitty_cases;
  Printf.printf "KD %s\n" (esc (Tui_graphics.kitty_delete ~id:123));
  Printf.printf "CI %d %d %d %d %d\n"
    (Tui_graphics.cube_index 0 0 0)
    (Tui_graphics.cube_index 255 255 255)
    (Tui_graphics.cube_index 25 26 76)
    (Tui_graphics.cube_index 77 128 229)
    (Tui_graphics.cube_index 230 254 26);
  Printf.printf "PAL %s\n" (esc (Tui_graphics.sixel_palette ()));
  List.iteri
    (fun i (w, h, px) ->
      Printf.printf "S%d %s\n" i (esc (Tui_graphics.sixel_encode ~width:w ~height:h px)))
    sixel_cases
