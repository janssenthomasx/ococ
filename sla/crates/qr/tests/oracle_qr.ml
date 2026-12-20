(* Oracle for the qr differential: runs the REAL lib/qr.ml and
   prints the same canonical trace as the SLA harness. *)

let grid_canon label modules =
  let size = Array.length modules in
  Printf.printf "E %s size=%d\n" label size;
  Array.iter
    (fun row ->
      Array.iter (fun dark -> print_char (if dark then '#' else '.')) row;
      print_newline ())
    modules

let encode_step label text =
  match (try Ok (Qr.encode text) with Invalid_argument msg -> Error msg) with
  | Ok modules -> grid_canon label modules
  | Error msg -> Printf.printf "E %s err=%s\n" label msg

let border_step label text border =
  match (try Ok (Qr.encode text) with Invalid_argument msg -> Error msg) with
  | Ok modules -> grid_canon label (Qr.add_border modules border)
  | Error msg -> Printf.printf "E %s err=%s\n" label msg

let svg_step label text border black white =
  match
    (try Ok (Qr.render_svg ~border ~black_color:black ~white_color:white text)
     with Invalid_argument msg -> Error msg)
  with
  | Ok svg -> Printf.printf "V %s %s\n" label svg
  | Error msg -> Printf.printf "V %s err=%s\n" label msg

let unicode_step label text border =
  match
    (try Ok (Qr.render_unicode_compact ~border text)
     with Invalid_argument msg -> Error msg)
  with
  | Ok rendered -> Printf.printf "U %s\n%s\n" label rendered
  | Error msg -> Printf.printf "U %s err=%s\n" label msg

let repeat c n = String.make n c

let () =
  encode_step "empty" "";
  encode_step "a" "A";
  encode_step "hello" "HELLO WORLD";
  encode_step "url" "https://example.com/path?q=1&x=2";
  encode_step "utf8" "h\xc3\xa9llo w\xc3\xb6rld \xe2\x9c\x93";
  encode_step "v1-max" (repeat 'a' 17);
  encode_step "v2-min" (repeat 'a' 18);
  encode_step "v7" (repeat 'b' 140);
  encode_step "v9-max" (repeat 'c' 230);
  encode_step "v10-min" (repeat 'c' 231);
  encode_step "mid-500" (repeat 'd' 500);
  encode_step "mid-1000" (repeat 'e' 1000);
  encode_step "v40-max" (repeat 'f' 2953);
  encode_step "too-long" (repeat 'f' 2954);
  encode_step "digits" "0123456789012345678901234567890123456789";
  encode_step "mixed-case" "The Quick Brown Fox Jumps Over 13 Lazy Dogs!";
  border_step "border-0" "A" 0;
  border_step "border-1" "A" 1;
  border_step "border-4" "HELLO" 4;
  svg_step "svg-default" "A" 1 "black" "white";
  svg_step "svg-border0" "HELLO" 0 "black" "white";
  svg_step "svg-colors" "x" 2 "#111" "#eee";
  svg_step "svg-escape" "x" 1 "a&\"<b>" "w&\"<>";
  svg_step "svg-err" (repeat 'f' 2954) 1 "black" "white";
  unicode_step "uni-default" "A" 1;
  unicode_step "uni-border0" "HELLO" 0;
  unicode_step "uni-border2" "https://x.example" 2;
  unicode_step "uni-err" (repeat 'f' 2954) 1;
  print_endline "END"
