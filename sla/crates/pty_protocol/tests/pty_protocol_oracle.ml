let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let checksum s =
  let acc = ref 0 in
  let i = ref 0 in
  while !i < String.length s do
    acc := ((!acc * 33) + Char.code s.[!i] + 1) mod 1000003;
    i := !i + 997
  done;
  ((!acc * 33) + String.length s) mod 1000003

let pattern n = String.init n (fun i -> Char.chr ((i * 37 + 11) mod 256))

let print_chunks label data =
  let frames = Pty_protocol.chunks data in
  Printf.printf "CH %s n=%d%s joined=%d orig=%d\n" label (List.length frames)
    (String.concat ""
       (List.map (fun f -> Printf.sprintf " [%d:%d]" (String.length f) (checksum f)) frames))
    (checksum (String.concat "" frames)) (checksum data)

let opt_esc = function Some s -> esc s | None -> "-"

let () =
  List.iter
    (fun cursor -> Printf.printf "M cursor=%d frame=%s\n" cursor (esc (Pty_protocol.meta_frame cursor)))
    [ -1; 0; 42; 2147483647 ];
  print_chunks "empty" "";
  print_chunks "small" "abc";
  print_chunks "65535" (pattern 65535);
  print_chunks "65536" (pattern 65536);
  print_chunks "65537" (pattern 65537);
  print_chunks "131073" (pattern 131073);
  let cases =
    [
      "";
      "hello";
      "\xc2\x80";
      "\xdf\xbf";
      "\xc0\x80";
      "\xc1\xbf";
      "\xe0\xa0\x80";
      "\xe0\x9f\xbf";
      "\xed\x9f\xbf";
      "\xed\xa0\x80";
      "\xf0\x90\x80\x80";
      "\xf0\x8f\xbf\xbf";
      "\xf4\x8f\xbf\xbf";
      "\xf4\x90\x80\x80";
      "\xf5\x80\x80\x80";
      "\xe2\x82";
      "\x80";
      "a\xc3\xa9\xe2\x82\xac\xf0\x9f\x98\x80z";
      "\xff\xfe\xfd";
      "a\xc3(";
    ]
  in
  List.iteri
    (fun i s ->
      Printf.printf "U%d in=%s valid=%d bin=%s text=%s\n" i (esc s)
        (if Pty_protocol.valid_utf8 s then 1 else 0)
        (opt_esc (Pty_protocol.decode_input (Pty_protocol.Binary s)))
        (opt_esc (Pty_protocol.decode_input (Pty_protocol.Text s))))
    cases
