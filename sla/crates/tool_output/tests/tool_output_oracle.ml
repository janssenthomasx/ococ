(* Oracle for the tool_output differential. Fixture under
   FIXDIR: data/ (writable), data2/tool-output as a regular
   file (write fails ENOTDIR), blocker file with data3 =
   blocker/data (mkdir fails ENOTDIR), data4/tool-output
   with retention files at runner-set mtimes. Random is
   seeded 42; the SLA side receives the same Random.int 256
   sequence via TO_RNG. Saved-file names embed wall-clock
   time and are normalized by the runner. *)

let fix = Sys.getenv "FIXDIR"
let now_epoch = 1_700_000_000.0

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c >= 127 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line name value = Printf.printf "%s=%s\n" name value
let bstr b = if b then "true" else "false"

let show_content content =
  String.concat "|"
    (List.map
       (function
         | Tool_output.Text s -> "T:" ^ esc s
         | Tool_output.File j -> "F:" ^ Json.to_string j)
       content)

let show_result name (r : Tool_output.result) =
  line (name ^ ".content") (show_content r.content);
  line (name ^ ".meta") (Json.to_string (Json.Object r.metadata))

let () = Random.init 42

let () =
  line "id1" (Tool_output.identifier_create ~timestamp:1_700_000_000_000 ());
  line "id2" (Tool_output.identifier_create ~timestamp:1_700_000_000_000 ());
  line "id3" (Tool_output.identifier_create ~timestamp:1_700_000_000_001 ());
  line "id4" (Tool_output.identifier_create ~timestamp:0 ());
  line "id5" (Tool_output.identifier_create ~timestamp:1_099_511_627_775 ());
  line "fn1" (Tool_output.file_name ~timestamp:1_700_000_000_000 ())

let () =
  let cl name s = line name (string_of_int (Tool_output.count_lines s)) in
  cl "cl1" "";
  cl "cl2" "a";
  cl "cl3" "a\n";
  cl "cl4" "a\nb";
  cl "cl5" "\n";
  cl "cl6" "a\n\n";
  cl "cl7" "a\r\nb";
  let al name s n =
    line name (string_of_int (Tool_output.after_lines s n))
  in
  al "al1" "a\nb\nc" 0;
  al "al2" "a\nb\nc" 1;
  al "al3" "a\nb\nc" 2;
  al "al4" "a\nb\nc" 3;
  al "al5" "a\nb\nc" 5;
  al "al6" "" 1;
  al "al7" "abc" 1

let () =
  let bb name s budget =
    line name (string_of_int (Tool_output.byte_boundary s budget))
  in
  bb "bb1" "hello" 3;
  bb "bb2" "hello" 0;
  bb "bb3" "hello" 10;
  bb "bb4" "hello" (-1);
  bb "bb5" "a\r\nb" 2;
  bb "bb6" "a\r\nb" 3;
  bb "bb7" "h\xc3\xa9llo" 2;
  bb "bb8" "h\xc3\xa9llo" 3;
  bb "bb9" "e\xcc\x81x" 2;
  bb "bb10" "e\xcc\x81x" 3;
  bb "bb11" "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7x" 6;
  bb "bb12" "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7x" 13;
  bb "bb13" "\xf0\x9f\x87\xa6\xf0\x9f\x87\xa7\xf0\x9f\x87\xa8x" 5;
  bb "bb14" "\xf0\x9f\x87\xa6\xf0\x9f\x87\xa7\xf0\x9f\x87\xa8x" 9;
  bb "bb15" "a\xffb" 2;
  bb "bb16" "1\xef\xb8\x8f\xe2\x83\xa3x" 3;
  bb "bb17" "\xe1\x84\x80\xe1\x85\xa1x" 3;
  bb "bb18" "\xd8\x80ax" 2;
  bb "bb19" "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7x" 6;
  bb "bb20" "\xe0\xa4\x95\xe0\xa4\xbex" 3;
  bb "bb21" "a\x01b" 2;
  bb "bb22" "ab\n\xc3\xa9\xcc\x81x" 6;
  bb "bb23" "\xef\xbb\xbfx" 2;
  bb "bb24" "\xe2\x80\x8dx" 2;
  bb "bb25" "a\xc2\xadb" 2

let wakes = ref 0

let mk_state data =
  Tool_output.create ~data ~wake:(fun () -> incr wakes) ()

let show_limits name (t : Tool_output.t) =
  line name
    (Printf.sprintf "%d,%d" t.limits.max_lines t.limits.max_bytes)

let () =
  let t = mk_state (fix ^ "/data") in
  show_limits "lim0" t;
  Tool_output.transform t (Tool_output.configure ~max_lines:3);
  show_limits "lim1" t;
  Tool_output.transform t (Tool_output.configure ~max_bytes:10);
  show_limits "lim2" t;
  Tool_output.transform t (fun l -> l.max_lines <- l.max_lines + 5);
  show_limits "lim3" t;
  Tool_output.reload t;
  show_limits "lim4" t;
  Tool_output.transform t (Tool_output.configure);
  show_limits "lim5" t

let text s = Tool_output.Text s
let file j = Tool_output.File j

let run_trunc name t result =
  let before = !wakes in
  let r = Tool_output.truncate t result in
  show_result name r;
  line (name ^ ".wake") (string_of_int (!wakes - before))

let () =
  let t = mk_state (fix ^ "/data") in
  run_trunc "t1" t
    { content = [ text "hello" ]; metadata = [ ("k", Json.Number "1") ] };
  run_trunc "t2" t
    {
      content = [ text (String.make 100 'x') ];
      metadata = [ ("truncated", Json.Bool false) ];
    };
  run_trunc "t3" t
    {
      content = [ text "hi" ];
      metadata = [ ("truncated", Json.Bool true); ("a", Json.String "b") ];
    };
  let t4 = mk_state (fix ^ "/data") in
  Tool_output.transform t4
    (Tool_output.configure ~max_lines:2 ~max_bytes:1000);
  run_trunc "t4" t4
    { content = [ text "a\nb\nc\nd" ]; metadata = [] };
  let t5 = mk_state (fix ^ "/data") in
  Tool_output.transform t5
    (Tool_output.configure ~max_lines:100 ~max_bytes:5);
  run_trunc "t5" t5 { content = [ text "abcdefghij" ]; metadata = [] };
  let t6 = mk_state (fix ^ "/data") in
  Tool_output.transform t6
    (Tool_output.configure ~max_lines:100 ~max_bytes:7);
  run_trunc "t6" t6
    {
      content =
        [
          text "ab";
          text "cd\nef";
          file (Json.Object [ ("a", Json.Number "1") ]);
          text "gh";
        ];
      metadata = [ ("m", Json.String "v") ];
    };
  let t7 = mk_state (fix ^ "/data") in
  Tool_output.transform t7
    (Tool_output.configure ~max_lines:100 ~max_bytes:2);
  run_trunc "t7" t7 { content = [ text ""; text "abc" ]; metadata = [] };
  let t8 = mk_state (fix ^ "/data") in
  Tool_output.transform t8
    (Tool_output.configure ~max_lines:2 ~max_bytes:3);
  run_trunc "t8" t8 { content = [ text "a\nb" ]; metadata = [] };
  let t9 = mk_state (fix ^ "/data") in
  Tool_output.transform t9
    (Tool_output.configure ~max_lines:1 ~max_bytes:1000);
  run_trunc "t9" t9 { content = [ text "a\r\nb\r\nc" ]; metadata = [] };
  let t10 = mk_state (fix ^ "/data2") in
  Tool_output.transform t10
    (Tool_output.configure ~max_lines:1 ~max_bytes:1000);
  run_trunc "t10" t10 { content = [ text "a\nb" ]; metadata = [] };
  let t11 = mk_state (fix ^ "/blocker/data") in
  Tool_output.transform t11
    (Tool_output.configure ~max_lines:1 ~max_bytes:1000);
  run_trunc "t11" t11 { content = [ text "a\nb" ]; metadata = [] };
  let t12 = mk_state (fix ^ "/data") in
  Tool_output.transform t12
    (Tool_output.configure ~max_lines:100 ~max_bytes:0);
  run_trunc "t12" t12 { content = [ text "abc" ]; metadata = [] };
  let t13 = mk_state (fix ^ "/data") in
  Tool_output.transform t13
    (Tool_output.configure ~max_lines:2 ~max_bytes:3);
  run_trunc "t13" t13 { content = [ text "a\nb\n" ]; metadata = [] };
  let t14 = mk_state (fix ^ "/data") in
  Tool_output.transform t14
    (Tool_output.configure ~max_lines:100 ~max_bytes:(-5));
  run_trunc "t14" t14
    { content = [ file (Json.Array [ Json.Bool true ]) ]; metadata = [] };
  let t15 = mk_state (fix ^ "/data") in
  Tool_output.transform t15
    (Tool_output.configure ~max_lines:100 ~max_bytes:4);
  run_trunc "t15" t15
    { content = [ text "ab"; text "cd" ]; metadata = [] };
  let t16 = mk_state (fix ^ "/data") in
  Tool_output.transform t16
    (Tool_output.configure ~max_lines:100 ~max_bytes:4);
  run_trunc "t16" t16
    { content = [ text "ab\n"; text "cd" ]; metadata = [] };
  let t17 = mk_state (fix ^ "/data") in
  Tool_output.transform t17
    (Tool_output.configure ~max_lines:1 ~max_bytes:100);
  run_trunc "t17" t17
    {
      content = [ text "a\nb"; file Json.Null ];
      metadata = [];
    };
  let t18 = mk_state (fix ^ "/data") in
  Tool_output.transform t18
    (Tool_output.configure ~max_lines:100 ~max_bytes:4);
  run_trunc "t18" t18
    { content = [ text "e\xcc\x81e\xcc\x81e\xcc\x81" ]; metadata = [] };
  let t19 = mk_state (fix ^ "/data") in
  Tool_output.transform t19
    (Tool_output.configure ~max_lines:100 ~max_bytes:100);
  run_trunc "t19" t19
    {
      content = [ text "x\n"; text "y"; text "" ];
      metadata = [ ("truncatedx", Json.Bool false) ];
    }

let () =
  let t = mk_state (fix ^ "/data") in
  let before = !wakes in
  line "s1" (Tool_output.save t "hello" ".txt");
  line "s1.wake" (string_of_int (!wakes - before));
  let t2 = mk_state (fix ^ "/data2") in
  (try
     ignore (Tool_output.save t2 "x" ".bin");
     line "s2" "ok"
   with Sys_error m -> line "s2" ("Sys_error:" ^ m));
  let t3 = mk_state (fix ^ "/blocker/data") in
  (try
     ignore (Tool_output.save t3 "x" ".bin");
     line "s3" "ok"
   with
   | Unix.Unix_error (c, _, _) -> line "s3" ("Unix:" ^ Unix.error_message c)
   | Sys_error m -> line "s3" ("Sys_error:" ^ m))

let () =
  let ito name s = line name (bstr (Tool_output.is_tool_output s)) in
  ito "ito1" "tool_0123456789abXYZ";
  ito "ito2" "tool_0123456789ab";
  ito "ito3" "tool_0123456789ag";
  ito "ito4" "tool_0123456789AB";
  ito "ito5" "xool_0123456789ab";
  ito "ito6" "tool_";
  ito "ito7" "tool_0123456789abc"

let () =
  let t = mk_state (fix ^ "/data4") in
  let remaining = Tool_output.cleanup ~now:now_epoch t in
  line "cu1" (string_of_int remaining);
  let entries =
    Sys.readdir (fix ^ "/data4/tool-output") |> Array.to_list
    |> List.sort String.compare
  in
  line "cu1.entries" (String.concat "," entries)
