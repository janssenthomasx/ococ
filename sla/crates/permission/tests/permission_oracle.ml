(* permission differential oracle: canonical lines for the
   SLA harness to match byte-for-byte. *)

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c >= 32 && Char.code c < 127 -> Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents b

let out s = Printf.printf "%s\n" s
let bstr b = if b then "true" else "false"

let show_strs tag items =
  out (Printf.sprintf "%s|%d" tag (List.length items));
  List.iteri (fun i s -> out (Printf.sprintf "%s.%d|%d|%s" tag i (String.length s) (esc s))) items

let rule_show (r : Permission.rule) =
  esc r.action ^ "|" ^ esc r.resource ^ "|" ^ Permission.effect_to_string r.effect

let show_rules tag rules =
  out (Printf.sprintf "%s|%d" tag (List.length rules));
  List.iteri (fun i r -> out (Printf.sprintf "%s.%d|%s" tag i (rule_show r))) rules

let rec json_msg_show = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> Printf.sprintf "int:%d" i
  | Message.Float f -> Printf.sprintf "float:%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "str:" ^ esc s
  | Message.Array items -> "arr[" ^ String.concat "," (List.map json_msg_show items) ^ "]"
  | Message.Object fields ->
      "obj{" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ json_msg_show v) fields) ^ "}"

let rec jsont_show = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number n -> "num:" ^ esc n
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> "arr[" ^ String.concat "," (List.map jsont_show items) ^ "]"
  | Json.Object fields ->
      "obj{" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ jsont_show v) fields) ^ "}"

let opt_str = function None -> "none" | Some s -> esc s

let show_request tag (r : Permission.request) =
  out (tag ^ "|id|" ^ esc r.id);
  out (tag ^ "|session|" ^ esc r.session_id);
  out (tag ^ "|action|" ^ esc r.action);
  show_strs (tag ^ "|resources") r.resources;
  (match r.save with
   | None -> out (tag ^ "|save|none")
   | Some items -> show_strs (tag ^ "|save") items);
  (match r.source with
   | None -> out (tag ^ "|source|none")
   | Some s -> out (tag ^ "|source|" ^ esc s.message_id ^ "|" ^ esc s.id));
  out (tag ^ "|message|" ^ opt_str r.message);
  out (tag ^ "|required|" ^ bstr r.required);
  out (Printf.sprintf "%s|metadata|%d" tag (List.length r.metadata));
  List.iteri
    (fun i (k, v) -> out (Printf.sprintf "%s|meta.%d|%s|%s" tag i (esc k) (esc v)))
    r.metadata;
  (match r.metadata_json with
   | None -> out (tag ^ "|metadata_json|none")
   | Some fields ->
       out
         (tag ^ "|metadata_json|obj{"
         ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ json_msg_show v) fields)
         ^ "}"));
  out (tag ^ "|tool_name|" ^ opt_str r.tool_name);
  (match r.tool_input with
   | None -> out (tag ^ "|tool_input|none")
   | Some j -> out (tag ^ "|tool_input|" ^ json_msg_show j));
  out (tag ^ "|scope|" ^ opt_str r.scope);
  match r.files with
  | None -> out (tag ^ "|files|none")
  | Some j -> out (tag ^ "|files|" ^ json_msg_show j)

let show_blocked tag (b : Permission.blocked) =
  show_rules (tag ^ "|rules") b.rules;
  out (tag ^ "|permission|" ^ esc b.permission);
  show_strs (tag ^ "|resources") b.resources;
  out (tag ^ "|reason|" ^ opt_str b.reason);
  out (tag ^ "|message|" ^ esc (Permission.blocked_message b))

let show_decision tag = function
  | Permission.Allowed -> out (tag ^ "|allowed")
  | Permission.Denied b ->
      out (tag ^ "|denied");
      show_blocked tag b
  | Permission.Asking r ->
      out (tag ^ "|asking");
      show_request tag r

let effects_show effects =
  String.concat "," (List.map Permission.effect_to_string effects)

let rule action resource effect : Permission.rule = { action; resource; effect }

let req ?id ?save ?source ?message ?scope ?(required = false) ?(metadata = [])
    ?metadata_json ?tool_name ?tool_input ?files ~session_id ~action ~resources () =
  Permission.make_request ?id ?save ?source ?message ?scope ~required ~metadata
    ?metadata_json ?tool_name ?tool_input ?files ~session_id ~action ~resources ()

(* Identifier replica with injected clock/random. *)
let id_last = ref 0L
let id_counter = ref 0

let id_create ~descending ~now_ms ~random14 =
  let timestamp = Int64.of_int now_ms in
  if timestamp <> !id_last then begin
    id_last := timestamp;
    id_counter := 0
  end;
  incr id_counter;
  let current = Int64.add (Int64.shift_left timestamp 12) (Int64.of_int !id_counter) in
  let value = if descending then Int64.lognot current else current in
  let time =
    String.init 12 (fun i ->
        let byte_index = i / 2 in
        let byte =
          Int64.to_int
            (Int64.logand (Int64.shift_right_logical value (40 - (8 * byte_index))) 0xffL)
        in
        let nibble = if i mod 2 = 0 then byte lsr 4 else byte land 0xf in
        "0123456789abcdef".[nibble])
  in
  time ^ random14

let () =
  (* ---- effect / reply ---- *)
  List.iter
    (fun e -> out ("effect|" ^ Permission.effect_to_string e))
    [ Permission.Allow; Permission.Deny; Permission.Ask ];
  List.iter
    (fun s ->
      out
        ("effect_of|" ^ esc s ^ "|"
        ^ match Permission.effect_of_string s with
          | Some e -> Permission.effect_to_string e
          | None -> "none"))
    [ "allow"; "deny"; "ask"; "Allow"; "ALLOW"; ""; "allows"; " ask"; "ask " ];
  List.iter
    (fun r -> out ("reply|" ^ Permission.reply_to_string r))
    [ Permission.Once; Permission.Always; Permission.Reject ];

  (* ---- identifier ---- *)
  let id_case tag ~descending ~now_ms ~random14 =
    out (tag ^ "|" ^ id_create ~descending ~now_ms ~random14)
  in
  id_case "id1" ~descending:false ~now_ms:1700000000000 ~random14:"Ab3dEf7hIjKlMn";
  id_case "id2" ~descending:false ~now_ms:1700000000000 ~random14:"00000000000000";
  id_case "id3" ~descending:false ~now_ms:1700000000001 ~random14:"zzzzzzzzzzzzzz";
  id_case "id4" ~descending:true ~now_ms:1700000000001 ~random14:"ABCDEFGHIJKLMN";
  id_case "id5" ~descending:true ~now_ms:0 ~random14:"0123456789abcd";
  id_case "id6" ~descending:false ~now_ms:0 ~random14:"0123456789abcd";
  (* counter bleed past 4095 *)
  id_last := 0L;
  id_counter := 4094;
  id_case "id7" ~descending:false ~now_ms:0 ~random14:"aaaaaaaaaaaaaa";
  id_case "id8" ~descending:false ~now_ms:0 ~random14:"aaaaaaaaaaaaaa";
  id_case "id9" ~descending:false ~now_ms:0 ~random14:"aaaaaaaaaaaaaa";
  let real_id = Permission.create_id () in
  let charset_ok =
    String.for_all
      (fun c ->
        (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')
        || (c >= 'A' && c <= 'Z') || (c >= 'g' && c <= 'z'))
      (String.sub real_id 4 (String.length real_id - 4))
  in
  out
    (Printf.sprintf "idshape|%s|%d|%s"
       (String.sub real_id 0 4) (String.length real_id) (bstr charset_ok));

  (* ---- make_request ---- *)
  id_last := 0L;
  id_counter := 0;
  let gen_id = "per_" ^ id_create ~descending:false ~now_ms:1700000000000 ~random14:"Ab3dEf7hIjKlMn" in
  let r1 =
    req ~id:gen_id ~session_id:"ses_1" ~action:"read" ~resources:[ "/a"; "/b" ] ()
  in
  show_request "req1" r1;
  let r2 =
    req ~id:"per_x" ~save:[ "/a/*" ] ~source:{ message_id = "msg_1"; id = "call_1" }
      ~message:"need it" ~scope:"prj_1" ~required:true
      ~metadata:[ ("k1", "v1"); ("timeout", "30") ]
      ~metadata_json:[ ("n", Message.Int 3); ("b", Message.Bool true) ]
      ~tool_name:"read" ~tool_input:(Message.Object [ ("path", Message.String "/a") ])
      ~files:(Message.Array [ Message.Object [ ("path", Message.String "/a") ] ])
      ~session_id:"ses_2" ~action:"webfetch" ~resources:[ "https://x.test/a" ] ()
  in
  show_request "req2" r2;

  (* ---- json_of_message / %g ---- *)
  let g6_case tag bits =
    let f = Int64.float_of_bits bits in
    out (tag ^ "|" ^ Printf.sprintf "%g" f ^ "|" ^ jsont_show (Permission.json_of_message (Message.Float f)))
  in
  List.iteri
    (fun i bits -> g6_case (Printf.sprintf "g6.%d" i) bits)
    [
      0x0000000000000000L; 0x8000000000000000L; 0x3ff0000000000000L; 0xbff0000000000000L;
      0x4000000000000000L; 0x3fb999999999999aL; 0x400921fb54442d18L; 0x7ff0000000000000L;
      0xfff0000000000000L; 0x7ff8000000000000L; 0x0000000000000001L; 0x000fffffffffffffL;
      0x0010000000000000L; 0x7fefffffffffffffL; 0x4340000000000000L; 0x44b52d02c7e14af6L;
      0x3e45798ee2308c3aL; 0x4059000000000000L; 0x40f86a0000000000L; 0x412e847f00000000L;
      0x3f50624dd2f1a9fcL; 0x42b3de4355555555L; 0x3ff8cccccccccccdL; 0x4330000000000000L;
      0x41cdcd6500000000L; 0x3d719799812dea11L; 0x5a00000000000000L; 0x0010000000000001L;
    ];
  (* exact %g ties and boundaries via decimal literals *)
  List.iteri
    (fun i f -> out (Printf.sprintf "g6d.%d|%s" i (Printf.sprintf "%g" f)))
    [
      1234565.0; 1234575.0; 1234564.0; 1234566.0; 999999.5; 999999.4; 0.0001; 0.00001;
      0.000123456; 0.0000123456; 100000.0; 1000000.0; 999999.0; 10000000.0; 1.5; 2.5;
      0.125; 123.456; 1234.5678; 1e20; 1e21; 1e-7; 5e-324; 2.5e-324; 4503599627370496.0;
      9007199254740992.0; 0.1; 0.2; 0.3; 0.7; 3.14159265358979; 2.2250738585072014e-308;
    ];
  let jm_case tag j = out (tag ^ "|" ^ jsont_show (Permission.json_of_message j)) in
  jm_case "jm1" Message.Null;
  jm_case "jm2" (Message.Bool true);
  jm_case "jm3" (Message.Int 0);
  jm_case "jm4" (Message.Int max_int);
  jm_case "jm5" (Message.Int min_int);
  jm_case "jm6" (Message.Int (-42));
  jm_case "jm7" (Message.String "hi\n\t\x01\xff");
  jm_case "jm8" (Message.Array [ Message.Int 1; Message.String "x"; Message.Array [] ]);
  jm_case "jm9"
    (Message.Object [ ("a", Message.Int 1); ("a", Message.Int 2); ("b", Message.Object []) ]);
  jm_case "jm10"
    (Message.Array
       [ Message.Object [ ("k", Message.Array [ Message.Float 0.5; Message.Null ]) ] ]);
  (* deep nesting *)
  let rec deep n = if n = 0 then Message.Int 0 else Message.Array [ deep (n - 1) ] in
  jm_case "jm11" (deep 30);

  (* ---- metadata_json ---- *)
  let mj_case tag r =
    out (tag ^ "|fields|" ^ jsont_show (Json.Object (Permission.metadata_json_of_request r)));
    match Permission.metadata_json r with
    | None -> out (tag ^ "|json|none")
    | Some j -> out (tag ^ "|json|" ^ jsont_show j)
  in
  mj_case "mj1" (req ~id:"p1" ~session_id:"s" ~action:"read" ~resources:[ "/a" ] ());
  mj_case "mj2"
    (req ~id:"p2" ~session_id:"s" ~action:"read" ~resources:[ "/a" ]
       ~metadata:[ ("a", "1"); ("b", "two") ] ());
  mj_case "mj3"
    (req ~id:"p3" ~session_id:"s" ~action:"webfetch" ~resources:[ "https://x" ]
       ~metadata:
         [
           ("timeout", "30"); ("timeout", "30.5"); ("timeout", "abc"); ("timeout", "0x10");
           ("timeout", "inf"); ("timeout", "1_000"); ("timeout", " 5"); ("timeout", "5 ");
           ("timeout", "nan(9)"); ("timeout", "1e3"); ("timeout", ".5"); ("timeout", "5.");
           ("timeout", "+7"); ("timeout", "-0"); ("other", "9");
         ]
       ());
  mj_case "mj4"
    (req ~id:"p4" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ]
       ~metadata:[ ("timeout", "30") ] ());
  mj_case "mj5"
    (req ~id:"p5" ~session_id:"s" ~action:"webfetch" ~resources:[ "https://x" ]
       ~metadata:[ ("timeout", "30") ]
       ~metadata_json:[ ("timeout", Message.Int 30); ("flag", Message.Bool false) ]
       ());
  mj_case "mj6"
    (req ~id:"p6" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ]
       ~metadata:[ ("a", "1") ]
       ~files:(Message.Array [ Message.Object [ ("path", Message.String "/a") ] ])
       ());
  mj_case "mj7"
    (req ~id:"p7" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ]
       ~files:Message.Null ());
  mj_case "mj8"
    (req ~id:"p8" ~session_id:"s" ~action:"glob" ~resources:[ "*" ]
       ~metadata_json:[] ~files:(Message.Array []) ());

  (* ---- float_of_string_opt ---- *)
  List.iteri
    (fun i s ->
      out
        (Printf.sprintf "fos.%d|%s|%s" i (esc s)
           (match float_of_string_opt s with
            | Some f -> Printf.sprintf "%016Lx" (Int64.bits_of_float f)
            | None -> "none")))
    [
      "0"; "0.0"; "1"; "1."; ".5"; "."; "1e3"; "1E3"; "1e+3"; "1e-3"; "1e"; "e3"; "+1.5";
      "-1.5"; " 1.5"; "1.5 "; "1_000"; "_1"; "1_"; "1__0"; "1.5_5"; "1e1_0"; "0x10";
      "0x1p3"; "0x1.8p1"; "0x1.8"; "0x"; "0xg"; "0X1P-2"; "0x1p"; "0x1.8p"; "inf"; "INF";
      "Infinity"; "infinity"; "infi"; "nan"; "NaN"; "NAN"; "nan(foo)"; "nan()"; "-inf";
      "+nan"; "-nan"; "1e9999"; "1e-9999"; "0b101"; "0o17"; "00.5"; "1,5"; ""; "abc"; "1a";
      "--1"; "+-1"; "1.5e3x"; "0x1_0p1"; "1_p3"; "0x1p1_0"; "5."; ".e3"; "1.e3"; "1.e";
      "0x.p1"; "0x1p+"; "infinit"; "na"; "nana"; "1_000.000_001"; "0xabcdef"; "0xABCDEFP4";
      "123456789012345678901234567890"; "1e+"; "1e-"; "+"; "-"; "0x1.fffffffffffffp1023";
      "2.5e-324"; "4.9e-324"; "1e-324"; "0.1"; "9007199254740993"; "0x1p-1075"; "0x1p-1074";
      "0x0.0000000000001p-1022"; "1_2_3"; "0_x1"; "0x_1"; "1e_3"; "1e3_"; ".5e2"; "5.e2";
      "0x1.p3"; "0x.8p1"; "0x.p"; "inf "; " inf"; "nan(123)"; "nan(a_b)"; "nan(a b)";
      "infinityy"; "infx"; "_"; "__"; "_.5"; "1_.5"; "1._5"; "+_1"; "-_1"; " _1"; "0x1p_3";
      "0x1_p3"; "i_nf"; "n_an"; "nan(1a)"; "nan(0x10)"; "nan(99999999999999999999)";
      "nan(12_3)"; "nan( 1)"; "nan(1 )"; "nan(18446744073709551615)"; "nan(4503599627370495)";
      "nan(4503599627370496)"; "nan(9007199254740991)"; "\t1.5"; "\n1.5"; "\r1.5"; "\0111.5";
      "\0121.5"; "1.5\t"; "0x1p3 "; "+ 1"; "++1"; "0xx1"; "0x1.2.3"; "1..5"; "..5"; "0x1e3";
      "0x1e3p1"; "1e3p1"; "0XABC"; "0xABCp-1"; "infinitY"; "INFINITY"; "Nan(5)"; "nan(007)";
      "0x1p9999"; "0x1p-9999"; "0x0p9999"; "0.0e9999"; "0e-9999"; "1e308";
      "1.7976931348623157e308"; "1.7976931348623159e308"; "2.2250738585072014e-308";
      "2.2250738585072009e-308"; "5e-324"; "2.4703282292062327e-324"; "2.4703282292062328e-324";
      "0x1.fffffffffffff8p1023"; "0x1.fffffffffffff7p1023"; "9007199254740992";
      "9007199254740995"; "0.5"; "0.25"; "0.3"; "3.141592653589793238462643383279"; "1e23";
      "12345678901234567890.5"; "0x1.00000000000008p0"; "0x1.00000000000007p0";
      "0x1.00000000000018p0"; "nan(010)"; "nan(08)"; "nan(0x)"; "nan(1e3)"; "nan(0b1)";
      "0.30000000000000004"; "123456789.123456789"; "1e-320"; "0x1p-1076"; "0x3p-1075";
      "7.410984687618698e-324"; "1.4821969375237396e-323"; "2.225073858507201e-308";
      "0x1.0000000000001p-1022"; "0x0.fffffffffffffp-1022"; "17976931348623157e292";
      "0e999999999999999999"; "1e-999999999999999999"; "0x1p+0003"; "000.000";
      "340282366920938463463374607431768211456"; "1.5e310"; "-0.0"; "-0x0p5"; "-0x1p-1075";
    ];

  (* ---- wildcard ---- *)
  let wc_case tag ~ignore_case input pattern =
    out
      (tag ^ "|" ^ bstr ignore_case ^ "|" ^ esc input ^ "|" ^ esc pattern ^ "|"
      ^ bstr (Permission.wildcard_match ~ignore_case input pattern))
  in
  let wc i input pattern = wc_case (Printf.sprintf "wc.%d" i) ~ignore_case:false input pattern in
  List.iteri
    (fun i (input, pattern) -> wc i input pattern)
    [
      ("", ""); ("", "*"); ("a", ""); ("a", "*"); ("a", "?"); ("ab", "?"); ("ab", "??");
      ("hello", "h*"); ("hello", "h?llo"); ("hello", "*llo"); ("hello", "h*o");
      ("hello", "h*x"); ("hello world", "hello *"); ("hello", "hello *"); ("hell", "hello *");
      ("hello  ", "hello *"); ("foo", "foo *"); ("foo bar", "foo *"); ("foobar", "foo *");
      ("foo bar baz", "foo *"); ("*", "*"); ("?", "?"); ("a*b", "a*b"); ("a?b", "a?b");
      ("axb", "a?b"); ("a/b/c", "a/*/c"); ("a\\b\\c", "a/b/c"); ("a/b", "a\\b");
      ("C:\\Users\\x", "c:/users/*"); ("file.txt", "*.txt"); ("file.txt", "*.TXT");
      (".env", "*.env"); ("prod.env", "*.env"); ("prod.env.local", "*.env.*");
      ("prod.env.example", "*.env.example"); ("aaaaaaaaab", "*a*a*a*b");
      ("aaaaaaaaaaaaaaaaaaaaaaaaaaaaac", "*a*a*a*a*a*a*b"); ("", "?"); ("x", "**");
      ("xyz", "***"); ("xyz", "*?*?*"); ("abc", "a**c"); ("abc", "a**d"); ("ab", "a*");
      ("ba", "a*"); ("ab", "*a"); ("ba", "*a"); ("aab", "*ab"); ("aba", "*ab");
      ("mississippi", "m*ss*pp*"); ("mississippi", "m*ss*pp"); ("abcabc", "a*c*c");
      ("abcabc", "a*c*d"); ("a", " *"); (" a", " *"); ("a b", "* *"); ("ab", "* *");
      ("", " *"); (" ", "*"); ("a b c", "a *"); ("a", "a *"); ("a ", "a *"); ("a  b", "a *");
      ("\xc3\xa9", "?"); ("\xc3\xa9", "??"); ("\xf0\x9f\x98\x80", "?");
      ("\xf0\x9f\x98\x80", "??"); ("\xf0\x9f\x98\x80x", "???"); ("a\xf0\x9f\x98\x80b", "a?b");
      ("a\xf0\x9f\x98\x80b", "a??b"); ("\xff", "?"); ("\xff\xfe", "??"); ("\xc3", "?");
      ("\xc3\x28", "??"); ("\xe2\x82", "??"); ("\xe2\x82\xac", "?"); ("\xf4\x90\x80\x80", "??");
      ("\xc0\x80", "??"); ("\xed\xa0\x80", "?"); ("\xed\xa0\x80", "???");
      ("shell:ls -la", "shell:*"); ("shell:", "shell:*"); ("shell", "shell:*");
      ("tool:read:/a", "tool:*:/a"); ("/home/u/.env", "*/.env"); ("/home/u/.env", "~/.env");
      ("read", "read"); ("read", "rea?"); ("read", "r*"); ("read", "*d"); ("read", "*x");
      ("external_directory", "external_*"); ("artifact_publish", "*");
      ("artifact_publish", "artifact_*"); ("a/b", "*"); ("a/b", "a*"); ("a/b", "*/b");
    ];
  let wci i input pattern =
    wc_case (Printf.sprintf "wci.%d" i) ~ignore_case:true input pattern
  in
  List.iteri
    (fun i (input, pattern) -> wci i input pattern)
    [
      ("Hello", "hello"); ("HELLO", "hello"); ("File.TXT", "*.txt"); ("file.txt", "*.TXT");
      ("\xc3\x80", "\xc3\xa0"); ("\xc3\x97", "\xc3\xb7"); ("\xc3\x9f", "\xc3\xbf");
      ("\xc5\xb8", "\xc3\xbf"); ("\xc5\xbf", "s"); ("S", "\xc5\xbf");
      ("\xe2\x84\xaa", "k"); ("K", "\xe2\x84\xaa"); ("\xce\x91", "\xce\xb1");
      ("\xce\xa3", "\xcf\x83"); ("\xce\xa3", "\xcf\x82"); ("\xce\xb1", "\xce\x91");
      ("\xd0\x90", "\xd0\xb0"); ("\xd0\xaf", "\xd1\x8f"); ("\xd0\xb0", "\xd0\x90");
      ("ABC", "abc"); ("AbC", "aBc"); ("K", "k"); ("\xc3\xa9", "\xc3\x89");
      ("file", "FILE"); ("file", "file"); ("\xf0\x9f\x98\x80", "?");
    ];
  (* code_units / fold_unit / tokens *)
  let cu_case tag s =
    let units = Permission.code_units s in
    out
      (tag ^ "|" ^ esc s ^ "|"
      ^ String.concat "," (List.map string_of_int (Array.to_list units)))
  in
  List.iteri
    (fun i s -> cu_case (Printf.sprintf "cu.%d" i) s)
    [
      ""; "a"; "ab"; "\xc3\xa9"; "\xf0\x9f\x98\x80"; "\xff"; "\xc3"; "\xc3\x28";
      "\xe2\x82\xac"; "\xf4\x90\x80\x80"; "\xc0\x80"; "\xed\xa0\x80"; "a\x00b";
      "\xf0\x9f\x98"; "\xe0\x80\x80"; "\xf5\x80\x80\x80"; "\x80\x80"; "hello";
    ];
  List.iteri
    (fun i u -> out (Printf.sprintf "fold.%d|%d|%d" i u (Permission.fold_unit u)))
    [
      0; 64; 65; 90; 91; 97; 122; 192; 214; 215; 216; 222; 223; 913; 929; 930; 931; 939;
      940; 1040; 1071; 1072; 8490; 376; 383; 255; 1114112; 55296; 42; 63;
    ];
  let tok_case tag pattern =
    let toks = Permission.tokens_of_pattern pattern in
    let show = function
      | Permission.Lit u -> "L" ^ string_of_int u
      | Permission.Star -> "S"
      | Permission.Quest -> "Q"
    in
    out (tag ^ "|" ^ esc pattern ^ "|" ^ String.concat "," (List.map show (Array.to_list toks)))
  in
  List.iteri (fun i p -> tok_case (Printf.sprintf "tok.%d" i) p)
    [ ""; "*"; "?"; "a*b?c"; "**??"; "\xc3\xa9*"; "\xf0\x9f\x98\x80?"; "a b" ];

  (* ---- pattern helpers ---- *)
  List.iteri
    (fun i p ->
      out (Printf.sprintf "univ.%d|%s|%s" i (esc p) (bstr (Permission.is_universal_pattern p))))
    [ ""; "*"; "**"; "***"; "* "; " *"; "** *"; "* *"; "a*"; "*a"; "*a*"; "**a"; " * *"; "*** *" ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "winrest.%d|%s|%s" i (esc s) (bstr (Permission.is_windows_rest s))))
    [
      ""; "C:/x"; "c:\\x"; "C:"; "C:x"; "1:/x"; "//srv"; "\\\\srv"; "/x"; "\\x"; "CC:/x";
      "z:/"; ":/x"; "a:/"; "ab:/x";
    ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "wsid.%d|%s|%s" i (esc s) (bstr (Permission.is_workspace_id s))))
    [
      "wrk_"; "wrk_a"; "wrk_A-1_2"; "wrk_a b"; "wrk_a.b"; "wrka"; "WRK_a"; "wrk_é"; "wrk_-";
      "wrk_a/b";
    ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "mname.%d|%s|%s" i (esc s) (bstr (Permission.is_machine_name s))))
    [
      ""; "a"; "ab"; "a-b"; "local"; "local1"; "1ab"; "Ab"; "aB"; "a_b"; "a b"; "a.b";
      String.make 63 'a'; String.make 64 'a'; "z9-9"; "-ab"; "a-";
    ];
  List.iteri
    (fun i s ->
      out (Printf.sprintf "mrest.%d|%s|%s" i (esc s) (bstr (Permission.is_machine_rest s))))
    [
      ""; "*"; "**"; "~"; "~/x"; "\\x"; "\\"; "/"; "/x"; "//x"; "C:/x"; "c:\\x"; "C:x"; "x";
      "*/x"; " /x";
    ];
  out ("platform|" ^ bstr (Lazy.force Permission.platform_ignores_case));

  (* ---- ignores_case ---- *)
  let opts_case tag options action resource =
    out
      (tag ^ "|" ^ esc action ^ "|"
      ^ (match resource with None -> "none" | Some r -> esc r)
      ^ "|" ^ bstr (Permission.ignores_case ?options action resource))
  in
  let machine_table =
    [ ("buildbox", Some true); ("quietbox", Some false); ("nullbox", None) ]
  in
  let opts_machine : Permission.evaluate_options =
    {
      case_insensitive = None;
      machine_case_insensitive =
        Some
          (fun p ->
            match List.assoc_opt p machine_table with Some v -> v | None -> None);
    }
  in
  let opts_ci_true : Permission.evaluate_options =
    { case_insensitive = Some true; machine_case_insensitive = None }
  in
  let opts_ci_false : Permission.evaluate_options =
    { case_insensitive = Some false; machine_case_insensitive = None }
  in
  let ic_cases =
    [
      ("read", Some "/home/u/File.TXT"); ("read", Some "C:/Users/File.TXT");
      ("read", Some "c:\\x"); ("read", Some "//srv/share"); ("read", Some "\\\\srv\\share");
      ("read", Some "wrk_abc:/path"); ("read", Some "wrk_abc:C:/path");
      ("read", Some "local:/path"); ("read", Some "local:C:/path");
      ("read", Some "buildbox:/path"); ("read", Some "buildbox:~/path");
      ("read", Some "buildbox:*"); ("read", Some "buildbox:C:/path");
      ("read", Some "quietbox:/path"); ("read", Some "nullbox:/path");
      ("read", Some "otherbox:/path"); ("read", Some "buildbox://double");
      ("read", Some "buildbox:\\win"); ("read", Some "x:/path"); ("read", Some "ab:/path");
      ("read", Some "a:/path"); ("read", Some ":nocolon"); ("read", Some "nocolon");
      ("read", None); ("edit", Some "/x"); ("external_directory", Some "/x");
      ("shell", Some "/x"); ("shell", Some "C:/x"); ("webfetch", Some "https://x");
      ("read", Some "wrk_:/x"); ("read", Some "wrk_a b:/x"); ("read", Some "LOCAL:/x");
      ("read", Some "Local:C:/x"); ("read", Some "buildbox:relative");
      ("read", Some "buildbox:"); ("read", Some "buildbox:C:x");
    ]
  in
  List.iteri
    (fun i (action, resource) ->
      opts_case (Printf.sprintf "ic.%d" i) None action resource)
    ic_cases;
  List.iteri
    (fun i (action, resource) ->
      opts_case (Printf.sprintf "icm.%d" i) (Some opts_machine) action resource)
    ic_cases;
  List.iteri
    (fun i (action, resource) ->
      opts_case (Printf.sprintf "ict.%d" i) (Some opts_ci_true) action resource)
    ic_cases;
  List.iteri
    (fun i (action, resource) ->
      opts_case (Printf.sprintf "icf.%d" i) (Some opts_ci_false) action resource)
    ic_cases;

  (* ---- policy ---- *)
  let eval_case tag policy action resource =
    let r = Permission.evaluate policy action resource in
    out (tag ^ "|eval|" ^ rule_show r);
    out
      (tag ^ "|rule|"
      ^ match Permission.evaluate_rule policy action resource with
        | Some r -> rule_show r
        | None -> "none");
    out (tag ^ "|reachable|" ^ effects_show (Permission.reachable_effects policy action));
    out (tag ^ "|denied|" ^ bstr (Permission.is_action_denied policy action));
    out (tag ^ "|hasdeny|" ^ bstr (Permission.has_deny policy action));
    show_rules (tag ^ "|relevant") (Permission.relevant policy action);
    show_rules (tag ^ "|scoped") (Permission.scoped_rules policy action);
    out (tag ^ "|empty|" ^ bstr (Permission.is_empty policy))
  in
  let eval_all_case tag policy action resources =
    out
      (tag ^ "|all|"
      ^ Permission.effect_to_string (Permission.evaluate_all policy action resources))
  in
  let p_empty = Permission.empty in
  eval_case "pol-empty" p_empty "read" "/a";
  eval_all_case "pol-empty" p_empty "read" [ "/a"; "/b" ];
  eval_all_case "pol-empty" p_empty "read" [];
  let p1 =
    Permission.from_rules
      [
        [
          rule "read" "*" Permission.Allow;
          rule "read" "*.env" Permission.Ask;
          rule "read" "*.env.example" Permission.Allow;
          rule "shell" "*" Permission.Deny;
        ];
      ]
  in
  eval_case "pol1-a" p1 "read" "/x/file.txt";
  eval_case "pol1-b" p1 "read" "/x/.env";
  eval_case "pol1-c" p1 "read" "prod.env";
  eval_case "pol1-d" p1 "read" "prod.env.example";
  eval_case "pol1-e" p1 "shell" "ls";
  eval_case "pol1-f" p1 "write" "/a";
  eval_case "pol1-g" p1 "read" "C:/X/.ENV";
  eval_all_case "pol1" p1 "read" [ "/a"; "x.env" ];
  eval_all_case "pol1b" p1 "read" [ "/a"; "/b" ];
  eval_all_case "pol1c" p1 "shell" [ "ls"; "pwd" ];
  let p2 =
    Permission.from_rules
      [
        [ rule "*" "*" Permission.Deny ];
        [ rule "read" "*" Permission.Allow ];
      ]
  in
  eval_case "pol2-a" p2 "read" "/a";
  eval_case "pol2-b" p2 "shell" "ls";
  eval_case "pol2-c" p2 "artifact_publish" "x";
  let p3 =
    Permission.from_rules
      [
        [ rule "*" "*" Permission.Allow; rule "artifact_publish" "*" Permission.Deny ];
      ]
  in
  eval_case "pol3-a" p3 "artifact_publish" "dest";
  eval_case "pol3-b" p3 "read" "/a";
  let p3b = Permission.from_rules [ [ rule "*" "*" Permission.Allow ] ] in
  eval_case "pol3b" p3b "artifact_publish" "dest";
  let p3c = Permission.from_rules [ [ rule "*" "*" Permission.Ask ] ] in
  eval_case "pol3c" p3c "artifact_publish" "dest";
  let p4 = Permission.override p1 [ [ rule "read" "/secret/*" Permission.Deny ] ] in
  eval_case "pol4-a" p4 "read" "/secret/x";
  eval_case "pol4-b" p4 "read" "/public/x";
  let p4b = Permission.override p1 [ [] ] in
  eval_case "pol4b" p4b "read" "/x/.env";
  let p5base = Permission.fallback p1 p2 in
  eval_case "pol5-a" p5base "read" "/x/.env";
  eval_case "pol5-b" p5base "shell" "ls";
  eval_case "pol5-c" p5base "write" "/a";
  let p6 = Permission.fallback Permission.empty p1 in
  eval_case "pol6" p6 "read" "/a";
  let p7 = Permission.fallback p1 Permission.empty in
  eval_case "pol7" p7 "read" "/a";
  let p8 = Permission.override p5base [ [ rule "write" "*" Permission.Allow ] ] in
  eval_case "pol8-a" p8 "write" "/a";
  eval_case "pol8-b" p8 "read" "/x/.env";
  let p9 = Permission.fallback p8 p3 in
  eval_case "pol9-a" p9 "artifact_publish" "d";
  eval_case "pol9-b" p9 "shell" "ls";
  (* reachable/scoped corner: universal reset, fallback ask *)
  let p10 =
    Permission.from_rules
      [
        [
          rule "read" "/a" Permission.Allow;
          rule "read" "*" Permission.Deny;
          rule "read" "/b" Permission.Ask;
        ];
      ]
  in
  eval_case "pol10" p10 "read" "/a";
  let p11 =
    Permission.fallback
      (Permission.from_rules [ [ rule "read" "/a" Permission.Allow ] ])
      (Permission.from_rules [ [ rule "read" "/b" Permission.Deny ] ])
  in
  eval_case "pol11-a" p11 "read" "/a";
  eval_case "pol11-b" p11 "read" "/b";
  eval_case "pol11-c" p11 "read" "/c";
  let p12 =
    Permission.fallback
      (Permission.from_rules [ [ rule "read" "*" Permission.Deny ] ])
      (Permission.from_rules [ [ rule "read" "/b" Permission.Allow ] ])
  in
  eval_case "pol12" p12 "read" "/b";
  (* matches_action wildcard on action names *)
  let p13 =
    Permission.from_rules
      [
        [
          rule "r*" "*" Permission.Allow;
          rule "shell" "ls *" Permission.Ask;
          rule "shell" "ls" Permission.Allow;
        ];
      ]
  in
  eval_case "pol13-a" p13 "read" "/a";
  eval_case "pol13-b" p13 "run" "/a";
  eval_case "pol13-c" p13 "shell" "ls";
  eval_case "pol13-d" p13 "shell" "ls -la";
  eval_case "pol13-e" p13 "shell" "lsblk";
  (* options threading *)
  let eval_opts_case tag options policy action resource =
    out (tag ^ "|" ^ rule_show (Permission.evaluate ?options policy action resource))
  in
  eval_opts_case "polopt1" (Some opts_ci_true) p1 "read" "PROD.ENV";
  eval_opts_case "polopt2" (Some opts_ci_false) p1 "read" "C:/X/.ENV";
  eval_opts_case "polopt3" (Some opts_machine) p1 "read" "buildbox:/X/.ENV";
  eval_opts_case "polopt4" (Some opts_machine) p1 "read" "quietbox:/X/.ENV";

  (* ---- rules_of_json / policy_for ---- *)
  let rj_case tag j =
    show_rules tag (Permission.rules_of_json j)
  in
  rj_case "rj1" None;
  rj_case "rj2" (Some Json.Null);
  rj_case "rj3" (Some (Json.Array []));
  rj_case "rj4"
    (Some
       (Json.Array
          [
            Json.Object
              [
                ("action", Json.String "read"); ("resource", Json.String "*");
                ("effect", Json.String "allow");
              ];
            Json.Object
              [
                ("effect", Json.String "deny"); ("resource", Json.String "/x");
                ("action", Json.String "edit"); ("extra", Json.Number "1");
              ];
          ]));
  rj_case "rj5"
    (Some
       (Json.Array
          [
            Json.Object [ ("action", Json.String "read"); ("resource", Json.String "*") ];
            Json.Object
              [
                ("action", Json.Number "1"); ("resource", Json.String "*");
                ("effect", Json.String "allow");
              ];
            Json.Object
              [
                ("action", Json.String "read"); ("resource", Json.String "*");
                ("effect", Json.String "maybe");
              ];
            Json.String "nope";
            Json.Object
              [
                ("action", Json.String "a"); ("action", Json.String "b");
                ("resource", Json.String "*"); ("effect", Json.String "ask");
              ];
            Json.Object
              [
                ("action", Json.String "read"); ("resource", Json.String "*");
                ("effect", Json.String "ALLOW");
              ];
          ]));
  let pf =
    Permission.policy_for
      [ rule "read" "*" Permission.Allow ]
      (Some
         (Json.Array
            [
              Json.Object
                [
                  ("action", Json.String "read"); ("resource", Json.String "*.env");
                  ("effect", Json.String "deny");
                ];
            ]))
  in
  eval_case "polfor-a" pf "read" "/a";
  eval_case "polfor-b" pf "read" "x.env";

  (* ---- builtin permissions / normalize ---- *)
  show_rules "missing" Permission.missing_agent_permissions;
  show_rules "build" Permission.build_permissions;
  show_rules "general" Permission.general_permissions;
  show_rules "explore" Permission.explore_permissions;
  List.iteri
    (fun i a ->
      out
        (Printf.sprintf "norm.%d|%s|%s|%s" i (esc a)
           (Permission.renamed_tool a) (Permission.normalize_action a)))
    [
      "write"; "patch"; "apply_patch"; "task"; "bash"; "experimental_image_generate";
      "experimental_video_generate"; "read"; "edit"; "shell"; "subagent"; "generate_image";
      ""; "Write"; "BASH"; "task2";
    ];

  (* ---- expand_home / expand_permissions ---- *)
  let eh_case tag home resource =
    out (tag ^ "|" ^ esc home ^ "|" ^ esc resource ^ "|" ^ esc (Permission.expand_home ~home resource))
  in
  List.iteri
    (fun i (home, resource) -> eh_case (Printf.sprintf "eh.%d" i) home resource)
    [
      ("/home/u", "~"); ("/home/u", "$HOME"); ("/home/u", "~/x"); ("/home/u", "$HOME/x");
      ("/home/u", "$HOME\\x"); ("/home/u", "~x"); ("/home/u", "~/"); ("/home/u", "$HOME/");
      ("/home/u", "~/a/b/../c"); ("/home/u", "~/a/./b//c/"); ("/home/u", "~/../x");
      ("/home/u", "~/../../x"); ("/home/u", "~/a/../../x"); ("/", "~/x"); ("/", "~/../x");
      ("/home/u/", "~/x"); ("/home//u", "~/x"); ("/home/./u", "~/x"); ("/home/../home/u", "~/x");
      ("relative/home", "~/x"); ("relative/home", "~/../x"); ("relative/home", "~/../../x");
      ("", "~/x"); ("", "~"); (".", "~/x"); ("..", "~/x"); ("a/b", "~/../../x");
      ("C:\\Users\\u", "~/x"); ("C:\\Users\\u", "$HOME\\x"); ("C:\\Users\\u", "~/a/b");
      ("C:\\Users\\u", "~/a\\b"); ("C:/Users/u", "~/x"); ("C:Users\\u", "~/x");
      ("C:Users\\u", "~/../x"); ("C:", "~/x"); ("C:\\", "~/x"); ("\\\\srv\\share", "~/x");
      ("\\Users\\u", "~/x"); ("C:\\Users\\u\\", "~/x"); ("C:\\Users\\..\\u", "~/x");
      ("D:\\a\\b\\..\\..\\c", "~/x"); ("/home/u", "/abs/path"); ("/home/u", "rel/path");
      ("/home/u", ""); ("/home/u", "~/a/.."); ("/home/u", "~/.."); ("/home/u", "~/a/../..");
      ("home", "~/a/../.."); ("home", "~/.."); ("C:\\u", "~/.."); ("C:u", "~/..");
      ("C:u", "~/a/../.."); ("/home/u", "$HOMEx"); ("/home/u", "$HOME"); ("/home/u", "~\\x");
      ("/home/u", "~~/x"); ("/home/u", "~/a//../b"); ("//double", "~/x");
    ];
  show_rules "expandp1"
    (Permission.expand_permissions ~home:"/home/u"
       [
         rule "read" "~/x" Permission.Allow;
         rule "shell" "~/x" Permission.Allow;
         rule "external_directory" "$HOME/y" Permission.Ask;
         rule "edit" "~" Permission.Deny;
         rule "webfetch" "~/x" Permission.Allow;
       ]);
  show_rules "expandp2"
    (Permission.expand_permissions ~home:"C:\\Users\\u"
       [ rule "read" "~/x" Permission.Allow; rule "edit" "$HOME\\y" Permission.Ask ]);

  (* ---- site ---- *)
  List.iteri
    (fun i url -> show_strs (Printf.sprintf "site.%d" i) (Permission.site url))
    [
      "https://example.com/path?q=1"; "http://example.com"; "https://example.com/";
      "HTTPS://EXAMPLE.COM/Path"; "Http://Example.com:8080/a"; "https://user@example.com/";
      "https://exa mple.com/"; "https://example.com/*"; "https://example.com/a*b";
      "https://example.com/a?b"; "ftp://example.com/"; "example.com"; "example.com/*";
      "example.com/a?b"; ""; "https://"; "http://"; "https:/x"; "https://x";
      "https://x\\y"; "https://x#frag"; "https://x?y"; "https://x\ty"; "https://x\ny";
      "https://x\ry"; "https://x\011y"; "https://x\012y"; "https://x@y"; "https://*";
      "https://x*"; "https://x/*"; "http://a.b.c.d:443/p"; "https://[::1]:8080/p";
      "https://[::1/p"; "http://x"; "https://x//double"; "https://x y/z"; "file:///etc/passwd";
      "https://x.test/a b"; "https://x.test/%20"; "http://x.test"; "HTTP://X.TEST/A";
    ];

  (* ---- errors / mode ---- *)
  let blocked1 : Permission.blocked =
    {
      rules = [ rule "read" "*" Permission.Deny ];
      permission = "read";
      resources = [ "/a" ];
      reason = None;
    }
  in
  out ("errmsg1|" ^ esc (Permission.error_message (Permission.Blocked blocked1)));
  out
    ("errmsg2|"
    ^ esc
        (Permission.error_message
           (Permission.Blocked { blocked1 with reason = Some "custom reason" })));
  out ("errmsg3|" ^ esc (Permission.error_message Permission.Declined));
  out ("errmsg4|" ^ esc (Permission.error_message (Permission.Corrected "do it differently")));
  out ("errmsg5|" ^ esc (Permission.error_message (Permission.Not_found "per_9")));
  out ("errmsg6|" ^ esc (Permission.error_message (Permission.Already_exists "per_9")));
  out ("errmsg7|" ^ esc (Permission.error_message (Permission.Corrected "")));
  List.iteri
    (fun i (auto, config) ->
      let mode = Permission.mode_of ~auto ~config_mode:config in
      out
        (Printf.sprintf "mode.%d|%s|%s|%s" i (bstr auto)
           (match config with Permission.Prompt -> "prompt" | Permission.Autoaccept -> "autoaccept")
           (match mode with Permission.Prompt -> "prompt" | Permission.Autoaccept -> "autoaccept")))
    [
      (true, Permission.Prompt); (true, Permission.Autoaccept); (false, Permission.Prompt);
      (false, Permission.Autoaccept);
    ];
  let mode_req required =
    req ~id:"pm" ~session_id:"s" ~action:"read" ~resources:[ "/a" ] ~required ()
  in
  List.iteri
    (fun i (mode, required) ->
      out
        (Printf.sprintf "autoreply.%d|%s" i
           (match Permission.auto_reply ~mode (mode_req required) with
            | Some r -> Permission.reply_to_string r
            | None -> "none")))
    [
      (Permission.Autoaccept, false); (Permission.Autoaccept, true);
      (Permission.Prompt, false); (Permission.Prompt, true);
    ];
  out ("feedback|" ^ esc Permission.permission_rejected_feedback);
  List.iteri
    (fun i (auto, required) ->
      let reply, feedback = Permission.noninteractive_reply ~auto (mode_req required) in
      out
        (Printf.sprintf "nonint.%d|%s|%s" i (Permission.reply_to_string reply)
           (match feedback with None -> "none" | Some f -> esc f)))
    [ (true, false); (true, true); (false, false); (false, true) ];
  out
    ("nonintmsg1|"
    ^ esc
        (Permission.noninteractive_requested_message
           (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls"; "pwd" ] ())));
  out
    ("nonintmsg2|"
    ^ esc
        (Permission.noninteractive_requested_message
           (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[] ())));
  out
    ("nonintmsg3|"
    ^ esc
        (Permission.noninteractive_requested_message
           (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "a,b"; "c" ] ())));

  (* ---- managed policy ---- *)
  List.iteri
    (fun i org ->
      out
        (Printf.sprintf "pbm.%d|%s" i
           (esc (Permission.policy_blocked_message org))))
    [ Some "Acme"; Some ""; None; Some "O'Reilly" ];
  let stmt action resource effect message : Permission.managed_statement =
    { m_action = action; m_resource = resource; m_effect = effect; m_message = message }
  in
  let managed1 =
    [
      stmt "tool.use" "shell:rm *" "deny" "no rm";
      stmt "tool.use" "read:*" "allow" "";
      stmt "tool.use" "read:/secret/*" "deny" "secret";
      stmt "experimental.tool.auto" "edit:*" "deny" "";
      stmt "experimental.permission.save" "read:/tmp/*" "deny" "";
    ]
  in
  let mm_case tag statements action resource =
    out
      (tag ^ "|"
      ^ match Permission.managed_match statements action resource with
        | Some s -> esc s.m_action ^ "|" ^ esc s.m_resource ^ "|" ^ esc s.m_effect ^ "|" ^ esc s.m_message
        | None -> "none");
    out (tag ^ "|decision|" ^ esc (Permission.managed_decision statements action resource))
  in
  mm_case "mm1" managed1 "tool.use" "shell:rm -rf /";
  mm_case "mm2" managed1 "tool.use" "shell:ls";
  mm_case "mm3" managed1 "tool.use" "read:/secret/x";
  mm_case "mm4" managed1 "tool.use" "read:/public/x";
  mm_case "mm5" managed1 "other" "read:/secret/x";
  mm_case "mm6" [] "tool.use" "shell:ls";
  let mm_tool_case tag statements tool_action tool_resource action resource =
    out
      (tag ^ "|"
      ^ match
          Permission.managed_match ~tool_action ~tool_resource statements action resource
        with
        | Some s -> esc s.m_resource
        | None -> "none")
  in
  let managed_case =
    [ stmt "tool.use" "read:/X/.ENV" "deny" "case" ]
  in
  mm_tool_case "mmc1" managed_case "read" "/x/.env" "tool.use" "read:/x/.env";
  mm_tool_case "mmc2" managed_case "read" "C:/x/.env" "tool.use" "read:C:/x/.env";
  mm_tool_case "mmc3" managed_case "shell" "/x/.env" "tool.use" "read:/x/.env";
  List.iteri
    (fun i (statements, action) ->
      out
        (Printf.sprintf "opaque.%d|%s|%s" i (esc action)
           (bstr (Permission.opaque_shell_denied statements action))))
    [
      ([ stmt "tool.use" "*" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "*" "allow" "" ], "tool.use");
      ([ stmt "tool.use" "shell:*" "allow" "" ], "tool.use");
      ([ stmt "tool.use" "shell:*" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "shell:ls" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "shell:ls" "allow" "" ], "tool.use");
      ([ stmt "tool.use" "read:*" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "read:*" "deny" ""; stmt "tool.use" "shell:*" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "shell:*" "allow" ""; stmt "tool.use" "*" "deny" "" ], "tool.use");
      ([ stmt "tool.use" "*" "maybe" "" ], "tool.use");
      ([ stmt "tool.use" "shell:x" "maybe" "" ], "tool.use");
      ([ stmt "experimental.tool.auto" "*" "deny" "" ], "tool.use");
      ([], "tool.use");
    ];
  let mtp_case tag statements r =
    out
      (tag ^ "|"
      ^ match Permission.managed_tool_policy statements r with
        | Some (Permission.Managed_deny m) -> "deny|" ^ esc m
        | Some Permission.Managed_ask -> "ask"
        | None -> "none");
    out (tag ^ "|save_denied|" ^ bstr (Permission.managed_save_denied statements r))
  in
  mtp_case "mtp1" managed1 (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "rm -rf /" ] ());
  mtp_case "mtp2" managed1 (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ] ());
  mtp_case "mtp3" managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/public/x"; "/secret/x" ] ());
  mtp_case "mtp4" managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/secret/x"; "/public/x" ] ());
  mtp_case "mtp5" managed1 (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  mtp_case "mtp6" managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/tmp/x" ] ~save:[ "/tmp/*" ] ());
  mtp_case "mtp7" managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/a" ] ~save:[ "/tmp/*" ] ());
  let managed_opaque = [ stmt "tool.use" "shell:*" "deny" "no shell" ] in
  mtp_case "mtp8" managed_opaque
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ]
       ~metadata:[ ("reason", "opaque") ] ());
  mtp_case "mtp9" managed_opaque
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ] ());
  mtp_case "mtp10" managed_opaque
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/a" ]
       ~metadata:[ ("reason", "opaque") ] ());
  let managed_opaque_auto = [ stmt "experimental.tool.auto" "*" "deny" "" ] in
  mtp_case "mtp11" managed_opaque_auto
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ]
       ~metadata:[ ("reason", "x") ] ());
  let managed_allow_first =
    [ stmt "tool.use" "shell:*" "allow" ""; stmt "tool.use" "shell:rm *" "deny" "no rm" ]
  in
  mtp_case "mtp12" managed_allow_first
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "rm x" ] ());
  mtp_case "mtp13" managed1 (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[] ());

  (* ---- decide ---- *)
  let decide_case tag ?options ?unattended ?(managed = []) ~policy ~saved r =
    show_decision tag (Permission.decide ?options ?unattended ~managed ~policy ~saved r)
  in
  let dpol =
    Permission.from_rules
      [
        [
          rule "read" "*" Permission.Allow;
          rule "read" "*.env" Permission.Ask;
          rule "shell" "*" Permission.Deny;
          rule "edit" "*" Permission.Ask;
        ];
      ]
  in
  decide_case "dec1" ~policy:dpol ~saved:[] (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/a" ] ());
  decide_case "dec2" ~policy:dpol ~saved:[] (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ] ());
  decide_case "dec3" ~policy:dpol ~saved:[]
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ] ~message:"because" ());
  decide_case "dec4" ~policy:dpol ~saved:[] (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "x.env" ] ());
  decide_case "dec5" ~policy:dpol ~saved:[ ("read", "*.env") ]
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "x.env" ] ());
  decide_case "dec6" ~policy:dpol ~saved:[ ("read", "/a") ]
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "x.env" ] ());
  decide_case "dec7" ~policy:dpol ~saved:[ ("shell", "*") ]
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ] ());
  decide_case "dec8" ~policy:dpol ~saved:[] ~managed:managed1
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "rm x" ] ());
  decide_case "dec9" ~policy:dpol ~saved:[] ~managed:managed1
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ~save:[ "/a" ] ());
  decide_case "dec10" ~policy:dpol ~saved:[] ~managed:managed1
    ~unattended:[ rule "edit" "*" Permission.Allow ]
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  decide_case "dec11" ~policy:dpol ~saved:[] ~managed:managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/tmp/x" ] ~save:[ "/tmp/*" ]
       ~metadata:[ ("k", "v") ] ());
  decide_case "dec12" ~policy:dpol ~saved:[ ("read", "/tmp/*") ] ~managed:managed1
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/tmp/x.env" ] ~save:[ "/tmp/*" ] ());
  decide_case "dec13" ~policy:dpol ~saved:[] ~unattended:[ rule "edit" "*" Permission.Allow ]
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  decide_case "dec14" ~policy:dpol ~saved:[] ~unattended:[ rule "edit" "*" Permission.Deny ]
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  decide_case "dec15" ~policy:dpol ~saved:[] ~unattended:[]
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  decide_case "dec16" ~policy:dpol ~saved:[]
    ~unattended:[ rule "read" "*.env" Permission.Allow; rule "edit" "*" Permission.Ask ]
    (req ~id:"p" ~session_id:"s" ~action:"edit" ~resources:[ "/a" ] ());
  decide_case "dec17" ~policy:dpol ~saved:[] ~managed:managed_opaque
    (req ~id:"p" ~session_id:"s" ~action:"shell" ~resources:[ "ls" ]
       ~metadata:[ ("reason", "opaque") ] ~save:[ "ls" ] ());
  decide_case "dec18" ~policy:dpol ~saved:[] ~options:opts_ci_true
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "X.ENV" ] ());
  decide_case "dec19" ~policy:dpol ~saved:[ ("read", "*.env"); ("read", "/a") ]
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "x.env"; "/a" ] ());
  decide_case "dec20" ~policy:dpol ~saved:[]
    (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/a"; "x.env" ] ~save:[ "*.env" ] ());
  let dpol_fb =
    Permission.fallback
      (Permission.from_rules [ [ rule "read" "/a" Permission.Allow ] ])
      (Permission.from_rules [ [ rule "read" "/b" Permission.Deny ] ])
  in
  decide_case "dec21" ~policy:dpol_fb ~saved:[] (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/b" ] ());
  decide_case "dec22" ~policy:dpol_fb ~saved:[] (req ~id:"p" ~session_id:"s" ~action:"read" ~resources:[ "/c" ] ());

  (* ---- cascade_reaches ---- *)
  let cr_case tag answered other =
    out (tag ^ "|" ^ bstr (Permission.cascade_reaches answered other))
  in
  let cr_req session scope =
    req ~id:"p" ~session_id:session ~action:"read" ~resources:[ "/a" ] ?scope ()
  in
  cr_case "cr1" (cr_req "s1" (Some "prj")) (cr_req "s2" (Some "prj"));
  cr_case "cr2" (cr_req "s1" (Some "prj")) (cr_req "s1" (Some "other"));
  cr_case "cr3" (cr_req "s1" (Some "")) (cr_req "s1" (Some ""));
  cr_case "cr4" (cr_req "s1" (Some "")) (cr_req "s2" (Some ""));
  cr_case "cr5" (cr_req "s1" None) (cr_req "s1" (Some "prj"));
  cr_case "cr6" (cr_req "s1" (Some "prj")) (cr_req "s1" None);
  cr_case "cr7" (cr_req "s1" None) (cr_req "s2" None);
  cr_case "cr8" (cr_req "s1" None) (cr_req "s1" None);

  (* ---- store ---- *)
  let store = Permission.create_store ~policy:dpol in
  let ask_case tag r =
    match Permission.ask store r with
    | Ok e -> out (tag ^ "|ok|" ^ Permission.effect_to_string e)
    | Error e -> out (tag ^ "|error|" ^ esc (Permission.error_message e))
  in
  let pending_case tag =
    let pending = Permission.list_pending store in
    out (Printf.sprintf "%s|pending|%d" tag (List.length pending));
    List.iteri (fun i r -> out (Printf.sprintf "%s|pending.%d|%s" tag i (esc r.Permission.id))) pending;
    out (Printf.sprintf "%s|saved|%d" tag (List.length store.saved));
    List.iteri
      (fun i (a, r) -> out (Printf.sprintf "%s|saved.%d|%s|%s" tag i (esc a) (esc r)))
      store.saved;
    List.iteri
      (fun i (_, outcome) ->
        out
          (Printf.sprintf "%s|outcome.%d|%s" tag i
             (match !outcome with
              | Permission.Pending -> "pending"
              | Permission.Approved -> "approved"
              | Permission.Rejected m -> "rejected|" ^ opt_str m)))
      store.pending
  in
  let reply_case tag request_id reply ?message () =
    match Permission.reply store ~request_id ~reply ?message () with
    | Ok () -> out (tag ^ "|ok")
    | Error e -> out (tag ^ "|error|" ^ esc (Permission.error_message e))
  in
  ask_case "st1" (req ~id:"a1" ~session_id:"s1" ~action:"read" ~resources:[ "/a" ] ());
  pending_case "st1";
  ask_case "st2" (req ~id:"a2" ~session_id:"s1" ~action:"shell" ~resources:[ "ls" ] ());
  ask_case "st3" (req ~id:"a3" ~session_id:"s1" ~action:"read" ~resources:[ "x.env" ]
                    ~save:[ "*.env" ] ~source:{ message_id = "m1"; id = "c1" } ());
  ask_case "st4" (req ~id:"a4" ~session_id:"s1" ~action:"edit" ~resources:[ "/b" ]
                    ~source:{ message_id = "m1"; id = "c2" } ());
  ask_case "st5" (req ~id:"a5" ~session_id:"s2" ~action:"edit" ~resources:[ "/c" ]
                    ~source:{ message_id = "m1"; id = "c3" } ());
  ask_case "st6" (req ~id:"a6" ~session_id:"s1" ~action:"edit" ~resources:[ "/d" ]
                    ~source:{ message_id = "m2"; id = "c4" } ());
  ask_case "st7" (req ~id:"a3" ~session_id:"s1" ~action:"read" ~resources:[ "y.env" ] ());
  pending_case "st7";
  reply_case "st8" "nope" Permission.Once ();
  reply_case "st9" "a4" Permission.Once ();
  pending_case "st9";
  reply_case "st10" "a3" Permission.Always ();
  pending_case "st10";
  ask_case "st11" (req ~id:"a7" ~session_id:"s9" ~action:"read" ~resources:[ "z.env" ] ());
  ask_case "st12" (req ~id:"a8" ~session_id:"s1" ~action:"read" ~resources:[ "w.env" ]
                     ~save:[ "*.env" ] ~scope:"prj" ());
  ask_case "st13" (req ~id:"a9" ~session_id:"s2" ~action:"read" ~resources:[ "v.env" ]
                     ~save:[ "*.env" ] ~scope:"prj" ());
  pending_case "st13";
  reply_case "st14" "a6" Permission.Reject ~message:"no way" ();
  pending_case "st14";
  reply_case "st15" "a5" Permission.Reject ();
  pending_case "st15";
  (* fresh store: reject cascade with None sources, Always cascades *)
  let store2 = Permission.create_store ~policy:dpol in
  let ask2 tag r =
    match Permission.ask store2 r with
    | Ok e -> out (tag ^ "|ok|" ^ Permission.effect_to_string e)
    | Error e -> out (tag ^ "|error|" ^ esc (Permission.error_message e))
  in
  let pending2 tag =
    let pending = Permission.list_pending store2 in
    out (Printf.sprintf "%s|pending|%d" tag (List.length pending));
    List.iteri (fun i r -> out (Printf.sprintf "%s|pending.%d|%s" tag i (esc r.Permission.id))) pending;
    out (Printf.sprintf "%s|saved|%d" tag (List.length store2.saved));
    List.iteri
      (fun i (a, r) -> out (Printf.sprintf "%s|saved.%d|%s|%s" tag i (esc a) (esc r)))
      store2.saved
  in
  let reply2 tag request_id reply ?message () =
    match Permission.reply store2 ~request_id ~reply ?message () with
    | Ok () -> out (tag ^ "|ok")
    | Error e -> out (tag ^ "|error|" ^ esc (Permission.error_message e))
  in
  ask2 "t1" (req ~id:"b1" ~session_id:"s1" ~action:"edit" ~resources:[ "/1" ] ());
  ask2 "t2" (req ~id:"b2" ~session_id:"s1" ~action:"edit" ~resources:[ "/2" ] ());
  ask2 "t3" (req ~id:"b3" ~session_id:"s2" ~action:"edit" ~resources:[ "/3" ] ());
  ask2 "t4" (req ~id:"b4" ~session_id:"s1" ~action:"edit" ~resources:[ "/4" ]
               ~source:{ message_id = "m9"; id = "c9" } ());
  pending2 "t4";
  reply2 "t5" "b1" Permission.Reject ();
  pending2 "t5";
  ask2 "t6" (req ~id:"b5" ~session_id:"s1" ~action:"read" ~resources:[ "q.env" ]
               ~save:[ "*.env" ] ~scope:"prj" ());
  ask2 "t7" (req ~id:"b6" ~session_id:"s2" ~action:"read" ~resources:[ "q.env" ]
               ~scope:"prj" ());
  ask2 "t8" (req ~id:"b7" ~session_id:"s2" ~action:"read" ~resources:[ "q.env" ]
               ~scope:"other" ());
  ask2 "t9" (req ~id:"b8" ~session_id:"s1" ~action:"read" ~resources:[ "q.env" ] ());
  ask2 "t10" (req ~id:"b9" ~session_id:"s1" ~action:"read" ~resources:[ "q.env" ]
                ~required:true ());
  ask2 "t11" (req ~id:"b10" ~session_id:"s1" ~action:"edit" ~resources:[ "/e" ] ());
  pending2 "t11";
  reply2 "t12" "b5" Permission.Always ();
  pending2 "t12";
  ask2 "t13" (req ~id:"b11" ~session_id:"s1" ~action:"edit" ~resources:[ "/f" ]
                ~save:[] ());
  ask2 "t14" (req ~id:"b12" ~session_id:"s1" ~action:"edit" ~resources:[ "/g" ]
                ~save:[ "/g" ] ~required:true ());
  reply2 "t15" "b12" Permission.Always ();
  pending2 "t15";
  reply2 "t16" "b11" Permission.Always ();
  pending2 "t16";
  ask2 "t17" (req ~id:"b13" ~session_id:"s1" ~action:"edit" ~resources:[ "/h" ]
                ~save:[ "/h"; "/h" ] ());
  reply2 "t18" "b13" Permission.Always ();
  pending2 "t18";

  (* ---- globals: authorizers / pending content ---- *)
  let leaf_case tag r =
    match Permission.assert_leaf r with
    | Ok () -> out (tag ^ "|ok")
    | Error e -> out (tag ^ "|error|" ^ esc e)
  in
  let leaf_req action resources save metadata : Permission.leaf_request =
    { action; resources; save; metadata }
  in
  leaf_case "leaf1" (leaf_req "shell" [ "ls" ] None []);
  Permission.leaf_authorizer :=
    Some
      (fun r ->
        if r.action = "shell" && r.resources = [ "/etc" ] then Error "no shell on /etc"
        else if r.action = "read" then Error "reads blocked"
        else Ok ());
  leaf_case "leaf2" (leaf_req "shell" [ "/etc" ] None []);
  leaf_case "leaf3" (leaf_req "shell" [ "/tmp" ] None []);
  leaf_case "leaf4" (leaf_req "read" [ "/a" ] (Some [ "/a" ]) [ ("k", Message.Int 1) ]);
  leaf_case "leaf5" (leaf_req "edit" [ "/a" ] None []);
  Permission.leaf_authorizer := None;
  leaf_case "leaf6" (leaf_req "read" [ "/a" ] None []);
  let publish_case tag target =
    match !Permission.publish_authorizer with
    | None -> out (tag ^ "|none")
    | Some f -> (
        match f target with
        | Ok () -> out (tag ^ "|ok")
        | Error e -> out (tag ^ "|error|" ^ esc e))
  in
  let ptarget provider destination visibility title : Permission.publish_target =
    { provider; destination; visibility; title }
  in
  publish_case "pub1" (ptarget "gh" "repo" "public" "T");
  Permission.publish_authorizer :=
    Some
      (fun t ->
        if t.provider = "gh" && t.visibility = "public" then Error "public blocked"
        else Ok ());
  publish_case "pub2" (ptarget "gh" "repo" "public" "T");
  publish_case "pub3" (ptarget "gh" "repo" "private" "T");
  publish_case "pub4" (ptarget "other" "repo" "public" "T");
  Permission.publish_authorizer := None;
  publish_case "pub5" (ptarget "gh" "repo" "public" "T");
  let content_case tag =
    match !Permission.pending_tool_content with
    | None -> out (tag ^ "|none")
    | Some items ->
        out (Printf.sprintf "%s|%d" tag (List.length items));
        List.iteri
          (fun i item ->
            out
              (Printf.sprintf "%s.%d|%s" tag i
                 (match item with
                  | Message.ToolText { text } -> "text|" ^ esc text
                  | Message.ToolFile { uri; mime; name } ->
                      "file|" ^ esc uri ^ "|" ^ esc mime ^ "|" ^ opt_str name)))
          items
  in
  content_case "content1";
  Permission.pending_tool_content :=
    Some
      [
        Message.ToolText { text = "hello" };
        Message.ToolFile { uri = "file:///x.png"; mime = "image/png"; name = Some "x.png" };
        Message.ToolFile { uri = "data:,"; mime = "text/plain"; name = None };
      ];
  content_case "content2";
  Permission.pending_tool_content := Some [];
  content_case "content3";
  Permission.pending_tool_content := None;
  content_case "content4";

  (* ---- registry ---- *)
  let events = ref [] in
  Permission.set_event_hook (fun e -> events := e :: !events);
  let drain_events tag =
    let lines =
      List.map
        (function
          | Permission.Asked r ->
              "asked|" ^ esc r.id ^ "|" ^ esc r.session_id ^ "|" ^ esc r.action ^ "|"
              ^ String.concat "," (List.map esc r.resources)
          | Permission.Replied { session_id; request_id; reply } ->
              "replied|" ^ esc session_id ^ "|" ^ esc request_id ^ "|"
              ^ Permission.reply_to_string reply)
        !events
    in
    events := [];
    let sorted = List.sort String.compare lines in
    out (Printf.sprintf "%s|events|%d" tag (List.length sorted));
    List.iteri (fun i l -> out (Printf.sprintf "%s|event.%d|%s" tag i l)) sorted
  in
  let pending_reg tag =
    let pending = Permission.pending_requests () in
    out (Printf.sprintf "%s|pending|%d" tag (List.length pending));
    List.iteri (fun i r -> out (Printf.sprintf "%s|pending.%d|%s" tag i (esc r.Permission.id))) pending
  in
  let rreq id session action resources ?save ?source ?scope ?(required = false) () =
    req ~id ~session_id:session ~action ~resources ?save ?source ?scope ~required ()
  in
  out ("reg1|" ^ bstr (Permission.register_pending (rreq "w1" "s1" "read" [ "x.env" ] ~save:[ "*.env" ] ~scope:"prj" ())));
  out ("reg2|" ^ bstr (Permission.register_pending (rreq "w1" "s1" "read" [ "y.env" ] ())));
  out ("reg3|" ^ bstr (Permission.register_pending (rreq "w2" "s1" "edit" [ "/a" ] ~source:{ message_id = "m1"; id = "c1" } ())));
  out ("reg4|" ^ bstr (Permission.register_pending (rreq "w3" "s2" "edit" [ "/b" ] ~source:{ message_id = "m1"; id = "c2" } ())));
  out ("reg5|" ^ bstr (Permission.register_pending (rreq "w4" "s1" "edit" [ "/c" ] ~source:{ message_id = "m2"; id = "c3" } ())));
  pending_reg "reg5";
  drain_events "reg5";
  out
    ("find1|"
    ^ match Permission.find_pending "w2" with
      | Some r -> esc r.id ^ "|" ^ esc r.action
      | None -> "none");
  out ("find2|" ^ match Permission.find_pending "nope" with Some _ -> "some" | None -> "none");
  let sess = Permission.for_session "s1" in
  out (Printf.sprintf "forsess|%d" (List.length sess));
  List.iteri (fun i r -> out (Printf.sprintf "forsess.%d|%s" i (esc r.Permission.id))) sess;
  out ("resolve1|" ^ bstr (Permission.resolve_pending ~request_id:"nope" ~reply:Permission.Once ()));
  out ("resolve2|" ^ bstr (Permission.resolve_pending ~request_id:"w2" ~reply:Permission.Once ()));
  pending_reg "resolve2";
  drain_events "resolve2";
  out ("resolve3|" ^ bstr (Permission.resolve_pending ~request_id:"w2" ~reply:Permission.Once ()));
  out
    ("find3|"
    ^ match Permission.find_pending "w2" with Some _ -> "some" | None -> "none");
  (* wait_reply after resolve returns the answer and removes *)
  let ans_reply, ans_msg = Permission.wait_reply (rreq "w2" "s1" "edit" [ "/a" ] ()) in
  out ("wait1|" ^ Permission.reply_to_string ans_reply ^ "|" ^ opt_str ans_msg);
  pending_reg "wait1";
  (* Always cascade *)
  out ("reg6|" ^ bstr (Permission.register_pending (rreq "w5" "s2" "read" [ "z.env" ] ~scope:"prj" ())));
  out ("reg7|" ^ bstr (Permission.register_pending (rreq "w6" "s2" "read" [ "z.env" ] ~scope:"other" ())));
  out ("reg8|" ^ bstr (Permission.register_pending (rreq "w7" "s1" "read" [ "a.txt" ] ())));
  out ("reg9|" ^ bstr (Permission.register_pending (rreq "w8" "s1" "read" [ "b.env" ] ~required:true ())));
  out ("reg10|" ^ bstr (Permission.register_pending (rreq "w9" "s1" "edit" [ "b.env" ] ())));
  drain_events "reg10";
  out ("resolve4|" ^ bstr (Permission.resolve_pending ~request_id:"w1" ~reply:Permission.Always ()));
  pending_reg "resolve4";
  drain_events "resolve4";
  let wr tag id session action resources =
    let reply, msg = Permission.wait_reply (rreq id session action resources ()) in
    out (tag ^ "|" ^ Permission.reply_to_string reply ^ "|" ^ opt_str msg)
  in
  wr "wait2" "w5" "s2" "read" [ "z.env" ];
  wr "wait3" "w1" "s1" "read" [ "x.env" ];
  pending_reg "wait3";
  (* Reject cascade *)
  out ("resolve5|" ^ bstr (Permission.resolve_pending ~request_id:"w4" ~reply:Permission.Reject ~message:"no" ()));
  pending_reg "resolve5";
  drain_events "resolve5";
  out ("reg11|" ^ bstr (Permission.register_pending (rreq "w10" "s1" "edit" [ "/x" ] ~source:{ message_id = "m5"; id = "c5" } ())));
  out ("reg12|" ^ bstr (Permission.register_pending (rreq "w11" "s1" "edit" [ "/y" ] ~source:{ message_id = "m5"; id = "c6" } ())));
  out ("reg13|" ^ bstr (Permission.register_pending (rreq "w12" "s1" "edit" [ "/z" ] ())));
  drain_events "reg13";
  out ("resolve6|" ^ bstr (Permission.resolve_pending ~request_id:"w10" ~reply:Permission.Reject ~message:"stop" ()));
  pending_reg "resolve6";
  drain_events "resolve6";
  wr "wait4" "w11" "s1" "edit" [ "/y" ];
  wr "wait5" "w10" "s1" "edit" [ "/x" ];
  (* remove_pending *)
  Permission.remove_pending "w12";
  pending_reg "remove1";
  Permission.remove_pending "w12";
  pending_reg "remove2";
  (* reject_session *)
  out ("reg14|" ^ bstr (Permission.register_pending (rreq "w13" "s7" "read" [ "/a" ] ())));
  out ("reg15|" ^ bstr (Permission.register_pending (rreq "w14" "s7" "read" [ "/b" ] ())));
  out ("reg16|" ^ bstr (Permission.register_pending (rreq "w15" "s8" "read" [ "/c" ] ())));
  out ("resolve7|" ^ bstr (Permission.resolve_pending ~request_id:"w14" ~reply:Permission.Once ()));
  drain_events "resolve7";
  Permission.reject_session "s7";
  pending_reg "rejectsess";
  drain_events "rejectsess";
  out
    ("find4|"
    ^ match Permission.find_pending "w13" with Some _ -> "some" | None -> "none");
  out ("reg17|" ^ bstr (Permission.register_pending (rreq "w13" "s7" "read" [ "/a" ] ())));
  pending_reg "reg17";
  drain_events "reg17";
  (* wait_reply fresh registration (register_pending is the
     observable equivalent of the blocking wait's entry) *)
  out ("waitfresh|" ^ bstr (Permission.register_pending (rreq "w20" "s9" "read" [ "/q" ] ())));
  pending_reg "waitfresh";
  drain_events "waitfresh";
  out ("resolve8|" ^ bstr (Permission.resolve_pending ~request_id:"w20" ~reply:Permission.Reject ~message:"bye" ()));
  wr "wait6" "w20" "s9" "read" [ "/q" ];
  pending_reg "wait6";
  drain_events "wait6";
  (* event hook raising is swallowed *)
  Permission.set_event_hook (fun _ -> failwith "hook boom");
  out ("hookraise|" ^ bstr (Permission.register_pending (rreq "w21" "s9" "read" [ "/r" ] ())));
  out ("hookraise2|" ^ bstr (Permission.resolve_pending ~request_id:"w21" ~reply:Permission.Once ()));
  Permission.set_event_hook (fun _ -> ());
  out ("hooknoop|" ^ bstr (Permission.register_pending (rreq "w22" "s9" "read" [ "/s" ] ())));
  pending_reg "final"
