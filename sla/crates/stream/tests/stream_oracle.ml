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

let show_payloads tag payloads =
  Printf.printf "%s|%d\n" tag (List.length payloads);
  List.iteri (fun i p -> Printf.printf "%s.%d|%d|%s\n" tag i (String.length p) (esc p)) payloads

let parse_case tag ?include_done ?events ?terminal body =
  match Stream.parse_all_result ?include_done ?events ?terminal body with
  | Ok ps -> show_payloads tag ps
  | Error e -> Printf.printf "%s|ERROR|%s\n" tag e

let feed_chunks tag ?include_done ?events ?terminal chunks =
  let p = Stream.create ?include_done ?events ?terminal () in
  let all = ref [] in
  let err = ref None in
  List.iter
    (fun c ->
      if !err = None then
        try all := !all @ Stream.feed p c with Stream.Framing_error e -> err := Some e)
    chunks;
  (match !err with
   | Some e -> Printf.printf "%s|ERROR|%s\n" tag e
   | None ->
       let fin = Stream.finish p in
       show_payloads tag (!all @ fin);
       Printf.printf "%s|stopped|%b\n" tag (Stream.stopped p))

let term_of = function
  | 1 -> Some Stream.never_terminal
  | 2 -> Some Stream.done_terminal
  | 3 -> Some Stream.responses_terminal
  | 4 -> Some Stream.cohere_terminal
  | 5 -> Some Stream.google_interactions_terminal
  | _ -> None

let term_case tag kind body =
  feed_chunks tag ?terminal:(term_of kind) [ body ]

let rec json_show = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> Printf.sprintf "int:%d" i
  | Message.Float f -> Printf.sprintf "float:%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "str:" ^ esc s
  | Message.Array items -> "arr[" ^ String.concat "," (List.map json_show items) ^ "]"
  | Message.Object fields ->
      "obj{" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ json_show v) fields) ^ "}"

let json_case tag input =
  (try
     let v = Stream.Json.parse input in
     Printf.printf "%s|ok|%s\n" tag (json_show v)
   with
   | Stream.Json.Error e -> Printf.printf "%s|error|%s\n" tag e
   | Failure _ -> Printf.printf "%s|failure\n" tag
   | Invalid_argument _ -> Printf.printf "%s|invalid\n" tag);
  match Stream.Json.parse_opt input with
  | Some v -> Printf.printf "%s|opt|%s\n" tag (json_show v)
  | None -> Printf.printf "%s|opt|none\n" tag

let pred_case tag payload =
  Printf.printf "%s|done|%b|resp|%b|cohere|%b|google|%b|default|%b|never|%b\n" tag
    (Stream.done_terminal payload) (Stream.responses_terminal payload)
    (Stream.cohere_terminal payload) (Stream.google_interactions_terminal payload)
    (Stream.default_terminal payload) (Stream.never_terminal payload)

let () =
  (* basic dispatch *)
  parse_case "b01" "data: hello\n\n";
  parse_case "b02" "data: a\n\ndata: b\n\n";
  parse_case "b03" "data: a\ndata: b\ndata: c\n\n";
  parse_case "b04" "data:\n\n";
  parse_case "b05" "data\n\n";
  parse_case "b06" "data: \n\n";
  parse_case "b07" "data:  x\n\n";
  parse_case "b08" "data:x\n\n";
  parse_case "b09" "data: null\n\n";
  parse_case "b10" "data:null\n\n";
  parse_case "b11" "data: nullx\n\n";
  parse_case "b12" "data: : keepalive\n\n";
  parse_case "b13" ": ping\ndata: a\n\n";
  parse_case "b14" ": only comment\n\n";
  parse_case "b15" "retry: 100\ndata: a\n\nid: 7\ndata: b\n\n";
  parse_case "b16" "foo\ndata: a\n\n";
  parse_case "b17" "data : x\n\ndata: y\n\n";
  parse_case "b18" "DATA: x\n\ndata: y\n\n";
  parse_case "b19" "data: a\n\n\n\ndata: b\n\n";
  parse_case "b20" "";
  parse_case "b21" "\n\n\n";
  parse_case "b22" "data: x\n";
  parse_case "b23" "data: x\n\npartial";
  parse_case "b24" "data: x";
  parse_case "b25" "data: a\ndata:\ndata: b\n\n";
  parse_case "b26" "data: a\ndata: null\n\n";
  parse_case "b27" "data: [DONE]\n\n";
  parse_case "b28" ~include_done:true "data: [DONE]\n\n";
  parse_case "b29" "data: [DONE]\n\ndata: x\n\n";
  parse_case "b30" ~include_done:true "data: [DONE]\n\ndata: x\n\n";
  (* events *)
  parse_case "e01" ~events:[ "foo" ] "event: foo\ndata: a\n\n";
  parse_case "e02" ~events:[ "foo" ] "data: a\n\n";
  parse_case "e03" ~events:[ "foo"; "bar" ] "event: bar\ndata: a\n\nevent: baz\ndata: b\n\n";
  parse_case "e04" ~events:[ "foo" ] "event: foo\n\ndata: x\n\n";
  parse_case "e05" ~events:[ "" ] "event\ndata: a\n\n";
  parse_case "e06" ~events:[ "" ] "event:\ndata: a\n\n";
  parse_case "e07" ~events:[ "foo" ] "event: foo\ndata: [DONE]\n\n";
  parse_case "e08" ~events:[ "message" ] "data: [DONE]\n\n";
  parse_case "e09" ~events:[ "message" ] ~include_done:true "data: [DONE]\n\n";
  parse_case "e10" "event: anything\ndata: a\n\n";
  parse_case "e11" ~events:[ "foo" ] "event: foo \ndata: a\n\n";
  parse_case "e12" ~events:[ "foo" ] "event:foo\ndata: a\n\n";
  (* line endings *)
  parse_case "l01" "data: a\r\n\r\n";
  parse_case "l02" "data: a\r\r";
  parse_case "l03" "data: a\r\ndata: b\r\r\n";
  parse_case "l04" "data: a\n\r\ndata: b\n\n";
  parse_case "l05" "data: a\r";
  parse_case "l06" "data: a\r\n";
  (* chunked *)
  feed_chunks "c01" [ "da"; "ta: he"; "llo\n"; "\n" ];
  feed_chunks "c02" [ "data: a\r"; "\n\r\n" ];
  feed_chunks "c03" [ "data: a\r"; "\r" ];
  feed_chunks "c04" [ "data: a\n"; "\n"; "data: b\n\n" ];
  feed_chunks "c05" [ "d"; "a"; "t"; "a"; ":"; " "; "x"; "\n"; "\n" ];
  feed_chunks "c06" [ "data: a\r\n\r"; "\n" ];
  feed_chunks "c07" [ ""; "data: a\n\n"; "" ];
  feed_chunks "c08" [ "data: a"; "\n\n"; "data: b" ];
  (* BOM *)
  feed_chunks "m01" [ "\xef\xbb\xbfdata: a\n\n" ];
  feed_chunks "m02" [ "\xef"; "\xbb\xbfdata: a\n\n" ];
  feed_chunks "m03" [ "\xef\xbb"; "\xbfdata: a\n\n" ];
  feed_chunks "m04" [ "\xef"; "\xbb"; "\xbf"; "data: a\n\n" ];
  feed_chunks "m05" [ "\xef\xbbXdata: a\n\n" ];
  feed_chunks "m06" [ "\xef\xbb" ];
  feed_chunks "m07" [ "\xefdata: a\n\n" ];
  feed_chunks "m08" [ "data: a\n\n\xef\xbb\xbfdata: b\n\n" ];
  feed_chunks "m09" [ "\xef\xbb\xbf\xef\xbb\xbfdata: a\n\n" ];
  (* terminal via feed *)
  term_case "t01" 0 "data: {\"type\":\"response.completed\"}\n\ndata: after\n\n";
  term_case "t02" 0 "data: {\"type\":\"delta\"}\n\ndata: {\"type\":\"error\"}\n\ndata: after\n\n";
  term_case "t03" 1 "data: {\"type\":\"response.completed\"}\n\ndata: after\n\n";
  term_case "t04" 2 "data: [DONE]\n\ndata: after\n\n";
  term_case "t05" 3 "data: {\"type\":\"message-end\"}\n\ndata: after\n\n";
  term_case "t06" 4 "data: {\"type\":\"message-end\"}\n\ndata: after\n\n";
  term_case "t07" 5 "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}\n\ndata: after\n\n";
  term_case "t08" 5 "data: {\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"done\"}}\n\ndata: after\n\n";
  term_case "t09" 0 "data: {\"type\":\"response.failed\"}\n\ndata: after\n\n";
  term_case "t10" 0 "data: not json \"response.completed\"\n\ndata: after\n\n";
  feed_chunks "t11" [ "data: {\"type\":\"error\"}\n\n"; "data: after\n\n" ];
  feed_chunks "t12" ~include_done:true [ "data: [DONE]\n\n"; "data: after\n\n" ];
  (* predicates *)
  pred_case "p01" "[DONE]";
  pred_case "p02" "{\"type\":\"response.completed\"}";
  pred_case "p03" "{\"type\":\"response.incomplete\"}";
  pred_case "p04" "{\"type\":\"error\"}";
  pred_case "p05" "{\"type\":\"delta\",\"note\":\"response.completed\"}";
  pred_case "p06" "{\"type\":\"message-end\"}";
  pred_case "p07" "{\"event_type\":\"interaction.completed\"}";
  pred_case "p08" "{\"event_type\":\"interaction.completed\",\"interaction\":{}}";
  pred_case "p09" "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":\"requires_continuation\"}}";
  pred_case "p10" "{\"event_type\":\"interaction.completed\",\"interaction\":{\"status\":5}}";
  pred_case "p11" "{\"type\":\"response.completed\",\"type\":\"delta\"}";
  pred_case "p12" "{\"type\":\"delta\",\"type\":\"response.completed\"}";
  pred_case "p13" "not json";
  pred_case "p14" "{\"type\":5}";
  pred_case "p15" "{\"type\":\"response.completed\"} trailing";
  pred_case "p16" "[]";
  pred_case "p17" "{\"x\":\"\\\"error\\\"\"}";
  pred_case "p18" "{\"type\":\"errorx\"}";
  pred_case "p19" " { \"type\" : \"error\" } ";
  pred_case "p20" "{\"event_type\":\"interaction.completed\",\"interaction\":\"requires_continuation\"}";
  (* json *)
  json_case "j01" "null";
  json_case "j02" "true";
  json_case "j03" "false";
  json_case "j04" "0";
  json_case "j05" "-0";
  json_case "j06" "123";
  json_case "j07" "-123";
  json_case "j08" "+123";
  json_case "j09" "01";
  json_case "j10" "1.5";
  json_case "j11" "1e3";
  json_case "j12" "1E-3";
  json_case "j13" ".5";
  json_case "j14" "1.";
  json_case "j15" "1e999";
  json_case "j16" "-1e999";
  json_case "j17" "9999999999999999999";
  json_case "j18" "4611686018427387903";
  json_case "j19" "4611686018427387904";
  json_case "j20" "-4611686018427387904";
  json_case "j21" "0x1F";
  json_case "j22" "1_000";
  json_case "j23" "1e";
  json_case "j24" "-";
  json_case "j25" "1.5e+2";
  json_case "j26" "\"hello\"";
  json_case "j27" "\"a\\nb\\t\\\"\\\\\\/\\b\\f\\r\"";
  json_case "j28" "\"\\u0041\\u00e9\\u20ac\"";
  json_case "j29" "\"\\ud83d\\ude00\"";
  json_case "j30" "\"\\ud83d\"";
  json_case "j31" "\"\\ude00\"";
  json_case "j32" "\"\\ud83d\\u0041\"";
  json_case "j33" "\"\\ud83dx\"";
  json_case "j34" "\"\\u1_23\"";
  json_case "j35" "\"\\u00zz\"";
  json_case "j36" "\"\\u041\"";
  json_case "j37" "\"abc";
  json_case "j38" "\"a\\qb\"";
  json_case "j39" "\"a\001b\"";
  json_case "j40" "[]";
  json_case "j41" "[1,2,3]";
  json_case "j42" "[1,]";
  json_case "j43" "[1 2]";
  json_case "j44" "{}";
  json_case "j45" "{\"a\":1,\"b\":[true,null]}";
  json_case "j46" "{1:2}";
  json_case "j47" "{'a':1}";
  json_case "j48" "{\"a\" 1}";
  json_case "j49" "{\"a\":1 \"b\":2}";
  json_case "j50" "{\"a\":}";
  json_case "j51" "tru";
  json_case "j52" "truex";
  json_case "j53" "nul";
  json_case "j54" "  [ 1 , { \"x\" : \"y\" } ]  ";
  json_case "j55" "";
  json_case "j56" "   ";
  json_case "j57" "[[]]";
  json_case "j58" "{\"a\":{\"b\":{\"c\":[1,{\"d\":2}]}}}";
  json_case "j59" "\"\\ud83d\\ud83d\"";
  json_case "j60" "\"\\uD83D\\uDE00\"";
  json_case "j61" "1e-999";
  json_case "j62" "0.1";
  json_case "j63" "3.141592653589793";
  json_case "j64" "[1e2,0.5,-0.0]";
  json_case "j65" "{\"dup\":1,\"dup\":2}";
  (* finish / reuse *)
  (let p = Stream.create () in
   let a = Stream.feed p "data: a\n\n" in
   let b = Stream.feed p "data: partial\n" in
   let f = Stream.finish p in
   let c = Stream.feed p "\xef\xbb\xbfdata: b\n\n" in
   show_payloads "r01" (a @ b @ f @ c);
   Printf.printf "r01|stopped|%b\n" (Stream.stopped p));
  (let p = Stream.create ~include_done:true () in
   let a = Stream.feed p "data: [DONE]\n\n" in
   let f = Stream.finish p in
   let c = Stream.feed p "data: b\n\n" in
   show_payloads "r02" (a @ f @ c);
   Printf.printf "r02|stopped|%b\n" (Stream.stopped p));
  (* compaction equivalence: many lines then more *)
  (let buf = Buffer.create 1024 in
   for i = 0 to 4999 do
     Buffer.add_string buf (Printf.sprintf "data: v%d\n\n" i)
   done;
   Buffer.add_string buf "data: tail\n\n";
   let body = Buffer.contents buf in
   let p = Stream.create () in
   let a = Stream.feed p (String.sub body 0 40000) in
   let b = Stream.feed p (String.sub body 40000 (String.length body - 40000)) in
   let all = a @ b in
   Printf.printf "k01|%d|%s|%s\n" (List.length all) (List.hd all) (List.nth all (List.length all - 1)));
  (* caps *)
  (let big = String.make (64 * 1024 * 1024 + 1) 'x' in
   parse_case "x01" ("data: " ^ big ^ "\n\n"));
  (let line = String.make (40 * 1024 * 1024) 'y' in
   parse_case "x02" ("data: " ^ line ^ "\ndata: " ^ line ^ "\n\n"));
  (let line = String.make (64 * 1024 * 1024 - 6) 'z' in
   parse_case "x03" ("data: " ^ line ^ "\n\n"))
