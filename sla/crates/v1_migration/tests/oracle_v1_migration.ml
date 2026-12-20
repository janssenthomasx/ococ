(* Oracle driver for the v1_migration differential: drives the
   real lib/v1_migration.ml (oracle_src copy) over canonical
   cases mirrored case-for-case by v1_migration_harness.sla.
   argv.(1) is the fixture directory; canonical output replaces
   that path with /cwd. Env cases run in order: OPENCODE_DB
   unset first, then :memory:, then other. *)

let fixture_dir = Sys.argv.(1)

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      let b = Char.code c in
      if c = '"' then Buffer.add_string buf "\\\""
      else if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if b < 32 || b >= 127 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let opt = function None -> "-" | Some s -> esc s
let b2s b = if b then "1" else "0"
let ob = function None -> "-" | Some b -> b2s b
let oi = function None -> "-" | Some n -> string_of_int n
let bits f = Printf.sprintf "%Lu" (Int64.bits_of_float f)
let obits = function None -> "-" | Some f -> bits f

let canon s =
  let n = String.length s and m = String.length fixture_dir in
  let buf = Buffer.create n in
  let rec go i =
    if i >= n then ()
    else if i + m <= n && String.sub s i m = fixture_dir then begin
      Buffer.add_string buf "/cwd";
      go (i + m)
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let line s = print_endline (canon s)

let jshow j = esc (Json.to_string j)
let oj = function None -> "-" | Some j -> jshow j

let parse s =
  match Json.parse s with Ok v -> v | Error _ -> Json.Null

module V = V1_migration

(* ---------- A: direct helpers ---------- *)

let () =
  line ("A1.req " ^ jshow (V.status_to_json V.Required));
  line ("A1.comp " ^ jshow (V.status_to_json V.Completed));
  line
    ("A1.run0 "
    ^ jshow
        (V.status_to_json
           (V.Running { label = "L"; numerator = None; denominator = None })));
  line
    ("A1.run1 "
    ^ jshow
        (V.status_to_json
           (V.Running { label = "L\"x"; numerator = Some 3; denominator = None })));
  line
    ("A1.run2 "
    ^ jshow
        (V.status_to_json
           (V.Running
              { label = ""; numerator = Some (-1); denominator = Some 0 })));
  line ("A1.err " ^ jshow (V.status_to_json (V.Error "boom\n\"x\"")))

let float_cases =
  [
    0.0;
    -0.0;
    1.0;
    -1.5;
    0.1;
    1e15;
    9007199254740991.0;
    9007199254740992.0;
    1e21;
    1e-7;
    5e-324;
    1.7976931348623157e308;
    infinity;
    neg_infinity;
    (* nan pinned by bits: bare [nan] payload differs by OCaml
       version (4.14.1: 0x7ff0000000000001, 5.3.0: 0x7ff8000000000001);
       pin to the 4.14.1 payload so the probe is platform-stable *)
    Int64.float_of_bits 0x7ff0000000000001L;
    123456789.123456789;
    2.675;
    1e20;
    0.0001;
    0.00001;
    0.30000000000000004;
    3.141592653589793;
    1e-5;
    123456789012345678.0;
    2.5e-10;
  ]

let () =
  List.iteri
    (fun i f ->
      line
        (Printf.sprintf "A2.%d %s -> %s" i (bits f)
           (jshow (V.json_float f))))
    float_cases;
  (* negative nan via bits *)
  let nnan = Int64.float_of_bits 0xfff8000000000000L in
  line
    (Printf.sprintf "A2.nan %s -> %s" (bits nnan) (jshow (V.json_float nnan)))

let () =
  let values =
    [
      "1e2";
      "1.5";
      "-0";
      "9007199254740993";
      "9007199254740991";
      "-9007199254740992";
      "1e999";
      "1e-999";
      "5e-324";
      "2.675";
      "0.30000000000000004";
      "123456789.123456789";
      "1E+5";
      "0";
      "-1";
      "3.0";
      "1e21";
      "0.1";
      "2.5e-10";
      "1.7976931348623157e308";
      "1.8e308";
      "4.9e-324";
      "2.4e-324";
      "1e-323";
    ]
  in
  List.iteri
    (fun i raw ->
      let v = Json.Number raw in
      line
        (Printf.sprintf "A3.%d %s f=%s i=%s" i (esc raw)
           (obits (Json.as_float v))
           (oi (Json.as_int v))))
    values;
  let obj = parse "{\"a\":1.5,\"b\":true,\"c\":\"x\",\"d\":-3,\"e\":null}" in
  line
    (Printf.sprintf "A3.obj fs=%s fb=%s ff=%s fi=%s nn=%s" (opt (V.fstring "c" obj))
       (ob (V.fbool "b" obj))
       (obits (V.ffloat "a" obj))
       (oi (V.fint "d" obj))
       (oi (V.nonneg_int "d" obj)));
  line
    (Printf.sprintf "A3.miss fs=%s fb=%s ff=%s fi=%s" (opt (V.fstring "z" obj))
       (ob (V.fbool "z" obj))
       (obits (V.ffloat "z" obj))
       (oi (V.fint "z" obj)));
  let arr = parse "[1,2]" in
  line
    (Printf.sprintf "A3.arr fs=%s isobj=%s" (opt (V.fstring "a" arr))
       (b2s (V.is_object arr)));
  line (Printf.sprintf "A3.isobj2 %s" (b2s (V.is_object obj)))

let () =
  let cases =
    [
      "";
      "abc";
      "%41%42";
      "%4";
      "%";
      "%%41";
      "%zz";
      "%2G";
      "a%20b";
      "%e2%9c%93";
      "%FF";
      "%ff";
      "100%";
      "%4a%4A";
      "a+b";
      "%25";
      "%252";
    ]
  in
  List.iteri
    (fun i s ->
      line (Printf.sprintf "A4.%d %s -> %s" i (esc s) (esc (V.percent_decode s))))
    cases

let () =
  let sources = [ ""; "a"; "msg_1234567890abcdef"; "x"; "msg_aaaaaaaaaaaaaaaaaaaa" ] in
  List.iteri
    (fun i source ->
      let used = ref [] in
      let id = V.synthetic_id source used in
      line (Printf.sprintf "A5.%d %s -> %s" i (esc source) (esc id));
      let id2 = V.synthetic_id source used in
      line (Printf.sprintf "A5.%d.salt %s" i (esc id2)))
    sources;
  line (Printf.sprintf "A5.sw %s %s %s" (b2s (V.starts_with "ab" "abc"))
          (b2s (V.starts_with "abc" "ab")) (b2s (V.starts_with "" "ab")))

let () =
  let cases =
    [
      "{\"name\":\"MessageOutputLengthError\",\"data\":{}}";
      "{\"name\":\"MessageOutputLengthError\"}";
      "{\"name\":\"MessageOutputLengthError\",\"data\":[]}";
      "{\"name\":\"ProviderAuthError\",\"data\":{\"providerID\":\"p\",\"message\":\"m\"}}";
      "{\"name\":\"ProviderAuthError\",\"data\":{\"providerID\":\"p\"}}";
      "{\"name\":\"ProviderAuthError\",\"data\":{\"message\":\"m\"}}";
      "{\"name\":\"MessageAbortedError\",\"data\":{\"message\":\"m\"}}";
      "{\"name\":\"ContextOverflowError\",\"data\":{}}";
      "{\"name\":\"ContentFilterError\",\"data\":{\"message\":3}}";
      "{\"name\":\"UnknownError\",\"data\":{\"message\":\"m\"}}";
      "{\"name\":\"StructuredOutputError\",\"data\":{\"message\":\"m\",\"retries\":2}}";
      "{\"name\":\"StructuredOutputError\",\"data\":{\"message\":\"m\",\"retries\":-1}}";
      "{\"name\":\"StructuredOutputError\",\"data\":{\"message\":\"m\",\"retries\":1.5}}";
      "{\"name\":\"StructuredOutputError\",\"data\":{\"message\":\"m\",\"retries\":1e2}}";
      "{\"name\":\"APIError\",\"data\":{\"message\":\"m\",\"isRetryable\":false}}";
      "{\"name\":\"APIError\",\"data\":{\"message\":\"m\",\"isRetryable\":\"yes\"}}";
      "{\"name\":\"Nope\",\"data\":{\"message\":\"m\"}}";
      "{\"data\":{\"message\":\"m\"}}";
      "{\"name\":3,\"data\":{}}";
      "[]";
      "\"str\"";
      "null";
    ]
  in
  List.iteri
    (fun i s ->
      line
        (Printf.sprintf "A6.%d %s" i
           (match V.decode_error (parse s) with
            | Some v -> jshow v
            | None -> "-")))
    cases

let () =
  let cases =
    [
      "{\"type\":\"text\",\"text\":\"hi\"}";
      "{\"type\":\"text\"}";
      "{\"type\":\"text\",\"text\":\"hi\",\"metadata\":{}}";
      "{\"type\":\"text\",\"text\":\"hi\",\"metadata\":[]}";
      "{\"type\":\"reasoning\",\"text\":\"r\",\"time\":{\"start\":5}}";
      "{\"type\":\"reasoning\",\"text\":\"r\",\"time\":{\"start\":-1}}";
      "{\"type\":\"reasoning\",\"text\":\"r\"}";
      "{\"type\":\"file\",\"mime\":\"image/png\",\"url\":\"data:,x\"}";
      "{\"type\":\"file\",\"mime\":\"image/png\"}";
      "{\"type\":\"agent\",\"name\":\"a\"}";
      "{\"type\":\"agent\"}";
      "{\"type\":\"compaction\",\"auto\":true}";
      "{\"type\":\"compaction\",\"auto\":\"x\"}";
      "{\"type\":\"subtask\",\"prompt\":\"p\",\"description\":\"d\",\"agent\":\"a\"}";
      "{\"type\":\"subtask\",\"prompt\":\"p\",\"agent\":\"a\"}";
      "{\"type\":\"retry\",\"attempt\":1,\"error\":{\"name\":\"UnknownError\",\"data\":{\"message\":\"m\"}},\"time\":{\"created\":3}}";
      "{\"type\":\"retry\",\"attempt\":-1,\"error\":{\"name\":\"UnknownError\",\"data\":{\"message\":\"m\"}},\"time\":{\"created\":3}}";
      "{\"type\":\"retry\",\"attempt\":1,\"error\":{\"name\":\"Nope\",\"data\":{}},\"time\":{\"created\":3}}";
      "{\"type\":\"step-start\"}";
      "{\"type\":\"step-start\",\"snapshot\":\"s\"}";
      "{\"type\":\"step-finish\",\"reason\":\"stop\",\"cost\":1.5,\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}}}";
      "{\"type\":\"step-finish\",\"reason\":\"stop\",\"cost\":1.5,\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4}}}";
      "{\"type\":\"snapshot\",\"snapshot\":\"abc\"}";
      "{\"type\":\"patch\",\"hash\":\"h\",\"files\":[\"a\",\"b\"]}";
      "{\"type\":\"patch\",\"hash\":\"h\",\"files\":[\"a\",3]}";
      "{\"type\":\"patch\",\"hash\":\"h\",\"files\":\"a\"}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"pending\",\"raw\":\"r\",\"input\":{}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"pending\",\"input\":{}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"running\",\"input\":{},\"time\":{\"start\":1}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":1,\"end\":2}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":[],\"time\":{\"start\":1,\"end\":2}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":\"e\",\"time\":{\"start\":1,\"end\":2}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":\"e\",\"time\":{\"start\":1}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"weird\",\"input\":{}}}";
      "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"pending\",\"raw\":\"r\",\"input\":[]}}";
      "{\"type\":\"tool\",\"tool\":\"bash\",\"state\":{\"status\":\"pending\",\"raw\":\"r\",\"input\":{}}}";
      "{\"type\":\"unknown\"}";
      "{\"text\":\"hi\"}";
      "{\"type\":42,\"text\":\"hi\"}";
    ]
  in
  List.iteri
    (fun i s -> line (Printf.sprintf "A7.%d %s" i (b2s (V.valid_part (parse s)))))
    cases

let () =
  let cases =
    [
      "{\"mime\":\"text/plain\",\"url\":\"https://x/y\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,SGVsbG8=\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,SGVsbG8\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,!!bad!!\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,Q\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,QQ\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,QQ==\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain;base64,S G V s\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain,Hello%20World\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:,a%2fb\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:text/plain\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:\"}";
      "{\"url\":\"data:,x\"}";
      "{\"mime\":\"image/png\",\"url\":\"data:image/png;base64,iVBORw0KGgo=\",\"filename\":\"a.png\",\"source\":{\"type\":\"resource\",\"uri\":\"file:///a.png\",\"text\":{\"value\":\"@a.png\",\"start\":2,\"end\":8}}}";
      "{\"mime\":\"image/png\",\"url\":\"data:,x\",\"source\":{\"type\":\"file\",\"uri\":\"file:///a\"}}";
      "{\"mime\":\"image/png\",\"url\":\"data:,x\",\"source\":{\"type\":\"resource\"}}";
      "{\"mime\":\"image/png\",\"url\":\"data:,x\",\"source\":{\"text\":{\"value\":\"v\",\"start\":\"s\",\"end\":3}}}";
      "{\"mime\":\"image/png\",\"url\":\"data:,x\",\"source\":{\"text\":{\"value\":\"v\",\"start\":1.5,\"end\":3}}}";
      "{\"mime\":\"text/plain\",\"url\":\"data:;base64,AAEC\"}";
      "{\"mime\":\"text/plain\",\"url\":\"data:x;base64;charset=utf-8,SGVsbG8=\"}";
    ]
  in
  List.iteri
    (fun i s ->
      let part = parse s in
      let migrated = V.migrate_file part in
      line
        (Printf.sprintf "A8.%d files=%s unavail=%s" i
           (esc (String.concat "," (List.map Json.to_string migrated)))
           (esc (V.unavailable_file part))))
    cases;
  let unavail_cases =
    [
      "{\"mime\":\"m\",\"url\":\"u\",\"filename\":\"f.txt\"}";
      "{\"mime\":\"m\",\"url\":\"u\",\"source\":{\"type\":\"resource\",\"uri\":\"file:///x\"}}";
      "{\"url\":\"u\"}";
      "{}";
    ]
  in
  List.iteri
    (fun i s ->
      line (Printf.sprintf "A8u.%d %s" i (esc (V.unavailable_file (parse s)))))
    unavail_cases

let () =
  let names =
    [
      "ProviderAuthError";
      "ContentFilterError";
      "ContextOverflowError";
      "StructuredOutputError";
      "MessageOutputLengthError";
      "MessageAbortedError";
      "APIError";
      "UnknownError";
      "Other";
      "";
    ]
  in
  List.iteri
    (fun i name ->
      let with_msg =
        Json.Object
          [
            ("name", Json.String name);
            ("data", Json.Object [ ("message", Json.String "msg!") ]);
          ]
      in
      let without_msg =
        Json.Object [ ("name", Json.String name); ("data", Json.Object []) ]
      in
      line
        (Printf.sprintf "A9.%d %s | %s" i (jshow (V.migrate_error with_msg))
           (jshow (V.migrate_error without_msg))))
    names;
  line (Printf.sprintf "A9.bare %s" (jshow (V.migrate_error Json.Null)));
  let finishes =
    [ None; Some "stop"; Some "length"; Some "tool-calls"; Some "content-filter"; Some "error"; Some "unknown"; Some "bogus"; Some "" ]
  in
  List.iteri
    (fun i f ->
      line (Printf.sprintf "A9f.%d %s" i (opt (V.normalize_finish f))))
    finishes

let () =
  let cases =
    [
      "{\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{\"cmd\":\"ls\"},\"output\":\"out\",\"metadata\":{\"k\":1},\"time\":{\"start\":10,\"end\":20}}}";
      "{\"callID\":\"c1\",\"tool\":\"bash\",\"metadata\":{\"native\":true},\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"out\",\"time\":{\"start\":10,\"end\":20,\"compacted\":5}}}";
      "{\"callID\":\"c1\",\"tool\":\"read\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"attachments\":[{\"url\":\"data:,x\",\"mime\":\"text/plain\",\"filename\":\"a.txt\"},{\"url\":\"u2\",\"mime\":\"m2\"},{\"mime\":\"m3\"}],\"time\":{\"start\":1,\"end\":2}}}";
      "{\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"attachments\":\"nope\",\"time\":{}}}";
      "{\"callID\":\"c2\",\"tool\":\"edit\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":\"bad\",\"metadata\":{\"output\":\"partial\"},\"time\":{\"start\":3,\"end\":4}}}";
      "{\"callID\":\"c2\",\"tool\":\"edit\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":\"bad\",\"time\":{\"start\":3,\"end\":4}}}";
      "{\"callID\":\"c2\",\"tool\":\"edit\",\"state\":{\"status\":\"error\",\"input\":{},\"error\":\"bad\",\"metadata\":{},\"time\":{}}}";
      "{\"callID\":\"c3\",\"tool\":\"write\",\"state\":{\"status\":\"running\",\"input\":{},\"metadata\":{\"m\":2},\"time\":{\"start\":7}}}";
      "{\"callID\":\"c3\",\"tool\":\"write\",\"state\":{\"status\":\"running\",\"input\":{},\"time\":{}}}";
      "{\"callID\":\"c4\",\"tool\":\"task\",\"state\":{\"status\":\"pending\",\"input\":{},\"raw\":\"r\"}}";
      "{\"callID\":\"c5\",\"tool\":\"skill\",\"state\":{\"status\":\"weird\",\"input\":{}}}";
      "{\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"time\":{\"start\":1,\"end\":2}}}";
      "{}";
      "{\"callID\":\"c6\",\"tool\":\"bash\"}";
    ]
  in
  List.iteri
    (fun i s ->
      line
        (Printf.sprintf "A10.%d %s" i
           (jshow (V.migrate_tool (parse s) 999))))
    cases

let mk_projected id type_ data : V.projected =
  {
    id;
    session_id = "ses";
    type_;
    seq = 0;
    time_created = 100;
    time_updated = 100;
    data;
  }

let assistant_with_tools names =
  mk_projected "a1" "assistant"
    (Json.Object
       [
         ( "content",
           Json.Array
             (List.map
                (fun name ->
                  Json.Object
                    [ ("type", Json.String "tool"); ("name", Json.String name) ])
                names) );
       ])

let () =
  let cases : (string * V.projected list) list =
    [
      ("empty", []);
      ("none", [ assistant_with_tools [ "read" ] ]);
      ("bash", [ assistant_with_tools [ "bash" ] ]);
      ("rename2", [ assistant_with_tools [ "task"; "bash" ] ]);
      ("rename3", [ assistant_with_tools [ "apply_patch"; "bash"; "task" ] ]);
      ("taskonly", [ assistant_with_tools [ "task" ] ]);
      ("path1", [ assistant_with_tools [ "edit" ] ]);
      ("path3", [ assistant_with_tools [ "write"; "read"; "edit" ] ]);
      ("skill", [ assistant_with_tools [ "skill" ] ]);
      ("removed", [ assistant_with_tools [ "todowrite" ] ]);
      ( "all",
        [ assistant_with_tools [ "bash"; "read"; "skill"; "todowrite"; "task" ] ]
      );
      ( "dup",
        [ assistant_with_tools [ "bash"; "bash"; "read"; "read" ] ] );
      ( "before-compaction",
        [
          assistant_with_tools [ "bash" ];
          mk_projected "c1" "compaction" (Json.Object []);
          assistant_with_tools [ "read" ];
        ] );
      ( "after-compaction",
        [
          mk_projected "c1" "compaction" (Json.Object []);
          assistant_with_tools [ "bash" ];
        ] );
      ( "user-tools-ignored",
        [
          mk_projected "u1" "user"
            (Json.Object
               [
                 ( "content",
                   Json.Array
                     [
                       Json.Object
                         [
                           ("type", Json.String "tool");
                           ("name", Json.String "bash");
                         ];
                     ] );
               ]);
        ] );
      ( "no-content",
        [ mk_projected "a1" "assistant" (Json.Object []) ] );
      ( "content-not-array",
        [
          mk_projected "a1" "assistant"
            (Json.Object [ ("content", Json.String "x") ]);
        ] );
      ( "tool-no-name",
        [
          mk_projected "a1" "assistant"
            (Json.Object
               [
                 ( "content",
                   Json.Array
                     [ Json.Object [ ("type", Json.String "tool") ] ] );
               ]);
        ] );
      ( "two-compactions",
        [
          assistant_with_tools [ "bash" ];
          mk_projected "c1" "compaction" (Json.Object []);
          assistant_with_tools [ "task" ];
          mk_projected "c2" "compaction" (Json.Object []);
          assistant_with_tools [ "skill" ];
        ] );
    ]
  in
  List.iteri
    (fun i (name, messages) ->
      line
        (Printf.sprintf "A11.%d %s %s" i name
           (opt (V.legacy_tool_notice messages))))
    cases

let () =
  let cases =
    [
      "0x10";
      "0o17";
      "0b101";
      "1_000";
      "0x_1";
      "1__2";
      "_1";
      "1_";
      "+5";
      "-0";
      " 5";
      "5 ";
      "4611686018427387903";
      "4611686018427387904";
      "-4611686018427387904";
      "-4611686018427387905";
      "0XFF";
      "08";
      "0b2";
      "";
      "-";
      "0x";
      "0o8";
      "99999999999999999999999999";
      "0b_101";
      "0o_7";
      "+0x1f";
      "-0b11";
    ]
  in
  List.iteri
    (fun i s ->
      line
        (Printf.sprintf "A12.%d %s %s" i (esc s)
           (oi (V.int_of_row (Some [ Some s ])))))
    cases;
  line (Printf.sprintf "A12.none %s" (oi (V.int_of_row None)));
  line (Printf.sprintf "A12.empty %s" (oi (V.int_of_row (Some []))));
  line (Printf.sprintf "A12.two %s" (oi (V.int_of_row (Some [ Some "1"; Some "2" ]))));
  line (Printf.sprintf "A12.null %s" (oi (V.int_of_row (Some [ None ]))))

(* ---------- C: transform_session ---------- *)

let sm id tc tu data : V.source_message =
  { id; session_id = "ses1"; time_created = tc; time_updated = tu; data }

let sp pid mid tc tu data : V.source_part =
  {
    part_id = pid;
    message_id = mid;
    part_session_id = "ses1";
    part_time_created = tc;
    part_time_updated = tu;
    part_data = data;
  }

let user_json ?(variant = None) agent provider model created =
  Printf.sprintf
    "{\"role\":\"user\",\"time\":{\"created\":%s},\"agent\":%s,\"model\":{\"providerID\":%s,\"modelID\":%s%s}}"
    created (esc agent) (esc provider) (esc model)
    (match variant with
     | Some v -> ",\"variant\":" ^ esc v
     | None -> "")

let assistant_json ?(summary = None) ?(finish = None) ?(error = None)
    ?(completed = None) ?(variant = None) parent model provider agent cost
    tokens =
  Printf.sprintf
    "{\"role\":\"assistant\",\"time\":{\"created\":100%s},\"parentID\":%s,\"modelID\":%s,\"providerID\":%s,\"mode\":\"primary\",\"agent\":%s,\"path\":{\"cwd\":\"/w\",\"root\":\"/w\"},\"cost\":%s,\"tokens\":%s%s%s%s%s}"
    (match completed with
     | Some c -> ",\"completed\":" ^ c
     | None -> "")
    (esc parent) (esc model) (esc provider) (esc agent) cost tokens
    (match summary with
     | Some s -> ",\"summary\":" ^ s
     | None -> "")
    (match finish with
     | Some f -> ",\"finish\":" ^ esc f
     | None -> "")
    (match error with
     | Some e -> ",\"error\":" ^ e
     | None -> "")
    (match variant with
     | Some v -> ",\"variant\":" ^ esc v
     | None -> "")

let tokens_json i o r cr cw =
  Printf.sprintf
    "{\"input\":%s,\"output\":%s,\"reasoning\":%s,\"cache\":{\"read\":%s,\"write\":%s}}"
    i o r cr cw

let print_transform tag (session : V.session_row) messages parts =
  let result = V.transform_session ~session ~messages ~parts in
  List.iter
    (fun (m : V.projected) ->
      line
        (Printf.sprintf "%s.msg %s %s %d %d %d %s" tag (esc m.id) m.type_ m.seq
           m.time_created m.time_updated (jshow m.data)))
    result.messages;
  let s = result.session in
  line
    (Printf.sprintf
       "%s.session agent=%s model=%s cost=%s in=%s out=%s reas=%s cr=%s cw=%s"
       tag (opt s.agent) (oj s.model) (bits s.cost) (bits s.tokens_input)
       (bits s.tokens_output) (bits s.tokens_reasoning)
       (bits s.tokens_cache_read) (bits s.tokens_cache_write));
  line (Printf.sprintf "%s.wm %d" tag result.watermark);
  List.iter
    (fun (w : V.warning) ->
      line
        (Printf.sprintf "%s.warn %s %s %s %s %s" tag w.reason (esc w.session_id)
           (opt w.message_id) (opt w.part_id) (opt w.observed_type)))
    result.warnings

let ses_none : V.session_row = { id = "ses1"; agent = None; model = None }

let () =
  print_transform "C1" ses_none [] [];
  (* C2 basic user *)
  print_transform "C2" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [ sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hello\"}" ];
  (* C3 user variants *)
  print_transform "C3a" ses_none
    [ sm "msg_u1" 10 11 (user_json ~variant:(Some "fast") "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"ignored\",\"ignored\":true}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"kept\"}";
      sp "prt3" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"synth\",\"synthetic\":true}";
    ];
  print_transform "C3b" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"only synth\",\"synthetic\":true}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"more\",\"synthetic\":true}";
    ];
  print_transform "C3c" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"subtask\",\"prompt\":\"p\",\"description\":\"d\",\"agent\":\"a\"}";
    ];
  print_transform "C3d" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"subtask\",\"prompt\":\"p\",\"description\":\"d\",\"agent\":\"a\"}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}";
    ];
  print_transform "C3e" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"synth\",\"synthetic\":true}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"file\",\"mime\":\"text/plain\",\"url\":\"data:,x\"}";
    ];
  (* C4 files + agents *)
  print_transform "C4" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"see files\"}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"file\",\"mime\":\"image/png\",\"url\":\"data:image/png;base64,iVBORw0KGgo=\",\"filename\":\"a.png\",\"source\":{\"type\":\"resource\",\"uri\":\"file:///a.png\",\"text\":{\"value\":\"@a.png\",\"start\":2,\"end\":8}}}";
      sp "prt3" "msg_u1" 10 10 "{\"type\":\"file\",\"mime\":\"text/plain\",\"url\":\"https://example.com/f.txt\"}";
      sp "prt4" "msg_u1" 10 10 "{\"type\":\"agent\",\"name\":\"explore\",\"source\":{\"value\":\"@explore\",\"start\":0,\"end\":8}}";
      sp "prt5" "msg_u1" 10 10 "{\"type\":\"agent\",\"name\":\"plan\"}";
      sp "prt6" "msg_u1" 10 10 "{\"type\":\"file\",\"mime\":\"text/plain\",\"url\":\"data:,plain%20text\"}";
    ];
  (* C5 compaction *)
  let summary_assistant completed error =
    assistant_json ~summary:(Some "true") ~completed ~error "msg_u2" "mod1"
      "prov" "build" "0.5" (tokens_json "10" "5" "1" "2" "3")
  in
  print_transform "C5a" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_a1" 20 21
        (assistant_json "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "1" "2" "3" "4" "5"));
      sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30");
      sm "msg_a2" 40 45 (summary_assistant (Some "44") None);
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"first question\"}";
      sp "prt2" "msg_a1" 20 20 "{\"type\":\"text\",\"text\":\"first answer\"}";
      sp "prt3" "msg_a1" 20 20 "{\"type\":\"reasoning\",\"text\":\"thinking\",\"time\":{\"start\":20,\"end\":21}}";
      sp "prt4" "msg_a1" 20 20 "{\"type\":\"reasoning\",\"text\":\"\",\"time\":{\"start\":20}}";
      sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":true,\"tail_start_id\":\"msg_u1\"}";
      sp "prt6" "msg_a2" 40 40 "{\"type\":\"text\",\"text\":\"summary text\"}";
    ];
  print_transform "C5b" ses_none
    [
      sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30");
      sm "msg_a2" 40 45 (summary_assistant (Some "44") None);
    ]
    [
      sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":false}";
      sp "prt6" "msg_a2" 40 40 "{\"type\":\"text\",\"text\":\"manual summary\"}";
    ];
  print_transform "C5c" ses_none
    [
      sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30");
      sm "msg_a2" 40 45
        (summary_assistant (Some "44")
           (Some "{\"name\":\"UnknownError\",\"data\":{\"message\":\"x\"}}"));
    ]
    [
      sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":true}";
      sp "prt6" "msg_a2" 40 40 "{\"type\":\"text\",\"text\":\"summary\"}";
    ];
  print_transform "C5d" ses_none
    [
      sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30");
      sm "msg_a2" 40 45 (summary_assistant None None);
    ]
    [
      sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":true}";
      sp "prt6" "msg_a2" 40 40 "{\"type\":\"text\",\"text\":\"summary\"}";
    ];
  print_transform "C5e" ses_none
    [ sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30") ]
    [ sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":true}" ];
  print_transform "C5f" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_u2" 30 35 (user_json "build" "prov" "mod1" "30");
      sm "msg_a2" 40 45 (summary_assistant (Some "44") None);
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"q\"}";
      sp "prt5" "msg_u2" 30 30 "{\"type\":\"compaction\",\"auto\":true,\"tail_start_id\":\"msg_missing\"}";
      sp "prt6" "msg_a2" 40 40 "{\"type\":\"text\",\"text\":\"summary\"}";
    ];
  (* C6 assistant rich *)
  print_transform "C6" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_a1" 20 25
        (assistant_json ~finish:(Some "bogus") ~completed:(Some "24")
           ~variant:(Some "fast")
           ~error:(Some "{\"name\":\"APIError\",\"data\":{\"message\":\"rate\",\"isRetryable\":true}}")
           "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "0.1" "2.675" "5e-324" "1e21" "123456789.123456789"));
      sm "msg_a2" 30 35
        (assistant_json ~finish:(Some "stop") "msg_u1" "mod1" "prov" "build"
           "0.2" (tokens_json "0.2" "1" "1" "1" "1"));
    ]
    [
      sp "prt01" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"q\"}";
      sp "prt02" "msg_a1" 20 20 "{\"type\":\"step-start\",\"snapshot\":\"snap-start\"}";
      sp "prt03" "msg_a1" 20 20 "{\"type\":\"reasoning\",\"text\":\"r1\",\"metadata\":{\"sig\":\"x\"},\"time\":{\"start\":20,\"end\":22}}";
      sp "prt04" "msg_a1" 20 20 "{\"type\":\"text\",\"text\":\"answer\",\"metadata\":{\"m\":1}}";
      sp "prt05" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"done\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":21,\"end\":22}}}";
      sp "prt06" "msg_a1" 20 20 "{\"type\":\"patch\",\"hash\":\"hash1\",\"files\":[\"a.txt\",\"b.txt\",\"a.txt\"]}";
      sp "prt07" "msg_a1" 20 20 "{\"type\":\"step-finish\",\"reason\":\"stop\",\"snapshot\":\"snap-end\",\"cost\":0.1,\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}}}";
      sp "prt08" "msg_a2" 30 30 "{\"type\":\"text\",\"text\":\"second\"}";
      sp "prt09" "msg_a2" 30 30 "{\"type\":\"snapshot\",\"snapshot\":\"snap-only\"}";
      sp "prt10" "msg_a2" 30 30 "{\"type\":\"step-finish\",\"reason\":\"stop\",\"cost\":0.2,\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":3,\"cache\":{\"read\":4,\"write\":5}}}";
    ];
  (* C7 warnings *)
  print_transform "C7" ses_none
    [
      sm "msg_bad1" 10 10 "not json";
      sm "msg_bad2" 11 11 "[1,2]";
      sm "msg_bad3" 12 12 "{\"role\":\"system\"}";
      sm "msg_u1" 13 13 (user_json "build" "prov" "mod1" "13");
    ]
    [
      sp "prt1" "msg_ghost" 10 10 "{\"type\":\"text\",\"text\":\"orphan\"}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":42}";
      sp "prt3" "msg_u1" 10 10 "{\"type\":true}";
      sp "prt4" "msg_u1" 10 10 "{\"type\":null}";
      sp "prt5" "msg_u1" 10 10 "{\"type\":[1]}";
      sp "prt6" "msg_u1" 10 10 "{\"type\":{\"x\":1}}";
      sp "prt7" "msg_u1" 10 10 "{\"text\":\"no type\"}";
      sp "prt8" "msg_u1" 10 10 "broken";
      sp "prt9" "msg_bad1" 10 10 "{\"type\":\"text\",\"text\":\"for bad msg\"}";
      sp "prta" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"kept\"}";
    ];
  (* C8 ordering *)
  print_transform "C8" ses_none
    [
      sm "msg_b" 20 20 (user_json "build" "prov" "mod1" "20");
      sm "msg_a" 20 20 (user_json "build" "prov" "mod1" "20");
      sm "msg_c" 10 10 (user_json "build" "prov" "mod1" "10");
    ]
    [
      sp "prt2" "msg_a" 20 20 "{\"type\":\"text\",\"text\":\"a-second\"}";
      sp "prt10" "msg_a" 20 20 "{\"type\":\"text\",\"text\":\"a-first\"}";
      sp "prt1" "msg_b" 20 20 "{\"type\":\"text\",\"text\":\"b text\"}";
      sp "prt0" "msg_c" 10 10 "{\"type\":\"text\",\"text\":\"c text\"}";
    ];
  (* C9 legacy notice via transform *)
  print_transform "C9" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_a1" 20 25
        (assistant_json "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "1" "1" "1" "1" "1"));
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"q\"}";
      sp "prt2" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"bash\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":20,\"end\":21}}}";
      sp "prt3" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c2\",\"tool\":\"read\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":20,\"end\":21}}}";
      sp "prt4" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c3\",\"tool\":\"skill\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":20,\"end\":21}}}";
      sp "prt5" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c4\",\"tool\":\"todowrite\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":20,\"end\":21}}}";
    ];
  (* C10 session preset + latest user rules *)
  print_transform "C10a"
    {
      id = "ses1";
      agent = Some "preset";
      model = Some (parse "{\"id\":\"pm\",\"providerID\":\"pp\"}");
    }
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10") ]
    [ sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}" ];
  print_transform "C10b" ses_none
    [
      sm "msg_u1" 10 11 (user_json "first" "prov" "mod1" "10");
      sm "msg_u2" 20 21 (user_json "second" "prov2" "mod2" "20");
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}";
      sp "prt2" "msg_u2" 20 20 "{\"type\":\"compaction\",\"auto\":true}";
    ];
  (* C11 duplicate keys *)
  print_transform "C11" ses_none
    [
      sm "msg_u1" 10 11
        "{\"role\":\"assistant\",\"role\":\"user\",\"time\":{\"created\":10},\"agent\":\"build\",\"model\":{\"providerID\":\"prov\",\"modelID\":\"mod1\"}}";
    ]
    [ sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}" ];
  (* C12 subtask suppression *)
  print_transform "C12" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_a1" 20 25
        (assistant_json "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "1" "1" "1" "1" "1"));
      sm "msg_a2" 30 35
        (assistant_json "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "1" "1" "1" "1" "1"));
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"subtask\",\"prompt\":\"p\",\"description\":\"d\",\"agent\":\"a\"}";
      sp "prt2" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"with text\"}";
      sp "prt3" "msg_a1" 20 20 "{\"type\":\"tool\",\"callID\":\"c1\",\"tool\":\"task\",\"state\":{\"status\":\"completed\",\"input\":{},\"output\":\"o\",\"title\":\"t\",\"metadata\":{},\"time\":{\"start\":20,\"end\":21}}}";
      sp "prt4" "msg_a2" 30 30 "{\"type\":\"text\",\"text\":\"kept assistant\"}";
    ];
  (* C13 synthetic id collision: same message id twice *)
  print_transform "C13" ses_none
    [
      sm "u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "u1" 20 21 (user_json "build" "prov" "mod1" "20");
    ]
    [
      sp "prt1" "u1" 10 10 "{\"type\":\"text\",\"text\":\"first\"}";
      sp "prt2" "u1" 10 10 "{\"type\":\"text\",\"text\":\"synth\",\"synthetic\":true}";
    ];
  (* C14 float edges *)
  print_transform "C14a" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "1e999") ]
    [ sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}" ];
  print_transform "C14b" ses_none
    [ sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "-0") ]
    [ sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}" ];
  print_transform "C14c" ses_none
    [
      sm "msg_u1" 10 11 (user_json "build" "prov" "mod1" "10");
      sm "msg_a1" 20 25
        (assistant_json "msg_u1" "mod1" "prov" "build" "1e999"
           (tokens_json "1e-999" "5e-324" "0" "0" "0"));
    ]
    [
      sp "prt1" "msg_u1" 10 10 "{\"type\":\"text\",\"text\":\"hi\"}";
      sp "prt2" "msg_a1" 20 20 "{\"type\":\"text\",\"text\":\"a\"}";
    ];
  print_transform "C14d" ses_none
    [
      sm "msg_a1" 20 25
        "{\"role\":\"assistant\",\"time\":{\"created\":9007199254740992},\"parentID\":\"msg_u1\",\"modelID\":\"m\",\"providerID\":\"p\",\"mode\":\"primary\",\"agent\":\"a\",\"path\":{\"cwd\":\"/\",\"root\":\"/\"},\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}}}";
      sm "msg_a2" 30 35
        "{\"role\":\"assistant\",\"time\":{\"created\":9007199254740991},\"parentID\":\"msg_u1\",\"modelID\":\"m\",\"providerID\":\"p\",\"mode\":\"primary\",\"agent\":\"a\",\"path\":{\"cwd\":\"/\",\"root\":\"/\"},\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}}}";
    ]
    [
      sp "prt1" "msg_a2" 30 30 "{\"type\":\"text\",\"text\":\"ok\"}";
    ];
  (* C15 decode edges *)
  print_transform "C15" ses_none
    [
      sm "msg_u1" 10 11 "{\"role\":\"user\",\"time\":{\"created\":-1},\"agent\":\"a\",\"model\":{\"providerID\":\"p\",\"modelID\":\"m\"}}";
      sm "msg_u2" 12 12 "{\"role\":\"user\",\"time\":{\"created\":1.5},\"agent\":\"a\",\"model\":{\"providerID\":\"p\",\"modelID\":\"m\"}}";
      sm "msg_a1" 13 13 "{\"role\":\"assistant\",\"time\":{\"created\":100},\"parentID\":\"xyz\",\"modelID\":\"m\",\"providerID\":\"p\",\"mode\":\"primary\",\"agent\":\"a\",\"path\":{\"cwd\":\"/\",\"root\":\"/\"},\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}}}";
      sm "msg_a2" 14 14 "{\"role\":\"assistant\",\"time\":{\"created\":100},\"parentID\":\"msg_u1\",\"modelID\":\"m\",\"providerID\":\"p\",\"mode\":\"primary\",\"agent\":\"a\",\"path\":{\"cwd\":\"/\"},\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}}}";
      sm "msg_a3" 15 15 "{\"role\":\"assistant\",\"time\":{\"created\":100},\"parentID\":\"msg_u1\",\"modelID\":\"m\",\"providerID\":\"p\",\"mode\":\"primary\",\"agent\":\"a\",\"path\":{\"cwd\":\"/\",\"root\":\"/\"},\"cost\":0,\"tokens\":{\"input\":0,\"output\":0,\"reasoning\":0,\"cache\":{\"read\":0,\"write\":0}},\"error\":{\"name\":\"Nope\",\"data\":{}}}";
    ]
    []

(* ---------- D: database face scenarios ---------- *)

module S = Sqlite_store

let row pairs : S.row =
  List.map (fun (k, v) -> (k, v)) pairs

let srow id project_id workspace directory path updated agent model : S.row =
  [
    ("id", Some id);
    ("project_id", Some project_id);
    ("workspace_id", workspace);
    ("directory", Some directory);
    ("path", path);
    ("time_updated", Some updated);
    ("agent", agent);
    ("model", model);
  ]

let mrow id sid created updated data : S.row =
  [
    ("id", Some id);
    ("session_id", Some sid);
    ("time_created", Some created);
    ("time_updated", Some updated);
    ("data", Some data);
  ]

let prow id mid sid created updated data : S.row =
  [
    ("id", Some id);
    ("message_id", Some mid);
    ("session_id", Some sid);
    ("time_created", Some created);
    ("time_updated", Some updated);
    ("data", Some data);
  ]

let base_tables =
  [
    "session";
    "kv";
    "project";
    "session_v2";
    "session_message";
    "event";
    "event_sequence";
    "message";
    "part";
  ]

let mkdb tables =
  let db = S.face_new () in
  db.tables <- tables;
  db

type driver_state = {
  warnings : (string * string) list ref;
  now_script : int list ref;
  resolve_calls : string list ref;
}

let mk_options st ~data_dir ?next_path ?(resolve = []) ?(now = [ 1000 ]) () :
    V.options =
  st.now_script := now;
  {
    data_dir;
    next_database_path = next_path;
    resolve_directory =
      (fun dir ->
        st.resolve_calls := !(st.resolve_calls) @ [ dir ];
        List.assoc_opt dir resolve |> Option.join);
    now_ms =
      (fun () ->
        match !(st.now_script) with
        | [] -> 0
        | [ last ] -> last
        | first :: rest ->
            st.now_script := rest;
            first);
    on_warning = (fun _ -> ());
  }

let with_warnings st db (options : V.options) : V.options =
  {
    options with
    on_warning =
      (fun message ->
        let snapshot =
          match V.status db with
          | Ok status -> Json.to_string (V.status_to_json status)
          | Error error -> "ERR:" ^ S.error_to_string error
        in
        st.warnings := !(st.warnings) @ [ (message, snapshot) ]);
  }

let print_db tag st db next_db result =
  (match result with
   | Ok V.Completed -> line (tag ^ ".result ok-completed")
   | Ok _ -> line (tag ^ ".result ok-other")
   | Error error -> line (tag ^ ".result err " ^ esc (S.error_to_string error)));
  (match V.status db with
   | Ok status -> line (tag ^ ".status " ^ jshow (V.status_to_json status))
   | Error error -> line (tag ^ ".status err " ^ esc (S.error_to_string error)));
  List.iteri
    (fun i (message, snapshot) ->
      line (Printf.sprintf "%s.warn %d %s | %s" tag i (esc message) (esc snapshot)))
    !(st.warnings);
  List.iteri
    (fun i script -> line (Printf.sprintf "%s.exec %d %s" tag i (esc script)))
    (List.rev db.exec_log);
  line
    (Printf.sprintf "%s.counts exec=%d query=%d" tag db.exec_count db.query_count);
  line
    (tag ^ ".kv "
    ^ opt (List.assoc_opt "migration.v1-v2" db.kv));
  line
    (tag ^ ".v2 "
    ^ esc
        (String.concat ","
           (List.filter_map (fun r -> S.get "id" r) db.session_v2)));
  line
    (tag ^ ".projects "
    ^ esc
        (String.concat ";"
           (List.map
              (fun r ->
                Option.value (S.get "id" r) ~default:"?"
                ^ "="
                ^ Option.value (S.get "worktree" r) ~default:"?")
              db.projects)));
  line (Printf.sprintf "%s.events %d" tag db.events);
  line
    (Printf.sprintf "%s.resolve calls=%d dirs=%s" tag
       (List.length !(st.resolve_calls))
       (esc (String.concat "," !(st.resolve_calls))));
  match next_db with
  | Some (ndb : S.t) ->
      line
        (Printf.sprintf "%s.next closed=%s exec=%d query=%d" tag
           (b2s ndb.closed) ndb.exec_count ndb.query_count);
      List.iteri
        (fun i script ->
          line (Printf.sprintf "%s.nexec %d %s" tag i (esc script)))
        (List.rev ndb.exec_log)
  | None -> ()

let new_state () =
  { warnings = ref []; now_script = ref [ 1000 ]; resolve_calls = ref [] }

let print_status_only tag db =
  match V.status db with
  | Ok status -> line (tag ^ ".status " ^ jshow (V.status_to_json status))
  | Error error -> line (tag ^ ".status err " ^ esc (S.error_to_string error))

(* D1 status matrix *)
let () =
  let d = mkdb [] in
  print_status_only "D1a" d;
  let d = mkdb [ "session" ] in
  print_status_only "D1b" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "{\"phase\":\"completed\"}") ];
  print_status_only "D1c" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "{\"phase\":\"sessions\",\"cursor\":\"ses9\"}") ];
  print_status_only "D1d" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "garbage") ];
  print_status_only "D1e" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "{\"phase\":\"sessions\",\"cursor\":3}") ];
  print_status_only "D1f" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "{\"phase\":\"other\"}") ];
  print_status_only "D1g" d;
  let d = mkdb [ "kv" ] in
  d.kv <- [ ("migration.v1-v2", "{\"phase\":\"sessions\"}") ];
  print_status_only "D1h" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("migration.v1-v2", "[1]") ];
  print_status_only "D1i" d;
  let d = mkdb [ "session"; "kv" ] in
  d.kv <- [ ("other-key", "{\"phase\":\"completed\"}") ];
  print_status_only "D1j" d

(* D2 parse_state + stored_absolute_path + next_path (env unset) *)
let () =
  let cases =
    [
      "{\"phase\":\"completed\"}";
      "{\"phase\":\"sessions\"}";
      "{\"phase\":\"sessions\",\"cursor\":\"x\"}";
      "{\"phase\":\"sessions\",\"cursor\":null}";
      "{\"phase\":\"sessions\",\"cursor\":3}";
      "{\"phase\":\"x\"}";
      "{}";
      "[]";
      "\"sessions\"";
      "3";
    ]
  in
  List.iteri
    (fun i s ->
      line
        (Printf.sprintf "D2.%d %s" i
           (match V.parse_state (parse s) with
            | Some V.Completed_state -> "completed"
            | Some (V.Sessions None) -> "sessions-none"
            | Some (V.Sessions (Some c)) -> "sessions " ^ esc c
            | None -> "-")))
    cases;
  let paths =
    [
      "/abs";
      "/";
      "rel";
      "";
      "C:/win";
      "c:\\win";
      "C:win";
      "1:/x";
      "\\\\server\\share";
      "\\single";
      "ab:/x";
      "Z:/";
    ]
  in
  List.iteri
    (fun i s ->
      line (Printf.sprintf "D3.%d %s" i (opt (V.stored_absolute_path s))))
    paths;
  let st = new_state () in
  let opts data_dir next_path =
    mk_options st ~data_dir ?next_path ()
  in
  line ("D4.a " ^ opt (V.next_path (opts fixture_dir None)));
  line ("D4.b " ^ opt (V.next_path (opts "rel/sub" None)));
  line ("D4.c " ^ opt (V.next_path (opts "" None)));
  line ("D4.d " ^ opt (V.next_path (opts "rel/" None)));
  line ("D4.e " ^ opt (V.next_path (opts fixture_dir (Some "/explicit/next.db"))));
  line ("D4.f " ^ opt (V.next_path (opts "." None)))

(* D5/D6 short circuits *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.kv <- [ ("migration.v1-v2", "{\"phase\":\"completed\"}") ];
  let options = with_warnings st db (mk_options st ~data_dir:fixture_dir ()) in
  print_db "D5" st db None (V.run db options);
  let st = new_state () in
  let db = mkdb [ "kv" ] in
  let options = with_warnings st db (mk_options st ~data_dir:fixture_dir ()) in
  print_db "D6" st db None (V.run db options)

(* D7 fresh empty + D8 event clearing *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D7" st db None (V.run db options);
  let st = new_state () in
  let db = mkdb base_tables in
  db.events <- 2500;
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D8" st db None (V.run db options)

(* D9 two sessions via run_layer *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.projects <- [ row [ ("id", Some "p1"); ("worktree", Some "/work") ] ];
  db.sessions <-
    [
      srow "sesA" "missing" None "rel/dir" (Some "sub") "500" None None;
      srow "sesB" "p1" None "/work" None "600" (Some "agentB")
        (Some "{\"id\":\"modB\",\"providerID\":\"provB\"}");
    ];
  db.messages <-
    [
      mrow "msg_u1" "sesB" "10" "11" (user_json "build" "prov" "mod1" "10");
      mrow "msg_a1" "sesB" "20" "25"
        (assistant_json "msg_u1" "mod1" "prov" "build" "0.1"
           (tokens_json "1" "2" "3" "4" "5"));
      mrow "msg_u2" "sesA" "10" "11" (user_json "plan" "prov" "mod1" "10");
      mrow "msg_bad" "sesA" "12" "12" "broken";
    ];
  db.parts <-
    [
      prow "prt1" "msg_u1" "sesB" "10" "10" "{\"type\":\"text\",\"text\":\"hello B\"}";
      prow "prt2" "msg_a1" "sesB" "20" "20" "{\"type\":\"text\",\"text\":\"answer B\"}";
      prow "prt3" "msg_u2" "sesA" "10" "10" "{\"type\":\"text\",\"text\":\"hello A\"}";
      prow "prt4" "msg_bad" "sesA" "12" "12" "{\"type\":\"text\",\"text\":\"orphan-ish\"}";
    ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir
         ~now:[ 1000; 2000; 3000; 4000; 5000; 6000 ] ())
  in
  print_db "D9" st db None (V.run_layer db options)

(* D10 resume cursor *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.kv <- [ ("migration.v1-v2", "{\"phase\":\"sessions\",\"cursor\":\"sesB\"}") ];
  db.sessions <-
    [
      srow "sesA" "global" None "/a" None "100" None None;
      srow "sesB" "global" None "/b" None "100" None None;
      srow "sesC" "global" None "/c" None "100" None None;
    ];
  db.messages <-
    [ mrow "msg_u1" "sesA" "10" "11" (user_json "build" "prov" "mod1" "10") ];
  db.parts <-
    [ prow "prt1" "msg_u1" "sesA" "10" "10" "{\"type\":\"text\",\"text\":\"hi\"}" ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D10" st db None (V.run_layer db options)

(* D11 api restore *)
let () =
  let st = new_state () in
  let db = mkdb (base_tables @ [ "migration_v1_api_message" ]) in
  db.sessions <-
    [
      srow "sesA" "global" None "/a" None "100" None None;
      srow "sesB" "global" None "/b" None "100" None None;
    ];
  db.api_messages <-
    [
      row [ ("session_id", Some "sesA"); ("seq", Some "3") ];
      row [ ("session_id", Some "sesA"); ("seq", Some "7") ];
      row [ ("session_id", Some "sesA"); ("seq", Some "5") ];
    ];
  db.messages <-
    [ mrow "msg_u1" "sesB" "10" "11" (user_json "build" "prov" "mod1" "10") ];
  db.parts <-
    [ prow "prt1" "msg_u1" "sesB" "10" "10" "{\"type\":\"text\",\"text\":\"hi B\"}" ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000; 4000 ] ())
  in
  print_db "D11" st db None (V.run_layer db options)

(* D12 copy failure + rerun *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.sessions <-
    [
      srow "sesA" "global" None "/a" None "100" None None;
      srow "sesX" "global" None "/x" None "100" None None;
    ];
  db.fail_copy_ids <- [ "sesX" ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D12" st db None (V.run_layer db options);
  db.fail_copy_ids <- [];
  let st2 = new_state () in
  let options2 =
    with_warnings st2 db
      (mk_options st2 ~data_dir:fixture_dir ~now:[ 5000; 6000 ] ())
  in
  print_db "D12b" st2 db None (V.run_layer db options2)

(* D13 exec failure during clearing *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.events <- 5;
  db.fail_exec_at <- 4;
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000 ] ())
  in
  print_db "D13" st db None (V.run_layer db options)

(* D14 resolve owner + timeout *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.sessions <-
    [
      srow "sesA" "missing" None "/some/dir" (Some "orig") "100" None None;
      srow "sesB" "missing" None "/some/dir" None "100" None None;
      srow "sesC" "missing" None "/other/dir" None "100" None None;
      srow "sesD" "missing" None "/third/dir" None "100" None None;
    ];
  let resolved : V.resolved_directory =
    {
      project_id = "pnew";
      project_canonical = "/some/dir";
      project_vcs = Some "git";
      path = "sub";
    }
  in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir
         ~resolve:[ ("/some/dir", Some resolved); ("/other/dir", None) ]
         ~now:[ 1000; 2000; 3000; 4000; 5000; 6000; 7000 ] ())
  in
  print_db "D14" st db None (V.run_layer db options)

(* D15 empty directory unowned *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.sessions <-
    [ srow "sesA" "missing" None "" (Some "p") "100" None None ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D15" st db None (V.run_layer db options)

(* D16 already-imported session *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.sessions <-
    [
      srow "sesA" "missing" (Some "ws1") "/a" None "100" (Some "agentA")
        (Some "{\"id\":\"m\",\"providerID\":\"p\"}");
    ];
  db.session_v2 <-
    [
      row
        [
          ("id", Some "sesA");
          ("agent", Some "agentA");
          ("model", Some "{\"id\":\"m\",\"providerID\":\"p\"}");
          ("time_updated", Some "100");
        ];
    ];
  db.messages <-
    [ mrow "msg_u1" "sesA" "10" "11" (user_json "build" "prov" "mod1" "10") ];
  db.parts <-
    [ prow "prt1" "msg_u1" "sesA" "10" "10" "{\"type\":\"text\",\"text\":\"hi\"}" ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D16" st db None (V.run_layer db options)

(* D17 relative data_dir roots *)
let () =
  let run_case tag data_dir =
    let st = new_state () in
    let db = mkdb base_tables in
    db.sessions <-
      [ srow "sesA" "missing" None "x/y" None "100" None None ];
    let options =
      with_warnings st db
        (mk_options st ~data_dir ~now:[ 1000; 2000; 3000 ] ())
    in
    print_db tag st db None (V.run db options)
  in
  run_case "D17a" "rel/sub";
  run_case "D17b" "rel";
  run_case "D17c" "";
  run_case "D17d" "/abs/dir";
  run_case "D17e" "a//b"

(* D25 query failure *)
let () =
  let st = new_state () in
  let db = mkdb base_tables in
  db.fail_query_at <- 1;
  let options =
    with_warnings st db (mk_options st ~data_dir:fixture_dir ())
  in
  print_db "D25" st db None (V.run_layer db options)

(* D27 direct db helpers *)
let () =
  let db = mkdb base_tables in
  db.pragma <-
    [
      ("project", [ "id"; "worktree" ]);
      ("session", [ "id"; "slug" ]);
    ];
  (match V.table_columns db "project" with
   | Ok cols -> line ("D27.cols " ^ esc (String.concat "," cols))
   | Error e -> line ("D27.cols err " ^ esc (S.error_to_string e)));
  (match V.select_next_rows db "session" V.next_session_columns with
   | Ok _ -> line "D27.sel ok"
   | Error e -> line ("D27.sel err " ^ esc (S.error_to_string e)));
  (match V.select_next_rows db "project" V.next_project_columns with
   | Ok _ -> line "D27.selp ok"
   | Error e -> line ("D27.selp err " ^ esc (S.error_to_string e)));
  (match V.count db "FROM session" with
   | Ok n -> line (Printf.sprintf "D27.count %d" n)
   | Error e -> line ("D27.count err " ^ esc (S.error_to_string e)));
  (match V.write_state db ~now:4242 (V.Sessions (Some "cur\"sor")) with
   | Ok () -> line "D27.write ok"
   | Error e -> line ("D27.write err " ^ esc (S.error_to_string e)));
  (match V.read_state db with
   | Ok (Some (V.Sessions (Some c))) -> line ("D27.read " ^ esc c)
   | Ok _ -> line "D27.read other"
   | Error e -> line ("D27.read err " ^ esc (S.error_to_string e)));
  (match V.upsert_event_sequence db "ses'quote" 42 ~only_raise:true with
   | Ok () -> line "D27.upsert ok"
   | Error e -> line ("D27.upsert err " ^ esc (S.error_to_string e)));
  List.iteri
    (fun i script -> line (Printf.sprintf "D27.exec %d %s" i (esc script)))
    (List.rev db.exec_log);
  line (Printf.sprintf "D27.counts exec=%d query=%d" db.exec_count db.query_count)

(* ---------- next-db import cases ---------- *)

let project_col_names =
  List.map fst V.next_project_columns

let session_col_names =
  List.map fst V.next_session_columns

let mk_next_db ~project_cols ~session_cols ~projects ~sessions ~messages =
  let db = S.face_new () in
  db.tables <- [ "project"; "session"; "session_message" ];
  db.pragma <- [ ("project", project_cols); ("session", session_cols) ];
  db.projects <- projects;
  db.sessions <- sessions;
  db.messages <- messages;
  db

let full_project_row id worktree : S.row =
  List.map
    (fun col ->
      ( col,
        match col with
        | "id" -> Some id
        | "worktree" -> Some worktree
        | "time_created" -> Some "111"
        | "time_updated" -> Some "222"
        | "sandboxes" -> Some "[]"
        | _ -> None ))
    project_col_names

let full_session_row id project_id : S.row =
  List.map
    (fun col ->
      ( col,
        match col with
        | "id" -> Some id
        | "project_id" -> Some project_id
        | "slug" -> Some ("slug-" ^ id)
        | "directory" -> Some ("/dir/" ^ id)
        | "version" -> Some "2.5.1"
        | "cost" -> Some "0.25"
        | "tokens_input" -> Some "10"
        | "tokens_output" -> Some "20"
        | "tokens_reasoning" -> Some "3"
        | "tokens_cache_read" -> Some "4"
        | "tokens_cache_write" -> Some "5"
        | "time_created" -> Some "1000"
        | "time_updated" -> Some "2000"
        | "agent" -> Some "build"
        | _ -> None ))
    session_col_names

let next_msg id sid seq data : S.row =
  [
    ("id", Some id);
    ("session_id", Some sid);
    ("type", Some "user");
    ("seq", Some seq);
    ("time_created", Some "1000");
    ("time_updated", Some "2000");
    ("data", Some data);
  ]

let touch path =
  let oc = open_out path in
  close_out oc

let () =
  (* D18 full import *)
  let next_path = Filename.concat fixture_dir "opencode-next.db" in
  touch next_path;
  let ndb =
    mk_next_db ~project_cols:project_col_names ~session_cols:session_col_names
      ~projects:[ full_project_row "p1" "/work" ]
      ~sessions:
        [ full_session_row "nses1" "missingp"; full_session_row "nses2" "p1" ]
      ~messages:
        [
          next_msg "nm2" "nses2" "1" "{\"text\":\"second\"}";
          next_msg "nm1" "nses2" "0" "{\"text\":\"first\"}";
          next_msg "nm3" "nses1" "0" "{\"text\":\"only\"}";
          row
            [
              ("id", Some "nm4");
              ("session_id", Some "nses1");
              ("type", Some "user");
              ("seq", Some "1");
              ("time_created", Some "1000");
              ("time_updated", Some "2000");
              ("data", None);
            ];
        ]
  in
  S.face_register next_path ndb;
  let st = new_state () in
  let db = mkdb base_tables in
  db.session_v2 <-
    [
      row
        [
          ("id", Some "nses2");
          ("agent", None);
          ("model", None);
          ("time_updated", Some "9");
        ];
    ];
  db.sessions <-
    [ srow "sesA" "global" None "/a" None "100" None None ];
  db.messages <-
    [ mrow "msg_u1" "sesA" "10" "11" (user_json "build" "prov" "mod1" "10") ];
  db.parts <-
    [ prow "prt1" "msg_u1" "sesA" "10" "10" "{\"type\":\"text\",\"text\":\"hi\"}" ];
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir
         ~now:[ 1000; 2000; 3000; 4000; 5000 ] ())
  in
  print_db "D18" st db (Some ndb) (V.run_layer db options)

let () =
  (* D19 missing optional columns -> fallback projection *)
  let next_path = Filename.concat fixture_dir "opencode-next.db" in
  let project_cols =
    List.filter (fun c -> c <> "icon_url_override" && c <> "commands")
      project_col_names
  in
  let session_cols =
    List.filter
      (fun c ->
        not
          (List.mem c
             [ "workspace_id"; "path"; "title"; "fork_session_id"; "time_suspended" ]))
      session_col_names
  in
  let prow_full = full_project_row "p1" "/work" in
  let prow_trimmed =
    List.filter (fun (c, _) -> List.mem c project_cols) prow_full
    |> List.map (fun (c, v) ->
           if c = "icon_url" then (c, Some "icon.png") else (c, v))
  in
  let srow_full = full_session_row "nses1" "p1" in
  let srow_trimmed =
    List.filter (fun (c, _) -> List.mem c session_cols) srow_full
  in
  let ndb =
    mk_next_db ~project_cols ~session_cols ~projects:[ prow_trimmed ]
      ~sessions:[ srow_trimmed ]
      ~messages:[ next_msg "nm1" "nses1" "0" "{\"text\":\"x\"}" ]
  in
  S.face_register next_path ndb;
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D19" st db (Some ndb) (V.run_layer db options)

let () =
  (* D20 missing required column *)
  let next_path = Filename.concat fixture_dir "opencode-next.db" in
  let session_cols = List.filter (fun c -> c <> "slug") session_col_names in
  let ndb =
    mk_next_db ~project_cols:project_col_names ~session_cols
      ~projects:[ full_project_row "p1" "/work" ]
      ~sessions:[ full_session_row "nses1" "p1" ]
      ~messages:[]
  in
  S.face_register next_path ndb;
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000 ] ())
  in
  print_db "D20" st db (Some ndb) (V.run_layer db options);
  (* D20b project missing required *)
  let project_cols =
    List.filter (fun c -> c <> "sandboxes") project_col_names
  in
  let ndb2 =
    mk_next_db ~project_cols ~session_cols:session_col_names
      ~projects:[ full_project_row "p1" "/work" ]
      ~sessions:[ full_session_row "nses1" "p1" ]
      ~messages:[]
  in
  S.face_register next_path ndb2;
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000 ] ())
  in
  print_db "D20b" st db (Some ndb2) (V.run_layer db options)

let () =
  (* D21 incompatible next db *)
  let next_path = Filename.concat fixture_dir "opencode-next.db" in
  let ndb =
    mk_next_db ~project_cols:project_col_names ~session_cols:session_col_names
      ~projects:[] ~sessions:[ full_session_row "nses1" "p1" ] ~messages:[]
  in
  ndb.tables <- [ "project"; "session" ];
  S.face_register next_path ndb;
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D21" st db (Some ndb) (V.run_layer db options)

let () =
  (* D22 next file absent *)
  let absent_dir = Filename.concat fixture_dir "absent" in
  (try Unix.mkdir absent_dir 0o755 with Unix.Unix_error _ -> ());
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:absent_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D22" st db None (V.run_layer db options)

let () =
  (* D23 open failure: file exists, face unregistered *)
  let fail_dir = Filename.concat fixture_dir "failopen" in
  (try Unix.mkdir fail_dir 0o755 with Unix.Unix_error _ -> ());
  touch (Filename.concat fail_dir "opencode-next.db");
  let st = new_state () in
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fail_dir ~now:[ 1000; 2000 ] ())
  in
  print_db "D23" st db None (V.run_layer db options)

let () =
  (* D24 env :memory: suppresses next import; D26 env other *)
  Unix.putenv "OPENCODE_DB" ":memory:";
  let st = new_state () in
  line ("D24.path " ^ opt (V.next_path (mk_options st ~data_dir:fixture_dir ())));
  let db = mkdb base_tables in
  let options =
    with_warnings st db
      (mk_options st ~data_dir:fixture_dir ~now:[ 1000; 2000; 3000 ] ())
  in
  print_db "D24" st db None (V.run_layer db options);
  Unix.putenv "OPENCODE_DB" "somewhere.db";
  let st = new_state () in
  line ("D26.path " ^ opt (V.next_path (mk_options st ~data_dir:fixture_dir ())));
  (* explicit next path overrides :memory: *)
  Unix.putenv "OPENCODE_DB" ":memory:";
  let st = new_state () in
  line
    ("D26.explicit "
    ^ opt
        (V.next_path
           (mk_options st ~data_dir:fixture_dir
              ~next_path:(Filename.concat fixture_dir "opencode-next.db")
              ())))
