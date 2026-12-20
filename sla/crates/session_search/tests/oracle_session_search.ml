(* Differential oracle for session_search: runs the real
   lib/session_search.ml (copy in oracle_src) with real
   lib/json.ml and scripted Sqlite_store / Message stubs, and
   prints one line per case plus the exact host call log per
   DB scenario; the SLA harness mirrors it. *)
module S = Session_search

let db = Sqlite_store.make ()

let print label value = Printf.printf "%s=%s\n" label value
let print_int label value = print label (string_of_int value)
let print_bool label value = print label (string_of_bool value)

let show_state state = Json.to_string (S.state_to_json state)

let show_ensured = function
  | S.Newer -> "newer"
  | S.Unsupported reason -> "unsupported:" ^ reason
  | S.Ready state -> "ready:" ^ show_state state

let show_result f = function
  | Ok value -> "ok:" ^ f value
  | Error e -> "err:" ^ e

let show_unit = show_result (fun () -> "unit")
let show_bool_result = show_result string_of_bool
let show_json_result = show_result Json.to_string
let show_ensured_result = show_result show_ensured

let show_state_opt_result =
  show_result (function None -> "none" | Some s -> "some:" ^ show_state s)

let reset () =
  Sqlite_store.reset ();
  Message.reset ()

let dump_log label =
  let entries = Sqlite_store.log_entries () in
  print_int (label ^ ".logcount") (List.length entries);
  List.iteri
    (fun i entry ->
      Printf.printf "%s.log%d=%d:%s\n" label i (String.length entry) entry)
    entries;
  print (label ^ ".used")
    (Sqlite_store.counts () ^ ",now " ^ Message.counts ())

let err_of_kind kind msg =
  match kind with
  | 1 -> Sqlite_store.Not_found msg
  | 2 -> Sqlite_store.Decode_error msg
  | 3 -> Sqlite_store.Invalid msg
  | _ -> Sqlite_store.Sqlite_error msg

let ex_ok lines = Sqlite_store.push_exec (Ok lines)
let ex_ok0 () = ex_ok []
let ex_err kind msg = Sqlite_store.push_exec (Error (err_of_kind kind msg))

let ex_ok_n n =
  for _ = 1 to n do
    ex_ok0 ()
  done

let q_ok rows = Sqlite_store.push_query (Ok rows)
let q_err kind msg = Sqlite_store.push_query (Error (err_of_kind kind msg))
let one_ok row = Sqlite_store.push_one (Ok row)
let one_err kind msg = Sqlite_store.push_one (Error (err_of_kind kind msg))
let now value = Message.push_now value

let base_state : S.state =
  {
    version = 1;
    layout = Compact;
    status = `Building;
    phase = `Titles;
    after = None;
    processed = 0;
    total = 10;
    skipped = 0;
    error = None;
  }

let state_json state = Json.to_string (S.state_to_json state)

let input0 : S.input =
  {
    query = None;
    project_id = None;
    session_id = None;
    directory = None;
    subagents = None;
    limit = None;
    offset = None;
  }

let () =
  (* ---- constants / layout / folds ---- *)
  print_int "const.version" S.version;
  print_int "const.max_text" S.max_text;
  print_int "const.max_chunk_bytes" S.max_chunk_bytes;
  print_int "const.chunk_limit" S.chunk_limit;
  print_int "const.snippet_context" S.snippet_context;
  print_int "const.max_matches" S.max_matches_per_session;
  print "const.state_key" S.state_key;
  print "const.index_unavailable" S.index_unavailable;
  print "layout.compact" (S.layout_name Compact);
  print "layout.text" (S.layout_name Text);
  List.iteri
    (fun i name ->
      print
        (Printf.sprintf "layout_of%d" i)
        (match S.layout_of_name name with
        | Some Compact -> "compact"
        | Some Text -> "text"
        | None -> "none"))
    [ "compact"; "text"; "Compact"; ""; " compact"; "text " ];
  List.iteri
    (fun i (from, into) -> print (Printf.sprintf "fold%d" i) (from ^ ">" ^ into))
    S.folds;
  List.iteri
    (fun i (text, from, into) ->
      print (Printf.sprintf "replace%d" i) (S.replace_all text from into))
    [
      ("hello world hello", "hello", "bye");
      ("aaaa", "aa", "b");
      ("abc", "", "x");
      ("abc", "abcd", "x");
      ("", "a", "b");
      ("aaa", "a", "aa");
      ("ßß", "ß", "ss");
      ("no match", "z", "q");
      ("ababab", "ab", "");
    ];
  List.iteri
    (fun i text -> print (Printf.sprintf "fold_text%d" i) (S.fold_text text))
    [
      "Đakovo łódź øya";
      "Æsop Œuvre þing ß";
      "plain ascii";
      "";
      "ĦıŋŊÐð";
      "café naïve";
    ];
  print "columns" S.columns;
  print "tokenizer" S.tokenizer;
  print "indexed_types" S.indexed_types;
  List.iteri
    (fun i column ->
      print (Printf.sprintf "fold_column%d" i) (S.fold_column column))
    [ "title"; "x" ];
  print "source_view" (string_of_int (String.length S.source_view));
  print "source_view.body" S.source_view;
  List.iteri
    (fun i row -> print (Printf.sprintf "finished%d" i) (S.finished row))
    [ "NEW"; "OLD"; "m" ];
  List.iteri
    (fun i row ->
      print (Printf.sprintf "parent_finished%d" i) (S.parent_finished row))
    [ "NEW"; "OLD" ];
  print "remove.compact" (S.remove_sql Compact "NEW.id");
  print "remove.text" (S.remove_sql Text "OLD.id");
  print "reindex.compact" (S.reindex_sql Compact "NEW.id" "NEW.session_id");
  print "reindex.text" (S.reindex_sql Text "NEW.id" "NEW.session_id");
  List.iter
    (fun (layout, tag) ->
      List.iteri
        (fun i (name, body) ->
          print (Printf.sprintf "src_trig.%s%d" tag i) (name ^ "|" ^ body))
        (S.source_triggers layout);
      print ("fts." ^ tag) (S.fts_sql "session_search" layout);
      print ("fts_probe." ^ tag) (S.fts_sql "session_search_probe" layout);
      print ("document." ^ tag) (S.document_sql layout);
      List.iteri
        (fun i (name, body) ->
          print (Printf.sprintf "lay_trig.%s%d" tag i) (name ^ "|" ^ body))
        (S.layout_triggers layout);
      print ("expected." ^ tag)
        (String.concat "," (S.expected_objects layout)))
    [ (Compact, "compact"); (Text, "text") ];
  (* ---- sql_text ---- *)
  List.iteri
    (fun i text -> print (Printf.sprintf "sql_text%d" i) (S.text text))
    [ ""; "abc"; "it's"; "ß"; "a\x00b"; "session.search"; "%_\\" ];
  (* ---- state json ---- *)
  let states =
    [
      base_state;
      { base_state with layout = Text; status = `Done; phase = `Messages };
      {
        base_state with
        status = `Failed;
        after = Some "msg_9";
        processed = 42;
        total = 100;
        skipped = 3;
        error = Some "boom \"quoted\"";
      };
      { base_state with version = 2; after = Some ""; error = Some "" };
      { base_state with processed = -5; total = 0 };
    ]
  in
  List.iteri
    (fun i state -> print (Printf.sprintf "state_json%d" i) (state_json state))
    states;
  List.iteri
    (fun i text ->
      let shown =
        match Json.parse text with
        | Error _ -> "parse-err"
        | Ok json -> (
            match S.state_of_json json with
            | None -> "none"
            | Some state -> "some:" ^ state_json state)
      in
      print (Printf.sprintf "state_of%d" i) shown)
    [
      {|{"version":1,"layout":"compact","status":"building","phase":"titles","processed":0,"total":10,"skipped":0}|};
      {|{"version":1,"layout":"text","status":"done","phase":"messages","after":"m1","processed":5,"total":6,"skipped":1,"error":"e"}|};
      {|{"version":1.0,"layout":"compact","status":"failed","phase":"titles","processed":1e2,"total":-0,"skipped":0}|};
      {|{"version":2,"layout":"bogus","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"version":1,"layout":"compact","status":"bogus","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"version":1,"layout":"compact","status":"building","phase":"bogus","processed":0,"total":0,"skipped":0}|};
      {|{"version":1,"layout":"compact","status":"building","phase":"titles","processed":0.5,"total":0,"skipped":0}|};
      {|{"version":"1","layout":"compact","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"layout":"compact","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"version":1,"layout":"compact","status":"building","phase":"titles","after":7,"processed":0,"total":0,"skipped":0,"error":true}|};
      {|[]|};
      {|"x"|};
      {|null|};
      {|{"version":9007199254740991,"layout":"compact","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"version":9007199254740992,"layout":"compact","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
      {|{"version":1,"version":2,"layout":"compact","status":"building","phase":"titles","processed":0,"total":0,"skipped":0}|};
    ];
  (* hand-built Number raw texts through state_of_json version *)
  List.iteri
    (fun i raw ->
      let json =
        Json.Object
          [
            ("version", Json.Number raw);
            ("layout", Json.String "compact");
            ("status", Json.String "building");
            ("phase", Json.String "titles");
            ("processed", Json.Number "0");
            ("total", Json.Number "0");
            ("skipped", Json.Number "0");
          ]
      in
      print
        (Printf.sprintf "state_num%d" i)
        (match S.state_of_json json with
        | None -> "none"
        | Some state -> "some:" ^ string_of_int state.version))
    [
      "1"; "+1"; " 1"; "1 "; "1_0"; "0x10p0"; "0x1.8p1"; "inf"; "-inf";
      "nan"; "1e2"; ".5"; "5."; "-0"; "007"; "1e"; ""; "abc"; "0x1p4";
      "_7"; "7_"; "1.0000000000000001"; "9007199254740993";
    ];
  (* ---- format_time ---- *)
  List.iteri
    (fun i ms ->
      print (Printf.sprintf "time%d" i) (S.format_time (Int64.of_string ms)))
    [
      "0"; "1"; "999"; "1000"; "-1"; "-999"; "-1000"; "-1500"; "-86400000";
      "1700000000123"; "951782400000"; "4102444800000"; "-62167219200000";
      "253402300799999"; "253402300800000"; "-377705116800000";
      "123456789"; "-123456789"; "86399000"; "86400000";
    ];
  (* ---- normalize_dir / escape_like / trim / clamp ---- *)
  List.iteri
    (fun i dir -> print (Printf.sprintf "normdir%d" i) (S.normalize_dir dir))
    [
      "/home/user/"; "/home/user"; "  /a/b///  "; ""; "   "; "/"; "///";
      "C:\\Users\\x\\"; "relative/path/"; "\\"; "a\\b"; "\t/x\n";
      "/a b/c ";
    ];
  List.iteri
    (fun i text -> print (Printf.sprintf "esclike%d" i) (S.escape_like text))
    [ "plain"; "100%"; "a_b"; "a\\b"; "%_\\"; "" ];
  List.iteri
    (fun i text -> print (Printf.sprintf "trim%d" i) ("[" ^ S.trim_query text ^ "]"))
    [ "  hello  "; ""; "   "; "\t\nx\r"; "a b"; "x" ];
  List.iteri
    (fun i (v, lo, hi) ->
      print_int (Printf.sprintf "clamp%d" i) (S.clamp v lo hi))
    [ (5, 1, 10); (0, 1, 10); (11, 1, 10); (-3, -2, 2); (3, 5, 2) ]
  ;
  (* ---- session_conditions / summary ---- *)
  let cond_cases =
    [
      ("", None, None, None, false);
      ("", None, None, None, true);
      ("", Some "s1", None, None, true);
      ("session_v2.", None, Some "p1", None, false);
      ("", None, None, Some "/a/b/", false);
      ("session_v2.", Some "s'1", Some "p1", Some "/", true);
      ("", None, None, Some "/a%b_c\\d", false);
      ("", None, None, Some "   ", false);
    ]
  in
  List.iteri
    (fun i (prefix, sid, pid, dir, sub) ->
      print
        (Printf.sprintf "cond%d" i)
        (String.concat " AND "
           (S.session_conditions ~prefix ?session_id:sid ?project_id:pid
              ?directory:dir ~subagents:sub ())))
    cond_cases;
  print "summary_cols" (String.concat "," (S.summary_columns ""));
  print "summary_cols.p" (String.concat "," (S.summary_columns "session_v2."));
  List.iteri
    (fun i row ->
      print
        (Printf.sprintf "summary%d" i)
        (match S.summary_of_row row with
        | None -> "none"
        | Some json -> Json.to_string json))
    [
      [ Some "s1"; Some "Title"; Some "/a"; Some "1700000000000"; Some "1700000060000"; None ];
      [ Some "s2"; None; Some "/b"; Some "0"; Some "bad"; Some "parent1" ];
      [ Some "s3"; Some ""; Some "/c"; Some "-1500"; Some "0x10"; None ];
      [ None; Some "T"; Some "/d"; Some "0"; Some "0"; None ];
      [ Some "s5"; Some "T"; None; Some "0"; Some "0"; None ];
      [ Some "s6"; Some "T"; Some "/d"; None; Some "0"; None ];
      [ Some "s7"; Some "T" ];
      [];
      [ Some "s8"; Some "T"; Some "/d"; Some " 12"; Some "+12"; Some "" ];
      [ Some "s9"; Some "T"; Some "/d"; Some "9223372036854775807"; Some "9223372036854775808"; None ];
    ];
  (* ---- codepoints / normalize / terms / stem ---- *)
  List.iteri
    (fun i text ->
      print
        (Printf.sprintf "points%d" i)
        (String.concat ";"
           (List.map
              (fun (off, len, cp) -> Printf.sprintf "%d,%d,%d" off len cp)
              (S.codepoints text))))
    [ "abc"; "café"; "ßæ"; "\xc3"; "a\xffb"; "\xe2\x82"; "😀x"; "" ];
  List.iteri
    (fun i cp -> print_bool (Printf.sprintf "letter%d" i) (S.is_letter_or_number cp))
    [ 47; 48; 57; 58; 64; 65; 90; 91; 96; 97; 122; 123; 191; 192; 0x300 ];
  let strip_shown =
    let acc = ref [] in
    for cp = 160 to 400 do
      match S.strip_diacritic cp with
      | Some c -> acc := Printf.sprintf "%d:%c" cp c :: !acc
      | None -> ()
    done;
    String.concat "," (List.rev !acc)
  in
  print "strip_diacritic" strip_shown;
  List.iteri
    (fun i text ->
      let normalized, offsets = S.normalize_with_offsets text in
      print
        (Printf.sprintf "normoff%d" i)
        (normalized ^ "|"
        ^ String.concat "," (List.map string_of_int (Array.to_list offsets))))
    [
      "Café ß Æsop";
      "Hello^World`x";
      "e\xcc\x81clair";
      "Łódź";
      "plain";
      "";
      "Ωμέγα";
      "naïve façade Ñoño";
    ];
  List.iteri
    (fun i text -> print (Printf.sprintf "normtext%d" i) (S.normalize_text text))
    [ "Café"; "ß"; "ABC xyz" ];
  List.iteri
    (fun i query ->
      print
        (Printf.sprintf "terms%d" i)
        (String.concat "," (S.parse_snippet_terms query)))
    [
      "hello world";
      "the quick brown fox";
      "and or not";
      "running runs runner";
      "café ß test";
      "a bb ccc dd";
      "hello hello HELLO";
      "foo-bar_baz 123";
      "";
      "!!!";
      "one two three four five";
    ];
  List.iteri
    (fun i term -> print (Printf.sprintf "stem%d" i) (S.stem_prefix term))
    [
      "running"; "runs"; "ponies"; "walked"; "classes"; "quickly"; "bigger";
      "biggest"; "creation"; "movement"; "darkness"; "cat"; "cats"; "ab";
      "hopping"; "stopped"; "flies"; "ties"; "ing"; "s"; "ssss"; "better";
    ];
  (* ---- snippet ---- *)
  let long_text =
    String.make 200 'a' ^ " needle " ^ String.make 200 'b'
  in
  List.iteri
    (fun i (text, terms) ->
      print (Printf.sprintf "snippet%d" i) (S.make_snippet text terms))
    [
      ("hello world this is a test", [ "world" ]);
      ("hello world", [ "missing" ]);
      ("running fast today", [ "runs" ]);
      (long_text, [ "needle" ]);
      ("  spaced   out\n\ttext  here ", [ "text" ]);
      ("café au lait", [ "cafe" ]);
      ("", [ "x" ]);
      ("short", []);
      (String.make 130 'x' ^ "target", [ "target" ]);
      ("target" ^ String.make 130 'y', [ "target" ]);
      ("Ünïcödé text with élan", [ "elan" ]);
      ("aaa bbb ccc", [ "ccc"; "aaa" ]);
    ];
  List.iteri
    (fun i query -> print_bool (Printf.sprintf "fts_syntax%d" i) (S.has_fts_syntax query))
    [
      "hello world"; "\"phrase\""; "wild*"; "a AND b"; "a OR b"; "a NOT b";
      "and or not"; "AND"; "a\tOR\tb"; "android"; ""; "a ANDROID b";
    ];
  List.iteri
    (fun i query ->
      print
        (Printf.sprintf "plain_or%d" i)
        (match S.plain_or_query query with None -> "none" | Some q -> q))
    [
      "hello world"; "  spaced  out "; "a\tb\nc"; "\"quoted\" word"; "!!! ???";
      ""; "café ß"; "a \" b"; "123 45.6"; "-foo bar-";
    ];
  (* ---- extract_indexed_text ---- *)
  List.iteri
    (fun i (type_, data) ->
      let text = S.extract_indexed_text type_ data in
      print
        (Printf.sprintf "extract%d" i)
        (string_of_int (String.length text) ^ ":" ^ text))
    [
      ("user", {|{"text":"hello"}|});
      ("user", {|{"text":7}|});
      ("user", {|{}|});
      ("user", "not json");
      ("compaction", {|{"status":"completed","summary":"sum"}|});
      ("compaction", {|{"status":"pending","summary":"sum"}|});
      ("compaction", {|{"status":"completed"}|});
      ( "assistant",
        {|{"content":[{"type":"text","text":"one"},{"type":"tool","text":"x"},{"type":"text","text":"  "},{"type":"text","text":"two"},{"type":"text"}]}|}
      );
      ("assistant", {|{"content":"nope"}|});
      ("assistant", {|{}|});
      ("system", {|{"text":"hello"}|});
      ("user", {|{"text":""}|});
    ];
  let big = String.make 70000 'a' in
  let capped =
    S.extract_indexed_text "user" ("{\"text\":\"" ^ big ^ "\"}")
  in
  print "extract.cap"
    (string_of_int (String.length capped) ^ ":"
    ^ String.sub capped 0 4 ^ String.sub capped (String.length capped - 4) 4);
  let capped2 =
    S.extract_indexed_text "assistant"
      ("{\"content\":[{\"type\":\"text\",\"text\":\"" ^ String.make 40000 'x'
     ^ "\"},{\"type\":\"text\",\"text\":\"" ^ String.make 40000 'y' ^ "\"}]}")
  in
  print "extract.cap2"
    (string_of_int (String.length capped2) ^ ":"
    ^ String.sub capped2 39996 12);
  (* ---- budget ---- *)
  List.iteri
    (fun i rows ->
      print
        (Printf.sprintf "budget%d" i)
        (String.concat ","
           (List.map (fun (id, _, _, _) -> id) (S.budget rows))))
    [
      [];
      [ ("a", "s", true, 10) ];
      [ ("a", "s", true, 2000000); ("b", "s", true, 10) ];
      [
        ("a", "s", true, 600000);
        ("b", "s", true, 600000);
        ("c", "s", true, 10);
      ];
      [
        ("a", "s", true, 524288);
        ("b", "s", true, 524288);
        ("c", "s", true, 1);
      ];
      [ ("a", "s", false, 0); ("b", "s", true, 1048576); ("c", "s", true, 0) ];
    ]
  ;
  (* ---- DB scenarios ---- *)
  let scenario label setup run =
    reset ();
    setup ();
    print label (run ());
    dump_log label
  in
  let all_compact = S.expected_objects Compact in
  let all_text = S.expected_objects Text in
  let name_rows names = List.map (fun n -> [ Some n ]) names in
  let building_json = state_json base_state in
  let building_text_json =
    state_json { base_state with layout = Text }
  in
  (* read_state / write_state / total / object_names / probe *)
  scenario "db.read_ok"
    (fun () -> one_ok (Some [ Some building_json ]))
    (fun () ->
      match S.read_state db with
      | Ok (`State (Some s)) -> "state:" ^ show_state s
      | Ok (`State None) -> "state-none"
      | Ok (`Version v) -> "version:" ^ string_of_int v
      | Ok `None -> "none"
      | Error e -> "err:" ^ e);
  scenario "db.read_newer_undecodable"
    (fun () -> one_ok (Some [ Some {|{"version":7,"layout":"x"}|} ]))
    (fun () ->
      match S.read_state db with
      | Ok (`Version v) -> "version:" ^ string_of_int v
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_bad_json"
    (fun () -> one_ok (Some [ Some "not json" ]))
    (fun () ->
      match S.read_state db with
      | Ok `None -> "none"
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_no_row" (fun () -> one_ok None) (fun () ->
      match S.read_state db with
      | Ok `None -> "none"
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_null_cell"
    (fun () -> one_ok (Some [ None ]))
    (fun () ->
      match S.read_state db with
      | Ok `None -> "none"
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_wide_row"
    (fun () -> one_ok (Some [ Some building_json; Some "x" ]))
    (fun () ->
      match S.read_state db with
      | Ok `None -> "none"
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_version_string"
    (fun () -> one_ok (Some [ Some {|{"version":"7"}|} ]))
    (fun () ->
      match S.read_state db with
      | Ok `None -> "none"
      | Ok _ -> "other"
      | Error e -> "err:" ^ e);
  scenario "db.read_err"
    (fun () -> one_err 1 "kv")
    (fun () ->
      match S.read_state db with
      | Ok _ -> "ok"
      | Error e -> "err:" ^ e);
  scenario "db.write_ok"
    (fun () ->
      now 1700000000123L;
      ex_ok [ "line1"; "line2" ])
    (fun () -> show_unit (S.write_state db base_state));
  scenario "db.write_err"
    (fun () ->
      now 42L;
      ex_err 2 "decode boom")
    (fun () -> show_unit (S.write_state db base_state));
  List.iteri
    (fun i row ->
      scenario
        (Printf.sprintf "db.total%d" i)
        (fun () -> one_ok row)
        (fun () -> show_result string_of_int (S.total_count db)))
    [
      Some [ Some "123" ];
      Some [ Some "bad" ];
      Some [ None ];
      None;
      Some [ Some "0x10" ];
      Some [ Some "1"; Some "2" ];
    ];
  scenario "db.total_err" (fun () -> one_err 3 "invalid x") (fun () ->
      show_result string_of_int (S.total_count db));
  scenario "db.objects"
    (fun () ->
      q_ok
        [
          [ Some "session_search" ];
          [ None ];
          [ Some "x"; Some "y" ];
          [];
          [ Some "session_search_source" ];
        ])
    (fun () ->
      show_result (String.concat ",") (S.object_names db));
  scenario "db.objects_err" (fun () -> q_err 0 "no table") (fun () ->
      show_result (String.concat ",") (S.object_names db));
  scenario "db.probe_noindex" (fun () -> ex_ok0 ()) (fun () ->
      match S.probe db false with None -> "none" | Some r -> "some:" ^ r);
  scenario "db.probe_index"
    (fun () ->
      ex_ok0 ();
      ex_ok0 ())
    (fun () ->
      match S.probe db true with None -> "none" | Some r -> "some:" ^ r);
  scenario "db.probe_json_err" (fun () -> ex_err 0 "no json fn") (fun () ->
      match S.probe db true with None -> "none" | Some r -> "some:" ^ r);
  scenario "db.probe_index_err"
    (fun () ->
      ex_ok0 ();
      ex_err 0 "fts corrupt")
    (fun () ->
      match S.probe db true with None -> "none" | Some r -> "some:" ^ r);
  (* creatable *)
  scenario "db.creatable_ok" (fun () -> ex_ok_n 4) (fun () ->
      match S.creatable db Compact with
      | None -> "none"
      | Some r -> "some:" ^ r);
  scenario "db.creatable_text_ok" (fun () -> ex_ok_n 4) (fun () ->
      match S.creatable db Text with None -> "none" | Some r -> "some:" ^ r);
  scenario "db.creatable_create_err"
    (fun () ->
      ex_ok0 ();
      ex_err 0 "no fts5";
      ex_ok0 ())
    (fun () ->
      match S.creatable db Compact with
      | None -> "none"
      | Some r -> "some:" ^ r);
  scenario "db.creatable_drop_err"
    (fun () ->
      ex_ok0 ();
      ex_ok0 ();
      ex_err 0 "drop fail";
      ex_ok0 ())
    (fun () ->
      match S.creatable db Text with None -> "none" | Some r -> "some:" ^ r);
  scenario "db.creatable_commit_err"
    (fun () ->
      ex_ok_n 3;
      ex_err 0 "commit fail")
    (fun () ->
      match S.creatable db Compact with
      | None -> "none"
      | Some r -> "some:" ^ r);
  scenario "db.creatable_begin_err" (fun () -> ex_err 0 "locked") (fun () ->
      match S.creatable db Compact with
      | None -> "none"
      | Some r -> "some:" ^ r);
  (* unlink / link / reset *)
  scenario "db.unlink"
    (fun () ->
      q_ok [ [ Some "trig_a" ]; [ None ]; [ Some "x"; Some "y" ]; [ Some "trig_b" ] ];
      ex_ok_n 3)
    (fun () -> show_unit (S.unlink db));
  scenario "db.unlink_drop_err"
    (fun () ->
      q_ok [ [ Some "trig_a" ]; [ Some "trig_b" ] ];
      ex_ok0 ();
      ex_err 0 "drop trig fail")
    (fun () -> show_unit (S.unlink db));
  scenario "db.unlink_query_err" (fun () -> q_err 0 "master fail") (fun () ->
      show_unit (S.unlink db));
  scenario "db.link_compact" (fun () -> ex_ok_n 10) (fun () ->
      show_unit (S.link db Compact));
  scenario "db.link_text" (fun () -> ex_ok_n 12) (fun () ->
      show_unit (S.link db Text));
  scenario "db.link_err"
    (fun () ->
      ex_ok_n 3;
      ex_err 0 "trigger fail")
    (fun () -> show_unit (S.link db Text));
  scenario "db.reset_compact"
    (fun () ->
      q_ok [ [ Some "old_trig" ] ];
      ex_ok_n 16)
    (fun () -> show_unit (S.reset db Compact));
  scenario "db.reset_text"
    (fun () ->
      q_ok [];
      ex_ok_n 17)
    (fun () -> show_unit (S.reset db Text));
  scenario "db.reset_err"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      ex_err 0 "drop table fail")
    (fun () -> show_unit (S.reset db Compact));
  (* ensure *)
  scenario "ensure.probe_fail"
    (fun () ->
      q_ok [];
      ex_err 0 "no json")
    (fun () -> show_ensured_result (S.ensure db));
  scenario "ensure.objects_err" (fun () -> q_err 0 "master fail") (fun () ->
      show_ensured_result (S.ensure db));
  scenario "ensure.newer_version"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some {|{"version":9}|} ]))
    (fun () -> show_ensured_result (S.ensure db));
  scenario "ensure.newer_state"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok
        (Some [ Some (state_json { base_state with version = 3 }) ]))
    (fun () -> show_ensured_result (S.ensure db));
  scenario "ensure.ready_compact"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]))
    (fun () -> show_ensured_result (S.ensure db));
  scenario "ensure.ready_text_done"
    (fun () ->
      q_ok (name_rows all_text);
      ex_ok_n 2;
      one_ok
        (Some
           [
             Some
               (state_json
                  { base_state with layout = Text; status = `Done });
           ]))
    (fun () -> show_ensured_result (S.ensure db));
  scenario "ensure.read_err"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_err 0 "kv fail")
    (fun () -> show_ensured_result (S.ensure db));
  (* missing object, kept compact layout, full reset inside txn *)
  scenario "ensure.rebuild_kept"
    (fun () ->
      q_ok (name_rows [ "session_search"; "session_search_document" ]);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]);
      ex_ok_n 4;
      (* creatable compact *)
      ex_ok0 ();
      (* begin *)
      one_ok (Some [ Some building_json ]);
      q_ok (name_rows [ "session_search" ]);
      q_ok [ [ Some "old_trig" ] ];
      (* unlink *)
      ex_ok_n 16;
      (* reset rest *)
      one_ok (Some [ Some "77" ]);
      now 1000L;
      ex_ok0 ();
      (* write state *)
      ex_ok0 () (* commit *))
    (fun () -> show_ensured_result (S.ensure db));
  (* no state, compact creatable *)
  scenario "ensure.fresh_compact"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_ok None;
      q_ok [];
      q_ok [];
      ex_ok_n 15;
      one_ok (Some [ Some "5" ]);
      now 2000L;
      ex_ok_n 2)
    (fun () -> show_ensured_result (S.ensure db));
  (* no state, compact fails, text ok *)
  scenario "ensure.fresh_text"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok0 ();
      ex_err 0 "no contentless";
      ex_ok0 ();
      (* rollback *)
      ex_ok_n 4;
      (* creatable text *)
      ex_ok0 ();
      one_ok None;
      q_ok [];
      q_ok [];
      ex_ok_n 17;
      one_ok (Some [ Some "5" ]);
      now 3000L;
      ex_ok_n 2)
    (fun () -> show_ensured_result (S.ensure db));
  (* both layouts uncreatable *)
  scenario "ensure.unsupported"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok0 ();
      ex_err 0 "no compact";
      ex_ok0 ();
      ex_ok0 ();
      ex_err 0 "no text either";
      ex_ok0 ())
    (fun () -> show_ensured_result (S.ensure db));
  (* kept layout no longer creatable, falls to compact *)
  scenario "ensure.kept_lost"
    (fun () ->
      q_ok (name_rows [ "session_search" ]);
      ex_ok_n 2;
      one_ok (Some [ Some building_text_json ]);
      ex_ok0 ();
      ex_err 0 "text gone";
      ex_ok0 ();
      ex_ok_n 4;
      ex_ok0 ();
      one_ok (Some [ Some building_text_json ]);
      q_ok (name_rows [ "session_search" ]);
      q_ok [];
      ex_ok_n 15;
      one_ok (Some [ Some "9" ]);
      now 4000L;
      ex_ok_n 2)
    (fun () -> show_ensured_result (S.ensure db));
  (* inner state became newer *)
  scenario "ensure.inner_newer"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_ok (Some [ Some {|{"version":8}|} ]);
      ex_ok0 ())
    (fun () -> show_ensured_result (S.ensure db));
  (* inner ready (another builder finished) *)
  scenario "ensure.inner_ready"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok (name_rows all_compact);
      ex_ok0 ())
    (fun () -> show_ensured_result (S.ensure db));
  (* inner layout mismatch resets *)
  scenario "ensure.inner_mismatch"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_ok (Some [ Some building_text_json ]);
      q_ok (name_rows all_text);
      q_ok [];
      ex_ok_n 15;
      one_ok (Some [ Some "3" ]);
      now 5000L;
      ex_ok_n 2)
    (fun () -> show_ensured_result (S.ensure db));
  (* begin fails *)
  scenario "ensure.begin_err"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_err 0 "locked")
    (fun () -> show_ensured_result (S.ensure db));
  (* commit fails after reset *)
  scenario "ensure.commit_err"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_ok None;
      q_ok [];
      q_ok [];
      ex_ok_n 15;
      one_ok (Some [ Some "5" ]);
      now 6000L;
      ex_ok0 ();
      ex_err 0 "commit fail")
    (fun () -> show_ensured_result (S.ensure db));
  (* body error rolls back *)
  scenario "ensure.body_err"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok None;
      ex_ok_n 4;
      ex_ok0 ();
      one_err 0 "kv inner fail";
      ex_ok0 ())
    (fun () -> show_ensured_result (S.ensure db))
  ;
  (* reindex_batch *)
  scenario "batch.compact"
    (fun () -> ex_ok_n 4)
    (fun () ->
      show_unit (S.reindex_batch db Compact [ ("m1", "s1"); ("m2", "s1") ]));
  scenario "batch.text" (fun () -> ex_ok_n 2) (fun () ->
      show_unit (S.reindex_batch db Text [ ("m1", "s1") ]));
  scenario "batch.empty" (fun () -> ()) (fun () ->
      show_unit (S.reindex_batch db Compact []));
  scenario "batch.big"
    (fun () -> ex_ok_n 12)
    (fun () ->
      let rows =
        List.init 120 (fun i ->
            (Printf.sprintf "m%d" i, Printf.sprintf "s%d" (i / 10)))
      in
      show_unit (S.reindex_batch db Compact rows));
  scenario "batch.err"
    (fun () ->
      ex_ok_n 2;
      ex_err 0 "insert fail")
    (fun () ->
      show_unit (S.reindex_batch db Compact [ ("m1", "s1") ]));
  scenario "batch.text_err"
    (fun () -> ex_err 1 "doc")
    (fun () -> show_unit (S.reindex_batch db Text [ ("m1", "s1") ]));
  (* build_chunk titles *)
  let chunk label setup limit skip =
    scenario label setup (fun () ->
        show_bool_result (S.build_chunk db ~limit ~skip ()))
  in
  chunk "chunk.no_state"
    (fun () ->
      ex_ok0 ();
      one_ok None;
      ex_ok0 ())
    50 false;
  chunk "chunk.done_state"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some [ Some (state_json { base_state with status = `Done }) ]);
      ex_ok0 ())
    50 false;
  chunk "chunk.failed_state"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some [ Some (state_json { base_state with status = `Failed }) ]);
      ex_ok0 ())
    50 false;
  chunk "chunk.titles_partial"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [ [ Some "s2" ]; [ Some "s1" ] ];
      ex_ok_n 4;
      now 100L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.titles_full"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [ [ Some "s1" ]; [ Some "s2" ]; [ Some "s3" ] ];
      ex_ok_n 4;
      now 101L;
      ex_ok_n 2)
    3 false;
  chunk "chunk.titles_skip"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some
           [
             Some
               (state_json
                  { base_state with after = Some "s0"; processed = 5 });
           ]);
      q_ok [ [ Some "s1" ]; [ None ]; [ Some "x"; Some "y" ]; [] ];
      now 102L;
      ex_ok_n 2)
    50 true;
  chunk "chunk.titles_empty"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [];
      now 103L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.titles_limit0"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [];
      now 104L;
      ex_ok_n 2)
    0 false;
  chunk "chunk.titles_text"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_text_json ]);
      q_ok [ [ Some "s1" ] ];
      ex_ok_n 2;
      now 105L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.titles_query_err"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "v2 fail";
      ex_ok0 ())
    50 false;
  chunk "chunk.titles_reindex_err"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [ [ Some "s1" ] ];
      ex_err 0 "reindex fail";
      ex_ok0 ())
    50 false;
  chunk "chunk.titles_write_err"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [];
      now 106L;
      ex_err 0 "kv write fail";
      ex_ok0 ())
    50 false;
  chunk "chunk.begin_err" (fun () -> ex_err 0 "locked") 50 false;
  chunk "chunk.commit_err"
    (fun () ->
      ex_ok0 ();
      one_ok None;
      ex_err 0 "commit fail")
    50 false;
  (* build_chunk messages *)
  let messages_json =
    state_json { base_state with phase = `Messages; processed = 2 }
  in
  let messages_text_json =
    state_json
      { base_state with layout = Text; phase = `Messages; processed = 2 }
  in
  chunk "chunk.msgs_done"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok
        [
          [ Some "m3"; Some "s1"; Some "1"; Some "100" ];
          [ Some "m2"; Some "s1"; Some "0"; Some "0" ];
          [ Some "m1"; Some "s2"; Some "1"; Some "bad" ];
        ];
      ex_ok_n 4;
      now 200L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.msgs_budget"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok
        [
          [ Some "m3"; Some "s1"; Some "1"; Some "900000" ];
          [ Some "m2"; Some "s1"; Some "1"; Some "900000" ];
          [ Some "m1"; Some "s1"; Some "1"; Some "10" ];
        ];
      ex_ok_n 4;
      now 201L;
      ex_ok_n 2)
    3 false;
  chunk "chunk.msgs_full_not_done"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some
           [
             Some
               (state_json
                  {
                    base_state with
                    phase = `Messages;
                    after = Some "m9";
                  });
           ]);
      q_ok
        [
          [ Some "m8"; Some "s1"; Some "0"; Some "0" ];
          [ Some "m7"; Some "s1"; Some "0"; Some "0" ];
        ];
      now 202L;
      ex_ok_n 2)
    2 false;
  chunk "chunk.msgs_empty"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok [];
      now 203L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.msgs_skip_text"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_text_json ]);
      q_ok [ [ Some "m1"; Some "s1"; Some "1"; Some "10" ] ];
      now 204L;
      ex_ok_n 2)
    50 true;
  chunk "chunk.msgs_bad_rows"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok
        [
          [ None; Some "s1"; Some "1"; Some "10" ];
          [ Some "m2"; None; Some "1"; Some "10" ];
          [ Some "m1"; Some "s1"; None; Some "10" ];
          [ Some "m0"; Some "s1"; Some "1"; None ];
          [ Some "mx"; Some "s1"; Some "1" ];
        ];
      now 205L;
      ex_ok_n 2)
    50 false;
  chunk "chunk.msgs_query_err"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_err 0 "msg fail";
      ex_ok0 ())
    50 false;
  (* fail / retry / state *)
  scenario "fail.building"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      now 300L;
      ex_ok_n 2)
    (fun () -> show_unit (S.fail db "chunk exploded"));
  scenario "fail.done"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some [ Some (state_json { base_state with status = `Done }) ]);
      ex_ok0 ())
    (fun () -> show_unit (S.fail db "x"));
  scenario "fail.no_state"
    (fun () ->
      ex_ok0 ();
      one_ok None;
      ex_ok0 ())
    (fun () -> show_unit (S.fail db "x"));
  scenario "fail.begin_err" (fun () -> ex_err 0 "locked") (fun () ->
      show_unit (S.fail db "x"));
  scenario "retry.failed"
    (fun () ->
      ex_ok0 ();
      one_ok
        (Some
           [
             Some
               (state_json
                  {
                    base_state with
                    status = `Failed;
                    phase = `Messages;
                    after = Some "m1";
                    processed = 9;
                    skipped = 2;
                    error = Some "old";
                  });
           ]);
      now 301L;
      ex_ok_n 2)
    (fun () -> show_unit (S.retry db));
  scenario "retry.building"
    (fun () ->
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      ex_ok0 ())
    (fun () -> show_unit (S.retry db));
  scenario "state.current"
    (fun () -> one_ok (Some [ Some building_json ]))
    (fun () -> show_state_opt_result (S.state db));
  scenario "state.old_version"
    (fun () ->
      one_ok (Some [ Some (state_json { base_state with version = 0 }) ]))
    (fun () -> show_state_opt_result (S.state db));
  scenario "state.err" (fun () -> one_err 0 "kv fail") (fun () ->
      show_state_opt_result (S.state db));
  (* build_all *)
  scenario "build_all.unsupported"
    (fun () ->
      q_ok [];
      ex_err 0 "no json")
    (fun () -> show_unit (S.build_all db));
  scenario "build_all.newer"
    (fun () ->
      q_ok [];
      ex_ok0 ();
      one_ok (Some [ Some {|{"version":9}|} ]))
    (fun () -> show_unit (S.build_all db));
  scenario "build_all.done"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok
        (Some [ Some (state_json { base_state with status = `Done }) ]))
    (fun () -> show_unit (S.build_all db));
  scenario "build_all.ensure_err" (fun () -> q_err 0 "master fail") (fun () ->
      show_unit (S.build_all db));
  (* ready building; titles chunk (1 id <50 -> messages), messages
     chunk empty -> done *)
  scenario "build_all.loop"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]);
      (* chunk 1 *)
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [ [ Some "s1" ] ];
      ex_ok_n 4;
      now 400L;
      ex_ok_n 2;
      (* chunk 2 *)
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok [];
      now 401L;
      ex_ok_n 2)
    (fun () -> show_unit (S.build_all db));
  (* chunk fails, skip succeeds, then done *)
  scenario "build_all.skip_once"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]);
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "titles boom";
      ex_ok0 ();
      (* rollback *)
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_ok [ [ Some "s1" ] ];
      now 402L;
      ex_ok_n 2;
      ex_ok0 ();
      one_ok (Some [ Some messages_json ]);
      q_ok [];
      now 403L;
      ex_ok_n 2)
    (fun () -> show_unit (S.build_all db));
  (* chunk fails twice -> fail marks failed, error returned *)
  scenario "build_all.fail_twice"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]);
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "first boom";
      ex_ok0 ();
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "second boom";
      ex_ok0 ();
      (* fail *)
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      now 404L;
      ex_ok_n 2)
    (fun () -> show_unit (S.build_all db));
  (* fail itself errors *)
  scenario "build_all.fail_err"
    (fun () ->
      q_ok (name_rows all_compact);
      ex_ok_n 2;
      one_ok (Some [ Some building_json ]);
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "first boom";
      ex_ok0 ();
      ex_ok0 ();
      one_ok (Some [ Some building_json ]);
      q_err 0 "second boom";
      ex_ok0 ();
      ex_err 0 "fail locked")
    (fun () -> show_unit (S.build_all db))
  ;
  (* list_sessions / search *)
  let summary_row id title =
    [
      Some id;
      title;
      Some "/work";
      Some "1700000000000";
      Some "1700000060000";
      None;
    ]
  in
  scenario "list.default"
    (fun () ->
      q_ok [ summary_row "s2" (Some "Two"); summary_row "s1" None ])
    (fun () -> show_json_result (S.list_sessions db input0));
  scenario "list.page_next"
    (fun () ->
      q_ok
        [
          summary_row "s3" (Some "Three");
          summary_row "s2" (Some "Two");
          summary_row "s1" (Some "One");
        ])
    (fun () ->
      show_json_result
        (S.list_sessions db { input0 with limit = Some 2; offset = Some 5 }));
  scenario "list.clamp_limit"
    (fun () -> q_ok [ summary_row "s1" (Some "One") ])
    (fun () ->
      show_json_result
        (S.list_sessions db { input0 with limit = Some 0; offset = Some (-3) }));
  scenario "list.clamp_limit_high"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result (S.list_sessions db { input0 with limit = Some 500 }));
  scenario "list.filters"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result
        (S.list_sessions db
           {
             input0 with
             project_id = Some "p1";
             directory = Some "/a/b/";
             subagents = Some true;
           }));
  scenario "list.session_overrides"
    (fun () -> q_ok [ summary_row "s1" (Some "One") ])
    (fun () ->
      show_json_result
        (S.list_sessions db
           {
             input0 with
             session_id = Some "s1";
             project_id = Some "p1";
             subagents = Some false;
           }));
  scenario "list.bad_rows_next"
    (fun () ->
      q_ok
        [
          [ None; Some "T"; Some "/d"; Some "0"; Some "0"; None ];
          summary_row "s1" (Some "One");
          summary_row "s0" (Some "Zero");
        ])
    (fun () ->
      show_json_result (S.list_sessions db { input0 with limit = Some 1 }));
  scenario "list.err" (fun () -> q_err 0 "v2 fail") (fun () ->
      show_json_result (S.list_sessions db input0));
  scenario "search.no_query"
    (fun () -> q_ok [ summary_row "s1" (Some "One") ])
    (fun () -> show_json_result (S.search db input0));
  scenario "search.blank_query"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "   " }));
  scenario "search.symbols_only" (fun () -> ()) (fun () ->
      show_json_result (S.search db { input0 with query = Some "!!! ???" }));
  let hit source session = [ Some source; Some session; Some "-1.5" ] in
  scenario "search.basic"
    (fun () ->
      q_ok [ hit "s1" "s1"; hit "m1" "s1"; hit "m2" "s2" ];
      q_ok [ summary_row "s1" (Some "Hello world"); summary_row "s2" (Some "Other") ];
      q_ok
        [
          [ Some "m1"; Some "user"; Some "1700000000000"; Some {|{"text":"hello there world"}|} ];
          [ Some "m2"; Some "assistant"; Some "1700000060000"; Some {|{"content":[{"type":"text","text":"world peace"}]}|} ];
        ])
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello world" }));
  scenario "search.grouping"
    (fun () ->
      q_ok
        [
          hit "m1" "s1";
          hit "m1" "s1";
          hit "m2" "s1";
          hit "m3" "s1";
          hit "m4" "s1";
          hit "m5" "s2";
          hit "m6" "s3";
          [ None; Some "s9"; Some "0" ];
          [ Some "m7"; None; Some "0" ];
          [ Some "m8"; Some "s9" ];
        ];
      q_ok [ summary_row "s1" (Some "One"); summary_row "s2" (Some "Two") ];
      q_ok
        [
          [ Some "m1"; Some "user"; Some "0"; Some {|{"text":"alpha one"}|} ];
          [ Some "m2"; Some "user"; Some "0"; Some {|{"text":"alpha two"}|} ];
          [ Some "m3"; Some "compaction"; Some "0"; Some {|{"status":"completed","summary":"alpha three"}|} ];
          [ Some "m5"; Some "user"; Some "0"; Some {|{"text":""}|} ];
        ])
    (fun () ->
      show_json_result
        (S.search db { input0 with query = Some "alpha"; limit = Some 2 }));
  scenario "search.no_hits" (fun () -> q_ok []) (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.missing_session"
    (fun () ->
      q_ok [ hit "m1" "ghost" ];
      q_ok [];
      q_ok
        [ [ Some "m1"; Some "user"; Some "0"; Some {|{"text":"hello"}|} ] ])
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.title_only_no_messages"
    (fun () ->
      q_ok [ hit "s1" "s1" ];
      q_ok [ summary_row "s1" (Some "Hello title") ])
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.empty_title_match"
    (fun () ->
      q_ok [ hit "s1" "s1" ];
      q_ok [ summary_row "s1" (Some "") ])
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.fts_syntax"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result
        (S.search db { input0 with query = Some "\"hello world\" AND x*" }));
  scenario "search.fts_fallback"
    (fun () ->
      q_err 0 "fts syntax error";
      q_ok [])
    (fun () ->
      show_json_result
        (S.search db { input0 with query = Some "hello AND world" }));
  scenario "search.fts_fallback_fail"
    (fun () ->
      q_err 0 "fts syntax error";
      q_err 0 "still bad")
    (fun () ->
      show_json_result
        (S.search db { input0 with query = Some "hello AND world" }));
  scenario "search.plain_fail" (fun () -> q_err 0 "no index") (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.filters"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result
        (S.search db
           {
             input0 with
             query = Some "hello";
             project_id = Some "p1";
             directory = Some "/a/";
             subagents = Some false;
             limit = Some 100;
           }));
  scenario "search.session_filter"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result
        (S.search db
           {
             input0 with
             query = Some "hello";
             session_id = Some "s1";
             project_id = Some "p1";
             limit = Some 1;
           }));
  scenario "search.folded_query"
    (fun () -> q_ok [])
    (fun () ->
      show_json_result
        (S.search db { input0 with query = Some "Æsop ß" }));
  scenario "search.session_rows_err"
    (fun () ->
      q_ok [ hit "s1" "s1" ];
      q_err 0 "v2 fail")
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  scenario "search.message_rows_err"
    (fun () ->
      q_ok [ hit "m1" "s1" ];
      q_ok [ summary_row "s1" (Some "One") ];
      q_err 0 "msg fail")
    (fun () ->
      show_json_result (S.search db { input0 with query = Some "hello" }));
  (* direct wrappers / exhausted scripts *)
  scenario "wrap.exec_ok"
    (fun () -> ex_ok [ "a"; "b" ])
    (fun () -> show_result (String.concat ",") (S.exec db "SELECT 1;"));
  scenario "wrap.exec_err_kinds"
    (fun () ->
      ex_err 1 "gone";
      ex_err 2 "decode";
      ex_err 3 "invalid";
      ex_err 0 "plain")
    (fun () ->
      String.concat "|"
        (List.map
           (fun _ -> show_result (String.concat ",") (S.exec db "X;"))
           [ 1; 2; 3; 4 ]));
  scenario "wrap.query_one_ok"
    (fun () -> one_ok (Some [ Some "v"; None ]))
    (fun () ->
      show_result
        (function
          | None -> "none"
          | Some row ->
              String.concat ","
                (List.map (function None -> "NULL" | Some v -> v) row))
        (S.query_one db [ "a"; "b" ] "FROM t"));
  scenario "wrap.exhausted" (fun () -> ()) (fun () ->
      let a = show_result (String.concat ",") (S.exec db "X;") in
      let b =
        show_result
          (fun rows -> string_of_int (List.length rows))
          (S.query_rows db [ "a" ] "FROM t")
      in
      let c = show_result (fun _ -> "row") (S.query_one db [ "a" ] "FROM t") in
      String.concat "|" [ a; b; c ]);
  print "done" "1"
