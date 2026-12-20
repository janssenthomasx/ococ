(* form_present oracle: real lib/form_present.ml + lib/tui_util.ml graphemes. *)
let esc s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' && c <> '|' then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let bstr b = if b then "true" else "false"
let line tag label value = Printf.printf "%s|%s|%s\n" tag label value

let answers_s answers =
  Json.to_string
    (Json.Array (List.map (fun (k, v) -> Json.Array [ Json.String k; v ]) answers))

let view_s (v : Form_present.view) outcome =
  Printf.sprintf "tab=%d|sel=%d|ed=%s|text=%s|err=%s|answers=%s|outcome=%s"
    v.tab v.selected (bstr v.editing) (esc v.text) (esc v.error)
    (answers_s v.answers)
    (match outcome with
     | None -> "-"
     | Some Form_present.Cancelled -> "cancelled"
     | Some (Form_present.Answered a) -> "answered:" ^ answers_s a)

let fld key type_ required custom default options : Form_present.field =
  { key; title = None; description = None; type_; required; custom; default; options }

let fldt key title desc type_ required custom default options : Form_present.field =
  { key; title; description = desc; type_; required; custom; default; options }

let run_script label fields keys =
  let view = ref (Form_present.create_view ~title:"T" ~fields) in
  line "script" (label ^ "-create") (view_s !view None);
  List.iteri
    (fun i key ->
      let v, outcome = Form_present.step_view !view key in
      view := v;
      line "script" (Printf.sprintf "%s-%02d" label i) (view_s v outcome))
    keys

let scripts () =
  run_script "s01" [fld "ok" "boolean" true false None []] [Form_present.Enter_key];
  run_script "s02" [fld "ok" "boolean" true false None []] [Form_present.Down_key; Form_present.Enter_key];
  run_script "s03" [fld "ok" "boolean" true false None []] [Form_present.Up_key; Form_present.Enter_key];
  run_script "s04" [fld "ok" "boolean" true false None []] [Form_present.Escape_key];
  run_script "s05" [fld "ok" "boolean" true false None []] [(Form_present.Char_key "k"); (Form_present.Char_key "j"); Form_present.Enter_key];
  run_script "s06" [fld "ok" "boolean" true false None []] [(Form_present.Char_key "2")];
  run_script "s07" [fld "ok" "boolean" true false None []] [(Form_present.Char_key "3"); Form_present.Enter_key];
  run_script "s08" [fld "ok" "boolean" true false None []] [Form_present.Tab_key; Form_present.Enter_key];
  run_script "s09" [fld "color" "string" false false None [("red", "Red", (Some "warm")); ("green", "Green", None); ("blue", "Blue", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key];
  run_script "s10" [fld "color" "string" false false None [("red", "Red", (Some "warm")); ("green", "Green", None); ("blue", "Blue", None)]] [Form_present.Enter_key];
  run_script "s11" [fld "color" "string" false false None [("red", "Red", (Some "warm")); ("green", "Green", None); ("blue", "Blue", None)]] [(Form_present.Char_key "3")];
  run_script "s12" [fld "pick" "string" false true None [("a", "A", None); ("b", "B", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key; (Form_present.Char_key "pink"); Form_present.Enter_key];
  run_script "s13" [fld "pick" "string" false true None [("a", "A", None); ("b", "B", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key; Form_present.Escape_key; Form_present.Enter_key; (Form_present.Char_key "x"); Form_present.Tab_key; Form_present.Enter_key];
  run_script "s14" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Enter_key; Form_present.Down_key; Form_present.Enter_key; Form_present.Up_key; Form_present.Enter_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s15" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Space_key; Form_present.Down_key; Form_present.Space_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s16" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key; (Form_present.Char_key "  custom1 "); Form_present.Enter_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s17" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Tab_key; Form_present.Enter_key];
  run_script "s18" [fld "n" "number" true false None []] [(Form_present.Char_key "42"); Form_present.Enter_key];
  run_script "s19" [fld "n" "number" true false None []] [(Form_present.Char_key "4.5"); Form_present.Enter_key];
  run_script "s20" [fld "n" "number" true false None []] [Form_present.Enter_key; (Form_present.Char_key "7"); Form_present.Enter_key];
  run_script "s21" [fld "n" "number" true false None []] [(Form_present.Char_key "abc"); Form_present.Enter_key; Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Backspace_key; (Form_present.Char_key "1e3"); Form_present.Enter_key];
  run_script "s22" [fld "n" "number" true false None []] [(Form_present.Char_key "0.30000000000000004"); Form_present.Enter_key];
  run_script "s23" [fld "n" "number" true false None []] [(Form_present.Char_key "1e20"); Form_present.Enter_key];
  run_script "s24" [fld "n" "number" true false None []] [(Form_present.Char_key "4611686018427387904"); Form_present.Enter_key];
  run_script "s25" [fld "n" "number" true false None []] [(Form_present.Char_key "9999999999999"); Form_present.Enter_key];
  run_script "s26" [fld "n" "number" true false None []] [(Form_present.Char_key "1.5e-10"); Form_present.Enter_key];
  run_script "s27" [fld "n" "number" true false None []] [(Form_present.Char_key "inf"); Form_present.Enter_key];
  run_script "s28" [fld "n" "number" true false None []] [(Form_present.Char_key "nan"); Form_present.Enter_key];
  run_script "s29" [fld "n" "number" true false None []] [(Form_present.Char_key "  2.50  "); Form_present.Enter_key];
  run_script "s30" [fld "n" "number" true false None []] [(Form_present.Char_key "5e-324"); Form_present.Enter_key];
  run_script "s31" [fld "n" "number" true false None []] [(Form_present.Char_key "0.00001"); Form_present.Enter_key];
  run_script "s32" [fld "n" "number" true false None []] [(Form_present.Char_key "0.0001"); Form_present.Enter_key];
  run_script "s33" [fld "n" "number" true false None []] [(Form_present.Char_key "1234567890123.5"); Form_present.Enter_key];
  run_script "s34" [fld "n" "number" true false None []] [(Form_present.Char_key "-0"); Form_present.Enter_key];
  run_script "s35" [fld "n" "number" true false None []] [(Form_present.Char_key "2.675"); Form_present.Enter_key];
  run_script "s36" [fld "n" "number" true false None []] [(Form_present.Char_key "9999999999999.5"); Form_present.Enter_key];
  run_script "s37" [fld "i" "integer" false false (Some "3") []] [Form_present.Enter_key];
  run_script "s38" [fld "i" "integer" false false (Some "3") []] [(Form_present.Char_key "4.5"); Form_present.Enter_key; Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Enter_key];
  run_script "s39" [fld "i" "integer" false false (Some "3") []] [Form_present.Backspace_key; Form_present.Enter_key];
  run_script "s40" [fld "name" "string" true false (Some "bob") []] [Form_present.Enter_key];
  run_script "s41" [fld "name" "string" true false (Some "bob") []] [(Form_present.Char_key "x"); Form_present.Backspace_key; Form_present.Enter_key];
  run_script "s42" [fld "name" "string" true false (Some "bob") []] [Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Enter_key; (Form_present.Char_key "al"); Form_present.Enter_key];
  run_script "s43" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [Form_present.Enter_key; (Form_present.Char_key "5"); Form_present.Enter_key; Form_present.Enter_key; Form_present.Tab_key; Form_present.Down_key; Form_present.Enter_key; Form_present.Enter_key];
  run_script "s44" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [Form_present.Tab_key; Form_present.Tab_key; Form_present.Tab_key; Form_present.Enter_key; Form_present.Shift_tab_key; Form_present.Shift_tab_key; Form_present.Shift_tab_key; (Form_present.Char_key "9"); Form_present.Tab_key; Form_present.Tab_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s45" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [Form_present.Escape_key];
  run_script "s46" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [Form_present.Down_key; Form_present.Tab_key; Form_present.Tab_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s47" [fld "t1" "string" false false None []; fld "i1" "integer" false false (Some "7") []; fld "b2" "boolean" false false (Some "true") []] [(Form_present.Char_key "hello"); Form_present.Tab_key; Form_present.Enter_key; Form_present.Enter_key; Form_present.Enter_key];
  run_script "s48" [fld "t1" "string" false false None []; fld "i1" "integer" false false (Some "7") []; fld "b2" "boolean" false false (Some "true") []] [Form_present.Tab_key; Form_present.Tab_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s49" [] [Form_present.Enter_key];
  run_script "s50" [] [Form_present.Tab_key; Form_present.Escape_key];
  run_script "s51" [fld "tags" "multiselect" false false None [("x", "X", None); ("y", "Y", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s52" [fld "color" "string" false false (Some "purple") [("red", "Red", None); ("green", "Green", None)]] [Form_present.Enter_key];
  run_script "s53" [fld "color" "string" false false (Some "purple") [("red", "Red", None); ("green", "Green", None)]] [Form_present.Down_key; Form_present.Enter_key];
  run_script "s54" [fld "n" "number" false false (Some "2.5") []] [Form_present.Enter_key];
  run_script "s55" [fld "n" "number" false false (Some "2.5") []] [Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Backspace_key; (Form_present.Char_key "0.125"); Form_present.Enter_key];
  run_script "s56" [fld "ok" "boolean" false false (Some "yes") []] [Form_present.Enter_key];
  run_script "s57" [fldt "w" (Some "Weird Title") (Some "desc") "weird" false false None [("o1", "One", None); ("o2", "Two", None)]] [Form_present.Enter_key; Form_present.Enter_key];
  run_script "s58" [fld "pick" "string" false true None [("a", "A", None); ("b", "B", None)]] [(Form_present.Char_key "1")];
  run_script "s59" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [(Form_present.Char_key "3"); Form_present.Tab_key; Form_present.Enter_key];
  run_script "s60" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [(Form_present.Char_key "4"); (Form_present.Char_key "zz"); Form_present.Space_key; Form_present.Enter_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s61" [fld "n" "number" true false None []] [(Form_present.Char_key "1_000"); Form_present.Enter_key];
  run_script "s62" [fld "n" "number" true false None []] [(Form_present.Char_key "0x1p4"); Form_present.Enter_key];
  run_script "s63" [fld "n" "number" true false None []] [(Form_present.Char_key "1e400"); Form_present.Enter_key];
  run_script "s64" [fld "n" "number" true false None []] [(Form_present.Char_key "-1e400"); Form_present.Enter_key];
  run_script "s65" [fld "n" "number" true false None []] [(Form_present.Char_key ".5"); Form_present.Enter_key];
  run_script "s66" [fld "n" "number" true false None []] [(Form_present.Char_key "5."); Form_present.Enter_key];
  run_script "s68" [fld "name" "string" true false (Some "bob") []] [Form_present.Backspace_key; Form_present.Backspace_key; Form_present.Backspace_key; (Form_present.Char_key "e\xcc\x81"); Form_present.Backspace_key; (Form_present.Char_key "\xf0\x9f\x87\xab\xf0\x9f\x87\xb7"); Form_present.Backspace_key; (Form_present.Char_key "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7"); Form_present.Backspace_key; (Form_present.Char_key "x\x0d\x0a"); Form_present.Backspace_key; (Form_present.Char_key "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbd"); Form_present.Backspace_key; (Form_present.Char_key "1\xef\xb8\x8f\xe2\x83\xa3"); Form_present.Backspace_key; (Form_present.Char_key "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7"); Form_present.Backspace_key; (Form_present.Char_key "\xe1\x84\x80\xe1\x85\xa1\xe1\x86\xa8"); Form_present.Backspace_key; (Form_present.Char_key "a\xc3\xbf\xc3\xbf"); Form_present.Backspace_key; (Form_present.Char_key "ok"); Form_present.Enter_key];
  run_script "s69" [fld "n" "number" true false None []] [(Form_present.Char_key "3.14159265358979"); Form_present.Enter_key];
  run_script "s70" [fld "n" "number" true false None []] [(Form_present.Char_key "2e-324"); Form_present.Enter_key];
  run_script "s71" [fld "n" "number" true false None []] [(Form_present.Char_key "4.9406564584124654e-324"); Form_present.Enter_key];
  run_script "s72" [fld "n" "number" true false None []] [(Form_present.Char_key "1.7976931348623157e308"); Form_present.Enter_key];
  run_script "s73" [fld "n" "number" true false None []] [(Form_present.Char_key "0.1"); Form_present.Enter_key];
  run_script "s74" [fld "n" "number" true false None []] [(Form_present.Char_key "100000000000000000000"); Form_present.Enter_key];
  run_script "s75" [fld "i" "integer" false false (Some "3") []] [(Form_present.Char_key "9223372036854775807"); Form_present.Enter_key];
  run_script "s76" [fld "ok" "boolean" true false None []] [Form_present.Space_key; Form_present.Enter_key];
  run_script "s77" [fld "color" "string" false false None [("red", "Red", (Some "warm")); ("green", "Green", None); ("blue", "Blue", None)]] [Form_present.Space_key; Form_present.Down_key; Form_present.Space_key; Form_present.Enter_key];
  run_script "s78" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Up_key; Form_present.Enter_key; Form_present.Escape_key; Form_present.Enter_key; (Form_present.Char_key "q"); Form_present.Tab_key; Form_present.Enter_key];
  run_script "s79" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [(Form_present.Char_key "j"); (Form_present.Char_key "k"); Form_present.Enter_key; (Form_present.Char_key "j"); Form_present.Enter_key; Form_present.Backspace_key; (Form_present.Char_key "8"); Form_present.Enter_key];
  run_script "s80" [fld "pick" "string" false true None [("a", "A", None); ("b", "B", None)]] [Form_present.Down_key; Form_present.Down_key; Form_present.Enter_key; (Form_present.Char_key "  spaced  "); Form_present.Enter_key];
  run_script "s81" [fld "n" "number" true false None []] [(Form_present.Char_key "-nan"); Form_present.Enter_key];
  run_script "s82" [fld "n" "number" true false None []] [(Form_present.Char_key "123456789.123456789"); Form_present.Enter_key];
  run_script "s83" [fld "n" "number" true false None []] [(Form_present.Char_key "0.5"); Form_present.Enter_key];
  run_script "s84" [fld "n" "number" true false None []] [(Form_present.Char_key "100"); Form_present.Enter_key];
  run_script "s85" [fld "tags" "multiselect" false true None [("x", "X", None); ("y", "Y", None); ("z", "Z", None)]] [Form_present.Enter_key; Form_present.Enter_key; Form_present.Tab_key; Form_present.Enter_key];
  run_script "s86" [fld "b1" "boolean" false false None []; fld "n1" "number" true false None []; fld "m1" "multiselect" false true None [("p", "P", None); ("q", "Q", None)]; fld "s1" "string" false false None [("u", "U", None); ("v", "V", None)]] [Form_present.Tab_key; (Form_present.Char_key "3.7"); Form_present.Shift_tab_key; Form_present.Tab_key; Form_present.Enter_key];
  ()

let direct () =
  let boolf = fld "ok" "boolean" true false None [] in
  let strf = fld "s" "string" false false None [ ("a", "A", None) ] in
  let textf = fld "t" "string" false false None [] in
  let numf = fld "n" "number" false false None [] in
  let intf = fld "i" "integer" false false None [] in
  let multf = fld "m" "multiselect" false true None [ ("x", "X", Some "dx") ] in
  let custf = fld "c" "string" false true None [ ("a", "A", None) ] in
  let weirdf = fld "w" "weird" false false None [ ("o", "O", None) ] in
  List.iteri
    (fun i f ->
      line "field" (Printf.sprintf "f%02d" i)
        (Printf.sprintf "textual=%s|custom=%s|label=%s|rows=%s"
           (bstr (Form_present.textual f)) (bstr (Form_present.has_custom f))
           (esc (Form_present.field_label f))
           (String.concat ";"
              (List.map
                 (fun (v, l, d) ->
                   Json.to_string v ^ ":" ^ esc l ^ ":"
                   ^ (match d with None -> "-" | Some d -> esc d))
                 (Form_present.rows f)))))
    [ boolf; strf; textf; numf; intf; multf; custf; weirdf ];
  let v1 = Form_present.create_view ~title:"T" ~fields:[ boolf ] in
  line "direct" "d00" (Printf.sprintf "single=%s|confirm=%s|action=%s|count=%d"
    (bstr (Form_present.single v1)) (bstr (Form_present.confirm v1))
    (Form_present.action_label v1) (Form_present.answered_count v1));
  let v2 = Form_present.create_view ~title:"T" ~fields:[ strf; numf ] in
  line "direct" "d01" (Printf.sprintf "single=%s|confirm=%s|action=%s|disp0=%s|disp1=%s|valid=%s"
    (bstr (Form_present.single v2)) (bstr (Form_present.confirm v2))
    (Form_present.action_label v2)
    (esc (Form_present.display_value v2 strf))
    (esc (Form_present.display_value v2 numf))
    (match Form_present.validate v2 with None -> "-" | Some e -> esc e));
  let v3 = Form_present.select_tab v2 2 in
  line "direct" "d02" (view_s v3 None);
  let v4 = Form_present.select_option v2 7 in
  line "direct" "d03" (view_s v4 None);
  let v5, o5 = Form_present.confirm_option v2 in
  line "direct" "d04" (view_s v5 o5);
  let v6 = Form_present.create_view ~title:"T" ~fields:[ multf ] in
  line "direct" "d05" (Printf.sprintf "action=%s|disp=%s" (Form_present.action_label v6)
    (esc (Form_present.display_value v6 multf)));
  let v7, _ = Form_present.step_view v6 Form_present.Enter_key in
  line "direct" "d06" (Printf.sprintf "action=%s|disp=%s" (Form_present.action_label v7)
    (esc (Form_present.display_value v7 multf)));
  let v8 = Form_present.select_option v6 1 in
  line "direct" "d07" (Printf.sprintf "action=%s" (Form_present.action_label v8));
  let v9, _ = Form_present.step_view v8 Form_present.Enter_key in
  line "direct" "d08" (Printf.sprintf "action=%s|text=%s" (Form_present.action_label v9) (esc v9.text));
  Form_present.presenter := None;
  line "present" "p00" (match Form_present.present ~session_id:None ~title:"T" ~fields:[] ~timeout_ms:None with None -> "none" | Some _ -> "some");
  Form_present.presenter := Some (fun ~session_id:_ ~title:_ ~fields:_ ~timeout_ms:_ -> Some (Form_present.Answered [ ("k", Json.String "v") ]));
  line "present" "p01" (match Form_present.present ~session_id:(Some "s") ~title:"T" ~fields:[] ~timeout_ms:(Some 5) with None -> "none" | Some Form_present.Cancelled -> "cancelled" | Some (Form_present.Answered a) -> "answered:" ^ answers_s a);
  Form_present.presenter := Some (fun ~session_id:_ ~title:_ ~fields:_ ~timeout_ms:_ -> Some Form_present.Cancelled);
  line "present" "p02" (match Form_present.present ~session_id:None ~title:"T" ~fields:[] ~timeout_ms:None with None -> "none" | Some Form_present.Cancelled -> "cancelled" | Some (Form_present.Answered a) -> "answered:" ^ answers_s a);
  Form_present.presenter := Some (fun ~session_id:_ ~title:_ ~fields:_ ~timeout_ms:_ -> None);
  line "present" "p03" (match Form_present.present ~session_id:None ~title:"T" ~fields:[] ~timeout_ms:None with None -> "none" | Some _ -> "some");
  Form_present.presenter := None;
  ()

let grapheme_cases () =
  line "grapheme" "g00" (String.concat "|" (List.map esc (Tui_util.graphemes "hello")));
  line "droplast" "g00" (esc (Form_present.drop_last "hello"));
  line "grapheme" "g01" (String.concat "|" (List.map esc (Tui_util.graphemes "e\xcc\x81x")));
  line "droplast" "g01" (esc (Form_present.drop_last "e\xcc\x81x"));
  line "grapheme" "g02" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x87\xab\xf0\x9f\x87\xb7\xf0\x9f\x87\xa9\xf0\x9f\x87\xaa")));
  line "droplast" "g02" (esc (Form_present.drop_last "\xf0\x9f\x87\xab\xf0\x9f\x87\xb7\xf0\x9f\x87\xa9\xf0\x9f\x87\xaa"));
  line "grapheme" "g03" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x87\xa6\xf0\x9f\x87\xa7\xf0\x9f\x87\xa8")));
  line "droplast" "g03" (esc (Form_present.drop_last "\xf0\x9f\x87\xa6\xf0\x9f\x87\xa7\xf0\x9f\x87\xa8"));
  line "grapheme" "g04" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7\xe2\x80\x8d\xf0\x9f\x91\xa6")));
  line "droplast" "g04" (esc (Form_present.drop_last "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7\xe2\x80\x8d\xf0\x9f\x91\xa6"));
  line "grapheme" "g05" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x8f\xb3\xef\xb8\x8f\xe2\x80\x8d\xf0\x9f\x8c\x88")));
  line "droplast" "g05" (esc (Form_present.drop_last "\xf0\x9f\x8f\xb3\xef\xb8\x8f\xe2\x80\x8d\xf0\x9f\x8c\x88"));
  line "grapheme" "g06" (String.concat "|" (List.map esc (Tui_util.graphemes "a\xcc\x81\xcc\xa7")));
  line "droplast" "g06" (esc (Form_present.drop_last "a\xcc\x81\xcc\xa7"));
  line "grapheme" "g07" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7")));
  line "droplast" "g07" (esc (Form_present.drop_last "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7"));
  line "grapheme" "g08" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe1\x84\x80\xe1\x85\xa1\xe1\x86\xa8")));
  line "droplast" "g08" (esc (Form_present.drop_last "\xe1\x84\x80\xe1\x85\xa1\xe1\x86\xa8"));
  line "grapheme" "g09" (String.concat "|" (List.map esc (Tui_util.graphemes "\xea\xb0\x81")));
  line "droplast" "g09" (esc (Form_present.drop_last "\xea\xb0\x81"));
  line "grapheme" "g10" (String.concat "|" (List.map esc (Tui_util.graphemes "\x0d\x0a")));
  line "droplast" "g10" (esc (Form_present.drop_last "\x0d\x0a"));
  line "grapheme" "g11" (String.concat "|" (List.map esc (Tui_util.graphemes "a\x0db")));
  line "droplast" "g11" (esc (Form_present.drop_last "a\x0db"));
  line "grapheme" "g12" (String.concat "|" (List.map esc (Tui_util.graphemes "a\x0ab")));
  line "droplast" "g12" (esc (Form_present.drop_last "a\x0ab"));
  line "grapheme" "g13" (String.concat "|" (List.map esc (Tui_util.graphemes "a\x07b")));
  line "droplast" "g13" (esc (Form_present.drop_last "a\x07b"));
  line "grapheme" "g14" (String.concat "|" (List.map esc (Tui_util.graphemes "\xd8\x80a")));
  line "droplast" "g14" (esc (Form_present.drop_last "\xd8\x80a"));
  line "grapheme" "g15" (String.concat "|" (List.map esc (Tui_util.graphemes "a\xe0\xa4\xbe")));
  line "droplast" "g15" (esc (Form_present.drop_last "a\xe0\xa4\xbe"));
  line "grapheme" "g16" (String.concat "|" (List.map esc (Tui_util.graphemes "x\xe2\x80\x8d")));
  line "droplast" "g16" (esc (Form_present.drop_last "x\xe2\x80\x8d"));
  line "grapheme" "g17" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe2\x80\x8dx")));
  line "droplast" "g17" (esc (Form_present.drop_last "\xe2\x80\x8dx"));
  line "grapheme" "g18" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbd\xf0\x9f\x91\x8d")));
  line "droplast" "g18" (esc (Form_present.drop_last "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbd\xf0\x9f\x91\x8d"));
  line "grapheme" "g19" (String.concat "|" (List.map esc (Tui_util.graphemes "1\xef\xb8\x8f\xe2\x83\xa32")));
  line "droplast" "g19" (esc (Form_present.drop_last "1\xef\xb8\x8f\xe2\x83\xa32"));
  line "grapheme" "g20" (String.concat "|" (List.map esc (Tui_util.graphemes "a\xc3\xbf\xc3\xbfb")));
  line "droplast" "g20" (esc (Form_present.drop_last "a\xc3\xbf\xc3\xbfb"));
  line "grapheme" "g21" (String.concat "|" (List.map esc (Tui_util.graphemes "\xef\xbf\xbd")));
  line "droplast" "g21" (esc (Form_present.drop_last "\xef\xbf\xbd"));
  line "grapheme" "g22" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe0\xa4\xa8\xe0\xa4\xae\xe0\xa4\xb8\xe0\xa5\x8d\xe0\xa4\xa4\xe0\xa5\x87")));
  line "droplast" "g22" (esc (Form_present.drop_last "\xe0\xa4\xa8\xe0\xa4\xae\xe0\xa4\xb8\xe0\xa5\x8d\xe0\xa4\xa4\xe0\xa5\x87"));
  line "grapheme" "g23" (String.concat "|" (List.map esc (Tui_util.graphemes "a\xcd\x8f")));
  line "droplast" "g23" (esc (Form_present.drop_last "a\xcd\x8f"));
  line "grapheme" "g24" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x8f\xb4\xf3\xa0\x81\xa7\xf3\xa0\x81\xa2\xf3\xa0\x81\xa5\xf3\xa0\x81\xae\xf3\xa0\x81\xa7\xf3\xa0\x81\xbf")));
  line "droplast" "g24" (esc (Form_present.drop_last "\xf0\x9f\x8f\xb4\xf3\xa0\x81\xa7\xf3\xa0\x81\xa2\xf3\xa0\x81\xa5\xf3\xa0\x81\xae\xf3\xa0\x81\xa7\xf3\xa0\x81\xbf"));
  line "grapheme" "g25" (String.concat "|" (List.map esc (Tui_util.graphemes "")));
  line "droplast" "g25" (esc (Form_present.drop_last ""));
  line "grapheme" "g26" (String.concat "|" (List.map esc (Tui_util.graphemes "a")));
  line "droplast" "g26" (esc (Form_present.drop_last "a"));
  line "grapheme" "g27" (String.concat "|" (List.map esc (Tui_util.graphemes "\xcc\x81")));
  line "droplast" "g27" (esc (Form_present.drop_last "\xcc\x81"));
  line "grapheme" "g28" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe0\xa4\x95\xe0\xa4\xbc\xe0\xa5\x8d\xe0\xa4\xb7")));
  line "droplast" "g28" (esc (Form_present.drop_last "\xe0\xa4\x95\xe0\xa4\xbc\xe0\xa5\x8d\xe0\xa4\xb7"));
  line "grapheme" "g29" (String.concat "|" (List.map esc (Tui_util.graphemes "\xf0\x9f\x98\x80\xf0\x9f\x98\x80")));
  line "droplast" "g29" (esc (Form_present.drop_last "\xf0\x9f\x98\x80\xf0\x9f\x98\x80"));
  line "grapheme" "g30" (String.concat "|" (List.map esc (Tui_util.graphemes "e\xcc\x81\xcc\xa7\xcd\x82")));
  line "droplast" "g30" (esc (Form_present.drop_last "e\xcc\x81\xcc\xa7\xcd\x82"));
  line "grapheme" "g31" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe0\xb8\x81\xe0\xb8\xb4")));
  line "droplast" "g31" (esc (Form_present.drop_last "\xe0\xb8\x81\xe0\xb8\xb4"));
  line "grapheme" "g32" (String.concat "|" (List.map esc (Tui_util.graphemes "\xe0\xb8\x81\xe0\xb9\x88")));
  line "droplast" "g32" (esc (Form_present.drop_last "\xe0\xb8\x81\xe0\xb9\x88"));
  ()

let () =
  scripts ();
  direct ();
  grapheme_cases ()

