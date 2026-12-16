open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("assert failed: " ^ name)

let close a b = Float.abs (a -. b) < 1e-9

let () =
  (* fuzzysort single: exact, substring-at-beginning, scattered *)
  (match Fuzzy.single_score "session" "session" with
   | Some s -> check "exact near 1" (s > 0.99 && s <= 1.0)
   | None -> check "exact" false);
  check "no match" (Fuzzy.single_score "zzz" "session" = None);
  check "empty search" (Fuzzy.single_score "" "session" = None);
  check "empty target" (Fuzzy.single_score "a" "" = None);
  (* prefix substring beats scattered subsequence *)
  (match
     ( Fuzzy.single_score "ses" "session list",
       Fuzzy.single_score "ses" "switches" )
   with
   | Some a, Some b -> check "prefix beats scattered" (a > b)
   | _ -> check "prefix/scattered present" false);
  (* word-beginning (camelCase) match beats mid-word *)
  (match
     (Fuzzy.single_score "fb" "fooBar", Fuzzy.single_score "fb" "fooxbar")
   with
   | Some a, Some b -> check "camel beginning" (a > b)
   | _ -> check "camel present" false);
  (* accents fold before matching, as remove_accents does
     (cli-rs fuzzy tests) *)
  List.iter
    (fun (search, target, plain) ->
      check
        ("accent " ^ target)
        (Fuzzy.single_score search target = Fuzzy.single_score search plain
        && Option.is_some (Fuzzy.single_score search target)))
    [
      ("cafe", "Café crème", "Cafe creme");
      ("ang", "Ångström", "Angstrom");
      ("cafe", "Cafe\u{301}", "Cafe");
      ("crème", "cream creme", "cream creme");
    ];
  check "no decomposition stays" (Fuzzy.single_score "o" "Ø" = None);
  check "greek accent stays" (Fuzzy.single_score "α" "ά" = None);
  check "js whitespace only search"
    (Fuzzy.single_score "\u{feff} " "\u{feff}" = None);
  (* spaces: every word must match somewhere across keys *)
  let targets =
    [
      ("Switch session", Some "session.list", Some "Session");
      ("New session", Some "session.new", Some "Session");
      ("Open editor", Some "prompt.editor", None);
      ("Toggle sidebar", None, Some "View");
      ("Session timeline", Some "session.timeline session timeline", Some "Session");
    ]
  in
  let keys (title, search_text, category) = [ Some title; category; search_text ] in
  let score scores _combined _index =
    match scores with
    | [ title; category; search ] -> (title *. 2.0) +. category +. search
    | _ -> 0.0
  in
  let go ?(threshold = 0.0) q =
    Fuzzy.go ~threshold ~keys ~score_fn:score q targets
  in
  check "session order" (go "session" = [ 1; 0; 4 ]);
  check "ses new words" (go "ses new" = [ 1 ]);
  check "new ses words" (go "new ses" = [ 1 ]);
  check "no match go" (go "zzz" = []);
  check "threshold filters" (go ~threshold:3.99 "session" = []);
  check "limit keeps best"
    (Fuzzy.go ~limit:1 ~keys ~score_fn:score "session" targets = [ 1 ]);
  (* dialog-select wiring: title weight 2 *)
  let item title category search_text =
    Tui_dialog.make_item ~value:title ~title ?category ~search_text ()
  in
  let items =
    [
      item "Switch session" (Some "Session") "session.list";
      item "New session" (Some "Session") "session.new";
      item "Toggle sidebar" (Some "View") "sidebar.toggle";
    ]
  in
  check "dialog visible_scored"
    (List.map
       (fun (i : Tui_dialog.item) -> i.title)
       (Tui_dialog.visible_scored "session" 0.0 items)
    = [ "New session"; "Switch session" ]);
  (* autocomplete wiring *)
  let opt value kind =
    Tui_input.completion_option ~kind ~display:value value
  in
  check "input filter"
    (List.map
       (fun (o : Tui_input.completion_option) -> o.value)
       (Tui_input.filter_options Tui_input.Command "mod"
          [ opt "models" Tui_input.OCommand; opt "compact" Tui_input.OCommand ])
    = [ "models" ]);
  (* graphemes: UAX #29 *)
  check "family zwj"
    (Tui_util.graphemes "a👨‍👩‍👧‍👦b" = [ "a"; "👨‍👩‍👧‍👦"; "b" ]);
  check "flag pair" (Tui_util.graphemes "🇺🇸🇨🇦" = [ "🇺🇸"; "🇨🇦" ]);
  check "combining" (Tui_util.graphemes "e\u{301}x" = [ "e\u{301}"; "x" ]);
  check "skin tone" (Tui_util.graphemes "👋🏽!" = [ "👋🏽"; "!" ]);
  check "keycap" (Tui_util.graphemes "1️⃣2" = [ "1️⃣"; "2" ]);
  check "crlf" (Tui_util.graphemes "a\r\nb" = [ "a"; "\r\n"; "b" ]);
  check "hangul jamo"
    (Tui_util.graphemes "\u{1100}\u{1161}\u{11a8}x"
    = [ "\u{1100}\u{1161}\u{11a8}"; "x" ]);
  check "zwj non-emoji breaks"
    (Tui_util.graphemes "a\u{200d}b" = [ "a\u{200d}"; "b" ]);
  (* terminal width: string-width / Bun.stringWidth *)
  check "ascii width" (Tui_util.string_width "hello" = 5);
  check "cjk width" (Tui_util.string_width "你好" = 4);
  check "mixed width" (Tui_util.string_width "ab界cd" = 6);
  check "combining width" (Tui_util.string_width "e\u{301}" = 1);
  check "emoji width" (Tui_util.string_width "🧭" = 2);
  check "family width" (Tui_util.string_width "👨‍👩‍👧‍👦" = 2);
  check "flag width" (Tui_util.string_width "🇺🇸" = 2);
  check "keycap width" (Tui_util.string_width "1️⃣" = 2);
  check "text emoji width" (Tui_util.string_width "☀" = 1);
  check "vs16 emoji width" (Tui_util.string_width "☀️" = 2);
  check "ansi stripped" (Tui_util.string_width "\027[31mred\027[0m" = 3);
  check "control zero" (Tui_util.string_width "a\tb" = 2);
  check "tui text_width wide" (Tui.text_width "你好a" = 5);
  check "tui truncate wide" (Tui.truncate 3 "你好a" = "你");
  check "close sanity" (close 1.0 1.0);
  (* localeCompare root order (cli-rs js tests, from Bun) *)
  let words =
    [
      "a-b"; "a/b"; "ab"; "a.b"; "A-b"; "a_b"; "aB"; "Ab"; "ab"; "9"; "10";
      "~"; "openai/gpt-5"; "openai-x/a"; "OpenAI/b"; "Alpha"; "beta";
      "alpha";
    ]
  in
  check "locale order"
    (List.sort Fuzzy.locale_compare words
    = [
        "~"; "10"; "9"; "a_b"; "a-b"; "A-b"; "a.b"; "a/b"; "ab"; "ab"; "aB";
        "Ab"; "alpha"; "Alpha"; "beta"; "openai-x/a"; "OpenAI/b";
        "openai/gpt-5";
      ]);
  check "locale base ignores case/accent"
    (Fuzzy.locale_compare_base "Éclair" "eclair" = 0);
  check "locale base order"
    (Fuzzy.locale_compare_base "banana" "Apple" > 0);
  print_endline "test_fuzzy ok"
