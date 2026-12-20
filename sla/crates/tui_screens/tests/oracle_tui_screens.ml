(* Differential oracle for tui_screens: drives the real
   lib/tui_screens.ml (oracle_src/tui_screens.ml, verbatim) plus
   the Tui/Tui_util/Tui_dialog(s)/Worktree faces with the same
   cases and canonical lines as tui_screens_harness.sla.
   format_reset_time runs under TZ=UTC0 (runner sets it); the
   harness derives UTC hour/minute arithmetically. *)

let esc s =
  let buf = Buffer.create (String.length s + 2) in
  Buffer.add_char buf '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.add_char buf '"';
  Buffer.contents buf

let b2s b = if b then "1" else "0"
let hex16 f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_str = function None -> "-" | Some s -> esc s
let opt_int = function None -> "-" | Some i -> string_of_int i
let vec_str l = "[" ^ String.concat "," (List.map esc l) ^ "]"
let vec_int l = "[" ^ String.concat "," (List.map string_of_int l) ^ "]"

let color_canon (c : Tui_theme.color) =
  Printf.sprintf "%d,%d,%d,%d" c.r c.g c.b c.a

let opt_color = function None -> "-" | Some c -> color_canon c

let theme_fp (t : Tui_theme.t) =
  let gray100 =
    match List.assoc_opt 100 t.hue.gray with
    | Some c -> color_canon c
    | None -> "-"
  in
  Printf.sprintf "th[%s|%s|tb=%s|bg=%s|dlg=%s|cat=%d|g100=%s|kw=%s|link=%s]"
    (esc t.name)
    (match t.mode with Tui_theme.Light -> "light" | Tui_theme.Dark -> "dark")
    (color_canon t.text_base) (color_canon t.background_base)
    (color_canon t.dialog_background_base)
    (List.length t.categorical) gray100
    (color_canon t.syntax.keyword) (color_canon t.markdown.link)

let kind_canon = function
  | Tui_dialog.Commands -> "Commands"
  | Tui_dialog.Model -> "Model"
  | Tui_dialog.Agent -> "Agent"
  | Tui_dialog.Sessions -> "Sessions"

let size_canon = function
  | Tui_dialog.Medium -> "Medium"
  | Tui_dialog.Large -> "Large"
  | Tui_dialog.Xlarge -> "Xlarge"

let item_canon (it : Tui_dialog.item) =
  Printf.sprintf
    "item[v=%s t=%s d=%s sd=%s f=%s sf=%s c=%s st=%s cur=%s dis=%s sug=%s \
     fd=%s fso=%s det=%s dtl=%s gut=%s fw=%s bg=%s fg=%s]"
    (esc it.value) (esc it.title) (opt_str it.description)
    (opt_str it.search_description) (opt_str it.footer)
    (opt_str it.search_footer) (opt_str it.category) (esc it.search_text)
    (b2s it.current) (b2s it.disabled) (b2s it.suggested)
    (b2s it.footer_danger) (b2s it.footer_selected_only)
    (vec_str it.details) (opt_str it.detail) (opt_str it.gutter)
    (b2s it.footer_warning) (opt_color it.row_bg) (opt_color it.row_fg)

let actions_canon l =
  "["
  ^ String.concat ","
      (List.map (fun (t, k) -> esc t ^ ":" ^ esc k) l)
  ^ "]"

let state_canon (s : Tui_dialog.state) =
  Printf.sprintf
    "state[k=%s t=%s tp=%s opts=[%s] filt=%s sel=%d cur=%s flat=%s thr=%s \
     size=%s fa=%s fs=%d nav=%s so=%d sr=%s desc=%s sit=%s rf=%s ev=%s \
     nmv=%s ee=%s sf=%s btn=%s ft=%s hl=%s cen=%s fit=%s nd=%s %s ce=%s]"
    (kind_canon s.kind) (esc s.title) (esc s.title_placeholder)
    (String.concat "," (List.map item_canon s.options))
    (esc s.filter) s.selected (opt_str s.current) (b2s s.flat)
    (hex16 s.filter_threshold) (size_canon s.size)
    (actions_canon s.footer_actions) s.footer_secondary (b2s s.navigated)
    s.scroll_offset (b2s s.scroll_reveal) (opt_str s.description)
    (b2s s.search_in_title) (b2s s.render_filter) (opt_str s.empty_view)
    (opt_str s.no_match_view) (b2s s.empty_error) (b2s s.skip_filter)
    (vec_str s.buttons) (opt_str s.footer_text) (b2s s.hide_list)
    (b2s s.centered) (b2s s.fit) (b2s s.new_designs) (theme_fp s.theme)
    (b2s s.color_enabled)

let panel_canon (p : Tui_dialogs.panel) =
  Printf.sprintf
    "panel[t=%s cl=%s lines=%s muted=%s fa=%s fs=%d size=%s nd=%s %s ce=%s]"
    (esc p.title) (esc p.close_label) (vec_str p.lines)
    (vec_int p.muted_lines) (actions_canon p.footer_actions)
    p.footer_secondary (size_canon p.size) (b2s p.new_designs)
    (theme_fp p.theme) (b2s p.color_enabled)

let () =
  (* ---- base ---- *)
  let basenames =
    [
      ""; "/"; "/a"; "/a/"; "a/b/c"; "a//b"; "C:\\x\\y"; "a/"; "//";
      "/a/b/"; "x";
    ]
  in
  List.iter
    (fun p -> Printf.printf "base|basename|%s|%s\n" (esc p) (esc (Tui_screens.basename p)))
    basenames;
  let trunc_cases =
    [
      (0, "hello"); (1, "hello"); (2, "hello"); (5, "hello"); (6, "hello");
      (-1, "hello"); (3, ""); (3, "\xe4\xb8\xad\xe6\x96\x87ab");
      (4, "\xe4\xb8\xad\xe6\x96\x87ab"); (5, "\xe4\xb8\xad\xe6\x96\x87ab");
      (2, "e\xcc\x81xyz"); (4, "\xf0\x9f\x98\x80\xf0\x9f\x98\x80x");
      (3, "\xf0\x9f\x98\x80\xf0\x9f\x98\x80x");
      (4, "\x1b[31mred\x1b[0m"); (6, "\x1b[31mred\x1b[0m");
    ]
  in
  List.iter
    (fun (n, s) ->
      Printf.printf "base|trunc_locale|%d|%s|%s\n" n (esc s)
        (esc (Tui_screens.truncate_locale n s)))
    trunc_cases;
  let file_cases =
    [
      (40, "/home/u/project/src/main.ml"); (20, "/home/u/project/src/main.ml");
      (10, "/home/u/project/src/main.ml"); (5, "/home/u/project/src/main.ml");
      (0, "/a/b"); (-3, "/a/b"); (10, "relative/path/file.txt");
      (12, "C:\\Users\\u\\project\\file.txt");
      (12, "\\\\server\\share\\dir\\file.txt");
      (8, "/verylongbasenamewithoutseps");
      (30, "/a/very/long/path/with/many/segments/to/a/file.ml");
      (15, "/a/very/long/path/with/many/segments/to/a/file.ml");
      (6, "/a/b/c/d/e/f/g/h/i/j/k.ml");
      (20, "\xe4\xb8\xad\xe6\x96\x87/\xe7\x9b\xae\xe5\xbd\x95/\xe6\x96\x87\xe4\xbb\xb6.txt");
      (10, "\xe4\xb8\xad\xe6\x96\x87/\xe7\x9b\xae\xe5\xbd\x95/\xe6\x96\x87\xe4\xbb\xb6.txt");
      (4, "ab/cd"); (3, "ab/cd"); (2, "ab/cd"); (1, "ab/cd");
      (12, "C:/Users/u/file.txt"); (12, "c:\\a\\b\\c.txt");
      (9, "\\\\srv\\sh\\f.txt");
    ]
  in
  List.iter
    (fun (n, s) ->
      Printf.printf "base|trunc_file|%d|%s|%s\n" n (esc s)
        (esc (Tui_screens.truncate_file_path n s)))
    file_cases;
  let wrap_cases =
    [
      (10, "hello world foo bar"); (5, "hello world"); (0, "hello world");
      (-2, "hello world"); (1, "a b c"); (3, "aaaa bbbb");
      (10, ""); (10, "   "); (10, "a  b   c"); (7, "one\ntwo three four");
      (4, "\xe4\xb8\xad\xe6\x96\x87 \xe6\xb5\x8b\xe8\xaf\x95 \xe6\x96\x87\xe6\x9c\xac");
      (6, "word"); (2, "word"); (10, "a\n\nb"); (10, "trailing ");
      (10, " leading"); (5, "ab cd ef gh"); (100, "short");
      (8, "\xf0\x9f\x98\x80\xf0\x9f\x98\x80 \xf0\x9f\x98\x80\xf0\x9f\x98\x80 x");
    ]
  in
  List.iter
    (fun (w, s) ->
      Printf.printf "base|wrap|%d|%s|%s\n" w (esc s)
        (vec_str (Tui_screens.wrap_words w s)))
    wrap_cases;
  let sw_lines = [ "l0"; "l1"; "l2"; "l3"; "l4" ] in
  let sw_cases =
    [
      (3, 0); (3, 1); (3, 2); (3, 3); (3, 99); (3, -1); (0, 0); (5, 0);
      (10, 5); (1, 4); (-1, 0); (2, -5);
    ]
  in
  List.iter
    (fun (mh, off) ->
      let o, shown = Tui_screens.scroll_window ~max_height:mh ~offset:off sw_lines in
      Printf.printf "base|scroll_window|%d|%d|%d|%s\n" mh off o (vec_str shown))
    sw_cases;
  Printf.printf "base|scroll_window_empty|%d|%s\n"
    (fst (Tui_screens.scroll_window ~max_height:3 ~offset:2 []))
    (vec_str (snd (Tui_screens.scroll_window ~max_height:3 ~offset:2 [])));
  let keys : (string * Tui_dialog.key) list =
    [
      ("up", Tui_dialog.Up); ("down", Tui_dialog.Down);
      ("char_j", Tui_dialog.Char "j"); ("char_k", Tui_dialog.Char "k");
      ("char_x", Tui_dialog.Char "x"); ("char_J", Tui_dialog.Char "J");
      ("pageup", Tui_dialog.Page_up); ("pagedown", Tui_dialog.Page_down);
      ("home", Tui_dialog.Home); ("end", Tui_dialog.End);
      ("enter", Tui_dialog.Enter); ("esc", Tui_dialog.Escape);
      ("left", Tui_dialog.Left); ("right", Tui_dialog.Right);
      ("ctrlp", Tui_dialog.Ctrl_p); ("ctrln", Tui_dialog.Ctrl_n);
      ("tab", Tui_dialog.Tab); ("other", Tui_dialog.Other);
      ("char_empty", Tui_dialog.Char "");
    ]
  in
  List.iter
    (fun (kn, key) ->
      List.iter
        (fun vim ->
          List.iter
            (fun (page, off, total, mh) ->
              Printf.printf "base|scroll_step|%s|%s|%d|%d|%d|%d|%s\n" kn
                (b2s vim) page off total mh
                (opt_int
                   (Tui_screens.scroll_step ~page ~vim_keys:vim off total mh key)))
            [ (5, 3, 20, 4); (1, 0, 0, 3); (10, 18, 20, 4); (0, 2, 5, 2) ])
        [ true; false ])
    keys;
  (* ---- width ---- *)
  let width_probes =
    [
      ""; "a"; "hello"; "\xe4\xb8\xad\xe6\x96\x87"; "a\xe4\xb8\xadb";
      "e\xcc\x81"; "\xcc\x81"; "a\xcc\x81\xcc\x81b";
      "\xf0\x9f\x98\x80"; "\xf0\x9f\x98\x80\xf0\x9f\x98\x80";
      "\xf0\x9f\x91\xa8\xe2\x80\x8d\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x91\xa7";
      "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8"; "\xf0\x9f\x87\xba";
      "\xf0\x9f\x87\xba\xf0\x9f\x87\xb8\xf0\x9f\x87\xa8";
      "1\xef\xb8\x8f\xe2\x83\xa3"; "\xe2\x9d\xa4\xef\xb8\x8f";
      "\xe2\x9d\xa4"; "\x1b[31mred\x1b[0m"; "\x1b]8;;http://x\x07link\x1b]8;;\x07";
      "\x1b[1;2Hxy"; "\xff\xfe"; "\xc3\x28"; "\xe4\xb8";
      "\x80abc"; "a\tb"; "a\x00b"; "a\x7fb"; "\xed\x95\x9c";
      "\xe1\x84\x80\xe1\x85\xa1"; "\xe0\xa4\x95\xe0\xa5\x8d\xe0\xa4\xb7";
      "\xe0\xa4\x95\xe0\xa4\xbf"; "\xf0\x9f\x8f\xb3\xef\xb8\x8f\xe2\x80\x8d\xf0\x9f\x8c\x88";
      "\xe2\x80\x8d"; "a\xe2\x80\x8db"; "\xc2\x80"; "\xc2\x9f";
      "\xe2\x80\x8b"; "\xef\xbb\xbfabc"; "\xf0\x9f\x91\x8d\xf0\x9f\x8f\xbf";
      "\xe2\x9c\x88\xef\xb8\x8f"; "\xf0\x9f\x91\xa9\xe2\x80\x8d\xf0\x9f\x92\xbb";
      "\x1b[38;5;196mX\x1b[0m"; "\x1b]0;title\x07Y"; "\x1b[31";
      "\x1b]abc"; "\xe2\x83\xa3"; "#\xef\xb8\x8f\xe2\x83\xa3";
    ]
  in
  List.iter
    (fun s ->
      Printf.printf "width|text_width|%s|%d\n" (esc s) (Tui.text_width s);
      Printf.printf "width|string_width|%s|%d\n" (esc s) (Tui_util.string_width s))
    width_probes;
  List.iter
    (fun s ->
      List.iter
        (fun w ->
          Printf.printf "width|truncate|%d|%s|%s\n" w (esc s) (esc (Tui.truncate w s));
          Printf.printf "width|take_width|%d|%s|%s\n" w (esc s)
            (esc (Tui_util.take_width s w));
          Printf.printf "width|take_end|%d|%s|%s\n" w (esc s)
            (esc (Tui_util.take_end_width s w)))
        [ 0; 1; 2; 3; 5; 8; -1 ])
    width_probes;
  List.iter
    (fun s ->
      Printf.printf "width|graphemes|%s|%s\n" (esc s)
        (vec_str (Tui_util.graphemes s));
      Printf.printf "width|strip_ansi|%s|%s\n" (esc s) (esc (Tui_util.strip_ansi s)))
    width_probes
  ;
  (* ---- open ---- *)
  let sess id title dir pname pcan upd att run tab parent arch :
      Tui_screens.open_session =
    {
      session_id = id;
      title;
      directory = dir;
      project_name = pname;
      project_canonical = pcan;
      updated_ms = upd;
      attention = att;
      running = run;
      in_tab = tab;
      parent_id = parent;
      archived = arch;
    }
  in
  let sess_canon (s : Tui_screens.open_session) =
    Printf.sprintf "sess[%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s]" (esc s.session_id)
      (esc s.title) (esc s.directory) (opt_str s.project_name)
      (opt_str s.project_canonical) (hex16 s.updated_ms) (b2s s.attention)
      (b2s s.running) (b2s s.in_tab) (opt_str s.parent_id) (b2s s.archived)
  in
  let now = 1_700_000_000_000.0 in
  let ago_cases =
    [
      0.0; 1.0; 59_999.0; 60_000.0; 61_000.0; 3_599_999.0; 3_600_000.0;
      86_399_999.0; 86_400_000.0; 2_591_999_999.0; 2_592_000_000.0;
      31_535_999_999.0; 31_536_000_000.0; -60_000.0; -1.0; 90_000.0;
      7_200_000.0; 172_800_000.0; 5_184_000_000.0; 63_072_000_000.0;
    ]
  in
  List.iter
    (fun d ->
      Printf.printf "open|time_ago|%s|%s\n" (hex16 d)
        (esc (Tui_screens.open_time_ago ~now_ms:now (now -. d))))
    ago_cases;
  let targets : (string * Tui_screens.open_target) list =
    [
      ("sess", Tui_screens.Open_session "s1");
      ("sess_empty", Tui_screens.Open_session "");
      ("sess_colon", Tui_screens.Open_session "a:b\nc");
      ("proj", Tui_screens.Open_project { directory = "/x/y"; project_id = Some "p1" });
      ("proj_none", Tui_screens.Open_project { directory = "/x"; project_id = None });
      ("proj_empty_dir", Tui_screens.Open_project { directory = ""; project_id = Some "" });
    ]
  in
  let target_canon = function
    | Tui_screens.Open_session id -> "session:" ^ esc id
    | Tui_screens.Open_project { directory; project_id } ->
        "project:" ^ esc directory ^ "|" ^ opt_str project_id
  in
  List.iter
    (fun (n, t) ->
      let enc = Tui_screens.open_encode_target t in
      Printf.printf "open|encode|%s|%s\n" n (esc enc);
      Printf.printf "open|decode_rt|%s|%s\n" n
        (match Tui_screens.open_decode_target enc with
         | None -> "-"
         | Some t2 -> target_canon t2))
    targets;
  let decode_cases =
    [
      ""; "session:"; "session:x"; "project:"; "project:\n"; "project:p\n";
      "project:p\n/d"; "project:\n/d"; "project:p"; "Session:x"; "x";
      "project:a\nb\nc"; "session:a\nb"; "projectx:/d"; "sessio:x";
    ]
  in
  List.iter
    (fun v ->
      Printf.printf "open|decode|%s|%s\n" (esc v)
        (match Tui_screens.open_decode_target v with
         | None -> "-"
         | Some t -> target_canon t))
    decode_cases;
  let sessions =
    [
      sess "s1" "First" "/home/u/alpha" (Some "Alpha") (Some "/home/u/alpha") (now -. 60_000.0) false false false None false;
      sess "s2" "Second" "/home/u/beta/sub" (Some "Beta") (Some "/home/u/beta") (now -. 120_000.0) true false false None false;
      sess "s1" "Dup" "/dup" None None (now -. 1_000.0) false false false None false;
      sess "s3" "Child" "/home/u/alpha" None None (now -. 30_000.0) false false false (Some "s1") false;
      sess "s4" "Arch" "/old" None None (now -. 40_000.0) false false false None true;
      sess "s5" "Tab" "/tab" None None (now -. 50_000.0) false true true None false;
      sess "s6" "TabAtt" "/tabatt" None None (now -. 10_000.0) true false true None false;
      sess "s7" "Plain" "/plain" (Some "plain") (Some "/other") (now -. 200_000.0) false false false None false;
      sess "s8" "Same" "/same" (Some "SAME") (Some "/same") (now -. 300_000.0) false false false None false;
      sess "s9" "" "/x" None None (now -. 400_000.0) false false false None false;
    ]
  in
  let vis_cases =
    [
      ("", None); ("  ", None); ("x", None); ("", Some "s3"); ("", Some "s4");
      ("q", Some "s3"); ("", Some "nope"); ("\t\n", None);
    ]
  in
  List.iter
    (fun (f, m) ->
      let vis = Tui_screens.open_visible_sessions ~filter:f ~matched_id:m sessions in
      Printf.printf "open|visible|%s|%s|[%s]\n" (esc f) (opt_str m)
        (String.concat "," (List.map sess_canon vis)))
    vis_cases;
  let many =
    List.init 12 (fun i ->
        sess (Printf.sprintf "m%d" i) "T" "/d" None None
          (now -. float_of_int (i * 1000)) (i < 3) false false None false)
  in
  Printf.printf "open|visible_many|[%s]\n"
    (String.concat ","
       (List.map sess_canon
          (Tui_screens.open_visible_sessions ~filter:"" ~matched_id:None many)));
  let many_att =
    List.init 12 (fun i ->
        sess (Printf.sprintf "a%d" i) "T" "/d" None None
          (now -. float_of_int (i * 1000)) (i < 10) false false None false)
  in
  Printf.printf "open|visible_many_att|[%s]\n"
    (String.concat ","
       (List.map sess_canon
          (Tui_screens.open_visible_sessions ~filter:"" ~matched_id:None many_att)));
  List.iter
    (fun s ->
      Printf.printf "open|label|%s|%s\n" (sess_canon s)
        (esc (Tui_screens.open_session_label s)))
    sessions;
  let projects : Tui_screens.open_project list =
    [
      { project_id = Some "p1"; canonical = "/home/u/alpha"; name = Some "Alpha"; vcs_git = true };
      { project_id = None; canonical = "/home/u/beta"; name = None; vcs_git = false };
      { project_id = Some "p3"; canonical = "/"; name = Some "Root"; vcs_git = true };
      { project_id = Some "p4"; canonical = "/home/u/alpha"; name = Some "Dup"; vcs_git = false };
      { project_id = None; canonical = "/outside"; name = Some "Out"; vcs_git = true };
      { project_id = Some "p6"; canonical = "/home/u"; name = None; vcs_git = false };
    ]
  in
  let open_dlg theme ce filter matched cur =
    Tui_screens.open_dialog ?theme ?color_enabled:ce ~now_ms:now ~home:"/home/u"
      ~current_directory:"/home/u/alpha" ~current_session_id:cur ~filter
      ~matched_id:matched sessions projects
  in
  Printf.printf "open|dialog|%s\n" (state_canon (open_dlg None None "" None (Some "s2")));
  Printf.printf "open|dialog_filter|%s\n" (state_canon (open_dlg None None "alp" None None));
  Printf.printf "open|dialog_nocolor|%s\n" (state_canon (open_dlg None (Some false) "" (Some "s3") (Some "s1")));
  Printf.printf "open|dialog_empty|%s\n"
    (state_canon
       (Tui_screens.open_dialog ~now_ms:now ~home:"/h" ~current_directory:"/c"
          ~current_session_id:None ~filter:"" ~matched_id:None [] []));
  Printf.printf "open|dialog_light|%s\n"
    (state_canon (open_dlg (Some Tui_theme.opencode_light) None "" None None));
  Printf.printf "open|consts|%d|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s\n"
    Tui_screens.open_recent_limit (esc Tui_screens.open_title)
    (esc Tui_screens.open_placeholder) (esc Tui_screens.open_worktrees_placeholder)
    (esc Tui_screens.open_empty) (esc Tui_screens.open_loading_worktrees)
    (esc Tui_screens.open_refreshing) (esc Tui_screens.open_searching)
    (esc Tui_screens.open_no_matching_worktrees)
    (esc Tui_screens.open_new_worktree_placeholder)
    (esc Tui_screens.open_new_worktree_description)
    (esc Tui_screens.open_creating_worktree)
    (esc Tui_screens.open_loading_worktrees_failed_title)
    (esc Tui_screens.open_creating_worktree_failed_title);
  List.iter
    (fun (sf, pf) ->
      Printf.printf "open|refresh_failed|%s|%s|%s\n" (b2s sf) (b2s pf)
        (esc (Tui_screens.open_refresh_failed ~sessions_failed:sf ~projects_failed:pf)))
    [ (true, true); (true, false); (false, true); (false, false) ];
  List.iter
    (fun sc ->
      Printf.printf "open|no_matches|%s|%s\n" (opt_str sc)
        (esc (Tui_screens.open_no_matches ~session_list_shortcut:sc)))
    [ None; Some "ctrl+l"; Some "" ];
  let wt_dirs = [ "/home/u/alpha/wt2"; "/home/u/alpha"; "/home/u/alpha/wt1"; "/home/u/alpha/wt2"; "/other" ] in
  Printf.printf "open|wt_dialog|%s\n"
    (state_canon
       (Tui_screens.open_worktrees_dialog ~home:"/home/u" ~project_name:(Some "Alpha")
          ~canonical:"/home/u/alpha" ~current_directory:"/home/u/alpha/wt1" wt_dirs));
  Printf.printf "open|wt_dialog_noname|%s\n"
    (state_canon
       (Tui_screens.open_worktrees_dialog ~home:"/home/u" ~project_name:None
          ~canonical:"/home/u/alpha" ~current_directory:"/nowhere" []));
  Printf.printf "open|wt_dialog_curcanon|%s\n"
    (state_canon
       (Tui_screens.open_worktrees_dialog ~home:"/h" ~project_name:(Some "")
          ~canonical:"/c" ~current_directory:"/c" [ "/c"; "/d" ]));
  List.iter
    (fun pn ->
      Printf.printf "open|new_wt_title|%s|%s\n" (opt_str pn)
        (esc (Tui_screens.open_new_worktree_title pn)))
    [ None; Some "Alpha"; Some "" ];
  (* ---- workspaces / worktree face ---- *)
  let entry d s : Worktree.directory_entry = { directory = d; strategy = s } in
  let binding sid parent pid dir ws sub : Worktree.session_binding =
    {
      session_id = sid;
      parent_id = parent;
      project_id = pid;
      directory = dir;
      workspace_id = ws;
      subpath = sub;
    }
  in
  let roots =
    [
      entry "/home/u/alpha" None;
      entry "/home/u/alpha/wt" (Some "git");
      entry "/home/u/beta" (Some "copy");
      entry "/home/u" None;
    ]
  in
  let bindings =
    [
      binding "b1" None "p1" "/home/u/alpha" None None;
      binding "b2" None "p1" "/home/u/alpha/sub" None (Some "sub");
      binding "b3" (Some "b1") "p1" "/home/u/alpha/sub" None None;
      binding "b4" None "p2" "/home/u/beta" (Some "w1") None;
      binding "b5" None "p1" "/elsewhere" None None;
      binding "b6" None "p1" "/home/u/alpha/wt" None None;
      binding "b7" None "p1" "/home/u/alpha/wt/deep" None (Some "deep");
    ]
  in
  let sel_canon = function
    | Worktree.Directory { directory; subdirectory } ->
        "dir:" ^ esc directory ^ "|" ^ b2s subdirectory
    | Worktree.New name -> "new:" ^ esc name
  in
  let opt_canon (o : Worktree.dialog_option) =
    Printf.sprintf "wopt[t=%s tv=%s del=%s rem=%s v=%s c=%s]" (esc o.title)
      (opt_str o.title_view) (b2s o.deleting) (b2s o.removing)
      (sel_canon o.value) (esc o.category)
  in
  let dopts cur td rem =
    Worktree.dialog_options ~roots ~current_directory:cur ~sessions:bindings
      ~project_id:"p1" ~home:"/home/u" ~to_delete:td ~removing:rem
      ~delete_shortcut:"ctrl+d"
  in
  Printf.printf "ws|options|[%s]\n"
    (String.concat "," (List.map opt_canon (dopts (Some "/home/u/alpha/sub") None None)));
  Printf.printf "ws|options_del|[%s]\n"
    (String.concat ","
       (List.map opt_canon (dopts (Some "/home/u/alpha") (Some "/home/u/alpha/wt") (Some "/home/u/beta"))));
  Printf.printf "ws|options_nocur|[%s]\n"
    (String.concat "," (List.map opt_canon (dopts None None None)));
  Printf.printf "ws|options_empty|[%s]\n"
    (String.concat ","
       (List.map opt_canon
          (Worktree.dialog_options ~roots:[] ~current_directory:None ~sessions:[]
             ~project_id:"p1" ~home:"/home/u" ~to_delete:None ~removing:None
             ~delete_shortcut:"ctrl+d")));
  List.iter
    (fun (r, d) ->
      Printf.printf "ws|contains|%s|%s|%s\n" (esc r) (esc d)
        (b2s (Worktree.contains ~root:r ~directory:d)))
    [
      ("/a", "/a"); ("/a", "/a/b"); ("/a/", "/a/b"); ("/a", "/ab");
      ("/a/b", "/a"); ("", "/a"); ("/a//b", "/a/b/c"); ("C:\\a", "C:\\a\\b");
      ("/a/./b", "/a/b/c"); ("/a/../b", "/b/c"); ("/", "/x"); ("/a", "");
    ];
  List.iter
    (fun (h, p) ->
      Printf.printf "ws|abbrev|%s|%s|%s\n" (esc h) (esc p)
        (esc (Worktree.abbreviate_home ~home:h p)))
    [
      ("/home/u", "/home/u"); ("/home/u", "/home/u/x"); ("/home/u", "/home/u2");
      ("/home/u", "/other"); ("", "/x"); ("/home/u/", "/home/u/x");
      ("/home/u", "/home/u/"); ("/h", "/h");
    ];
  Printf.printf "ws|wt_consts|%s|%s|%s|%s|%s|%s\n" (esc Worktree.dialog_title)
    (esc Worktree.dialog_empty_loading) (esc Worktree.dialog_empty_none)
    (esc Worktree.dialog_no_match) (esc Worktree.dialog_error_title)
    (esc Worktree.dialog_error_hint);
  List.iter
    (fun load ->
      Printf.printf "ws|empty_lines|%s\n" (vec_str (Tui_screens.workspaces_empty_lines load)))
    [
      Tui_screens.Workspaces_loading;
      Tui_screens.Workspaces_loaded;
      Tui_screens.Workspaces_failed "boom";
      Tui_screens.Workspaces_failed "";
    ];
  let ws_dlg load route td rem =
    Tui_screens.workspaces_dialog ~load ~session_route:route ~roots
      ~current_directory:(Some "/home/u/alpha/sub") ~sessions:bindings
      ~project_id:"p1" ~home:"/home/u" ~to_delete:td ~removing:rem ()
  in
  Printf.printf "ws|dialog|%s\n" (state_canon (ws_dlg Tui_screens.Workspaces_loaded true None None));
  Printf.printf "ws|dialog_loading|%s\n" (state_canon (ws_dlg Tui_screens.Workspaces_loading true None None));
  Printf.printf "ws|dialog_failed|%s\n" (state_canon (ws_dlg (Tui_screens.Workspaces_failed "net down") false (Some "/home/u/alpha/wt") None));
  Printf.printf "ws|dialog_noroute|%s\n" (state_canon (ws_dlg Tui_screens.Workspaces_loaded false None (Some "/home/u/beta")));
  Printf.printf "ws|dialog_empty|%s\n"
    (state_canon
       (Tui_screens.workspaces_dialog ~roots:[] ~current_directory:None ~sessions:[]
          ~project_id:"p9" ~home:"/h" ~to_delete:None ~removing:None ()));
  List.iter
    (fun v ->
      Printf.printf "ws|decode|%s|%s\n" (esc v)
        (match Tui_screens.workspace_decode v with
         | None -> "-"
         | Some s -> sel_canon s))
    [ ""; "/a"; "/a\nroot"; "/a\nsub"; "/a\nx"; "\nsub"; "/a/b\nsub\n"; "x\ny\nsub" ]
  ;
  (* ---- highlights ---- *)
  let hl_items : Tui_screens.highlight list =
    [
      { highlight_title = "Faster startup"; body = "Use `opencode --fast` to skip `warmup` steps and get going quickly today" };
      { highlight_title = "Empty body"; body = "" };
      { highlight_title = "Ticks"; body = "`` `a` b `` c" };
      { highlight_title = "Multi"; body = "line one\nline two with `code` span" };
      { highlight_title = ""; body = "orphan body text here" };
    ]
  in
  List.iter
    (fun th ->
      Printf.printf "hl|max_height|%d|%d\n" th
        (Tui_screens.highlights_max_height ~terminal_height:th))
    [ 0; 1; 10; 13; 14; 20; 24; 40; 100; -5 ];
  List.iter
    (fun (w, b) ->
      Printf.printf "hl|body_lines|%d|%s|%s\n" w (esc b)
        (vec_str (Tui_screens.highlight_body_lines ~width:w b)))
    [
      (10, "hello `world` foo"); (5, "`a` `b`"); (10, ""); (10, "``");
      (3, "aaaa `bbbb`"); (20, "no ticks at all here"); (0, "x `y`");
      (10, "`unterminated"); (10, "trailing`"); (10, "a\nb `c`");
    ];
  List.iter
    (fun w ->
      Printf.printf "hl|lines|%d|%s\n" w
        (vec_str (Tui_screens.highlights_lines ~width:w hl_items)))
    [ 20; 40; 8; 1 ];
  Printf.printf "hl|lines_empty|%s\n" (vec_str (Tui_screens.highlights_lines ~width:20 []));
  Printf.printf "hl|title|%s\n" (esc (Tui_screens.highlights_title "1.2.3"));
  Printf.printf "hl|title_empty|%s\n" (esc (Tui_screens.highlights_title ""));
  Printf.printf "hl|panel|%s\n"
    (panel_canon
       (Tui_screens.highlights_panel ~version:"2.0" ~width:48 ~max_height:5 ~offset:0 hl_items));
  Printf.printf "hl|panel_scroll|%s\n"
    (panel_canon
       (Tui_screens.highlights_panel ~version:"2.0" ~width:48 ~max_height:3 ~offset:2 hl_items));
  Printf.printf "hl|panel_narrow|%s\n"
    (panel_canon
       (Tui_screens.highlights_panel ~version:"2.0" ~width:5 ~max_height:10 ~offset:99 hl_items));
  Printf.printf "hl|panel_empty|%s\n"
    (panel_canon
       (Tui_screens.highlights_panel ~version:"0.1" ~width:40 ~max_height:4 ~offset:0 []));
  (* ---- pair ---- *)
  List.iter
    (fun (c, u) ->
      Printf.printf "pair|link|%s|%s|%s\n" (esc c) (esc u)
        (esc (Tui_screens.pair_link ~code:c u)))
    [
      ("abc", "http://localhost:4096"); ("abc", "http://localhost:4096/");
      ("", "https://x.dev"); ("a b", "https://x.dev/base/");
      ("xyz", ""); ("xyz", "/"); ("c", "http://h//");
    ];
  List.iter
    (fun u ->
      Printf.printf "pair|hostname|%s|%s\n" (esc u) (esc (Tui_screens.url_hostname u)))
    [
      "http://localhost:4096/x"; "https://example.com/path"; "example.com/path";
      "example.com"; "http://[::1]:4096/"; "http://[2001:db8::1]/x";
      "http://[::1"; "http://user@host:80/p"; "http://127.0.0.1:1";
      "ftp://h"; "http:/one"; "http:8080"; "http://http:8080/";
      "://x"; "a/b/c"; ""; "http://"; "http://:8080/x"; "HTTP://UP.COM/P";
      "http://h:80:90/"; "x://y://z/"; "http://h/p?q=1"; "//host/path";
    ];
  let pair_info_canon (p : Tui_screens.pair_info) =
    Printf.sprintf "pinfo[links=%s local=%s min=%d loop=%s]" (vec_str p.links)
      (opt_str p.localhost) p.minutes (b2s p.loopback)
  in
  List.iter
    (fun (urls, code, exp) ->
      Printf.printf "pair|info|%s|%s|%d|%s\n" (vec_str urls) (esc code) exp
        (pair_info_canon (Tui_screens.pair_info_of ~urls ~code ~expires_in:exp)))
    [
      ([ "http://192.168.1.5:4096" ], "c1", 600);
      ([ "http://localhost:4096" ], "c1", 90);
      ([ "http://127.0.0.1:4096"; "http://10.0.0.2:4096" ], "zz", 30);
      ([], "c1", 600);
      ([ "http://http:8080" ], "c9", 150);
      ([ "https://example.com" ], "c2", 89);
      ([ "http://[::1]:4096" ], "c3", 0);
      ([ "http://h:1/" ], "c4", 3600);
      ([ "http://10.0.0.2:4096"; "http://localhost:4096" ], "c5", 45);
      ([ "http://localhost" ], "c6", -30);
      ([ "http://LOCALHOST:4096" ], "c7", 120);
    ];
  let pair_loads : (string * Tui_screens.pair_load) list =
    [
      ("loading", Tui_screens.Pair_loading);
      ("failed", Tui_screens.Pair_failed "server unreachable");
      ("failed_empty", Tui_screens.Pair_failed "");
      ( "loaded",
        Tui_screens.Pair_loaded
          (Tui_screens.pair_info_of ~urls:[ "http://192.168.1.5:4096" ] ~code:"c1" ~expires_in:600) );
      ( "loaded_loop",
        Tui_screens.Pair_loaded
          (Tui_screens.pair_info_of ~urls:[ "http://localhost:4096" ] ~code:"c1" ~expires_in:90) );
      ( "loaded_nolinks",
        Tui_screens.Pair_loaded { links = []; localhost = None; minutes = 5; loopback = false } );
      ( "loaded_multi",
        Tui_screens.Pair_loaded
          (Tui_screens.pair_info_of
             ~urls:[ "http://10.0.0.2:4096"; "http://172.16.0.3:4096" ] ~code:"multi" ~expires_in:300) );
    ]
  in
  List.iter
    (fun (n, load) ->
      List.iter
        (fun w ->
          Printf.printf "pair|lines|%s|%d|%s\n" n w
            (vec_str (Tui_screens.pair_lines ~width:w load)))
        [ 40; 20; 8 ];
      Printf.printf "pair|panel|%s|%s\n" n
        (panel_canon (Tui_screens.pair_panel ~width:48 load)))
    pair_loads;
  Printf.printf "pair|consts|%s|%s|%s|%s|%s\n" (esc Tui_screens.pair_title)
    (esc Tui_screens.pair_loading) (esc Tui_screens.pair_error_title)
    (esc Tui_screens.pair_error_hint) (esc Tui_screens.pair_loopback_hint);
  List.iter
    (fun t ->
      Printf.printf "pair|qr|%s|%s\n" (esc t)
        (esc (Qr.render_unicode_compact ~border:1 t)))
    [ "http://192.168.1.5:4096/auth/connect/c1"; "x"; ""; "https://example.com/auth/connect/zz9" ];
  (* ---- update ---- *)
  let upd_states : (string * Tui_screens.update_state) list =
    [
      ("checking", Tui_screens.Update_checking);
      ("available", Tui_screens.Update_available);
      ("available_v", Tui_screens.Update_available_version "1.2.3");
      ("installing", Tui_screens.Update_installing "1.2.3");
      ("installed", Tui_screens.Update_installed);
      ("installed_v", Tui_screens.Update_installed_version "2.0.0");
      ("current", Tui_screens.Update_current);
      ("unavailable", Tui_screens.Update_unavailable "no channel");
      ("failed", Tui_screens.Update_failed "disk full");
      ("check_failed", Tui_screens.Update_check_failed "timeout");
    ]
  in
  let upd_action_canon = function
    | Tui_screens.Update_skip -> "skip"
    | Tui_screens.Update_install -> "install"
    | Tui_screens.Update_restart -> "restart"
    | Tui_screens.Update_none -> "none"
  in
  List.iter
    (fun (n, st) ->
      Printf.printf "upd|title|%s|%s\n" n (esc (Tui_screens.update_title st));
      Printf.printf "upd|lines|%s|%s\n" n (vec_str (Tui_screens.update_lines st));
      Printf.printf "upd|buttons|%s|%s\n" n (vec_str (Tui_screens.update_buttons st));
      List.iter
        (fun a ->
          Printf.printf "upd|confirm|%s|%d|%s\n" n a
            (upd_action_canon (Tui_screens.update_confirm st a));
          Printf.printf "upd|panel|%s|%d|%s\n" n a
            (panel_canon (Tui_screens.update_panel ~active:a st)))
        [ 0; 1; 2; 5 ];
      List.iter
        (fun (a, step) ->
          Printf.printf "upd|move|%s|%d|%d|%d\n" n a step
            (Tui_screens.update_move st a step))
        [ (0, 1); (1, 1); (0, -1); (1, -1); (0, 2); (5, 1); (-3, 1); (0, 0) ];
      List.iter
        (fun remote ->
          Printf.printf "upd|notif|%s|%s|%s\n" n (b2s remote)
            (match Tui_screens.update_notification_of_state ~remote st with
             | None -> "-"
             | Some nt ->
                 Printf.sprintf "notif[%s|%s|%s]"
                   (match nt.Tui_feature.kind with
                    | `Available -> "Available"
                    | `Installed -> "Installed")
                   (esc nt.Tui_feature.version) (b2s nt.Tui_feature.remote)))
        [ false; true ])
    upd_states;
  (* ---- experiments ---- *)
  let exp_canon (e : Tui_screens.experiment) =
    Printf.sprintf "exp[%s|%s|%s|%s|%s]" (esc e.experiment_id)
      (esc e.experiment_title) (esc e.experiment_description)
      (b2s e.experiment_default) (opt_str e.experiment_flag)
  in
  Printf.printf "exp|registry|[%s]\n"
    (String.concat "," (List.map exp_canon Tui_screens.experiments));
  Printf.printf "exp|consts|%s|%s\n" (esc Tui_screens.experiments_title)
    (esc Tui_screens.experiments_empty);
  let configs : (string * (string * bool) list * string list * string list) list =
    [
      ("empty", [], [], []);
      ("cfg", [ ("new-designs", false); ("client-mcp", true) ], [], []);
      ("flag", [], [ "rich_media" ], []);
      ("env", [], [ "rich_media" ], [ "rich_media" ]);
      ("both", [ ("rich_media", true); ("session-find", true) ], [], [ "rich_media" ]);
      ("dup", [ ("new-designs", false); ("new-designs", true) ], [], []);
    ]
  in
  let change_canon = function
    | Tui_screens.Experiment_toggle (id, next) ->
        "toggle:" ^ esc id ^ "|" ^ b2s next
    | Tui_screens.Experiment_env_locked msg -> "locked:" ^ esc msg
    | Tui_screens.Experiment_saving -> "saving"
  in
  List.iter
    (fun (cn, config, flags, envs) ->
      let flag_enabled f = List.mem f flags in
      let flag_source_env f = List.mem f envs in
      List.iter
        (fun e ->
          Printf.printf "exp|enabled|%s|%s|%s\n" cn (esc e.Tui_screens.experiment_id)
            (b2s (Tui_screens.experiment_enabled ~config ~flag_enabled e));
          Printf.printf "exp|locked_msg|%s|%s\n" (esc e.Tui_screens.experiment_id)
            (esc (Tui_screens.experiment_env_locked_message e));
          List.iter
            (fun saving ->
              Printf.printf "exp|change|%s|%s|%s|%s\n" cn
                (esc e.Tui_screens.experiment_id) (b2s saving)
                (change_canon
                   (Tui_screens.experiment_change ~config ~flag_enabled
                      ~flag_source_env ~saving e)))
            [ false; true ])
        Tui_screens.experiments;
      Printf.printf "exp|dialog|%s|%s\n" cn
        (state_canon (Tui_screens.experiments_dialog ~config ~flag_enabled ())))
    configs;
  (* ---- stash ---- *)
  let stash_now = 1_700_000_000_000.0 in
  let datetime _ = "2024-01-02 03:04" in
  List.iter
    (fun d ->
      Printf.printf "stash|rel|%s|%s\n" (hex16 d)
        (esc
           (Tui_screens.stash_relative_time ~now_ms:stash_now ~datetime
              (stash_now -. d))))
    [
      0.0; 999.0; 59_999.0; 60_000.0; 119_999.0; 120_000.0; 3_599_999.0;
      3_600_000.0; 86_399_999.0; 86_400_000.0; 518_399_999.0; 518_400_000.0;
      604_800_000.0; -5_000.0; 1_800_000.0; 43_200_000.0; 259_200_000.0;
    ];
  List.iter
    (fun (ml, t) ->
      Printf.printf "stash|preview|%d|%s|%s\n" ml (esc t)
        (esc (Tui_screens.stash_preview ~max_length:ml t));
      Printf.printf "stash|line_count|%s|%d\n" (esc t)
        (Tui_screens.stash_line_count t))
    [
      (50, "hello world"); (50, "  padded  "); (50, "first\nsecond\nthird");
      (5, "abcdefghij"); (50, ""); (50, "\n"); (3, "ab\ncd"); (0, "abc");
      (10, "   \nnext"); (50, "trailing spaces   \n");
      (8, "\xe4\xb8\xad\xe6\x96\x87\xe6\xb5\x8b\xe8\xaf\x95\xe6\x96\x87\xe6\x9c\xac\xe5\x86\x85\xe5\xae\xb9");
    ];
  Printf.printf "stash|preview_default|%s\n"
    (esc (Tui_screens.stash_preview "a default length preview text that is somewhat long indeed yes"));
  let stash_entries : Tui_screens.stash_entry list =
    [
      { stash_id = "e1"; text = "first entry"; timestamp_ms = stash_now -. 60_000.0 };
      { stash_id = "e2"; text = "multi\nline\nentry here"; timestamp_ms = stash_now -. 3_600_000.0 };
      { stash_id = "e3"; text = ""; timestamp_ms = stash_now -. 604_800_000.0 };
      { stash_id = "e4"; text = "  trimmed preview text  "; timestamp_ms = stash_now -. 1_000.0 };
    ]
  in
  Printf.printf "stash|dialog|%s\n"
    (state_canon
       (Tui_screens.stash_dialog ~now_ms:stash_now ~datetime ~to_delete:None stash_entries));
  Printf.printf "stash|dialog_del|%s\n"
    (state_canon
       (Tui_screens.stash_dialog ~now_ms:stash_now ~datetime ~to_delete:(Some "e2") stash_entries));
  Printf.printf "stash|dialog_empty|%s\n"
    (state_canon
       (Tui_screens.stash_dialog ~now_ms:stash_now ~datetime ~to_delete:None []));
  Printf.printf "stash|consts|%s|%s\n" (esc Tui_screens.stash_title)
    (esc Tui_screens.stash_delete_shortcut);
  List.iter
    (fun (td, id) ->
      Printf.printf "stash|step|%s|%s|%s\n" (opt_str td) (esc id)
        (match Tui_screens.stash_delete_step ~to_delete:td id with
         | Tui_screens.Stash_arm x -> "arm:" ^ esc x
         | Tui_screens.Stash_delete_now x -> "now:" ^ esc x))
    [ (None, "e1"); (Some "e1", "e1"); (Some "e2", "e1"); (Some "", "") ];
  (* ---- image ---- *)
  List.iter
    (fun (i, c) ->
      Printf.printf "img|title|%d|%d|%s\n" i c
        (esc (Tui_screens.image_title ~index:i ~count:c)))
    [ (0, 1); (0, 3); (2, 3); (0, 0); (-1, 2); (9, 2) ];
  List.iter
    (fun th ->
      Printf.printf "img|height|%d|%d\n" th
        (Tui_screens.image_height ~terminal_height:th))
    [ 0; 5; 11; 12; 20; 40; -3 ];
  List.iter
    (fun (c, i) ->
      Printf.printf "img|clamp|%d|%d|%d\n" c i
        (Tui_screens.image_clamp_index ~count:c i);
      List.iter
        (fun d ->
          Printf.printf "img|move|%d|%d|%d|%d\n" c i d
            (Tui_screens.image_move ~count:c i d))
        [ 1; -1; 2; -5; 0 ])
    [ (0, 0); (1, 0); (1, 5); (3, 0); (3, 2); (3, 3); (3, -1); (5, 4); (-1, 0) ];
  let img_items : Tui_screens.image_item list =
    [
      { uri = "file:///a.png"; mention = Some "@a.png" };
      { uri = "file:///b.jpg"; mention = None };
      { uri = "https://x/c.gif"; mention = Some "" };
    ]
  in
  List.iter
    (fun (failed, idx) ->
      List.iter
        (fun (it : Tui_screens.image_item) ->
          Printf.printf "img|footer|%s|%d|%s|%s\n" (b2s failed) idx (esc it.uri)
            (esc (Tui_screens.image_footer_label ~failed ~index:idx it)))
        img_items;
      Printf.printf "img|panel|%s|%d|%s\n" (b2s failed) idx
        (panel_canon (Tui_screens.image_panel ~failed ~index:idx img_items)))
    [ (false, 0); (false, 1); (false, 2); (true, 1); (false, 9); (false, -1) ];
  Printf.printf "img|panel_empty|%s\n"
    (panel_canon (Tui_screens.image_panel ~failed:false ~index:0 []));
  Printf.printf "img|panel_one|%s\n"
    (panel_canon
       (Tui_screens.image_panel ~failed:true ~index:0
          [ { uri = "file:///only.png"; mention = None } ]))
  ;
  (* ---- media ---- *)
  let kind_canon = function
    | Tui_screens.Media_image -> "image"
    | Tui_screens.Media_video -> "video"
    | Tui_screens.Media_other -> "other"
  in
  let media_canon (m : Tui_screens.media_item) =
    Printf.sprintf "media[%s|%s|%s|%s|%s|%s|%s|%s]" (esc m.media_id)
      (kind_canon m.kind) (esc m.mime) (esc m.uri) (opt_str m.name)
      (opt_str m.path) (opt_str m.source) (opt_str m.mention)
  in
  List.iter
    (fun n ->
      Printf.printf "media|mime|%s|%s\n" (esc n)
        (opt_str (Tui_screens.media_mime_of_name n)))
    [
      "a.png"; "a.PNG"; "a.jpg"; "a.jpeg"; "a.gif"; "a.webp"; "a.mp4";
      "a.mov"; "a.m4v"; "a.bmp"; "a.svg"; "a.avif"; "a.tar.png"; ".png";
      "png"; "a.pngx"; "a.xpng"; ""; "a.MP4"; "dir/b.mov"; "a.mp4 ";
      "a.m4v.bak"; ".jpeg"; "x.JPEG"; "a.pn"; "a.mp40";
    ];
  List.iter
    (fun (mime, name) ->
      Printf.printf "media|kind_of|%s|%s|%s\n" (esc mime) (opt_str name)
        (kind_canon (Tui_screens.media_kind_of ~mime ?name ())))
    [
      ("image/png", None); ("IMAGE/JPEG", None); ("video/mp4", None);
      ("Video/QuickTime", None); ("text/plain", None); ("", Some "a.png");
      ("", Some "a.mp4"); ("", Some "a.txt"); ("", None);
      ("application/octet-stream", Some "a.gif");
      ("application/octet-stream", None); ("image/", None);
      ("video", Some "a.png"); ("imagex/png", None);
      ("application/octet-stream", Some "a.mov"); ("", Some ".webp");
      ("audio/mpeg", Some "a.png"); ("IMAGE", None); ("video/", None);
    ];
  let mitem id kind mime uri name path source mention : Tui_screens.media_item =
    Tui_screens.media_make ?name ?path ?source ?mention ~id ~kind ~mime uri
  in
  let media_items =
    [
      mitem "m1" Tui_screens.Media_video "video/mp4" "file:///v.mp4" (Some "v.mp4") None None None;
      mitem "m2" Tui_screens.Media_video "video/webm" "https://x/v.webm" None None None None;
      mitem "m3" Tui_screens.Media_video "" "file:///v.mov" None None None None;
      mitem "m4" Tui_screens.Media_video "application/octet-stream" "file:///v.bin" (Some "clip.m4v") None None None;
      mitem "m5" Tui_screens.Media_image "image/png" "file:///a.png" (Some "a.png") (Some "/tmp/a.png") None (Some "@a.png");
      mitem "m6" Tui_screens.Media_other "text/plain" "file:///r.txt" None None None None;
      mitem "m7" Tui_screens.Media_video "VIDEO/MP4" "https://x/v" None None None None;
      mitem "m8" Tui_screens.Media_video "video/x-matroska" "file:///v.mkv" (Some "v.mp4") None None None;
      mitem "m9" Tui_screens.Media_image "" "data:image/png;base64,xx" None None None None;
      mitem "m10" Tui_screens.Media_other "" "https://x/f" (Some "") None None None;
      mitem "m11" Tui_screens.Media_video "video/quicktime" "file:///c.mov" None (Some "/tmp/c.mov") None None;
      mitem "m12" Tui_screens.Media_image "image/gif" "file:///g.gif" (Some "dir/g.gif") None None None;
    ]
  in
  List.iter
    (fun (m : Tui_screens.media_item) ->
      Printf.printf "media|item|%s\n" (media_canon m);
      Printf.printf "media|playable|%s|%s\n" (esc m.media_id)
        (b2s (Tui_screens.media_is_playable m));
      Printf.printf "media|name|%s|%s\n" (esc m.media_id)
        (esc (Tui_screens.media_name m));
      Printf.printf "media|path|%s|%s\n" (esc m.media_id)
        (opt_str (Tui_screens.media_path m));
      Printf.printf "media|source_key|%s|%s\n" (esc m.media_id)
        (esc (Tui_screens.media_source_key m));
      Printf.printf "media|unsupported|%s|%s\n" (esc m.media_id)
        (match Tui_screens.media_unsupported m with
         | None -> "-"
         | Some l -> vec_str l))
    media_items;
  List.iter
    (fun n ->
      Printf.printf "media|basename|%s|%s\n" (esc n)
        (esc (Tui_screens.media_basename n)))
    [
      "a/b/c.png"; "C:\\a\\b.png"; "c:/a/b.png"; "\\\\srv\\sh\\f.png";
      "a\\b.png"; "/a/b/"; "x"; "C:\\"; "ab\\cd/ef"; "C:a\\b";
      "\\\\a/b\\c"; "a/b\\c/d"; ""; "/"; "\\\\"; "C:/"; "c:\\x\\y/z.png";
      "ab/cd\\ef.png";
    ];
  List.iter
    (fun t ->
      Printf.printf "media|pct|%s|%s\n" (esc t)
        (esc (Tui_screens.media_percent_decode t)))
    [
      "plain"; "%41%42"; "%4a%4A"; "%zz"; "%4"; "%"; "a%20b"; "%e4%b8%ad";
      "100%"; "%2f%2F"; "%%41"; "%g1"; "a+b"; "%00x"; "%ff"; "%c3%a9";
    ];
  let path_items =
    [
      mitem "p1" Tui_screens.Media_image "image/png" "file:///home/u/a%20b.png" None None None None;
      mitem "p2" Tui_screens.Media_image "image/png" "file://localhost/home/u/a.png" None None None None;
      mitem "p3" Tui_screens.Media_image "image/png" "file://server/share/a.png" None None None None;
      mitem "p4" Tui_screens.Media_image "image/png" "file:///C:/Users/u/a.png" None None None None;
      mitem "p5" Tui_screens.Media_image "image/png" "file:///c:/Users/u/a.png" None None None None;
      mitem "p6" Tui_screens.Media_image "image/png" "FILE:///home/u/A.PNG" None None None None;
      mitem "p7" Tui_screens.Media_image "image/png" "https://x/a.png" None None (Some "file:///src/a.png") None;
      mitem "p8" Tui_screens.Media_image "image/png" "https://x/a.png" None None (Some "https://y/b.png") None;
      mitem "p9" Tui_screens.Media_image "image/png" "file:relative/a.png" None None None None;
      mitem "p10" Tui_screens.Media_image "image/png" "file://host" None None None None;
      mitem "p11" Tui_screens.Media_image "image/png" "file:////unc/share/a.png" None None None None;
      mitem "p12" Tui_screens.Media_image "image/png" "file:///home/u/%e4%b8%ad.png" None None None None;
      mitem "p13" Tui_screens.Media_image "image/png" "file:///home/u/a.png" None (Some "/explicit/a.png") None None;
      mitem "p14" Tui_screens.Media_image "image/png" "file:/one/a.png" None None None None;
      mitem "p15" Tui_screens.Media_image "image/png" "file:///1:/a.png" None None None None;
      mitem "p16" Tui_screens.Media_image "image/png" "file:///Z:/a.png" None None None None;
      mitem "p17" Tui_screens.Media_image "image/png" "file://h%6fst/a.png" None None None None;
      mitem "p18" Tui_screens.Media_image "image/png" "file:" None None None None;
      mitem "p19" Tui_screens.Media_image "image/png" "file://" None None None None;
      mitem "p20" Tui_screens.Media_image "image/png" "file:///a/b%2fc.png" None None None None;
    ]
  in
  List.iter
    (fun (m : Tui_screens.media_item) ->
      Printf.printf "media|path2|%s|%s\n" (esc m.media_id)
        (opt_str (Tui_screens.media_path m));
      Printf.printf "media|key2|%s|%s\n" (esc m.media_id)
        (esc (Tui_screens.media_source_key m)))
    path_items;
  let viewer_items =
    [
      mitem "v1" Tui_screens.Media_image "image/png" "file:///a.png" None None None None;
      mitem "v2" Tui_screens.Media_image "image/png" "file:///b.png" None None None None;
      mitem "v3" Tui_screens.Media_image "image/png" "file:///a.png" None None None None;
      mitem "v4" Tui_screens.Media_image "image/png" "https://x/c.png" None None None None;
      mitem "v5" Tui_screens.Media_image "image/png" "https://x/c.png" None None None None;
      mitem "v6" Tui_screens.Media_image "image/png" "file:///c:/d.png" None None None None;
      mitem "v7" Tui_screens.Media_image "image/png" "file:///C:/d.png" None None None None;
    ]
  in
  let viewer_canon (items, idx) =
    Printf.sprintf "viewer[%s|%d]"
      (String.concat "," (List.map media_canon items)) idx
  in
  Printf.printf "media|viewer_none|%s\n"
    (viewer_canon (Tui_screens.media_viewer_items viewer_items));
  Printf.printf "media|viewer_v2|%s\n"
    (viewer_canon
       (Tui_screens.media_viewer_items ~item:(List.nth viewer_items 1) viewer_items));
  Printf.printf "media|viewer_v3dup|%s\n"
    (viewer_canon
       (Tui_screens.media_viewer_items ~item:(List.nth viewer_items 2) viewer_items));
  Printf.printf "media|viewer_v7|%s\n"
    (viewer_canon
       (Tui_screens.media_viewer_items ~item:(List.nth viewer_items 6) viewer_items));
  Printf.printf "media|viewer_outsider|%s\n"
    (viewer_canon
       (Tui_screens.media_viewer_items
          ~item:(mitem "vx" Tui_screens.Media_image "image/png" "file:///zzz.png" None None None None)
          viewer_items));
  Printf.printf "media|viewer_empty|%s\n"
    (viewer_canon (Tui_screens.media_viewer_items []));
  Printf.printf "media|hint|%s\n" (esc Tui_screens.media_playable_hint);
  List.iter
    (fun s ->
      Printf.printf "media|duration|%s|%s\n" (hex16 s)
        (esc (Tui_screens.media_format_duration s));
      Printf.printf "media|timecode|%s|%s\n" (hex16 s)
        (esc (Tui_screens.media_format_timecode s)))
    [
      0.0; 0.4; 0.5; 0.6; 1.5; 2.5; 59.4; 59.5; 59.6; 60.0; 61.0; 599.5;
      3599.4; 3599.5; 3600.0; 3601.0; 3661.0; 86399.0; 90061.0; -1.0;
      -0.5; 1e9; 123456.7;
    ];
  List.iter
    (fun (h, c) ->
      Printf.printf "media|roomy|%d|%s\n" h (b2s (Tui_screens.media_roomy ~height:h));
      Printf.printf "media|filmstrip|%d|%d|%s\n" h c
        (b2s (Tui_screens.media_filmstrip ~height:h ~count:c)))
    [ (0, 0); (21, 2); (22, 2); (23, 2); (24, 1); (24, 2); (100, 5); (-1, 3) ];
  List.iter
    (fun (w, c, i) ->
      let card, first, shown = Tui_screens.media_strip ~width:w ~count:c ~index:i in
      Printf.printf "media|strip|%d|%d|%d|%d|%d|%d\n" w c i card first shown)
    [
      (80, 5, 0); (80, 5, 2); (80, 5, 4); (80, 0, 0); (80, -1, 0);
      (40, 10, 5); (200, 3, 1); (20, 4, 3); (10, 2, 0); (0, 3, 1);
      (100, 20, 19); (100, 20, 0); (60, 7, 3); (60, 7, 6); (30, 2, 1);
    ];
  List.iter
    (fun w ->
      Printf.printf "media|pip_width|%d|%d\n" w
        (Tui_screens.media_pip_width ~width:w))
    [ 0; 10; 24; 25; 48; 72; 100; 144; 200; -5; 71; 73 ];
  List.iter
    (fun (w, h, a) ->
      Printf.printf "media|pip_vh|%d|%d|%s|%d\n" w h
        (match a with None -> "-" | Some f -> hex16 f)
        (Tui_screens.media_pip_video_height ~width:w ~height:h ?aspect:a ()))
    [
      (48, 40, None); (48, 40, Some 1.0); (48, 40, Some 0.5);
      (24, 10, None); (100, 20, Some 2.35); (10, 100, None);
      (48, 3, None); (0, 40, None); (48, 40, Some 0.0); (48, 40, Some 4.0);
      (33, 24, Some (16.0 /. 9.0)); (33, 25, None);
    ];
  List.iter
    (fun (w, h, pw, vh, mv) ->
      let l, t =
        Tui_screens.media_pip_place ~width:w ~height:h ~pip_width:pw
          ~video_height:vh ?moved:mv ()
      in
      Printf.printf "media|pip_place|%d|%d|%d|%d|%s|%d|%d\n" w h pw vh
        (match mv with
         | None -> "-"
         | Some (a, b) -> string_of_int a ^ "," ^ string_of_int b)
        l t)
    [
      (100, 40, 48, 14, None); (100, 40, 48, 14, Some (0, 0));
      (100, 40, 48, 14, Some (90, 35)); (100, 40, 48, 14, Some (-5, -5));
      (30, 20, 48, 14, None); (100, 12, 48, 14, None);
      (80, 24, 27, 8, Some (10, 5)); (0, 0, 0, 0, None);
    ];
  List.iter
    (fun (bw, total, gap, shown) ->
      Printf.printf "media|show_total|%d|%s|%d|%s|%s\n" bw (esc total) gap
        (b2s shown)
        (b2s (Tui_screens.media_show_total ~bar_width:bw ~total ~gap ~shown)))
    [
      (20, "1:00", 2, false); (15, "1:00", 2, false); (16, "1:00", 2, false);
      (10, "1:00", 2, true); (9, "1:00", 2, true); (20, "10:00", 1, false);
      (16, "10:00", 1, false); (15, "10:00", 1, false); (0, "", 0, false);
      (10, "", 0, false);
    ];
  List.iter
    (fun (w, pos, dur) ->
      Printf.printf "media|seek|%d|%s|%s|%d\n" w (hex16 pos) (hex16 dur)
        (Tui_screens.media_seek_head ~width:w ~position:pos ~duration:dur))
    [
      (20, 0.0, 100.0); (20, 50.0, 100.0); (20, 100.0, 100.0);
      (20, 150.0, 100.0); (20, -5.0, 100.0); (20, 50.0, 0.0);
      (1, 50.0, 100.0); (2, 50.0, 100.0); (11, 1.0, 3.0); (11, 2.0, 3.0);
      (101, 33.3, 100.0); (20, 50.0, -10.0); (0, 50.0, 100.0);
    ];
  Printf.printf "media|keys|[%s]\n"
    (String.concat ","
       (List.map
          (fun (name, keys) ->
            "group[" ^ esc name ^ "|" ^ actions_canon keys ^ "]")
          Tui_screens.media_keys_groups));
  (* ---- shell ---- *)
  Printf.printf "shell|consts|%d|%d|%s|%s|%s|%s|%s|%s\n"
    Tui_screens.shell_page_bytes Tui_screens.shell_poll_interval_ms
    (esc Tui_screens.shell_title) (esc Tui_screens.shell_omitted)
    (esc Tui_screens.shell_loading) (esc Tui_screens.shell_no_output)
    (esc Tui_screens.shell_missing) (esc Tui_screens.shell_retrying);
  List.iter
    (fun th ->
      Printf.printf "shell|height|%d|%d\n" th
        (Tui_screens.shell_height ~terminal_height:th))
    [ 0; 5; 15; 16; 20; 40; 100; -2 ];
  List.iter
    (fun (n, st) ->
      Printf.printf "shell|label|%s|%s\n" n (esc (Tui_screens.shell_status_label st)))
    [
      ("running", Tui_screens.Shell_running);
      ("timeout", Tui_screens.Shell_timeout);
      ("killed", Tui_screens.Shell_killed);
      ("exited_none", Tui_screens.Shell_exited None);
      ("exited_0", Tui_screens.Shell_exited (Some 0));
      ("exited_1", Tui_screens.Shell_exited (Some 1));
      ("exited_137", Tui_screens.Shell_exited (Some 137));
      ("exited_neg", Tui_screens.Shell_exited (Some (-1)));
    ];
  List.iter
    (fun s ->
      Printf.printf "shell|text|%s|%s\n" (esc s) (esc (Tui_screens.shell_text s)))
    [
      "plain"; "a\r\nb"; "a\rb"; "a\r\r\nb"; "\r\n"; "\r"; "a\nb";
      "\x1b[31mred\x1b[0m"; "\x1b[1;2Hxy"; "\x1b[31"; "\x1b[31m";
      "\x1b]8;;u\x07link"; "\x1b(Bx"; "a\x1bb"; "\x1b"; "\x1b[?25lhi";
      "x\x1b[38;5;9my"; "\x1b[mz"; "\r\n\r\n"; "end\r";
    ];
  let big = String.make 65536 'a' in
  let big1 = String.make 65537 'b' in
  let big2 = String.make 70000 'c' in
  List.iter
    (fun (n, s) ->
      let text, omitted = Tui_screens.shell_tail s in
      Printf.printf "shell|tail|%s|%d|%s|%s\n" n (String.length text)
        (b2s omitted)
        (esc (String.sub text 0 (min 8 (String.length text)))))
    [ ("empty", ""); ("small", "abc"); ("exact", big); ("plus1", big1); ("over", big2) ];
  List.iter
    (fun (copied, kind) ->
      let t, k = Tui_screens.shell_copy_action ~copied kind in
      Printf.printf "shell|copy|%s|%s|%s|%s\n"
        (match copied with
         | None -> "-"
         | Some Tui_screens.Shell_copy_command -> "command"
         | Some Tui_screens.Shell_copy_output -> "output")
        (match kind with
         | Tui_screens.Shell_copy_command -> "command"
         | Tui_screens.Shell_copy_output -> "output")
        (esc t) (esc k))
    [
      (None, Tui_screens.Shell_copy_command);
      (None, Tui_screens.Shell_copy_output);
      (Some Tui_screens.Shell_copy_command, Tui_screens.Shell_copy_command);
      (Some Tui_screens.Shell_copy_command, Tui_screens.Shell_copy_output);
      (Some Tui_screens.Shell_copy_output, Tui_screens.Shell_copy_output);
      (Some Tui_screens.Shell_copy_output, Tui_screens.Shell_copy_command);
    ];
  let shell_panel_case name status output omitted error copied width mh off =
    Printf.printf "shell|panel|%s|%s\n" name
      (panel_canon
         (Tui_screens.shell_panel ~command:"ls -la /some/dir" ~status ~output
            ~omitted ~error ~copied ~width ~max_height:mh ~offset:off ()))
  in
  shell_panel_case "loading" Tui_screens.Shell_running None false None None 48 5 0;
  shell_panel_case "empty_out" Tui_screens.Shell_running (Some "") false None None 48 5 0;
  shell_panel_case "ansi_out" Tui_screens.Shell_running
    (Some "\x1b[32mfile1\x1b[0m\r\nfile2\nfile3") false None None 48 5 0;
  shell_panel_case "exited" (Tui_screens.Shell_exited (Some 1))
    (Some "line1\nline2\nline3\nline4\nline5\nline6") false None None 48 3 1;
  shell_panel_case "omitted_err" Tui_screens.Shell_timeout
    (Some "partial output here") true (Some "read failed")
    (Some Tui_screens.Shell_copy_output) 40 5 0;
  shell_panel_case "copied_cmd" Tui_screens.Shell_killed
    (Some "killed output") false None (Some Tui_screens.Shell_copy_command) 30 2 0;
  shell_panel_case "narrow" Tui_screens.Shell_running
    (Some "a very long output line that wraps around the panel width several times over")
    false None None 24 4 0;
  shell_panel_case "scroll" Tui_screens.Shell_running
    (Some "l1\nl2\nl3\nl4\nl5\nl6\nl7\nl8") false None None 48 3 3;
  shell_panel_case "crlf_only" Tui_screens.Shell_running (Some "\r\n") false None None 48 5 0;
  (* ---- error ---- *)
  let err_cases : (string * Tui_screens.error_details) list =
    [
      ( "full",
        {
          error_title = "Component crashed";
          source = Some "src/widget.ml";
          error = "Null pointer\nat render";
          context = Some "while opening dialog";
          diagnostic_ref = Some "ref-123";
        } );
      ( "bare",
        {
          error_title = "Oops";
          source = None;
          error = "boom";
          context = None;
          diagnostic_ref = None;
        } );
      ( "ctx_only",
        {
          error_title = "T";
          source = None;
          error = "e";
          context = Some "ctx";
          diagnostic_ref = None;
        } );
      ( "ref_only",
        {
          error_title = "T2";
          source = Some "/very/long/path/to/the/source/file/that/exceeds/inner/width/component.ml";
          error = "multi\nline\nerror\nwith\nmany\nlines\nto\nscroll\npast\nthe\nbox\nheight\nlimit\nof\ntwenty\nrows\nhere\nnow\nok";
          context = None;
          diagnostic_ref = Some "r-9";
        } );
      ( "empty_err",
        {
          error_title = "";
          source = Some "";
          error = "";
          context = Some "";
          diagnostic_ref = Some "";
        } );
    ]
  in
  List.iter
    (fun (n, d) ->
      Printf.printf "err|text|%s|%s\n" n (esc (Tui_screens.error_details_text d));
      Printf.printf "err|prompt|%s|%s\n" n (esc (Tui_screens.error_details_prompt d));
      List.iter
        (fun (nd, copied, w, off) ->
          Printf.printf "err|panel|%s|%s|%s|%d|%d|%s\n" n (b2s nd) (b2s copied)
            w off
            (panel_canon
               (Tui_screens.error_panel ~new_designs:nd ~copied ~width:w
                  ~offset:off d)))
        [
          (true, false, 80, 0); (true, true, 80, 0); (false, false, 80, 0);
          (false, true, 40, 2); (true, false, 20, 0); (true, false, 200, 5);
          (false, false, 10, 0); (true, false, 80, 99);
        ])
    err_cases;
  Printf.printf "err|max_height|%d\n" Tui_screens.error_max_height
  ;
  (* ---- go ---- *)
  let rec json_canon = function
    | Json.Null -> "null"
    | Json.Bool b -> "bool:" ^ b2s b
    | Json.Number n -> "num:" ^ esc n
    | Json.String s -> "str:" ^ esc s
    | Json.Array l -> "arr:[" ^ String.concat "," (List.map json_canon l) ^ "]"
    | Json.Object fs ->
        "obj:["
        ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ json_canon v) fs)
        ^ "]"
  in
  let store_canon (s : Tui_screens.go_upsell_store) =
    Printf.sprintf "store[seen=%s ds=%s]"
      (match s.last_seen_at with None -> "-" | Some f -> hex16 f)
      (b2s s.dont_show)
  in
  Printf.printf "go|consts|%s|%s|%s|%s\n" (esc Tui_screens.go_url)
    (esc Tui_screens.go_upsell_title) (vec_str Tui_screens.go_upsell_body)
    (vec_str Tui_screens.go_upsell_actions);
  List.iter
    (fun ms ->
      Printf.printf "go|reset|%d|%s\n" ms
        (esc (Tui_screens.format_reset_time (float_of_int ms))))
    [
      0; 1000; 59999; 60000; 3723000; 43140000; 43200000; 46740000;
      46800000; 86340000; 86399000; 86400000; 91800000; 360000000; -60000;
      -3600000; -86400000; 123456789000; 2700000; 70200000;
    ];
  List.iter
    (fun r ->
      Printf.printf "go|body_reset|%s|%s\n" (opt_str r)
        (vec_str (Tui_screens.go_upsell_body_with_reset r)))
    [ None; Some "3:00 PM"; Some ""; Some "12:00 AM" ];
  let go_stores : (string * Tui_screens.go_upsell_store) list =
    [
      ("none", { last_seen_at = None; dont_show = false });
      ("none_ds", { last_seen_at = None; dont_show = true });
      ("zero", { last_seen_at = Some 0.0; dont_show = false });
      ("neg", { last_seen_at = Some (-5.0); dont_show = false });
      ("s1000", { last_seen_at = Some 1000.0; dont_show = false });
      ("s1000_ds", { last_seen_at = Some 1000.0; dont_show = true });
      ("big", { last_seen_at = Some 1e12; dont_show = false });
      ("nan", { last_seen_at = Some Float.nan; dont_show = false });
      ("inf", { last_seen_at = Some Float.infinity; dont_show = false });
      ("ninf", { last_seen_at = Some Float.neg_infinity; dont_show = false });
    ]
  in
  List.iter
    (fun (sn, st) ->
      List.iter
        (fun now ->
          Printf.printf "go|should|%s|%s|%s\n" (hex16 now) (store_canon st)
            (b2s (Tui_screens.go_upsell_should_show ~now_ms:now st)))
        [
          0.0; 1000.0; 86400999.0; 86401000.0; 86401001.0; 500.0; Float.nan;
          Float.infinity; Float.neg_infinity; 1e12;
        ];
      ignore sn)
    go_stores;
  let go_json_cases : (string * Json.t) list =
    [
      ("empty_obj", Json.Object []);
      ("num", Json.Object [ ("lastSeenAt", Json.Number "123") ]);
      ("num_frac", Json.Object [ ("lastSeenAt", Json.Number "1.5") ]);
      ("num_exp", Json.Object [ ("lastSeenAt", Json.Number "1e3") ]);
      ("num_neg", Json.Object [ ("lastSeenAt", Json.Number "-42") ]);
      ("num_space", Json.Object [ ("lastSeenAt", Json.Number " 12") ]);
      ("num_trail", Json.Object [ ("lastSeenAt", Json.Number "12 ") ]);
      ("num_plus", Json.Object [ ("lastSeenAt", Json.Number "+12") ]);
      ("num_hex", Json.Object [ ("lastSeenAt", Json.Number "0x10") ]);
      ("num_hexf", Json.Object [ ("lastSeenAt", Json.Number "0x1p4") ]);
      ("num_under", Json.Object [ ("lastSeenAt", Json.Number "1_000") ]);
      ("num_nan", Json.Object [ ("lastSeenAt", Json.Number "nan") ]);
      ("num_inf", Json.Object [ ("lastSeenAt", Json.Number "inf") ]);
      ("num_ninf", Json.Object [ ("lastSeenAt", Json.Number "-inf") ]);
      ("num_big", Json.Object [ ("lastSeenAt", Json.Number "1e999") ]);
      ("num_empty", Json.Object [ ("lastSeenAt", Json.Number "") ]);
      ("num_dot", Json.Object [ ("lastSeenAt", Json.Number ".") ]);
      ("num_dot5", Json.Object [ ("lastSeenAt", Json.Number ".5") ]);
      ("num_5dot", Json.Object [ ("lastSeenAt", Json.Number "5.") ]);
      ("num_1e", Json.Object [ ("lastSeenAt", Json.Number "1e") ]);
      ("num_dd", Json.Object [ ("lastSeenAt", Json.Number "--1") ]);
      ("num_bin", Json.Object [ ("lastSeenAt", Json.Number "0b101") ]);
      ("num_NaN", Json.Object [ ("lastSeenAt", Json.Number "NaN") ]);
      ("num_Infinity", Json.Object [ ("lastSeenAt", Json.Number "Infinity") ]);
      ("num_negexp", Json.Object [ ("lastSeenAt", Json.Number "1e-3") ]);
      ("num_precise", Json.Object [ ("lastSeenAt", Json.Number "9007199254740993") ]);
      ("str_seen", Json.Object [ ("lastSeenAt", Json.String "123") ]);
      ("bool_seen", Json.Object [ ("lastSeenAt", Json.Bool true) ]);
      ("null_seen", Json.Object [ ("lastSeenAt", Json.Null) ]);
      ("ds_true", Json.Object [ ("dontShow", Json.Bool true) ]);
      ("ds_false", Json.Object [ ("dontShow", Json.Bool false) ]);
      ("ds_str", Json.Object [ ("dontShow", Json.String "true") ]);
      ("ds_num", Json.Object [ ("dontShow", Json.Number "1") ]);
      ("ds_null", Json.Object [ ("dontShow", Json.Null) ]);
      ( "both",
        Json.Object
          [ ("lastSeenAt", Json.Number "777"); ("dontShow", Json.Bool true) ] );
      ( "dup_seen",
        Json.Object
          [ ("lastSeenAt", Json.Number "111"); ("lastSeenAt", Json.Number "222") ] );
      ( "dup_ds",
        Json.Object
          [ ("dontShow", Json.Bool true); ("dontShow", Json.Bool false) ] );
      ( "extra",
        Json.Object
          [ ("other", Json.Number "9"); ("lastSeenAt", Json.Number "5") ] );
      ("arr", Json.Array [ Json.Number "1" ]);
      ("str", Json.String "x");
      ("num_top", Json.Number "5");
      ("null_top", Json.Null);
      ("bool_top", Json.Bool true);
    ]
  in
  List.iter
    (fun (n, j) ->
      Printf.printf "go|of_json|%s|%s|%s\n" n (json_canon j)
        (store_canon (Tui_screens.go_upsell_store_of_json j)))
    go_json_cases;
  let go_to_stores : Tui_screens.go_upsell_store list =
    [
      { last_seen_at = None; dont_show = false };
      { last_seen_at = None; dont_show = true };
      { last_seen_at = Some 0.0; dont_show = false };
      { last_seen_at = Some 0.5; dont_show = false };
      { last_seen_at = Some 1.5; dont_show = true };
      { last_seen_at = Some 2.5; dont_show = false };
      { last_seen_at = Some 3.5; dont_show = false };
      { last_seen_at = Some (-0.5); dont_show = false };
      { last_seen_at = Some (-0.0); dont_show = false };
      { last_seen_at = Some (-1.5); dont_show = true };
      { last_seen_at = Some 1e21; dont_show = false };
      { last_seen_at = Some Float.nan; dont_show = false };
      { last_seen_at = Some Float.infinity; dont_show = true };
      { last_seen_at = Some Float.neg_infinity; dont_show = false };
      { last_seen_at = Some 123456789.4; dont_show = false };
      { last_seen_at = Some 123456789.5; dont_show = false };
      { last_seen_at = Some 0.4; dont_show = false };
      { last_seen_at = Some (-2.5); dont_show = false };
    ]
  in
  List.iter
    (fun st ->
      Printf.printf "go|to_json|%s|%s\n" (store_canon st)
        (json_canon (Tui_screens.go_upsell_store_to_json st)))
    go_to_stores;
  let decision_canon = function
    | Tui_screens.Skip -> "skip"
    | Tui_screens.Restore_only -> "restore_only"
    | Tui_screens.Restore_and_offer -> "restore_and_offer"
  in
  let limit_now = 100000000.0 in
  let limit_stores : (string * Tui_screens.go_upsell_store) list =
    [
      ("fresh", { last_seen_at = None; dont_show = false });
      ("recent", { last_seen_at = Some (limit_now -. 1000.0); dont_show = false });
      ("old", { last_seen_at = Some (limit_now -. 86400000.0); dont_show = false });
      ("ds", { last_seen_at = None; dont_show = true });
    ]
  in
  List.iter
    (fun err ->
      List.iter
        (fun ie ->
          List.iter
            (fun mn ->
              List.iter
                (fun dlg ->
                  List.iter
                    (fun (sn, st) ->
                      Printf.printf "go|limit|%s|%s|%s|%s|%s|%s\n" (esc err)
                        (b2s ie) (b2s mn) (b2s dlg) sn
                        (decision_canon
                           (Tui_screens.limit_restore_decision ~error_type:err
                              ~input_empty:ie ~mode_normal:mn ~dialog_open:dlg
                              ~now_ms:limit_now st)))
                    limit_stores)
                [ false; true ])
            [ false; true ])
        [ false; true ])
    [
      "provider.free-limit"; "provider.go-limit"; "provider.go-access";
      "provider.other"; ""; "provider.free-limit "; "PROVIDER.FREE-LIMIT";
    ];
  let attempt_canon (a : Tui_screens.go_upsell_attempt) =
    Printf.sprintf "attempt[%s|%s]" (esc a.go_url) (opt_str a.go_instructions)
  in
  Printf.printf "go|attempt|%s\n"
    (attempt_canon
       { go_url = Tui_screens.go_url; go_instructions = Some "Enter ABCD-1234" });
  Printf.printf "go|attempt|%s\n"
    (attempt_canon { go_url = "https://x"; go_instructions = None });
  List.iter
    (fun s ->
      Printf.printf "go|has_code|%s|%s\n" (esc s)
        (b2s (Tui_screens.go_upsell_has_code s)))
    [
      "ABCD-1234"; "ABC-1234"; "ABCD-123"; "ABCD-12345"; "ABCD-123456";
      "ABCDE-1234"; "ABCD-EFGH"; "abcd-1234"; "AB12-CD34";
      "Use code XY99-AB12 now"; "A1B2-C3D4E5"; "ABCD-1234E"; "ABCD-12345E";
      " ABCD-1234 "; "ABCD--1234"; "ABCD-1234-5678"; "1234-5678";
      "ZZZZ-99999"; "ZZZZ-999999"; ""; "-"; "ABCD-"; "-1234"; "AB CD-1234";
      "ABCDE-FGHIJ"; "ABCDE-FGHIJK"; "xABCD-1234y"; "ABCD-1234\nEFGH-5678";
      "AAAA-BBBB CCCC-DDDD"; "no code here"; "A1-2345"; "ABCD -1234";
      "ABCD- 1234"; "12345-6789"; "123456-7890";
    ];
  (* ---- wfc / btw / goal / execute / export ---- *)
  Printf.printf "wfc|consts|%s|%s\n"
    (esc Tui_screens.workspace_file_changes_title)
    (esc Tui_screens.workspace_file_changes_message);
  List.iter
    (fun s ->
      Printf.printf "wfc|label|%s|%s\n" (esc s)
        (esc (Tui_screens.workspace_change_status_label s)))
    [ "added"; "deleted"; "modified"; "Added"; "DELETED"; ""; "renamed"; "a" ];
  let change_canon (c : Tui_screens.workspace_file_change) =
    Printf.sprintf "change[%s|%s|%d|%d]" (esc c.change_file)
      (esc c.change_status) c.change_additions c.change_deletions
  in
  List.iter
    (fun c -> Printf.printf "wfc|change|%s\n" (change_canon c))
    [
      {
        change_file = "src/a.ml";
        change_status = "added";
        change_additions = 10;
        change_deletions = 0;
      };
      {
        change_file = "b.txt";
        change_status = "deleted";
        change_additions = 0;
        change_deletions = 3;
      };
      {
        change_file = "";
        change_status = "modified";
        change_additions = -1;
        change_deletions = 999999;
      };
    ];
  Printf.printf "btw|title|%s\n" (esc Tui_screens.btw_title);
  List.iter
    (fun th ->
      Printf.printf "btw|max_height|%d|%d\n" th
        (Tui_screens.btw_max_height ~terminal_height:th))
    [ 0; 10; 13; 14; 20; 40; 100; -5; 33 ];
  let goal_status_canon = function
    | Tui_screens.Goal_active -> "active"
    | Tui_screens.Goal_paused -> "paused"
    | Tui_screens.Goal_complete -> "complete"
  in
  Printf.printf "goal|title|%s\n" (esc Tui_screens.goal_title);
  List.iter
    (fun st ->
      Printf.printf "goal|labels|%s|%s|%s|%s\n" (goal_status_canon st)
        (esc (Tui_screens.goal_footer_label st))
        (esc (Tui_screens.goal_status_label st))
        (actions_canon (Tui_screens.goal_actions st)))
    [ Tui_screens.Goal_active; Tui_screens.Goal_paused; Tui_screens.Goal_complete ];
  List.iter
    (fun th ->
      Printf.printf "goal|max_height|%d|%d\n" th
        (Tui_screens.goal_max_height ~terminal_height:th))
    [ 0; 10; 17; 18; 20; 30; 40; 50; 100; -4; 24; 25; 33; 41 ];
  let goal_canon (g : Tui_screens.goal_view) =
    Printf.sprintf "goal[%s|%s|%s]" (esc g.goal_objective)
      (goal_status_canon g.goal_status) (opt_str g.goal_reason)
  in
  List.iter
    (fun g -> Printf.printf "goal|view|%s\n" (goal_canon g))
    [
      {
        goal_objective = "ship it";
        goal_status = Tui_screens.Goal_active;
        goal_reason = None;
      };
      {
        goal_objective = "";
        goal_status = Tui_screens.Goal_paused;
        goal_reason = Some "waiting";
      };
      {
        goal_objective = "done thing";
        goal_status = Tui_screens.Goal_complete;
        goal_reason = Some "";
      };
    ];
  Printf.printf "exec|title|%s\n" (esc Tui_screens.execute_title);
  List.iter
    (fun th ->
      Printf.printf "exec|max_height|%d|%d\n" th
        (Tui_screens.execute_max_height ~terminal_height:th))
    [ 0; 10; 13; 20; 40; 100; -2; 30 ];
  let exec_copy_canon = function
    | None -> "-"
    | Some Tui_screens.Execute_copy_code -> "code"
    | Some Tui_screens.Execute_copy_output -> "output"
  in
  List.iter
    (fun (copied, kind) ->
      let t, k = Tui_screens.execute_copy_action ~copied kind in
      Printf.printf "exec|copy|%s|%s|%s|%s\n" (exec_copy_canon copied)
        (exec_copy_canon (Some kind)) (esc t) (esc k))
    [
      (None, Tui_screens.Execute_copy_code);
      (None, Tui_screens.Execute_copy_output);
      (Some Tui_screens.Execute_copy_code, Tui_screens.Execute_copy_code);
      (Some Tui_screens.Execute_copy_code, Tui_screens.Execute_copy_output);
      (Some Tui_screens.Execute_copy_output, Tui_screens.Execute_copy_output);
      (Some Tui_screens.Execute_copy_output, Tui_screens.Execute_copy_code);
    ];
  let exec_canon (v : Tui_screens.execute_view) =
    Printf.sprintf "exec[%s|%s|%s|%s|%s]" (opt_str v.execute_code)
      (opt_str v.execute_output) (esc v.execute_status) (b2s v.execute_failed)
      (b2s v.execute_completed)
  in
  List.iter
    (fun v -> Printf.printf "exec|view|%s\n" (exec_canon v))
    [
      {
        execute_code = Some "print(1)";
        execute_output = Some "1";
        execute_status = "done";
        execute_failed = false;
        execute_completed = true;
      };
      {
        execute_code = None;
        execute_output = None;
        execute_status = "";
        execute_failed = true;
        execute_completed = false;
      };
      {
        execute_code = Some "";
        execute_output = Some "err\nline";
        execute_status = "running";
        execute_failed = false;
        execute_completed = false;
      };
    ];
  Printf.printf "export|titles|%s|%s\n" (esc Tui_screens.export_title)
    (esc Tui_screens.export_result_title);
  let export_canon (o : Tui_screens.export_options) =
    Printf.sprintf "export[%s|%s|%s|%s|%s|%s]"
      (match o.export_format with
       | Tui_screens.Export_markdown -> "markdown"
       | Tui_screens.Export_json -> "json")
      (match o.export_location with
       | Tui_screens.Export_project -> "project"
       | Tui_screens.Export_temp -> "temp")
      (b2s o.export_thinking) (b2s o.export_tools) (b2s o.export_sanitize)
      (esc o.export_active)
  in
  List.iter
    (fun o -> Printf.printf "export|options|%s\n" (export_canon o))
    [
      {
        export_format = Tui_screens.Export_markdown;
        export_location = Tui_screens.Export_project;
        export_thinking = true;
        export_tools = false;
        export_sanitize = true;
        export_active = "markdown";
      };
      {
        export_format = Tui_screens.Export_json;
        export_location = Tui_screens.Export_temp;
        export_thinking = false;
        export_tools = true;
        export_sanitize = false;
        export_active = "export";
      };
      {
        export_format = Tui_screens.Export_json;
        export_location = Tui_screens.Export_project;
        export_thinking = false;
        export_tools = false;
        export_sanitize = false;
        export_active = "";
      };
      {
        export_format = Tui_screens.Export_markdown;
        export_location = Tui_screens.Export_temp;
        export_thinking = true;
        export_tools = true;
        export_sanitize = true;
        export_active = "copy";
      };
    ];
  (* ---- toast ---- *)
  let variant_canon = function
    | Tui_screens.Toast_info -> "info"
    | Tui_screens.Toast_success -> "success"
    | Tui_screens.Toast_warning -> "warning"
    | Tui_screens.Toast_error -> "error"
  in
  let toast_canon (t : Tui_screens.toast) =
    Printf.sprintf "toast[t=%s m=%s v=%s d=%d a=%s]" (opt_str t.toast_title)
      (esc t.message) (variant_canon t.variant) t.duration_ms
      (opt_str t.action_label)
  in
  let queue_canon (q : Tui_screens.toast_queue) =
    Printf.sprintf "queue[cur=%s q=[%s] p=%s rem=%d st=%s]"
      (match q.current with None -> "-" | Some t -> toast_canon t)
      (String.concat "," (List.map toast_canon q.queue))
      (b2s q.paused) q.remaining_ms (hex16 q.started_at_ms)
  in
  let t_hello =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_info "hello"
  in
  let t_done =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_success "done"
  in
  let t_done9 =
    Tui_screens.toast_make ~duration_ms:9000 ~variant:Tui_screens.Toast_success
      "done"
  in
  let t_err = Tui_screens.toast_error "boom" in
  let t_hi =
    Tui_screens.toast_make ~title:"Hi" ~action_label:"Open"
      ~variant:Tui_screens.Toast_warning "careful now"
  in
  let t_hi7 =
    Tui_screens.toast_make ~title:"Hi" ~duration_ms:7000 ~action_label:"Open"
      ~variant:Tui_screens.Toast_warning "careful now"
  in
  let t_t2 =
    Tui_screens.toast_make ~duration_ms:3000 ~variant:Tui_screens.Toast_info
      "second"
  in
  let t_t2dup =
    Tui_screens.toast_make ~duration_ms:8000 ~variant:Tui_screens.Toast_info
      "second"
  in
  let t_t3 =
    Tui_screens.toast_make ~duration_ms:2000 ~variant:Tui_screens.Toast_error
      "third"
  in
  Printf.printf "toast|make|%s\n" (toast_canon t_hello);
  Printf.printf "toast|make|%s\n" (toast_canon t_hi);
  Printf.printf "toast|make|%s\n" (toast_canon t_err);
  Printf.printf "toast|make|%s\n"
    (toast_canon
       (Tui_screens.toast_make ~title:"" ~duration_ms:0 ~action_label:""
          ~variant:Tui_screens.Toast_info ""));
  Printf.printf "toast|empty|%s\n" (queue_canon Tui_screens.toast_empty);
  let qa = ref Tui_screens.toast_empty in
  let qa_show now t =
    qa := Tui_screens.toast_show ~now_ms:now !qa t;
    Printf.printf "toast|seqA|show|%s|%s|%s\n" (hex16 now) (toast_canon t)
      (queue_canon !qa)
  in
  qa_show 1000.0 t_hello;
  qa_show 2000.0 t_done;
  qa_show 3000.0 t_done9;
  qa_show 4000.0 t_err;
  Printf.printf "toast|seqA|expired|8999|%s\n"
    (b2s (Tui_screens.toast_expired ~now_ms:8999.0 !qa));
  Printf.printf "toast|seqA|expired|9000|%s\n"
    (b2s (Tui_screens.toast_expired ~now_ms:9000.0 !qa));
  qa := Tui_screens.toast_dismiss ~now_ms:10000.0 !qa;
  Printf.printf "toast|seqA|dismiss|%s\n" (queue_canon !qa);
  qa := Tui_screens.toast_dismiss ~now_ms:11000.0 !qa;
  Printf.printf "toast|seqA|dismiss2|%s\n" (queue_canon !qa);
  let qb = ref Tui_screens.toast_empty in
  let qb_print tag = Printf.printf "toast|seqB|%s|%s\n" tag (queue_canon !qb) in
  qb := Tui_screens.toast_show ~now_ms:0.0 !qb t_hi;
  qb_print "show_hi";
  qb := Tui_screens.toast_pause ~now_ms:1000.0 !qb;
  qb_print "pause";
  qb := Tui_screens.toast_show ~now_ms:1500.0 !qb t_t2;
  qb_print "show_t2";
  qb := Tui_screens.toast_show ~now_ms:1600.0 !qb t_t3;
  qb_print "show_t3";
  qb := Tui_screens.toast_show ~now_ms:1700.0 !qb t_t2dup;
  qb_print "show_t2dup";
  qb := Tui_screens.toast_show ~now_ms:1800.0 !qb t_hi7;
  qb_print "show_hi7";
  Printf.printf "toast|seqB|pending|%d\n" (Tui_screens.toast_pending !qb);
  Printf.printf "toast|seqB|expired_paused|%s\n"
    (b2s (Tui_screens.toast_expired ~now_ms:99999.0 !qb));
  qb := Tui_screens.toast_resume ~now_ms:5000.0 !qb;
  qb_print "resume";
  Printf.printf "toast|seqB|expired|11999|%s\n"
    (b2s (Tui_screens.toast_expired ~now_ms:11999.0 !qb));
  Printf.printf "toast|seqB|expired|12000|%s\n"
    (b2s (Tui_screens.toast_expired ~now_ms:12000.0 !qb));
  let qb_state, qb_action = Tui_screens.toast_activate ~now_ms:12000.0 !qb in
  qb := qb_state;
  Printf.printf "toast|seqB|activate|%s|%s\n" (opt_str qb_action) (queue_canon !qb);
  qb := Tui_screens.toast_dismiss ~now_ms:13000.0 !qb;
  qb_print "dismiss";
  let qb_state2, qb_action2 = Tui_screens.toast_activate ~now_ms:14000.0 !qb in
  qb := qb_state2;
  Printf.printf "toast|seqB|activate2|%s|%s\n" (opt_str qb_action2)
    (queue_canon !qb);
  let qc0 : Tui_screens.toast_queue =
    {
      current = None;
      queue = [ t_t2 ];
      paused = false;
      remaining_ms = 0;
      started_at_ms = 0.0;
    }
  in
  let qc1 = Tui_screens.toast_show ~now_ms:100.0 qc0 t_hello in
  Printf.printf "toast|seqC|show1|%s\n" (queue_canon qc1);
  let qc2 = Tui_screens.toast_show ~now_ms:200.0 qc1 t_t3 in
  Printf.printf "toast|seqC|show2|%s\n" (queue_canon qc2);
  let qd0 : Tui_screens.toast_queue =
    {
      current = Some t_hi;
      queue = [ t_hi; t_t2 ];
      paused = true;
      remaining_ms = 1234;
      started_at_ms = 50.0;
    }
  in
  let t_hi8 =
    Tui_screens.toast_make ~title:"Hi" ~duration_ms:8000 ~action_label:"Open"
      ~variant:Tui_screens.Toast_warning "careful now"
  in
  Printf.printf "toast|seqD|coalesce|%s\n"
    (queue_canon (Tui_screens.toast_show ~now_ms:999.0 qd0 t_hi8));
  let mk_state current queue paused rem started : Tui_screens.toast_queue =
    { current; queue; paused; remaining_ms = rem; started_at_ms = started }
  in
  Printf.printf "toast|pause_none|%s\n"
    (queue_canon (Tui_screens.toast_pause ~now_ms:100.0 Tui_screens.toast_empty));
  Printf.printf "toast|pause_paused|%s\n"
    (queue_canon
       (Tui_screens.toast_pause ~now_ms:2000.0 (mk_state (Some t_hello) [] true 4000 1000.0)));
  Printf.printf "toast|pause_over|%s\n"
    (queue_canon
       (Tui_screens.toast_pause ~now_ms:5000.0 (mk_state (Some t_hello) [] false 1000 0.0)));
  Printf.printf "toast|pause_neg|%s\n"
    (queue_canon
       (Tui_screens.toast_pause ~now_ms:4000.0 (mk_state (Some t_hello) [] false 3000 5000.0)));
  Printf.printf "toast|pause_frac|%s\n"
    (queue_canon
       (Tui_screens.toast_pause ~now_ms:2500.9 (mk_state (Some t_hello) [] false 5000 1000.0)));
  Printf.printf "toast|pause_negfrac|%s\n"
    (queue_canon
       (Tui_screens.toast_pause ~now_ms:999.5 (mk_state (Some t_hello) [] false 5000 1000.0)));
  Printf.printf "toast|resume_unpaused|%s\n"
    (queue_canon
       (Tui_screens.toast_resume ~now_ms:2000.0 (mk_state (Some t_hello) [] false 4000 1000.0)));
  Printf.printf "toast|resume_none|%s\n"
    (queue_canon (Tui_screens.toast_resume ~now_ms:100.0 Tui_screens.toast_empty));
  Printf.printf "toast|resume_ok|%s\n"
    (queue_canon
       (Tui_screens.toast_resume ~now_ms:2000.0 (mk_state (Some t_hello) [ t_t2 ] true 4000 1000.0)));
  List.iter
    (fun (n, now, st) ->
      Printf.printf "toast|expired|%s|%s\n" n
        (b2s (Tui_screens.toast_expired ~now_ms:now st)))
    [
      ("none", 100.0, Tui_screens.toast_empty);
      ("paused", 99999.0, mk_state (Some t_hello) [] true 100 0.0);
      ("before", 5999.0, mk_state (Some t_hello) [] false 5000 1000.0);
      ("exact", 6000.0, mk_state (Some t_hello) [] false 5000 1000.0);
      ("after", 6001.0, mk_state (Some t_hello) [] false 5000 1000.0);
      ("rem0_eq", 1000.0, mk_state (Some t_hello) [] false 0 1000.0);
      ("rem0_before", 999.0, mk_state (Some t_hello) [] false 0 1000.0);
      ("frac", 5999.9, mk_state (Some t_hello) [] false 5000 1000.0);
    ];
  List.iter
    (fun (tn, theme) ->
      List.iter
        (fun v ->
          Printf.printf "toast|color|%s|%s|%s\n" tn (variant_canon v)
            (color_canon (Tui_screens.toast_variant_color theme v)))
        [
          Tui_screens.Toast_info; Tui_screens.Toast_success;
          Tui_screens.Toast_warning; Tui_screens.Toast_error;
        ])
    [ ("default", Tui_theme.default); ("light", Tui_theme.opencode_light) ];
  let overlay_canon = function
    | None -> "-"
    | Some (r, c, lines) ->
        Printf.sprintf "ov[r=%d c=%d lines=%s]" r c (vec_str lines)
  in
  let ov_case name theme ce width st =
    Printf.printf "toast|overlay|%s|%s\n" name
      (overlay_canon
         (Tui_screens.toast_overlay ~theme ~color_enabled:ce ~width st))
  in
  let st_of t = mk_state (Some t) [] false t.Tui_screens.duration_ms 0.0 in
  let st_pend = mk_state (Some t_hi) [ t_t2; t_t3 ] false 5000 0.0 in
  let t_long =
    Tui_screens.toast_make ~variant:Tui_screens.Toast_info
      "a very long toast message that should wrap across several lines inside the box"
  in
  let t_empty = Tui_screens.toast_make ~variant:Tui_screens.Toast_info "" in
  let t_title_empty =
    Tui_screens.toast_make ~title:"T" ~variant:Tui_screens.Toast_info ""
  in
  let t_uni =
    Tui_screens.toast_make ~title:"标题" ~variant:Tui_screens.Toast_success
      "中文消息 with emoji 🎉 and more text here"
  in
  let t_longtitle =
    Tui_screens.toast_make
      ~title:"an extremely long title that exceeds the inner width of the toast box"
      ~action_label:"Open" ~variant:Tui_screens.Toast_warning "body"
  in
  let t_longaction =
    Tui_screens.toast_make ~title:"T"
      ~action_label:"a very long action label indeed"
      ~variant:Tui_screens.Toast_info "body text"
  in
  let t_action_notitle =
    Tui_screens.toast_make ~action_label:"Retry" ~variant:Tui_screens.Toast_error
      "failed to save the file"
  in
  List.iter
    (fun w ->
      ov_case ("w" ^ string_of_int w) Tui_theme.default true w (st_of t_hi))
    [ 0; 10; 13; 14; 20; 40; 66; 67; 100; 200 ];
  ov_case "empty_state" Tui_theme.default true 80 Tui_screens.toast_empty;
  ov_case "plain" Tui_theme.default true 80 (st_of t_hello);
  ov_case "plain_nocolor" Tui_theme.default false 80 (st_of t_hello);
  ov_case "titled_nocolor" Tui_theme.default false 80 (st_of t_hi);
  ov_case "long" Tui_theme.default true 80 (st_of t_long);
  ov_case "long40" Tui_theme.default true 40 (st_of t_long);
  ov_case "empty_msg" Tui_theme.default true 80 (st_of t_empty);
  ov_case "title_empty_msg" Tui_theme.default true 80 (st_of t_title_empty);
  ov_case "uni" Tui_theme.default true 80 (st_of t_uni);
  ov_case "uni_nocolor" Tui_theme.default false 80 (st_of t_uni);
  ov_case "longtitle" Tui_theme.default true 40 (st_of t_longtitle);
  ov_case "longaction" Tui_theme.default true 40 (st_of t_longaction);
  ov_case "action_notitle" Tui_theme.default true 80 (st_of t_action_notitle);
  ov_case "pending" Tui_theme.default true 80 st_pend;
  ov_case "pending_nocolor" Tui_theme.default false 80 st_pend;
  ov_case "light_theme" Tui_theme.opencode_light true 80 (st_of t_hi);
  ov_case "narrow14" Tui_theme.default true 14 (st_of t_long);
  ov_case "narrow15" Tui_theme.default true 15 (st_of t_long);
  let base_lines =
    [
      "line one"; "second line here"; "third"; "fourth"; "fifth"; "sixth";
      "seventh"; "eighth";
    ]
  in
  let ot_case name width st lines =
    Printf.printf "toast|overlay_toast|%s|%s\n" name
      (vec_str
         (Tui_screens.overlay_toast ~theme:Tui_theme.default ~color_enabled:true
            ~width st lines))
  in
  ot_case "basic" 80 (st_of t_hi) base_lines;
  ot_case "basic_nocolor" 80 (st_of t_hi) base_lines;
  ot_case "short" 80 (st_of t_hi) [ "a" ];
  ot_case "empty" 80 (st_of t_hi) [];
  ot_case "ansi" 80 (st_of t_hi)
    [ "\x1b[31mred text\x1b[0m more"; "plain second"; "x"; "y"; "z"; "w" ];
  ot_case "unicode" 80 (st_of t_hi)
    [ "中文中文中文中文"; "second"; "x"; "y"; "z"; "w" ];
  ot_case "narrow" 20 (st_of t_hi) base_lines;
  ot_case "toosmall" 10 (st_of t_hi) base_lines;
  ot_case "nostate" 80 Tui_screens.toast_empty base_lines;
  ot_case "pending" 80 st_pend base_lines;
  Printf.printf "toast|overlay_toast|basic_nocolor2|%s\n"
    (vec_str
       (Tui_screens.overlay_toast ~theme:Tui_theme.default ~color_enabled:false
          ~width:80 (st_of t_hi) base_lines));
  (* ---- data ---- *)
  let d = Tui_screens.default_data in
  let proj_canon (p : Tui_screens.open_project) =
    Printf.sprintf "proj[%s|%s|%s|%s]" (opt_str p.project_id) (esc p.canonical)
      (opt_str p.name) (b2s p.vcs_git)
  in
  let entry_canon (e : Worktree.directory_entry) =
    Printf.sprintf "entry[%s|%s]" (esc e.directory) (opt_str e.strategy)
  in
  let binding_canon (b : Worktree.session_binding) =
    Printf.sprintf "bind[%s|%s|%s|%s|%s|%s]" (esc b.session_id)
      (opt_str b.parent_id) (esc b.project_id) (esc b.directory)
      (opt_str b.workspace_id) (opt_str b.subpath)
  in
  let wload_canon = function
    | Tui_screens.Workspaces_loading -> "loading"
    | Tui_screens.Workspaces_loaded -> "loaded"
    | Tui_screens.Workspaces_failed m -> "failed:" ^ esc m
  in
  let pload_canon = function
    | Tui_screens.Pair_loading -> "loading"
    | Tui_screens.Pair_failed m -> "failed:" ^ esc m
    | Tui_screens.Pair_loaded p -> "loaded:" ^ pair_info_canon p
  in
  let ustate_canon = function
    | Tui_screens.Update_checking -> "checking"
    | Tui_screens.Update_available -> "available"
    | Tui_screens.Update_available_version v -> "available_version:" ^ esc v
    | Tui_screens.Update_installing v -> "installing:" ^ esc v
    | Tui_screens.Update_installed -> "installed"
    | Tui_screens.Update_installed_version v -> "installed_version:" ^ esc v
    | Tui_screens.Update_current -> "current"
    | Tui_screens.Update_unavailable m -> "unavailable:" ^ esc m
    | Tui_screens.Update_failed m -> "failed:" ^ esc m
    | Tui_screens.Update_check_failed m -> "check_failed:" ^ esc m
  in
  let shell_status_canon = function
    | Tui_screens.Shell_running -> "running"
    | Tui_screens.Shell_timeout -> "timeout"
    | Tui_screens.Shell_killed -> "killed"
    | Tui_screens.Shell_exited c -> "exited:" ^ opt_int c
  in
  Printf.printf "data|home|%s\n" (esc d.home);
  Printf.printf "data|open_sessions|[%s]\n"
    (String.concat "," (List.map sess_canon d.open_sessions));
  Printf.printf "data|open_projects|[%s]\n"
    (String.concat "," (List.map proj_canon d.open_projects));
  Printf.printf "data|open_worktrees|[%s]\n"
    (String.concat ","
       (List.map (fun (k, v) -> esc k ^ "=" ^ vec_str v) d.open_worktrees));
  Printf.printf "data|open_matched_id|%s\n" (opt_str d.open_matched_id);
  Printf.printf "data|workspace_roots|[%s]\n"
    (String.concat "," (List.map entry_canon d.workspace_roots));
  Printf.printf "data|workspace_sessions|[%s]\n"
    (String.concat "," (List.map binding_canon d.workspace_sessions));
  Printf.printf "data|workspace_project_id|%s\n" (esc d.workspace_project_id);
  Printf.printf "data|workspace_current_directory|%s\n"
    (opt_str d.workspace_current_directory);
  Printf.printf "data|workspace_load|%s\n" (wload_canon d.workspace_load);
  Printf.printf "data|highlights_version|%s\n" (esc d.highlights_version);
  Printf.printf "data|highlights_items|%d\n" (List.length d.highlights_items);
  Printf.printf "data|pair_load|%s\n" (pload_canon d.pair_load);
  Printf.printf "data|update_state|%s\n" (ustate_canon d.update_state);
  Printf.printf "data|experiments_config|[%s]\n"
    (String.concat ","
       (List.map (fun (k, v) -> esc k ^ "=" ^ b2s v) d.experiments_config));
  Printf.printf "data|session_flags|%s|%s|%s|%s|%s|%s|%s\n"
    (b2s d.session_scrollbar) (b2s d.mouse_enabled) (b2s d.session_thinking_show)
    (b2s d.session_grouping_auto) (esc d.session_verbosity)
    (b2s d.session_markdown_source) (b2s d.session_tps);
  List.iter
    (fun n ->
      Printf.printf "data|flag|%s|%s|%s\n" (esc n)
        (b2s (d.experiments_flag_enabled n))
        (b2s (d.experiments_flag_source_env n)))
    [
      ""; "new-designs"; "client-mcp"; "session-find"; "compaction_fold";
      "terminal-results"; "rich_media"; "unknown-flag";
    ];
  Printf.printf "data|stash_entries|%d\n" (List.length d.stash_entries);
  Printf.printf "data|images|%d\n" (List.length d.images);
  Printf.printf "data|shell_view|%s\n"
    (match d.shell_view with
     | None -> "-"
     | Some v ->
         Printf.sprintf "shell[%s|%s|%s|%s|%s]" (esc v.shell_command)
           (shell_status_canon v.shell_status) (opt_str v.shell_output)
           (b2s v.shell_omitted) (opt_str v.shell_error));
  Printf.printf "data|error_details|%s\n"
    (match d.error_details with
     | None -> "-"
     | Some e ->
         Printf.sprintf "err[%s|%s|%s|%s|%s]" (esc e.error_title)
           (opt_str e.source) (esc e.error) (opt_str e.context)
           (opt_str e.diagnostic_ref));
  Printf.printf "data|diff_lines|%s\n" (vec_str d.diff_lines);
  Printf.printf "data|plugin_lines|%s\n" (vec_str d.plugin_lines);
  Printf.printf "data|stats_lines|%s\n" (vec_str d.stats_lines);
  Printf.printf "data|terminal_lines|%s\n" (vec_str d.terminal_lines);
  Printf.printf "data|diff_files|%d\n" (List.length d.diff_files);
  Printf.printf "data|diff_source|%s\n" (esc d.diff_source);
  Printf.printf "data|diff_source_detail|%s\n" (opt_str d.diff_source_detail);
  Printf.printf "data|diff_loading|%s\n" (b2s d.diff_loading);
  Printf.printf "data|plugin_entries|%d\n" (List.length d.plugin_entries);
  Printf.printf "data|stats_input|%s\n"
    (match d.stats_input with None -> "-" | Some _ -> "some");
  Printf.printf "data|update_remote|%s\n" (b2s d.update_remote);
  Printf.printf "data|keybinds|%d|[%s]\n" (List.length d.keybinds)
    (String.concat ","
       (List.map (fun (n, ks) -> esc n ^ "=" ^ vec_str ks) d.keybinds));
  Printf.printf "data|leader_timeout_ms|%d\n" d.leader_timeout_ms;
  Printf.printf "data|cursor|%s|%s\n" (esc d.cursor_style) (b2s d.cursor_blinking);
  Printf.printf "data|diff_branches|%s\n" (vec_str d.diff_branches);
  List.iter
    (fun q ->
      Printf.printf "data|branch_search|%s|%s\n" (esc q)
        (match d.diff_branch_search q with
         | Ok bs -> "ok:" ^ vec_str bs
         | Error e -> "err:" ^ esc e))
    [ ""; "main"; "feat"; "zzz"; "a b" ];
  Printf.printf "data|plugin_slot_texts|[%s]\n"
    (String.concat ","
       (List.map
          (fun (p, path, t) ->
            Printf.sprintf "slot[%s|%s|%s]" (esc p) (esc path) (esc t))
          d.plugin_slot_texts));
  Printf.printf "data|plugin_panel|%s\n"
    (match d.plugin_panel with
     | None -> "-"
     | Some (p, n, pr) ->
         Printf.sprintf "panel[%s|%s|%s]" (esc p) (esc n) (esc pr));
  Printf.printf "data|diff_base|%s\n" (opt_str d.diff_base)
