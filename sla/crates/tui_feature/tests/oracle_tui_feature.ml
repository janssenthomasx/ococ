(* Differential oracle for tui_feature: exercises the real
   lib/tui_feature.ml against verbatim stub surfaces. Output
   format mirrors tests/tui_feature_harness.sla line for line.
   Run with TZ=UTC0 so Unix.localtime is deterministic. *)

open Tui_feature

let q s = Printf.sprintf "%S" s
let opt_s = function None -> "-" | Some s -> q s
let opt_i = function None -> "-" | Some n -> string_of_int n
let b2s b = if b then "true" else "false"
let label name = Printf.printf "== %s\n" name
let line fmt = Printf.ksprintf (fun s -> print_string s; print_newline ()) fmt

let join_map sep f xs = String.concat sep (List.map f xs)
let list_s xs = "[" ^ join_map ";" q xs ^ "]"
let list_i xs = "[" ^ join_map ";" string_of_int xs ^ "]"

(* ---------- message / prompt ---------- *)

let base tc : Message.base = { id = "m"; metadata = None; time_created = tc }
let model_ref : Message.model_ref = { id = "m1"; providerID = "p"; variant = None }

let msg_user text : Message.t =
  Message.User { base = base 0L; text; files = None; agents = None; skills = None }

let msg_assistant contents tokens tc : Message.t =
  Message.Assistant
    {
      base = base tc;
      agent = "a";
      model = model_ref;
      credentialID = None;
      content = contents;
      snapshot = None;
      finish = None;
      rawFinish = None;
      native = None;
      cost = None;
      tokens;
      error = None;
      retry = None;
      time_first_token = None;
      time_streamed = None;
      time_completed = None;
    }

let text_part text : Message.assistant_content =
  Message.Text { text; native = None }

let reasoning_part text : Message.assistant_content =
  Message.Reasoning
    { text; native = None; time_created = None; time_completed = None }

let tool_part : Message.assistant_content =
  Message.Tool
    {
      id = "t1";
      name = "tool";
      executed = None;
      native = None;
      state = Message.Streaming { input = "" };
      time_created = 0L;
      time_ran = None;
      time_completed = None;
    }

let () =
  label "copy";
  let cases =
    [
      ("user", msg_user "hello world");
      ("user-empty", msg_user "");
      ("assistant", msg_assistant [ text_part "one"; reasoning_part "r"; text_part "two"; tool_part; text_part "three" ] None 0L);
      ("assistant-empty", msg_assistant [] None 0L);
      ("assistant-notext", msg_assistant [ reasoning_part "r"; tool_part ] None 0L);
      ("system", Message.System { base = base 0L; text = "sys text"; description = None });
      ("synthetic", Message.Synthetic { base = base 0L; text = "syn text"; description = Some "d" });
      ("skill", Message.Skill { base = base 0L; skill = "s"; name = "n"; text = "skill text" });
      ("agent-selected", Message.AgentSelected { base = base 0L; agent = "a"; previous = None });
      ("idle", Message.Idle { base = base 0L; outcome = "ok"; error = None });
      ("shell", Message.Shell { base = base 0L; shellID = "sh"; command = "ls"; status = "exited"; exit = Some 0.; output = None; time_completed = None });
    ]
  in
  List.iter
    (fun (name, m) ->
      line "copy %s %s restored %s" name (q (message_copy_text m))
        (opt_s (restored_prompt_text m)))
    cases;
  label "append";
  List.iter
    (fun (d, r) -> line "append %s %s -> %s" (q d) (q r) (q (append_prompt d r)))
    [ ("", "x"); ("x", ""); ("", ""); ("a", "b"); ("a\n", "b") ]

(* ---------- diff sources / parse_patch ---------- *)

let patch_multi =
  String.concat "\n"
    [
      "diff --git a/src/a.ml b/src/a.ml";
      "index 111..222 100644";
      "--- a/src/a.ml";
      "+++ b/src/a.ml";
      "@@ -1,3 +1,3 @@";
      " context";
      "-old line";
      "+new line";
      "diff --git a/new.txt b/new.txt";
      "new file mode 100644";
      "index 000..333";
      "--- /dev/null";
      "+++ b/new.txt";
      "@@ -0,0 +1 @@";
      "+added";
      "diff --git a/gone.txt b/gone.txt";
      "deleted file mode 100644";
      "index 444..000";
      "--- a/gone.txt";
      "+++ /dev/null";
      "@@ -1 +0,0 @@";
      "-removed";
      "";
    ]

let patch_bare = "--- a/x.txt\n+++ b/x.txt\n@@ -1 +1 @@\n-a\n+b\n"

let print_files tag files =
  line "%s count %d" tag (List.length files);
  List.iteri
    (fun i f ->
      line "%s file %d %s add %d del %d status %s patch %s" tag i (q f.file)
        f.additions f.deletions (q f.status) (q f.patch))
    files

let () =
  label "sources";
  List.iter
    (fun m -> line "label %s -> %s" (q m) (q (diff_source_label m)))
    [ "branch"; "committed"; "working"; "turn"; "other"; "" ];
  label "parse";
  print_files "multi" (parse_patch patch_multi);
  print_files "bare" (parse_patch patch_bare);
  print_files "empty" (parse_patch "");
  print_files "header-only" (parse_patch "diff --git a/x b/x\n");
  print_files "no-newline" (parse_patch "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b");
  print_files "plus-content" (parse_patch "--- a/x\n+++ b/x\n@@ -1 +1 @@\n+++not-a-header\n---also-content\n+real\n-real\n");
  print_files "devnull-add" (parse_patch "--- /dev/null\n+++ b/y\n@@ -0,0 +1 @@\n+hi\n");
  print_files "crlf" (parse_patch "--- a/x\r\n+++ b/x\r\n@@ -1 +1 @@\r\n-a\r\n+b\r\n");
  print_files "blank-patch" (parse_patch "diff --git a/x b/x\n+++ b/x\n   \n");
  print_files "two-bare" (parse_patch "+++ b/one\n@@ -1 +1 @@\n-a\n+++ b/two\n@@ -1 +1 @@\n-b\n");
  label "hunks";
  List.iter
    (fun p -> line "hunks %s -> %s" (q p) (list_i (hunk_starts p)))
    [
      "@@ -1 +1 @@\n x\n@@ -5 +5 @@\n y";
      "@@-1 +1 @@\n@@x\n@@\n";
      "no hunks";
      "";
      "@@ -1,2 +3,4 @@ func\n@@ -9 +9 @@";
    ]

(* ---------- file tree ---------- *)

let mk_file file : diff_file =
  { file; patch = "@@ -1 +1 @@\n-a\n+b"; additions = 1; deletions = 1; status = "modified" }

let print_tree tag tree =
  line "%s roots %s" tag (list_i tree.roots);
  Array.iteri
    (fun i (n : tree_node) ->
      line "%s node %d id %d name %s parent %s depth %d kind %s file %s children %s"
        tag i n.id (q n.name) (opt_i n.parent) n.depth
        (match n.kind with `Directory -> "dir" | `File -> "file")
        (opt_i n.file_index) (list_i n.children))
    tree.nodes

let print_rows tag rows =
  List.iteri
    (fun i r ->
      line "%s row %d id %d depth %d kind %s name %s file %s" tag i r.row_id
        r.row_depth
        (match r.row_kind with `Directory -> "dir" | `File -> "file")
        (q r.row_name) (opt_i r.row_file_index))
    rows

let tree_files =
  List.map mk_file
    [ "src/a.ml"; "src/b.ml"; "src/sub/c.ml"; "top.ml"; "a/b/c/d.txt"; "a/b/e.txt"; "Z.txt"; "a.txt"; "src/sub/deep/f.ml" ]

let tree = build_file_tree tree_files

let () =
  label "tree";
  print_tree "tree" tree;
  print_tree "tree-empty" (build_file_tree []);
  print_tree "tree-slash" (build_file_tree [ mk_file "/x/y.txt"; mk_file "x//z.txt"; mk_file "/" ]);
  print_rows "flat-none" (flatten_file_tree tree);
  print_rows "flat-all" (flatten_file_tree ~expanded:(all_expanded_directories tree) tree);
  print_rows "flat-empty" (flatten_file_tree ~expanded:[] tree);
  let all_dirs = all_expanded_directories tree in
  line "all-dirs %s" (list_i all_dirs);
  (* collapsed chain: a/b chain nodes; expand only inner vs outer *)
  (match all_dirs with
   | _ :: _ ->
       let src_id =
         Array.to_list tree.nodes
         |> List.find (fun n -> n.name = "src" && n.kind = `Directory)
         |> fun n -> n.id
       in
       let a_id =
         Array.to_list tree.nodes
         |> List.find (fun n -> n.name = "a" && n.kind = `Directory)
         |> fun n -> n.id
       in
       let b_id =
         Array.to_list tree.nodes
         |> List.find (fun n -> n.name = "b" && n.kind = `Directory)
         |> fun n -> n.id
       in
       print_rows "flat-src" (flatten_file_tree ~expanded:[ src_id ] tree);
       print_rows "flat-a" (flatten_file_tree ~expanded:[ a_id ] tree);
       print_rows "flat-b" (flatten_file_tree ~expanded:[ b_id ] tree);
       print_rows "flat-ab" (flatten_file_tree ~expanded:[ a_id; b_id ] tree);
       line "toggle-add %s" (list_i (toggle_directory tree [] (Some src_id)));
       line "toggle-remove %s" (list_i (toggle_directory tree [ src_id; a_id ] (Some src_id)));
       line "toggle-file %s" (list_i (toggle_directory tree [ src_id ] (Some 3)));
       line "toggle-oob %s" (list_i (toggle_directory tree [ src_id ] (Some 999)));
       line "toggle-neg %s" (list_i (toggle_directory tree [ src_id ] (Some (-1))));
       line "toggle-none %s" (list_i (toggle_directory tree [ src_id ] None));
       line "toggle-dup %s" (list_i (toggle_directory tree [ src_id; src_id ] (Some src_id)))
   | [] -> ());
  List.iteri
    (fun i _ -> line "parents %d %s" i (list_i (file_parent_directories tree i)))
    tree_files;
  line "parents-missing %s" (list_i (file_parent_directories tree 42));
  let rows_all = flatten_file_tree tree in
  let indexes = ordered_patch_file_indexes rows_all in
  line "ordered %s" (list_i indexes);
  List.iter
    (fun (cur, off) ->
      line "move cur %s off %d -> %s" (opt_i cur) off
        (opt_i (move_patch_file_index indexes cur off)))
    [ (None, 0); (None, 1); (Some 0, 1); (Some 0, -1); (Some 8, 1); (Some 8, 5); (Some 99, 1); (Some 3, 2); (Some 3, -2) ];
  line "move-empty %s" (opt_i (move_patch_file_index [] None 1));
  line "move-empty-cur %s" (opt_i (move_patch_file_index [] (Some 1) 1));
  label "layout";
  List.iter
    (fun (e, c) -> line "show-tree %s %d -> %s" (b2s e) c (b2s (show_file_tree e c)))
    [ (true, 1); (true, 0); (false, 3); (false, 0) ];
  List.iter
    (fun w -> line "compact %d -> %s" w (b2s (diff_compact w)))
    [ 0; 87; 88; 89; 200 ];
  List.iter
    (fun m -> line "needs-base %s -> %s" (q m) (b2s (diff_needs_base m)))
    [ "branch"; "committed"; "working"; "turn"; "" ]

(* ---------- diff body state / source detail ---------- *)

let body_name = function
  | Diff_loading -> "loading"
  | Diff_error t -> "error " ^ q t
  | Diff_unavailable -> "unavailable"
  | Diff_empty -> "empty"
  | Diff_files -> "files"

let () =
  label "body-state";
  let details =
    [ None; Some "Diff unavailable"; Some "Base or diff unavailable"; Some "Base not reported"; Some "other" ]
  in
  List.iter
    (fun loading ->
      List.iter
        (fun mode ->
          List.iter
            (fun detail ->
              List.iter
                (fun fc ->
                  let st = diff_body_state ~loading ~mode ~detail ~file_count:fc in
                  line "body loading %s mode %s detail %s fc %d -> %s text %s"
                    (b2s loading) (q mode) (opt_s detail) fc (body_name st)
                    (opt_s (diff_body_state_text st)))
                [ 0; 3 ])
            details)
        [ "branch"; "committed"; "working"; "turn" ])
    [ true; false ];
  label "source-detail";
  List.iter
    (fun loading ->
      List.iter
        (fun mode ->
          List.iter
            (fun detail ->
              line "sdetail loading %s mode %s detail %s -> %s" (b2s loading)
                (q mode) (opt_s detail)
                (opt_s (diff_source_detail ~loading ~mode ~detail)))
            details)
        [ "branch"; "committed"; "working"; "turn" ])
    [ true; false ]

(* ---------- help groups ---------- *)

let print_help tag groups =
  List.iter
    (fun (title, rows) ->
      line "%s group %s" tag (q title);
      List.iter
        (fun r ->
          line "%s row ids %s all %s literal %s label %s" tag (list_s r.help_ids)
            (b2s r.help_all_bindings) (opt_s r.help_literal) (q r.help_label))
        rows)
    groups

let () =
  label "help";
  List.iter
    (fun single ->
      List.iter
        (fun tree_flag ->
          List.iter
            (fun fs ->
              print_help
                (Printf.sprintf "help-%s-%s-%s" (b2s single) (b2s tree_flag) (b2s fs))
                (diff_help_groups ~single ~tree:tree_flag ~fullscreen:fs))
            [ false; true ])
        [ false; true ])
    [ false; true ];
  let groups = diff_help_groups ~single:false ~tree:true ~fullscreen:true in
  List.iter
    (fun h -> line "help-height %d -> %d" h (diff_help_height ~terminal_height:h groups))
    [ 0; 5; 10; 30; 100 ];
  line "help-height-empty %d" (diff_help_height ~terminal_height:20 [])

(* ---------- body lines / jump / split ---------- *)

let () =
  label "body-lines";
  let files = parse_patch patch_multi in
  let show tag visible reviewed =
    let lines, fa, ha = diff_body_lines ~files ~visible ~reviewed in
    line "%s lines %s" tag (list_s lines);
    line "%s file-anchors %s" tag
      ("[" ^ join_map ";" (fun (f, l) -> Printf.sprintf "%d:%d" f l) fa ^ "]");
    line "%s hunk-anchors %s" tag
      ("[" ^ join_map ";" (fun (f, h, l) -> Printf.sprintf "%d:%d:%d" f h l) ha ^ "]")
  in
  show "all" [ 0; 1; 2 ] [ "src/a.ml" ];
  show "subset" [ 2; 0 ] [];
  show "oob" [ 5; 1 ] [ "new.txt"; "gone.txt" ];
  show "dup" [ 1; 1 ] [];
  show "none" [] [];
  label "jump";
  let anchors = [ (0, 0, 5); (0, 1, 12); (1, 0, 20); (1, 1, 30); (2, 0, 12) ] in
  let show_jump tag selected scroll offset =
    line "jump %s -> %s" tag
      (match jump_hunk ~anchors ~selected ~scroll_top:scroll offset with
       | None -> "-"
       | Some (f, h, l) -> Printf.sprintf "%d:%d:%d" f h l)
  in
  show_jump "sel-next" (Some (0, 0, 10)) 10 1;
  show_jump "sel-prev" (Some (0, 0, 10)) 10 (-1);
  show_jump "sel-next2" (Some (0, 0, 10)) 10 2;
  show_jump "sel-past-end" (Some (1, 1, 10)) 10 1;
  show_jump "sel-scroll-mismatch" (Some (0, 0, 9)) 10 1;
  show_jump "sel-missing" (Some (9, 9, 10)) 10 1;
  show_jump "nosel-next" None 10 1;
  show_jump "nosel-prev" None 10 (-1);
  show_jump "nosel-zero" None 10 0;
  show_jump "nosel-two" None 10 2;
  show_jump "top-next" None 0 1;
  show_jump "bottom-prev" None 100 (-1);
  show_jump "bottom-next" None 100 1;
  show_jump "exact-top" None 10 1;
  line "jump-empty %s"
    (match jump_hunk ~anchors:[] ~selected:None ~scroll_top:0 1 with
     | None -> "-"
     | Some _ -> "some");
  label "split";
  let split_lines =
    [
      "diff --git a/x b/x";
      "--- a/x";
      "+++ b/x";
      "@@ -1,5 +1,5 @@";
      " context line";
      "-old one";
      "-old two";
      "+new one";
      "+new two";
      "+new three";
      " middle";
      "+only add";
      "-only del";
      "no leading space";
      "";
      "index abc..def";
      "new file mode 100644";
      "deleted file mode 100644";
      "-del after header";
      " tail";
    ]
  in
  List.iter
    (fun w ->
      line "split w %d -> %s" w (list_s (split_diff_lines ~width:w split_lines)))
    [ 3; 4; 20; 21; 80 ];
  line "split-wide %s"
    (list_s
       (split_diff_lines ~width:16
          [ "-\228\184\173\230\150\135\229\173\151\231\172\166\228\184\178\230\181\139\232\175\149"; "+short"; " context \228\184\173\230\150\135 tail" ]));
  line "split-ansi %s"
    (list_s (split_diff_lines ~width:14 [ "-\027[31mred text here\027[0m"; "+plain" ]));
  line "split-empty %s" (list_s (split_diff_lines ~width:20 []))

(* ---------- plugins ---------- *)

let mk_entry ?(key = "k") ?(runtime = `Server) ?(internal = false) ?id
    ?(target = "tgt") ?(status = "active") ?error ?error_ref ?version
    ?(outdated = false) ?(updating = false) ?(local = false) ?package_target ()
    : plugin_entry =
  {
    key;
    runtime;
    internal;
    id;
    target;
    status;
    error;
    error_ref;
    version;
    outdated;
    updating;
    local;
    package_target;
  }

let print_entry tag e =
  line
    "%s entry key %s runtime %s internal %s id %s target %s status %s error %s ref %s version %s outdated %s updating %s local %s pkg %s label %s footer %s updatable %s"
    tag (q e.key)
    (match e.runtime with `Tui -> "tui" | `Server -> "server")
    (b2s e.internal) (opt_s e.id) (q e.target) (q e.status) (opt_s e.error)
    (opt_s e.error_ref) (opt_s e.version) (b2s e.outdated) (b2s e.updating)
    (b2s e.local) (opt_s e.package_target) (q (plugin_label e))
    (opt_s (plugin_footer e)) (b2s (plugin_updatable e))

let () =
  label "plugins";
  List.iter
    (fun t -> line "local-target %s -> %s" (q t) (b2s (plugin_is_local_target t)))
    [ "file:///x"; "./x"; "../x"; "/abs"; "pkg@1"; ""; "file:"; "."; ".." ];
  List.iter
    (fun v -> line "display-version %s -> %s" (q v) (q (display_version v)))
    [
      "0123456789abcdef0123456789abcdef01234567";
      "0123456789ABCDEF0123456789abcdef01234567";
      "0123456789abcdef0123456789abcdef0123456";
      "0123456789abcdef0123456789abcdef012345678";
      String.make 64 'a';
      String.make 64 'g';
      "1.2.3";
      "";
    ];
  print_entry "plain" (mk_entry ());
  print_entry "inactive" (mk_entry ~status:"inactive" ());
  print_entry "failed" (mk_entry ~status:"failed" ~error:"boom" ~error_ref:"r1" ());
  print_entry "local" (mk_entry ~local:true ~target:"./x" ());
  print_entry "versioned" (mk_entry ~version:"1.2.3" ~outdated:true ~package_target:"pkg" ());
  print_entry "updating" (mk_entry ~version:"0123456789abcdef0123456789abcdef01234567" ~outdated:true ~updating:true ~package_target:"pkg" ());
  print_entry "tui-entry" (mk_entry ~runtime:`Tui ~id:"my.plugin" ~outdated:true ~package_target:"pkg" ());
  let entries =
    [
      mk_entry ~key:"s1" ~target:"zeta" ();
      mk_entry ~key:"t1" ~runtime:`Tui ~id:"beta" ();
      mk_entry ~key:"s2" ~id:"alpha" ();
      mk_entry ~key:"t2" ~runtime:`Tui ~target:"alpha" ();
      mk_entry ~key:"s3" ~target:"alpha" ();
      mk_entry ~key:"t3" ~runtime:`Tui ~id:"beta" ~target:"other" ();
    ]
  in
  line "sorted %s"
    ("[" ^ join_map ";" (fun e -> q e.key) (sort_plugin_entries entries) ^ "]");
  let vis_entries =
    [
      mk_entry ~key:"pub" ();
      mk_entry ~key:"int" ~internal:true ();
      mk_entry ~key:"int-failed" ~internal:true ~status:"failed" ();
      mk_entry ~key:"pub-inactive" ~status:"inactive" ();
    ]
  in
  line "visible-hide %s"
    ("[" ^ join_map ";" (fun e -> q e.key) (visible_plugin_entries ~show_internal:false vis_entries) ^ "]");
  line "visible-show %s"
    ("[" ^ join_map ";" (fun e -> q e.key) (visible_plugin_entries ~show_internal:true vis_entries) ^ "]");
  label "plugin-infos";
  let infos : Plugin.info list =
    [
      { id = Some "pkg-a"; source = Plugin.Package { target = "pkg-a@1"; version = Some "1.0"; outdated = true; updating = false }; features = { server = true; tui = true; rpc = false; gui = false }; state = Plugin.Active };
      { id = None; source = Plugin.Package { target = "pkg-b"; version = None; outdated = false; updating = true }; features = { server = false; tui = true; rpc = true; gui = false }; state = Plugin.Failed { error = "load fail"; ref_ = Some "ref9" } };
      { id = Some "loc"; source = Plugin.Local "./plugins/loc"; features = { server = true; tui = false; rpc = false; gui = false }; state = Plugin.Active };
      { id = Some "core"; source = Plugin.Builtin; features = { server = false; tui = true; rpc = false; gui = false }; state = Plugin.Active };
      { id = None; source = Plugin.Sdk; features = { server = false; tui = false; rpc = false; gui = false }; state = Plugin.Active };
      { id = Some "srv-fail"; source = Plugin.Package { target = "srv"; version = Some "2.0"; outdated = false; updating = false }; features = { server = false; tui = false; rpc = false; gui = false }; state = Plugin.Failed { error = "x"; ref_ = None } };
      { id = Some "tui-fail"; source = Plugin.Local "/abs/p"; features = { server = false; tui = true; rpc = false; gui = false }; state = Plugin.Failed { error = "y"; ref_ = Some "rr" } };
    ]
  in
  List.iter (print_entry "info") (plugin_entries_of_infos infos);
  label "builtin-entries";
  List.iter (print_entry "builtin") (builtin_plugin_entries ~active:[ "opencode.diff"; "opencode.system" ]);
  List.iter (print_entry "builtin-none") (builtin_plugin_entries ~active:[])

(* ---------- stats ---------- *)

let () =
  label "stats-number";
  List.iter
    (fun v -> line "number %s -> %s" (Printf.sprintf "%g" v) (q (stats_number v)))
    [
      0.; 0.4; 0.5; 1.5; 2.5; 3.5; -0.4; -0.5; -1.5; -2.5; 999.4; 999.5;
      1000.; 1234.; 1250.; 1350.; 1150.; 9999.; 99949.; 999949.; 999950.;
      1000000.; 1250000.; 5650000000.; 7850000000000.; 123456789012345.;
      -1500.; -999.5; 42.; 100.; 10000.; 10500.; 11500.;
    ];
  label "big-number";
  List.iter
    (fun s ->
      line "big %s -> %s" (q s)
        (match big_number_lines s with
         | None -> "-"
         | Some lines -> list_s lines))
    [ "1.2K"; "999"; "5.6B"; "7.8T"; "12M"; "0"; "3.4M"; "abc"; ""; "-1.5K"; "1,000" ];
  label "stats-dates";
  let ms y m d =
    let days = Stats_debug.days_from_civil y m d in
    float_of_int days *. 86400000.
  in
  List.iter
    (fun (f, t) ->
      line "dates %g %g -> %s" f t (q (stats_dates ~from_ms:f ~to_ms:t)))
    [
      (ms 2026 1 15, ms 2026 1 20);
      (ms 2026 1 1, ms 2026 12 31);
      (ms 2025 12 1, ms 2026 1 31);
      (ms 2026 3 10, ms 2026 3 10);
      (ms 2026 3 10, ms 2026 3 9);
      (ms 2024 2 1, ms 2024 3 1);
      (ms 2026 6 15 +. 43200000., ms 2026 7 15);
    ];
  label "calendar";
  let show_cal tag activity from_ms to_ms max_weeks =
    let cal = Stats_debug.activity_calendar ~activity ~from_ms ~to_ms ~max_weeks in
    line "%s weeks %s" tag
      ("[" ^ join_map ";" (fun w -> list_i w) cal.weeks ^ "]");
    line "%s months %s clipped %s" tag
      ("[" ^ join_map ";" (fun (l, s) -> Printf.sprintf "%s:%d" (q l) s) cal.months ^ "]")
      (b2s cal.clipped)
  in
  let act : Stats_debug.activity list =
    [
      { date = "2026-01-01"; steps = 1 };
      { date = "2026-01-02"; steps = 5 };
      { date = "2026-01-03"; steps = 10 };
      { date = "2026-01-05"; steps = 3 };
      { date = "2026-02-14"; steps = 7 };
    ]
  in
  show_cal "cal-jan" act (ms 2026 1 1) (ms 2026 2 1) 53;
  show_cal "cal-clipped" act (ms 2026 1 1) (ms 2026 3 1) 4;
  show_cal "cal-empty" act (ms 2026 1 10) (ms 2026 1 10) 10;
  show_cal "cal-reversed" act (ms 2026 2 1) (ms 2026 1 1) 10;
  show_cal "cal-maxweeks0" act (ms 2026 1 1) (ms 2026 2 1) 0;
  show_cal "cal-noact" [] (ms 2026 1 1) (ms 2026 1 15) 10;
  show_cal "cal-year" act (ms 2025 12 28) (ms 2026 1 5) 10;
  label "poster";
  let stats1 : stats_input =
    {
      tokens = 1234567.;
      streak = 12;
      active_days = 34;
      sessions = 56;
      activity = act;
      range_from_ms = ms 2026 1 1;
      range_to_ms = ms 2026 3 1;
    }
  in
  let show_poster tag tw th logo stats =
    line "%s -> %s" tag
      (list_s (stats_poster_lines ~terminal_width:tw ~terminal_height:th ~logo_lines:logo stats))
  in
  show_poster "poster-wide" 128 40 [ "LOGO1"; "LOGO2" ] stats1;
  show_poster "poster-compact" 128 30 [ "LOGO1" ] stats1;
  show_poster "poster-mid" 58 40 [] stats1;
  show_poster "poster-narrow" 48 40 [] stats1;
  show_poster "poster-tiny" 20 40 [] stats1;
  show_poster "poster-small-num" 128 40 [] { stats1 with tokens = 42. };
  show_poster "poster-neg" 128 40 [] { stats1 with tokens = -1500. };
  show_poster "poster-huge" 128 40 [] { stats1 with tokens = 999950. };
  show_poster "poster-noact" 128 40 [] { stats1 with activity = []; streak = 0; active_days = 0; sessions = 0 };
  show_poster "poster-clipped" 40 40 [] stats1

(* ---------- stats_of_sessions ---------- *)

let () =
  label "stats-sessions";
  let ms y m d h =
    let days = Stats_debug.days_from_civil y m d in
    Int64.of_float (float_of_int days *. 86400000. +. float_of_int h *. 3600000.)
  in
  let from_ms = Int64.to_float (ms 2026 1 1 0) in
  let to_ms = Int64.to_float (ms 2026 2 1 0) in
  let tok i o r cr cw : Message.tokens =
    { input = i; output = o; reasoning = r; cache_read = cr; cache_write = cw }
  in
  let sess parent created history loaded : Session.t =
    { parentID = parent; time_created = created; history_list = history; loaded }
  in
  let sessions =
    [
      sess None (ms 2026 1 2 0)
        [
          msg_user "hi";
          msg_assistant [ text_part "a" ] (Some (tok 100. 50. 10. 5. 2.)) (ms 2026 1 2 10);
          msg_assistant [ text_part "b" ] (Some (tok 1.5 2.5 0. 0. 0.)) (ms 2026 1 3 10);
          msg_assistant [ text_part "c" ] None (ms 2026 1 4 10);
        ]
        None;
      sess (Some "parent") (ms 2026 1 5 0)
        [ msg_assistant [ text_part "d" ] (Some (tok 10. 0. 0. 0. 0.)) (ms 2026 1 5 10) ]
        None;
      sess None (ms 2025 12 31 0)
        [ msg_assistant [ text_part "e" ] (Some (tok 999. 0. 0. 0. 0.)) (ms 2026 1 6 10) ]
        None;
      sess None (ms 2026 1 20 0)
        [ msg_assistant [ text_part "f" ] (Some (tok 7. 0. 0. 0. 0.)) (ms 2026 1 20 10) ]
        (Some
           [
             msg_assistant [ text_part "g" ] (Some (tok 20. 0. 0. 0. 0.)) (ms 2026 1 21 10);
             msg_assistant [ text_part "h" ] (Some (tok 30. 0. 0. 0. 0.)) (ms 2026 1 22 10);
           ]);
      sess None (ms 2026 3 1 0)
        [ msg_assistant [ text_part "i" ] (Some (tok 5. 0. 0. 0. 0.)) (ms 2026 1 7 10) ]
        None;
      sess None (ms 2026 1 10 0)
        [
          msg_assistant [ text_part "j" ] (Some (tok 3. 0. 0. 0. 0.)) (ms 2025 12 31 23);
          msg_assistant [ text_part "k" ] (Some (tok 4. 0. 0. 0. 0.)) (ms 2026 2 1 0);
        ]
        None;
    ]
  in
  let load_history (s : Session.t) =
    match s.loaded with
    | Some h -> Some { s with history_list = h }
    | None -> None
  in
  let show_stats tag st =
    line "%s tokens %s streak %d active %d sessions %d from %g to %g activity %s"
      tag (Printf.sprintf "%.17g" st.tokens) st.streak st.active_days st.sessions
      st.range_from_ms st.range_to_ms
      ("[" ^ join_map ";" (fun (a : Stats_debug.activity) -> Printf.sprintf "%s:%d" (q a.date) a.steps) st.activity ^ "]")
  in
  show_stats "stats-loaded" (stats_of_sessions ~load_history ~from_ms ~to_ms sessions);
  show_stats "stats-default" (stats_of_sessions ~from_ms ~to_ms sessions);
  show_stats "stats-empty" (stats_of_sessions ~from_ms ~to_ms []);
  show_stats "stats-norange" (stats_of_sessions ~from_ms:to_ms ~to_ms:from_ms sessions)

(* ---------- update notification ---------- *)

let () =
  label "update";
  List.iter
    (fun (kind, version, remote) ->
      line "update %s %s %s -> %s"
        (match kind with `Available -> "available" | `Installed -> "installed")
        (q version) (b2s remote)
        (opt_s (update_notification_text { kind; version; remote })))
    [
      (`Available, "1.2.3", false);
      (`Installed, "1.2.3", false);
      (`Available, "2.0", true);
      (`Installed, "2.0", true);
      (`Available, "", false);
    ]

(* ---------- VT terminal ---------- *)

let show_vt tag vt =
  let cx, cy = vt_cursor vt in
  line "%s lines %s" tag (list_s (vt_lines vt));
  line "%s styled %s" tag (list_s (vt_styled_lines vt));
  line "%s cursor %d %d title %s scrollback %s" tag cx cy (opt_s (vt_title vt))
    (list_s vt.scrollback);
  line "%s pending %s sgr %s" tag (q vt.pending) (q vt.sgr);
  line "%s responses %s" tag (q (vt_drain_responses vt))

let feed tag cols rows chunks =
  let vt = vt_create ~cols ~rows in
  List.iter (fun c -> vt_feed vt c) chunks;
  show_vt tag vt;
  vt

let () =
  label "vt";
  ignore (feed "vt-plain" 10 3 [ "hello" ]);
  ignore (feed "vt-wrap" 5 3 [ "abcdefghijklm" ]);
  ignore (feed "vt-newlines" 10 3 [ "one\ntwo\nthree\nfour" ]);
  ignore (feed "vt-cr-bs-tab" 20 2 [ "abc\rX"; "yz\008\008Q"; "\tT" ]);
  ignore (feed "vt-tab-edge" 10 2 [ "12345678\tZ" ]);
  ignore (feed "vt-ctrl-skip" 10 2 [ "a\001\002\127b" ]);
  ignore (feed "vt-csi-move" 10 3 [ "abc\027[2;5HX\027[AY\027[2CZ\027[DW" ]);
  ignore (feed "vt-csi-efg" 10 3 [ "abc\027[EX\027[FY\027[5GZ\027[2dW\027[`V" ]);
  ignore (feed "vt-csi-j0" 10 3 [ "aaa\nbbb\nccc\027[2;2H\027[J" ]);
  ignore (feed "vt-csi-j1" 10 3 [ "aaa\nbbb\nccc\027[2;2H\027[1J" ]);
  ignore (feed "vt-csi-j2" 10 3 [ "aaa\nbbb\nccc\027[2J" ]);
  ignore (feed "vt-csi-j3" 10 3 [ "aaa\nbbb\nccc\027[3J" ]);
  ignore (feed "vt-csi-k" 10 2 [ "abcdef\027[3D\027[K" ]);
  ignore (feed "vt-csi-k1" 10 2 [ "abcdef\027[3D\027[1K" ]);
  ignore (feed "vt-csi-k2" 10 2 [ "abcdef\027[3D\027[2K" ]);
  ignore (feed "vt-csi-lm" 10 4 [ "1\n2\n3\n4\027[2;1H\027[L" ]);
  ignore (feed "vt-csi-m" 10 4 [ "1\n2\n3\n4\027[2;1H\027[M" ]);
  ignore (feed "vt-csi-p" 10 2 [ "abcdef\027[3D\027[2P" ]);
  ignore (feed "vt-csi-at" 10 2 [ "abcdef\027[3D\027[2@" ]);
  ignore (feed "vt-csi-x" 10 2 [ "abcdef\027[3D\027[2X" ]);
  ignore (feed "vt-csi-s" 10 3 [ "1\n2\n3\027[2S" ]);
  ignore (feed "vt-csi-unknown" 10 2 [ "ab\027[?25l\027[>4;1mcd\027[200~ef" ]);
  ignore (feed "vt-sgr" 20 2 [ "\027[31mred\027[1mbold-red\027[0mplain\027[32mgreen" ]);
  ignore (feed "vt-sgr-empty" 20 2 [ "\027[31mA\027[mB\027[0mC" ]);
  ignore (feed "vt-osc-title" 10 2 [ "\027]0;My Title\007hi" ]);
  ignore (feed "vt-osc-title2" 10 2 [ "\027]2;T2\027\\hi" ]);
  ignore (feed "vt-osc-title-empty" 10 2 [ "\027]0;First\007\027]0;\007x" ]);
  ignore (feed "vt-osc-semi" 10 2 [ "\027]0;a;b;c\007x" ]);
  ignore (feed "vt-dcs" 10 2 [ "\027Pz$rg\027\\after" ]);
  ignore (feed "vt-apc" 10 2 [ "\027_Gi=1;data\007after" ]);
  ignore (feed "vt-charset" 10 2 [ "\027(Babc\027#8xyz" ]);
  ignore (feed "vt-ris" 10 3 [ "abc\ndef\027cxy" ]);
  ignore (feed "vt-ind-nel-ri" 10 3 [ "ab\027Dc\027Ed\027Me" ]);
  ignore (feed "vt-esc-other" 10 2 [ "a\027=b\0277c" ]);
  ignore (feed "vt-pending-csi" 10 2 [ "ab\027[3"; "1mcd" ]);
  ignore (feed "vt-pending-esc" 10 2 [ "ab\027"; "[31mcd" ]);
  ignore (feed "vt-pending-osc" 10 2 [ "ab\027]0;Ti"; "tle\007cd" ]);
  ignore (feed "vt-pending-utf8" 10 2 [ "a\228\184"; "\173b" ]);
  ignore (feed "vt-wide" 10 3 [ "\228\184\173\230\150\135x" ]);
  ignore (feed "vt-wide-edge" 5 3 [ "abcd\228\184\173e" ]);
  ignore (feed "vt-combining" 10 2 [ "e\204\129x" ]);
  ignore (feed "vt-invalid" 10 2 [ "a\128b\255c" ]);
  ignore (feed "vt-pending-charset" 10 2 [ "ab\027("; "Bcd" ]);
  let vt = feed "vt-resize-before" 10 3 [ "abcdefghij\nklmnop" ] in
  vt_resize vt ~cols:5 ~rows:2;
  show_vt "vt-resize-shrink" vt;
  vt_resize vt ~cols:12 ~rows:4;
  show_vt "vt-resize-grow" vt;
  vt_resize vt ~cols:0 ~rows:0;
  show_vt "vt-resize-zero" vt;
  let vt = vt_create ~cols:0 ~rows:0 in
  vt_feed vt "x";
  show_vt "vt-create-zero" vt;
  label "vt-osc-color";
  let vt = vt_create ~cols:10 ~rows:2 in
  vt_feed vt "\027]4;1;?\007";
  line "osc4-query-default %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]4;1;#ff0000;2;rgb:00/ff/00;3;#0f0\007";
  vt_feed vt "\027]4;1;?;2;?;3;?\007";
  line "osc4-query-set %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]4;4;rgb:ffff/0000/8080;5;#123456789;6;#1234\007";
  vt_feed vt "\027]4;4;?;5;?;6;?\007";
  line "osc4-forms %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]4;99;#ffffff;1;bad;2;#xyz\007";
  vt_feed vt "\027]4;1;?;2;?\007";
  line "osc4-bad %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]10;?\007";
  line "osc10-query-none %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]10;#112233\007\027]11;rgb:ff/ff/ff\007";
  vt_feed vt "\027]10;?\007\027]11;?\007";
  line "osc10-11-query %s" (q (vt_drain_responses vt));
  line "vt-palette %s"
    (match vt_palette vt with
     | None -> "-"
     | Some (pal, fg, bg) ->
         Printf.sprintf "pal %d fg %d,%d,%d bg %d,%d,%d first %d,%d,%d"
           (List.length pal) fg.Tui_theme.r fg.Tui_theme.g fg.Tui_theme.b
           bg.Tui_theme.r bg.Tui_theme.g bg.Tui_theme.b
           (List.nth pal 1).Tui_theme.r (List.nth pal 1).Tui_theme.g
           (List.nth pal 1).Tui_theme.b);
  vt_feed vt "\027]104;1\007\027]4;1;?;2;?\007";
  line "osc104-one %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]110\007\027]10;?\007";
  line "osc110 %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]111\007\027]11;?\007";
  line "osc111 %s" (q (vt_drain_responses vt));
  vt_feed vt "\027]104\007";
  line "vt-palette-after104 %s"
    (match vt_palette vt with None -> "-" | Some _ -> "some");
  label "vt-theme-palette";
  let theme : Tui_theme.theme =
    {
      palette =
        List.init 16 (fun i -> Tui_theme.rgb (i * 16) (255 - i * 16) (i * 8));
      fg = Tui_theme.rgb 200 201 202;
      bg = Tui_theme.rgb 10 11 12;
    }
  in
  let vt = vt_create ~cols:20 ~rows:2 in
  vt_apply_theme_palette vt theme;
  line "theme-palette %s"
    (match vt_palette vt with
     | None -> "-"
     | Some (pal, fg, bg) ->
         Printf.sprintf "pal %d fg %d,%d,%d bg %d,%d,%d p3 %d,%d,%d"
           (List.length pal) fg.Tui_theme.r fg.Tui_theme.g fg.Tui_theme.b
           bg.Tui_theme.r bg.Tui_theme.g bg.Tui_theme.b
           (List.nth pal 3).Tui_theme.r (List.nth pal 3).Tui_theme.g
           (List.nth pal 3).Tui_theme.b);
  vt_feed vt "\027[31mred\027[0m \027[1;34mblue\027[0m";
  line "styled-palette %s"
    (list_s
       (vt_styled_lines_palette theme.palette theme.fg theme.bg vt));
  label "sgr-palette";
  List.iter
    (fun sgr ->
      line "sgr %s -> %s" (q sgr)
        (q (sgr_through_palette theme.palette theme.fg theme.bg sgr)))
    [
      ""; "0"; "1"; "31"; "91"; "41"; "101"; "1;31"; "31;1"; "38;5;9";
      "38;5;200"; "48;5;15"; "48;5;16"; "38;2;1;2;3"; "48;2;300;-5;12";
      "39"; "49"; "39;49"; "38;5"; "38;2;1;2"; "38"; "5"; "38:5:9"; "01";
      "31;;32"; "999"; "38;5;0"; "58;5;9"; "4;3;38;5;12;48;5;3";
    ]

(* ---------- key_to_bytes ---------- *)

let () =
  label "keys";
  let show tag ev = line "key %s -> %s" tag (q (key_to_bytes ev)) in
  show "ascii-a" (`Key (`ASCII 'a', []));
  show "ascii-A" (`Key (`ASCII 'A', []));
  show "ascii-ctrl-a" (`Key (`ASCII 'a', [ `Ctrl ]));
  show "ascii-ctrl-A" (`Key (`ASCII 'A', [ `Ctrl ]));
  show "ascii-ctrl-lbracket" (`Key (`ASCII '[', [ `Ctrl ]));
  show "ascii-ctrl-space" (`Key (`ASCII ' ', [ `Ctrl ]));
  show "ascii-ctrl-qmark" (`Key (`ASCII '?', [ `Ctrl ]));
  show "ascii-ctrl-meta" (`Key (`ASCII 'b', [ `Ctrl; `Meta ]));
  show "ascii-meta" (`Key (`ASCII 'x', [ `Meta ]));
  show "ascii-shift" (`Key (`ASCII 'x', [ `Shift ]));
  show "uchar-e" (`Key (`Uchar (Uchar.of_int 0xE9), []));
  show "uchar-emoji" (`Key (`Uchar (Uchar.of_int 0x1F600), []));
  show "uchar-meta" (`Key (`Uchar (Uchar.of_int 0x4E2D), [ `Meta ]));
  show "enter" (`Key (`Enter, []));
  show "enter-ctrl" (`Key (`Enter, [ `Ctrl ]));
  show "escape" (`Key (`Escape, []));
  show "tab" (`Key (`Tab, []));
  show "tab-shift" (`Key (`Tab, [ `Shift ]));
  show "tab-meta" (`Key (`Tab, [ `Meta ]));
  show "backspace" (`Key (`Backspace, []));
  show "up" (`Key (`Arrow `Up, []));
  show "down" (`Key (`Arrow `Down, []));
  show "right" (`Key (`Arrow `Right, []));
  show "left" (`Key (`Arrow `Left, []));
  show "up-meta" (`Key (`Arrow `Up, [ `Meta ]));
  show "down-ctrl" (`Key (`Arrow `Down, [ `Ctrl ]));
  show "home" (`Key (`Home, []));
  show "end" (`Key (`End, []));
  show "pageup" (`Key (`Page `Up, []));
  show "pagedown" (`Key (`Page `Down, []));
  show "insert" (`Key (`Insert, []));
  show "delete" (`Key (`Delete, []));
  List.iter
    (fun n -> show (Printf.sprintf "f%d" n) (`Key (`Function n, [])))
    [ 0; 1; 2; 3; 4; 5; 6; 7; 8; 9; 10; 11; 12; 13; 20 ];
  show "mouse" (`Mouse (`Press 1, 3, 4, []));
  show "paste" (`Paste `Start);
  show "resize" (`Resize (80, 24))

(* ---------- tui plugin lifecycle ---------- *)

let print_reg tag reg ok =
  line "%s ok %s id %s active %s routes %s slots %s cleanups %d error %s" tag
    (b2s ok) (q reg.plugin_id) (b2s reg.plugin_active) (list_s reg.plugin_routes)
    (list_s reg.plugin_slots) reg.plugin_cleanups (opt_s reg.plugin_setup_error)

let () =
  label "lifecycle";
  let reg = tui_plugin_register "plug1" in
  print_reg "register" reg false;
  let reg, ok =
    tui_plugin_activate reg ~setup:(fun () -> Ok ([ "r1"; "r2" ], [ "s1" ], 3))
  in
  print_reg "activate-ok" reg ok;
  let reg, ok = tui_plugin_deactivate reg ~cleanup:(fun () -> Ok ()) in
  print_reg "deactivate-ok" reg ok;
  let reg, ok = tui_plugin_deactivate reg ~cleanup:(fun () -> Ok ()) in
  print_reg "deactivate-inactive" reg ok;
  let reg, ok =
    tui_plugin_activate reg ~setup:(fun () -> Error "setup blew up")
  in
  print_reg "activate-err" reg ok;
  let reg, ok =
    tui_plugin_activate reg ~setup:(fun () -> Ok ([ "r9" ], [], 1))
  in
  print_reg "activate-again" reg ok;
  let reg, ok = tui_plugin_deactivate reg ~cleanup:(fun () -> Error "cleanup fail") in
  print_reg "deactivate-err" reg ok;
  let reg2 = tui_plugin_register "plug2" in
  let reg2, ok = tui_plugin_activate reg2 ~setup:(fun () -> Ok ([], [], 0)) in
  print_reg "activate-empty" reg2 ok;
  let reg2 = tui_plugin_clear_contributions reg2 in
  print_reg "clear" reg2 false
