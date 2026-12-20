(* Oracle for the tui_data diff/stats/branches/turn/plugin
   sections: real lib/tui_data.ml + extracted real
   lib/tui_feature.ml sections, dependencies stubbed with a
   scripted Worktree.git_run table (first exact args match,
   miss = (1,"","")) identical to the SLA TdGitCall lookup. *)

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '\000' -> Buffer.add_string b "\\0"
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let line label value = Printf.printf "%s|%s\n" label (esc value)
let lines label values =
  line (label ^ ".count") (string_of_int (List.length values));
  List.iteri (fun i v -> line (Printf.sprintf "%s.%d" label i) v) values

let opt = function None -> "<none>" | Some v -> v

let diff_files label (files : Tui_feature.diff_file list) =
  line (label ^ ".count") (string_of_int (List.length files));
  List.iteri
    (fun i (f : Tui_feature.diff_file) ->
      line
        (Printf.sprintf "%s.%d" label i)
        (Printf.sprintf "%s|%s|+%d|-%d|%s" f.file f.status f.additions
           f.deletions f.patch))
    files

let set_git table = Worktree.table := table
let ok stdout = (0, stdout, "")
let fail code stderr = (code, "", stderr)

let patch_a =
  "diff --git a/src/a.ml b/src/a.ml\n--- a/src/a.ml\n+++ b/src/a.ml\n\
   @@ -1,2 +1,2 @@\n-old\n+new\n ctx\n"

let patch_new =
  "diff --git a/new.txt b/new.txt\nnew file mode 100644\n--- /dev/null\n\
   +++ b/new.txt\n@@ -0,0 +1 @@\n+hello\n"

let patch_gone =
  "diff --git a/gone.ml b/gone.ml\ndeleted file mode 100644\n\
   --- a/gone.ml\n+++ /dev/null\n@@ -1 +0,0 @@\n-bye\n"

let porcelain_untracked = "?? untracked.md\000?? src/a.ml\000 M src/a.ml\000"

let untracked_patch_text =
  "diff --git a/untracked.md b/untracked.md\nnew file mode 100644\n\
   --- /dev/null\n+++ b/untracked.md\n@@ -0,0 +1,2 @@\n+one\n+++notcounted\n"

let untracked_call =
  ( [
      "diff"; "--no-index"; "--patch"; "--no-ext-diff"; "--no-renames";
      "--unified=1000000"; "--"; "/dev/null"; "untracked.md";
    ],
    ok untracked_patch_text )

let status_call =
  ( [
      "status"; "--porcelain=v1"; "--untracked-files=all"; "--no-renames";
      "-z"; "--"; ".";
    ],
    ok porcelain_untracked )

let () =
  (* A: diff_lines with origin HEAD (Http_server.trim keeps the
     trailing newline, so merge-base/diff refs carry it). *)
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        ok "origin/main\n" );
      ([ "merge-base"; "origin/main\n"; "HEAD" ], ok "abc123\n");
      ([ "rev-parse"; "--verify"; "HEAD" ], ok "deadbeef\n");
      ( [
          "diff"; "--no-ext-diff"; "--no-renames"; "--name-status"; "-z";
          "abc123\n"; "--"; ".";
        ],
        ok "M\000src/a.ml\000A\000new.txt\000D\000gone.ml\000X" );
      ( [
          "diff"; "--no-ext-diff"; "--no-renames"; "--numstat"; "-z";
          "abc123\n"; "--"; ".";
        ],
        ok "3\t1\tsrc/a.ml\000-\t-\tgone.ml\000badrow\000" );
      ( [
          "status"; "--porcelain=v1"; "--untracked-files=all"; "--no-renames";
          "-z"; "--"; ".";
        ],
        ok "?? untracked.md\000?? new.txt\000 M src/a.ml\000??\000" );
    ];
  lines "diff_lines_a" (Tui_data.diff_lines_of ~directory:"/repo");
  (* B: diff_lines outside a repo. *)
  set_git [ ([ "rev-parse"; "--git-dir" ], fail 128 "fatal: not a git repository\n") ];
  lines "diff_lines_b" (Tui_data.diff_lines_of ~directory:"/repo");
  (* C: diff_lines, no origin, no HEAD (empty-tree ref). *)
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        fail 1 "" );
      ([ "rev-parse"; "--verify"; "HEAD" ], fail 1 "");
      ( [
          "diff"; "--no-ext-diff"; "--no-renames"; "--name-status"; "-z";
          "4b825dc642cb6eb9a060e54bf8d69288fbee4904"; "--"; ".";
        ],
        ok "" );
      ( [
          "diff"; "--no-ext-diff"; "--no-renames"; "--numstat"; "-z";
          "4b825dc642cb6eb9a060e54bf8d69288fbee4904"; "--"; ".";
        ],
        ok "" );
      ( [
          "status"; "--porcelain=v1"; "--untracked-files=all"; "--no-renames";
          "-z"; "--"; ".";
        ],
        ok "?? only.txt\000" );
    ];
  lines "diff_lines_c" (Tui_data.diff_lines_of ~directory:"/repo");
  (* D: parse_patch via diff_files_of_directory is a subprocess;
     drive Tui_feature.parse_patch directly (same code path the
     SLA td_diff_files_of_directory wraps). *)
  diff_files "parse_a" (Tui_feature.parse_patch (patch_a ^ patch_new ^ patch_gone));
  diff_files "parse_bare"
    (Tui_feature.parse_patch "--- a/x.txt\n+++ b/x.txt\n@@ -1 +1 @@\n-a\n+b\n");
  diff_files "parse_empty" (Tui_feature.parse_patch "");
  diff_files "parse_noise" (Tui_feature.parse_patch "hello\nworld\n");
  (* E: stats_lines. *)
  let assistant ms tokens =
    Message.Assistant
      {
        base = { Message.time_created = ms };
        content = [];
        tokens;
      }
  in
  let tok i o r cr cw : Message.tokens =
    { input = i; output = o; reasoning = r; cache_read = cr; cache_write = cw }
  in
  let session id parent created messages : Session.t =
    {
      id;
      parentID = parent;
      projectID = "p";
      title = None;
      location = { Session.directory = "/repo" };
      time_created = created;
      time_updated = created;
      messages;
    }
  in
  let day = 86_400_000L in
  let s1_listed = session "s1" None 0L [] in
  let s1_loaded =
    session "s1" None 0L
      [
        assistant 0L (Some (tok 100. 20. 3. 4. 5.));
        assistant day None;
        Message.User { base = { Message.time_created = day }; text = "hi" };
      ]
  in
  let s2 =
    session "s2" (Some "s1") 0L
      [
        assistant (Int64.mul 2L day) (Some (tok 1000. 0. 0. 0. 0.));
        assistant (Int64.mul 4L day) (Some (tok 0.5 0.25 0. 0. 0.));
      ]
  in
  let s3 = session "s3" None 0L [] in
  let store : Session_store.t =
    { rows = [ (s1_listed, Some s1_loaded); (s2, None); (s3, None) ] }
  in
  lines "stats_lines" (Tui_data.stats_lines_of store);
  lines "stats_lines_empty" (Tui_data.stats_lines_of { rows = [] });
  line "stats_number_999" (Tui_data.stats_number 999.4);
  line "stats_number_k" (Tui_data.stats_number 12345.);
  line "stats_number_m" (Tui_data.stats_number 2_500_000.);
  (* F: branches. *)
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [
          "for-each-ref"; "--sort=refname"; "--sort=-committerdate";
          "--format=%(refname:lstrip=2)%00%(symref)"; "refs/heads";
          "refs/remotes";
        ],
        ok
          "main\000\nfeature/X\000\norigin/main\000\n\
           origin/HEAD\000refs/remotes/origin/main\n\nnosep\n" );
    ];
  lines "branches_search"
    (Tui_data.diff_branches_search "/repo" ~search:" MAIN " ~limit:10);
  lines "branches_limit"
    (Tui_data.diff_branches_search "/repo" ~search:"" ~limit:2);
  lines "branches_of" (Tui_data.diff_branches_of "/repo");
  (match Tui_data.diff_branches_search_result "/repo" ~search:"x" ~limit:5 with
   | Ok bs -> lines "branches_result_ok" bs
   | Error e -> line "branches_result_ok" ("error:" ^ e));
  set_git [ ([ "rev-parse"; "--git-dir" ], fail 128 " fatal: nope \n") ];
  (match Tui_data.diff_branches_search_result "/repo" ~search:"" ~limit:5 with
   | Ok bs -> lines "branches_result_err" bs
   | Error e -> line "branches_result_err" ("error:" ^ e));
  set_git [ ([ "rev-parse"; "--git-dir" ], fail 128 "  \n") ];
  (match Tui_data.diff_branches_search_result "/repo" ~search:"" ~limit:5 with
   | Ok bs -> lines "branches_result_err2" bs
   | Error e -> line "branches_result_err2" ("error:" ^ e));
  (* G: diff_base. *)
  set_git
    [
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        ok "origin/dev\n" );
      ([ "branch"; "--show-current" ], ok "main\n");
      ( [ "rev-parse"; "--verify"; "--quiet"; "origin/dev^{commit}" ],
        fail 1 "" );
      ( [ "rev-parse"; "--verify"; "--quiet"; "origin/main^{commit}" ],
        ok "aaa\n" );
      ([ "merge-base"; "origin/main"; "HEAD" ], ok "base111\n");
    ];
  (match Tui_data.diff_base_of "/repo" with
   | Some (name, mb) -> line "diff_base_a" (name ^ "|" ^ mb)
   | None -> line "diff_base_a" "<none>");
  set_git
    [
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        fail 1 "" );
      ([ "branch"; "--show-current" ], ok "main\n");
      ([ "rev-parse"; "--verify"; "--quiet"; "main^{commit}" ], ok "aaa\n");
      ([ "merge-base"; "main"; "HEAD" ], ok "base222\n");
    ];
  (match Tui_data.diff_base_of "/repo" with
   | Some (name, mb) -> line "diff_base_b" (name ^ "|" ^ mb)
   | None -> line "diff_base_b" "<none>");
  (* H: diff_files_of_source modes. *)
  let source label mode ?turn_files ?base () =
    let files, detail =
      Tui_data.diff_files_of_source ~directory:"/repo" ~mode ?turn_files ?base
        ()
    in
    line (label ^ ".detail") (opt detail);
    diff_files label files
  in
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ([ "diff"; "--no-color"; "-U12"; "HEAD" ], ok patch_a);
      status_call;
      untracked_call;
    ];
  source "source_working" "working" ();
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ([ "merge-base"; "feat"; "HEAD" ], ok "mb999\n");
      ([ "diff"; "--no-color"; "-U12"; "mb999"; "HEAD" ], ok patch_new);
    ];
  source "source_committed_base" "committed" ~base:"feat" ();
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ([ "merge-base"; "gone"; "HEAD" ], fail 1 "");
    ];
  source "source_committed_bad_base" "committed" ~base:"gone" ();
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        ok "origin/main\n" );
      ([ "branch"; "--show-current" ], ok "feat\n");
      ( [ "rev-parse"; "--verify"; "--quiet"; "origin/main^{commit}" ],
        ok "aaa\n" );
      ([ "merge-base"; "origin/main"; "HEAD" ], ok "mb111\n");
      ([ "diff"; "--no-color"; "-U12"; "mb111" ], ok patch_a);
      status_call;
      untracked_call;
    ];
  source "source_branch" "branch" ();
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [ "symbolic-ref"; "--short"; "refs/remotes/origin/HEAD" ],
        fail 1 "" );
      ([ "branch"; "--show-current" ], ok "main\n");
      ([ "diff"; "--no-color"; "-U12"; "HEAD" ], ok patch_gone);
      status_call;
      untracked_call;
    ];
  source "source_branch_nobase" "branch" ();
  set_git
    [
      ([ "rev-parse"; "--git-dir" ], ok ".git\n");
      ( [
          "diff"; "--no-color"; "-U12"; "HEAD"; "--"; ":(literal)src/a.ml";
          ":(literal)untracked.md";
        ],
        ok patch_a );
      status_call;
      untracked_call;
    ];
  source "source_turn" "turn" ~turn_files:[ "src/a.ml"; "untracked.md" ] ();
  set_git
    [ ([ "rev-parse"; "--git-dir" ], ok ".git\n"); status_call; untracked_call ];
  source "source_turn_empty" "turn" ~turn_files:[] ();
  set_git [ ([ "rev-parse"; "--git-dir" ], fail 128 "fatal\n") ];
  source "source_nogit_working" "working" ();
  source "source_nogit_turn" "turn" ();
  (* I: turn_files. *)
  let tool name state = Message.Tool { name; state } in
  let running input = Message.Running { input } in
  let messages =
    [
      Message.User { base = { Message.time_created = 0L }; text = "go" };
      Message.Assistant
        {
          base = { Message.time_created = 1L };
          tokens = None;
          content =
            [
              tool "edit" (running [ ("filePath", Message.String "/repo/src/a.ml") ]);
              tool "write" (running [ ("path", Message.String "b.ml") ]);
              tool "bash" (running [ ("filePath", Message.String "/repo/no.ml") ]);
              tool "edit" (Message.Streaming { input = "" });
            ];
        };
      Message.User { base = { Message.time_created = 2L }; text = "again" };
      Message.Assistant
        {
          base = { Message.time_created = 3L };
          tokens = None;
          content =
            [
              tool "apply_patch"
                (Message.Completed
                   { input = [ ("file", Message.String "src/a.ml") ] });
              tool "patch"
                (running
                   [
                     ("filePath", Message.Int 3);
                     ("path", Message.String "/other/c.ml");
                   ]);
              tool "write"
                (Message.Error
                   { input = [ ("filePath", Message.String "/repo") ] });
              tool "edit"
                (running [ ("filePath", Message.String "/repo/src/a.ml") ]);
            ];
        };
    ]
  in
  lines "turn_files"
    (Tui_data.turn_files_of_messages ~directory:"/repo" messages);
  (* J: stats_of_sessions (stats_input core; TZ=UTC in runner). *)
  let jan1_noon = 1767268800000L in
  let jan2_noon = 1767355200000L in
  let jan4_noon = 1767528000000L in
  let dec31_noon = 1767182400000L in
  let js1 =
    session "j1" None jan1_noon
      [
        assistant jan1_noon (Some (tok 10. 1. 0. 0. 0.));
        assistant jan2_noon (Some (tok 20. 2. 0. 0. 0.));
        assistant dec31_noon (Some (tok 999. 0. 0. 0. 0.));
      ]
  in
  let js2 =
    session "j2" (Some "j1") jan2_noon
      [ assistant jan4_noon (Some (tok 30. 3. 0. 0. 0.)) ]
  in
  let js3 = session "j3" None dec31_noon [] in
  let stats =
    Tui_feature.stats_of_sessions ~from_ms:1767225600000.
      ~to_ms:1798761600000. [ js1; js2; js3 ]
  in
  line "stats_input"
    (Printf.sprintf "%.1f|%d|%d|%d" stats.tokens stats.streak
       stats.active_days stats.sessions);
  lines "stats_activity"
    (List.map
       (fun (a : Stats_debug.activity) ->
         Printf.sprintf "%s:%d" a.date a.steps)
       stats.activity);
  (* K: plugin entries. *)
  let infos : Plugin.info list =
    [
      {
        id = Some "pkg.one";
        source =
          Plugin.Package
            {
              target = "pkg-one";
              version = Some "1.2.3";
              outdated = true;
              updating = false;
            };
        features = { tui = true; server = true };
        state = Plugin.Active;
      };
      {
        id = None;
        source = Plugin.Local "/tmp/local-plugin";
        features = { tui = false; server = true };
        state = Plugin.Failed { error = "boom"; ref_ = Some "ref1" };
      };
      {
        id = Some "builtin.one";
        source = Plugin.Builtin;
        features = { tui = true; server = false };
        state = Plugin.Active;
      };
      {
        id = Some "sdk.one";
        source = Plugin.Sdk;
        features = { tui = false; server = false };
        state = Plugin.Active;
      };
    ]
  in
  let entry_line (e : Tui_feature.plugin_entry) =
    Printf.sprintf "%s|%s|%b|%s|%s|%s|%s|%s|%s|%b|%b|%b|%s" e.key
      (match e.runtime with `Tui -> "tui" | `Server -> "server")
      e.internal (opt e.id) e.target e.status (opt e.error) (opt e.error_ref)
      (opt e.version) e.outdated e.updating e.local (opt e.package_target)
  in
  lines "plugin_infos"
    (List.map entry_line (Tui_feature.plugin_entries_of_infos infos));
  lines "plugin_builtin"
    (List.map entry_line
       (Tui_feature.builtin_plugin_entries
          ~active:[ "opencode.diff"; "opencode.system" ]));
  lines "plugin_sorted"
    (List.map entry_line
       (Tui_feature.sort_plugin_entries
          (Tui_feature.builtin_plugin_entries ~active:[ "opencode.diff" ]
          @ Tui_feature.plugin_entries_of_infos infos)));
  let targets = [ "-opencode.*"; "opencode.diff"; "-opencode.provider.opencode" ] in
  List.iter
    (fun id ->
      line ("tui_enabled." ^ id)
        (string_of_bool (Plugin.tui_enabled_of_targets targets id)))
    [ "opencode.diff"; "opencode.stats"; "opencode.provider.opencode"; "other" ];
  (* L: leader timeout. *)
  let config_of text =
    match Json.parse text with Ok json -> json | Error _ -> Json.Null
  in
  line "leader_a"
    (string_of_int
       (Tui_data.leader_timeout_of_config
          (config_of "{\"leader\":{\"timeout\":500}}")));
  line "leader_b"
    (string_of_int
       (Tui_data.leader_timeout_of_config
          (config_of "{\"leader\":{\"timeout\":0},\"leader_timeout\":750}")));
  line "leader_c"
    (string_of_int (Tui_data.leader_timeout_of_config (config_of "{}")))
