(* Migrations differential oracle: drives the real
   lib/migrations.ml against scripted faces (Sqlite_store,
   Credential, Message, Global_paths, Provider_bedrock,
   Unix/Sys over the Mig_fs fact table). Prints canonical
   lines mirrored case for case by migrations_harness.sla. *)

let root = Sys.getenv "MIG_FSROOT"

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line s = print_string (s ^ "\n")

let s x = Some x
let n = None

let resp rows = { Sqlite_store.err = None; rows }
let resp_err err = { Sqlite_store.err = Some err; rows = [] }

let q columns rest rows = Sqlite_store.script_query columns rest [ resp rows ]
let q_err columns rest err =
  Sqlite_store.script_query columns rest [ resp_err err ]

let q_seq columns rest resps = Sqlite_store.script_query columns rest resps

let pragma table rows =
  q [ "name" ]
    ("FROM pragma_table_info(" ^ Sqlite_store.sql_text table ^ ")")
    rows

let pragma_err table err =
  q_err [ "name" ]
    ("FROM pragma_table_info(" ^ Sqlite_store.sql_text table ^ ")")
    err

let fail_exact script err = Sqlite_store.script_exec_fail false script err
let fail_prefix script err = Sqlite_store.script_exec_fail true script err

let ctx () : Migrations.ctx = { db = (); data_dir = root ^ "/data" }

let print_res = function
  | Ok () -> line "res ok"
  | Error (Sqlite_store.Sqlite_error m) -> line ("res err " ^ esc m)
  | Error (Sqlite_store.Not_found m) -> line ("res err notfound " ^ esc m)
  | Error (Sqlite_store.Decode_error m) -> line ("res err decode " ^ esc m)
  | Error (Sqlite_store.Invalid m) -> line ("res err invalid " ^ esc m)

let print_logs () =
  List.iter (fun e -> line ("exec " ^ esc e)) !Sqlite_store.exec_log;
  List.iter (fun e -> line ("query " ^ esc e)) !Sqlite_store.query_log

let print_fs () =
  List.iter
    (fun (e : Mig_fs.entry) ->
      line
        (Printf.sprintf "fs %s k=%d size=%d mt=%016Lx ro=%d un=%d c=%s"
           (esc e.path) e.kind (String.length e.content)
           (Int64.bits_of_float e.mtime)
           (if e.readonly then 1 else 0)
           (if e.unreadable then 1 else 0)
           (esc e.content)))
    (Mig_fs.entries ())

let print_meta () =
  line
    (Printf.sprintf "meta clock=%d cred=%d" !Message.idx
       !Credential.counter)

let run_case id setup action =
  line ("case " ^ id);
  Sqlite_store.reset ();
  Mig_fs.reset root;
  Message.reset ();
  Credential.reset_counter ();
  Global_paths.data_dir := root ^ "/data";
  setup ();
  Mig_fs.materialize ();
  (try action ()
   with
   | Sys_error _ -> line "res exc sys_error"
   | Unix.Unix_error (e, _, _) ->
       line ("res exc unix_error:" ^ Unix.tag_of_error e));
  print_logs ();
  print_fs ();
  print_meta ()

let unit_case id setup f =
  run_case id setup (fun () -> print_res (f (ctx ())))

let apply_case id setup data_dir_opt =
  run_case id setup (fun () ->
      match Migrations.apply ?data_dir:data_dir_opt () with
      | Ok applied ->
          line "res ok";
          line ("applied " ^ string_of_int (List.length applied));
          List.iter (fun a -> line ("applied_id " ^ esc a)) applied
      | Error e -> print_res (Error e))

(* Scripts every imperative migration needs when a full apply
   runs: workspace has a name column, session has metadata,
   no V2 marker, no session_message rows, no blob rows, no
   session_asset draft. auth.json / blobs come from the FS
   setup of each case. *)
let apply_scripts () =
  pragma "workspace" [ [ s "id" ]; [ s "name" ] ];
  pragma "session" [ [ s "id" ]; [ s "metadata" ] ];
  q [ "id" ]
    ("FROM migration WHERE id = "
    ^ Sqlite_store.sql_text "20260730195856_optional_session_title")
    [];
  q [ "1" ] "FROM session_message LIMIT 1" [];
  q [ "id" ] "FROM blob_v2" [];
  q [ "id" ]
    "FROM migration WHERE id IN ('20261210185440_session_asset', \
     '20261211110435_session_asset')"
    []

let completed_seq seq =
  q_seq [ "id" ] "FROM \"migration\"" (List.map resp seq)

let has_drizzle rows =
  q [ "name" ]
    "FROM sqlite_master WHERE type = 'table' AND name = \
     '__drizzle_migrations'"
    rows

let fs_data () = Mig_fs.add_dir "/data"

let fs_auth content =
  fs_data ();
  Mig_fs.add_file "/data/auth.json" content

let exists_cred id rows =
  q [ "id" ]
    ("FROM credential WHERE integration_id = " ^ Sqlite_store.sql_text id)
    rows

let blob_id a b = "blob_" ^ a ^ b

let case_registry () =
  line "case registry";
  List.iter
    (fun (m : Migrations.migration) ->
      let kind, stmts =
        match m.body with
        | Migrations.Statements ss -> ("S", ss)
        | Migrations.Imperative _ -> ("I", [])
      in
      line
        (Printf.sprintf "mig %s fk=%d body=%s n=%d" (esc m.id)
           (if m.foreign_keys then 1 else 0)
           kind (List.length stmts));
      List.iter (fun st -> line ("stmt " ^ esc st)) stmts)
    Migrations.all;
  line ("ids " ^ string_of_int (List.length Migrations.ids));
  List.iter (fun id -> line ("id " ^ esc id)) Migrations.ids

let case_exec_transform () =
  run_case "exec_transform" (fun () -> ()) (fun () ->
      let scripts =
        [
          "CREATE TABLE `x` (a text)";
          "CREATE INDEX `i` ON `x` (a);";
          "CREATE UNIQUE INDEX `u` ON `x` (a)";
          "";
          "  \n\t ";
          "SELECT 1";
          "SELECT 1;  ";
          "CREATE TABLE `a`; CREATE TABLE `b` (c text)";
          "CREATE TABLEX `a`";
          "xCREATE TABLE `a`";
          "CREATE TABLE ``";
          "CREATE TABLE `CREATE TABLE `x`";
          "  CREATE TABLE `x`  ";
          "CREATE INDEX `i`;CREATE UNIQUE INDEX `u`";
        ]
      in
      List.iter
        (fun sc ->
          print_res (Migrations.exec (ctx ()) sc);
          line ("after " ^ esc sc))
        scripts)

let case_exec_fail () =
  unit_case "exec_fail"
    (fun () -> fail_exact "SELECT 1;" "boom")
    (fun c ->
      Migrations.run_statements c [ "SELECT 1"; "SELECT 2" ])

let case_workspace_name () =
  unit_case "workspace_name_name"
    (fun () ->
      pragma "workspace"
        [ [ s "id" ]; [ s "name" ]; [ n ]; [ s "x"; s "y" ]; [] ])
    Migrations.workspace_name;
  unit_case "workspace_name_noname"
    (fun () -> pragma "workspace" [ [ s "id" ]; [ s "type" ] ])
    Migrations.workspace_name;
  unit_case "workspace_name_qerr"
    (fun () -> pragma_err "workspace" "pragma boom")
    Migrations.workspace_name

let case_session_metadata () =
  unit_case "session_metadata_has"
    (fun () -> pragma "session" [ [ s "id" ]; [ s "metadata" ] ])
    Migrations.session_metadata;
  unit_case "session_metadata_add"
    (fun () -> pragma "session" [ [ s "id" ] ])
    Migrations.session_metadata

let marker_q rows =
  q [ "id" ]
    ("FROM migration WHERE id = "
    ^ Sqlite_store.sql_text "20260730195856_optional_session_title")
    rows

let v1_q rows =
  q [ "1" ]
    "FROM message WHERE NOT EXISTS (SELECT 1 FROM session_message \
     WHERE session_message.session_id = message.session_id) LIMIT 1"
    rows

let case_loose () =
  unit_case "loose_v2_clean"
    (fun () ->
      marker_q [ [ s "20260730195856_optional_session_title" ] ];
      v1_q [])
    Migrations.loose_psylocke;
  unit_case "loose_v2_dirty"
    (fun () ->
      marker_q [ [ s "x" ] ];
      v1_q [ [ s "1" ] ])
    Migrations.loose_psylocke;
  unit_case "loose_v1_msg"
    (fun () ->
      marker_q [];
      q [ "1" ] "FROM session_message LIMIT 1" [ [ s "1" ] ])
    Migrations.loose_psylocke;
  unit_case "loose_v1_nomsg"
    (fun () ->
      marker_q [];
      q [ "1" ] "FROM session_message LIMIT 1" [])
    Migrations.loose_psylocke;
  unit_case "loose_marker_err"
    (fun () ->
      q_err [ "id" ]
        ("FROM migration WHERE id = "
        ^ Sqlite_store.sql_text "20260730195856_optional_session_title")
        "marker boom")
    Migrations.loose_psylocke;
  unit_case "loose_v1q_err"
    (fun () ->
      marker_q [ [ s "x" ] ];
      q_err [ "1" ]
        "FROM message WHERE NOT EXISTS (SELECT 1 FROM session_message \
         WHERE session_message.session_id = message.session_id) LIMIT 1"
        "v1 boom")
    Migrations.loose_psylocke;
  unit_case "loose_first_exec_err"
    (fun () ->
      marker_q [];
      fail_prefix "\n        CREATE TABLE IF NOT EXISTS `instruction_blob`"
        "blob boom")
    Migrations.loose_psylocke

let import_auth =
  {|{
 "openai": {"type":"oauth","refresh":"r1","access":"a1","expires":1900000000000,"accountId":"acc1","enterpriseUrl":"https://ent"},
 "github-copilot": {"type":"oauth","refresh":"r2","access":"a2","expires":0},
 "xai": {"type":"oauth","refresh":"r3","access":"a3","expires":1e3},
 "opencode": {"type":"oauth","refresh":"r4","access":"a4","expires":9007199254740991},
 "toobig": {"type":"oauth","refresh":"r","access":"a","expires":9007199254740992},
 "neg": {"type":"oauth","refresh":"r","access":"a","expires":-5},
 "frac": {"type":"oauth","refresh":"r","access":"a","expires":1.5},
 "str": {"type":"oauth","refresh":"r","access":"a","expires":"123"},
 "badacc": {"type":"oauth","refresh":"r","access":"a","expires":5,"accountId":7},
 "nullacc": {"type":"oauth","refresh":"r","access":"a","expires":5,"accountId":null},
 "entonly": {"type":"oauth","refresh":"r5","access":"a5","expires":42,"enterpriseUrl":"https://e2"},
 "acconly": {"type":"oauth","refresh":"r6","access":"a6","expires":43,"accountId":"acc2"},
 "apikey": {"type":"api","key":"k1","metadata":{"a":"1","b":"2"}},
 "apinometa": {"type":"api","key":"k2"},
 "apibadmeta": {"type":"api","key":"k3","metadata":{"a":1}},
 "apimetaarr": {"type":"api","key":"k4","metadata":[]},
 "https://wk.example///": {"type":"wellknown","key":"wk1","token":"tok1"},
 "wk2": {"type":"wellknown","key":"wk2"},
 "wkexisting": {"type":"wellknown","key":"wk3","token":"tok3"},
 "existing": {"type":"api","key":"k9"},
 "///": {"type":"wellknown","key":"wk4","token":"tok4"},
 "unknown": {"type":"other","key":"k"},
 "notype": {"key":"k"},
 "scalar": 42,
 "dup": {"type":"api","key":"first","key":"second"}
}|}

let kv_q rows =
  q [ "value" ]
    ("FROM kv WHERE key = " ^ Sqlite_store.sql_text "wellknown:sources")
    rows

let case_import () =
  unit_case "import_missing" (fun () -> fs_data ())
    Migrations.import_legacy_credentials_migration;
  unit_case "import_badjson"
    (fun () -> fs_auth "{not json")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_notobject"
    (fun () -> fs_auth "[1,2]")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_dir"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/auth.json")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_mix"
    (fun () ->
      fs_auth import_auth;
      List.iter
        (fun id -> exists_cred id [])
        [
          "openai"; "github-copilot"; "xai"; "opencode"; "entonly";
          "acconly"; "apikey"; "apinometa"; "https://wk.example"; "dup";
        ];
      exists_cred "wkexisting" [ [ s "id" ] ];
      exists_cred "existing" [ [ s "id" ] ];
      kv_q [ [ s "[\"https://wk.example\", \"pre\", 7, \"pre\"]" ] ])
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_missing"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      kv_q [])
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_badvalue"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      kv_q [ [ s "not json" ] ])
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_nullcell"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      kv_q [ [ n ] ])
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_multirow"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      kv_q [ [ s "[\"a\"]"; s "x" ] ])
    Migrations.import_legacy_credentials_migration;
  unit_case "import_exec_err"
    (fun () ->
      fs_auth
        {|{"a1": {"type":"api","key":"k1"}, "a2": {"type":"api","key":"k2"}}|};
      exists_cred "a1" [];
      exists_cred "a2" [];
      fail_prefix "INSERT INTO credential" "cred boom")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_exists_err"
    (fun () ->
      fs_auth {|{"a1": {"type":"api","key":"k1"}}|};
      q_err [ "id" ]
        ("FROM credential WHERE integration_id = "
        ^ Sqlite_store.sql_text "a1")
        "exists boom")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_exec_err"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      kv_q [];
      fail_prefix "INSERT INTO kv" "kv boom")
    Migrations.import_legacy_credentials_migration;
  unit_case "import_kv_qerr"
    (fun () ->
      fs_auth {|{"wk": {"type":"wellknown","key":"k","token":"t"}}|};
      exists_cred "wk" [];
      q_err [ "value" ]
        ("FROM kv WHERE key = " ^ Sqlite_store.sql_text "wellknown:sources")
        "kv q boom")
    Migrations.import_legacy_credentials_migration

let case_blob_id () =
  run_case "is_blob_id" (fun () -> ()) (fun () ->
      let names =
        [
          blob_id "0123456789ab" "ABCDEFGHIJKLMN";
          blob_id "0123456789AB" "ABCDEFGHIJKLMN";
          blob_id "0123456789ab" "abcdefghijklmn";
          blob_id "0123456789ab" "ABCDEFGHIJKLM";
          blob_id "0123456789ab" "ABCDEFGHIJKLMNO";
          blob_id "0123456789ab" "ABCDEFGHIJKLM-";
          blob_id "0123456789ag" "ABCDEFGHIJKLMN";
          "Blob_0123456789abABCDEFGHIJKLMN";
          "blob_0123456789abABCDEFGHIJKLMN ";
          "";
          "blob_";
        ]
      in
      List.iter
        (fun nm ->
          line
            ("val " ^ esc nm ^ "="
            ^ (if Migrations.is_blob_id nm then "true" else "false")))
        names)

let fs_blob name content mtime =
  Mig_fs.add
    { (Mig_fs.blank ("/data/blobs/" ^ name) 0 content) with mtime }

let case_blob_catalog () =
  unit_case "blob_catalog_mix"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      fs_blob (blob_id "0123456789ab" "ABCDEFGHIJKLMN")
        "\x89PNG\r\n\x1a\n...." 1700000000.25;
      Mig_fs.add
        {
          (Mig_fs.blank
             ("/data/blobs/" ^ blob_id "ffffffffffff" "ZZZZZZZZZZZZZZ")
             0 "\xff\xd8\xff\xe0....")
          with
          mtime = 1700000000.5;
          size_override = 999;
        };
      fs_blob (blob_id "000000000000" "aaaaaaaaaaaaaa") "hello" 0.;
      Mig_fs.add
        {
          (Mig_fs.blank
             ("/data/blobs/" ^ blob_id "111111111111" "bbbbbbbbbbbbbb")
             0 "x")
          with
          stat_err = "EACCES";
        };
      Mig_fs.add
        {
          (Mig_fs.blank
             ("/data/blobs/" ^ blob_id "222222222222" "cccccccccccccc")
             0 "x")
          with
          unreadable = true;
        };
      Mig_fs.add_dir ("/data/blobs/" ^ blob_id "333333333333" "dddddddddddddd");
      Mig_fs.add_file "/data/blobs/notablob" "x";
      Mig_fs.add_file "/data/blobs/blob_short" "x";
      Mig_fs.add_dir "/data/blobs/sub";
      Mig_fs.add_file
        ("/data/blobs/sub/" ^ blob_id "444444444444" "eeeeeeeeeeeeee")
        "x")
    Migrations.blob_catalog;
  unit_case "blob_catalog_nodir" (fun () -> fs_data ())
    Migrations.blob_catalog;
  unit_case "blob_catalog_exec_err"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      fs_blob (blob_id "0123456789ab" "ABCDEFGHIJKLMN") "hello" 1.5;
      fail_prefix "INSERT OR IGNORE INTO blob_v2" "ins boom")
    Migrations.blob_catalog;
  unit_case "blob_catalog_heads"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      let heads =
        [
          "GIF89a....";
          "RIFF\x24\x00\x00\x00WEBP....";
          "RIFF\x24\x00\x00\x00WAVE....";
          "RIFF\x24\x00\x00\x00AVI ....";
          "RIFF\x24\x00\x00\x00XXXX....";
          "%PDF-1.7....";
          "\x00\x00\x00\x18ftypavif\x00\x00\x00\x00....";
          "\x00\x00\x00\x18ftypmp42\x00\x00\x00\x00....";
          "";
          "\x89PN";
          "\x89PNG\r\n\x1a\n" ^ String.make 92 'p';
        ]
      in
      List.iteri
        (fun i content ->
          fs_blob
            (blob_id (Printf.sprintf "%012x" i) "ABCDEFGHIJKLMN")
            content (float_of_int i))
        heads)
    Migrations.blob_catalog

let blob_v2_q rows = q [ "id" ] "FROM blob_v2" rows

let fs_blob_file name content =
  fs_data ();
  Mig_fs.add_dir "/data/blobs";
  Mig_fs.add_file ("/data/blobs/" ^ name) content

let case_blob_hash () =
  unit_case "blob_hash_basic"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add_file "/data/blobs/id1" "abc";
      Mig_fs.add_file "/data/blobs/id3" "";
      blob_v2_q
        [ [ s "id1" ]; [ n ]; [ s "missing" ]; [ s "id3" ]; [ s "zz"; s "yy" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_big"
    (fun () ->
      let big =
        let b = Buffer.create 70000 in
        for _ = 1 to 4375 do Buffer.add_string b "0123456789abcdef" done;
        Buffer.contents b
      in
      fs_blob_file "big" big;
      blob_v2_q [ [ s "big" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_link_exist"
    (fun () ->
      fs_blob_file "id1" "abc";
      Mig_fs.add_file
        "/data/blobs/ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
        "old";
      blob_v2_q [ [ s "id1" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_link_fallback"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add
        {
          (Mig_fs.blank "/data/blobs/id1" 0 "abc") with
          link_err = "EACCES";
        };
      blob_v2_q [ [ s "id1" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_link_fallback_ro"
    (fun () ->
      fs_data ();
      Mig_fs.add { (Mig_fs.blank "/data/blobs" 1 "") with readonly = true };
      Mig_fs.add
        {
          (Mig_fs.blank "/data/blobs/id1" 0 "abc") with
          link_err = "EACCES";
        };
      blob_v2_q [ [ s "id1" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_rename_err"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add
        {
          (Mig_fs.blank "/data/blobs/id1" 0 "abc") with
          link_err = "EACCES";
        };
      Mig_fs.rename_fails :=
        [
          ( "/data/blobs/ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad.id1.part",
            "/data/blobs/ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad",
            "EACCES" );
        ];
      blob_v2_q [ [ s "id1" ] ])
    Migrations.blob_hash;
  unit_case "blob_hash_create_err"
    (fun () ->
      fail_prefix "\n        CREATE TABLE IF NOT EXISTS `__new_blob_v2`"
        "create boom")
    Migrations.blob_hash;
  unit_case "blob_hash_insert_err"
    (fun () ->
      fs_blob_file "id1" "abc";
      blob_v2_q [ [ s "id1" ] ];
      fail_prefix "INSERT INTO __new_blob_v2" "ins boom")
    Migrations.blob_hash;
  unit_case "blob_hash_qerr"
    (fun () -> q_err [ "id" ] "FROM blob_v2" "q boom")
    Migrations.blob_hash;
  unit_case "blob_hash_drop_err"
    (fun () ->
      fs_blob_file "id1" "abc";
      blob_v2_q [ [ s "id1" ] ];
      fail_exact "DROP TABLE `blob_v2`;" "drop boom")
    Migrations.blob_hash

let case_cleanup () =
  unit_case "cleanup_basic"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add_file "/data/blobs/a" "1";
      Mig_fs.add_file "/data/blobs/c" "3";
      blob_v2_q [ [ s "a" ]; [ s "b" ]; [ s "c" ] ])
    Migrations.blob_hash_cleanup;
  unit_case "cleanup_err"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add
        { (Mig_fs.blank "/data/blobs/a" 0 "1") with unlink_err = "EACCES" };
      Mig_fs.add_file "/data/blobs/b" "2";
      blob_v2_q [ [ s "a" ]; [ s "b" ] ])
    Migrations.blob_hash_cleanup;
  unit_case "cleanup_dir"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add_dir "/data/blobs/d";
      blob_v2_q [ [ s "d" ] ])
    Migrations.blob_hash_cleanup;
  unit_case "cleanup_qerr"
    (fun () -> q_err [ "id" ] "FROM blob_v2" "q boom")
    Migrations.blob_hash_cleanup

let draft_q rows =
  q [ "id" ]
    "FROM migration WHERE id IN ('20261210185440_session_asset', \
     '20261211110435_session_asset')"
    rows

let case_session_asset () =
  unit_case "session_asset_nodraft" (fun () -> draft_q [])
    Migrations.session_asset;
  unit_case "session_asset_draft_notimeout"
    (fun () ->
      draft_q [ [ s "x" ] ];
      pragma "automation" [ [ s "id" ] ])
    Migrations.session_asset;
  unit_case "session_asset_draft_timeout"
    (fun () ->
      draft_q [ [ s "x" ] ];
      pragma "automation" [ [ s "timeout" ] ])
    Migrations.session_asset;
  unit_case "session_asset_drop_err"
    (fun () ->
      draft_q [ [ s "x" ] ];
      fail_exact "DROP TABLE IF EXISTS session_asset;" "drop boom")
    Migrations.session_asset;
  unit_case "session_asset_cols_err"
    (fun () ->
      draft_q [ [ s "x" ] ];
      pragma_err "automation" "cols boom")
    Migrations.session_asset;
  unit_case "session_asset_draft_err"
    (fun () ->
      q_err [ "id" ]
        "FROM migration WHERE id IN ('20261210185440_session_asset', \
         '20261211110435_session_asset')"
        "draft boom")
    Migrations.session_asset

let nth_migration i = List.nth Migrations.all i

let case_execute_apply_one () =
  unit_case "execute_stmt" (fun () -> ())
    (fun c -> Migrations.execute c (nth_migration 1));
  unit_case "execute_imp"
    (fun () -> pragma "workspace" [ [ s "name" ] ])
    (fun c -> Migrations.execute c (nth_migration 10));
  unit_case "apply_one_fk" (fun () -> ())
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_fkoff"
    (fun () -> pragma "workspace" [ [ s "name" ] ])
    (fun c -> Migrations.apply_one c (nth_migration 10));
  unit_case "apply_one_stmt_err"
    (fun () ->
      fail_exact "CREATE INDEX `session_workspace_idx` ON `session` (`workspace_id`);"
        "stmt boom")
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_begin_err"
    (fun () -> fail_exact "BEGIN IMMEDIATE;" "begin boom")
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_commit_err"
    (fun () -> fail_exact "COMMIT;" "commit boom")
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_journal_err"
    (fun () -> fail_prefix "INSERT INTO \"migration\"" "journal boom")
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_rollback_err"
    (fun () ->
      fail_exact "CREATE INDEX `session_workspace_idx` ON `session` (`workspace_id`);"
        "stmt boom";
      fail_exact "ROLLBACK;" "rb boom")
    (fun c -> Migrations.apply_one c (nth_migration 4));
  unit_case "apply_one_fkoff_on_err"
    (fun () ->
      pragma "workspace" [ [ s "name" ] ];
      fail_exact "PRAGMA foreign_keys = ON;" "on boom")
    (fun c -> Migrations.apply_one c (nth_migration 10));
  unit_case "apply_one_fkoff_off_err"
    (fun () -> fail_exact "PRAGMA foreign_keys = OFF;" "off boom")
    (fun c -> Migrations.apply_one c (nth_migration 10));
  unit_case "apply_one_fkoff_stmt_err_on_err"
    (fun () ->
      pragma "workspace" [];
      fail_exact "DROP TABLE `workspace`;" "stmt boom";
      fail_exact "PRAGMA foreign_keys = ON;" "on boom")
    (fun c -> Migrations.apply_one c (nth_migration 10));
  unit_case "apply_one_exc"
    (fun () ->
      fs_data ();
      Mig_fs.add { (Mig_fs.blank "/data/blobs" 1 "") with readonly = true };
      Mig_fs.add
        {
          (Mig_fs.blank "/data/blobs/id1" 0 "abc") with
          link_err = "EACCES";
        };
      blob_v2_q [ [ s "id1" ] ])
    (fun c -> Migrations.apply_one c (nth_migration 69))

let case_apply () =
  apply_case "apply_fresh"
    (fun () ->
      completed_seq [ []; [] ];
      has_drizzle [];
      apply_scripts ();
      fs_data ())
    None;
  apply_case "apply_partial"
    (fun () ->
      completed_seq
        [
          [
            [ s "20260127222353_familiar_lady_ursula" ];
            [ s "20260211171708_add_project_commands" ];
            [ s "20260213144116_wakeful_the_professor" ];
            [ s "unknown_id" ];
            [ n ];
            [ s "a"; s "b" ];
          ];
        ];
      apply_scripts ();
      fs_data ())
    None;
  apply_case "apply_seed_named"
    (fun () ->
      completed_seq
        [
          [];
          [
            [ s "20260127222353_familiar_lady_ursula" ];
            [ s "20260211171708_add_project_commands" ];
          ];
        ];
      has_drizzle [ [ s "__drizzle_migrations" ] ];
      pragma "__drizzle_migrations"
        [ [ s "id" ]; [ s "name" ]; [ s "created_at" ] ];
      apply_scripts ();
      fs_data ())
    None;
  apply_case "apply_seed_ts"
    (fun () ->
      completed_seq
        [
          [];
          [
            [ s "20260127222353_familiar_lady_ursula" ];
            [ s "20260410174513_workspace-name" ];
          ];
        ];
      has_drizzle [ [ s "x" ] ];
      pragma "__drizzle_migrations" [ [ s "id" ]; [ s "created_at" ] ];
      q
        [
          "created_at";
          "strftime('%Y%m%d%H%M%S', created_at / 1000, 'unixepoch')";
        ]
        "FROM \"__drizzle_migrations\" WHERE created_at IS NOT NULL"
        [
          [ s "1700000000000"; s "20260127222353" ];
          [ n; s "2026" ];
          [ s "1700000001000"; n ];
          [ s "1700000002000" ];
          [ s "1700000003000"; s "20260211171708"; s "extra" ];
          [ s "1700000004000"; s "20260410174513" ];
        ];
      apply_scripts ();
      fs_data ())
    None;
  apply_case "apply_seed_ts_nomatch"
    (fun () ->
      completed_seq [ [] ];
      has_drizzle [ [ s "x" ] ];
      pragma "__drizzle_migrations" [ [ s "id" ] ];
      q
        [
          "created_at";
          "strftime('%Y%m%d%H%M%S', created_at / 1000, 'unixepoch')";
        ]
        "FROM \"__drizzle_migrations\" WHERE created_at IS NOT NULL"
        [ [ s "1700000000000"; s "19990101000000" ] ])
    None;
  apply_case "apply_seed_ts_fullid"
    (fun () ->
      completed_seq [ [] ];
      has_drizzle [ [ s "x" ] ];
      pragma "__drizzle_migrations" [ [ s "id" ] ];
      q
        [
          "created_at";
          "strftime('%Y%m%d%H%M%S', created_at / 1000, 'unixepoch')";
        ]
        "FROM \"__drizzle_migrations\" WHERE created_at IS NOT NULL"
        [ [ s "1700000000000"; s "20260127222353_familiar_lady_ursula" ] ])
    None;
  apply_case "apply_seed_named_err"
    (fun () ->
      completed_seq [ [] ];
      has_drizzle [ [ s "x" ] ];
      pragma "__drizzle_migrations" [ [ s "name" ] ];
      fail_prefix "INSERT OR IGNORE INTO \"migration\" (id, time_completed) SELECT"
        "seed boom")
    None;
  apply_case "apply_journal_create_err"
    (fun () ->
      fail_exact
        "CREATE TABLE IF NOT EXISTS \"migration\" (id TEXT PRIMARY KEY, time_completed INTEGER NOT NULL);"
        "journal boom")
    None;
  apply_case "apply_completed_err"
    (fun () -> q_err [ "id" ] "FROM \"migration\"" "completed boom")
    None;
  apply_case "apply_seed_qerr"
    (fun () ->
      completed_seq [ [] ];
      q_err [ "name" ]
        "FROM sqlite_master WHERE type = 'table' AND name = \
         '__drizzle_migrations'"
        "seed q boom")
    None;
  apply_case "apply_mid_fail"
    (fun () ->
      completed_seq [ []; [] ];
      has_drizzle [];
      apply_scripts ();
      fs_data ();
      fail_exact "ALTER TABLE `workspace` DROP COLUMN `config`;" "mid boom")
    None

let completed_except skip_id =
  List.filter_map
    (fun id -> if id = skip_id then None else Some [ s id ])
    Migrations.ids

let case_apply_dirs () =
  apply_case "apply_default_dir"
    (fun () ->
      completed_seq [ completed_except "20260805200742_import_legacy_credentials" ];
      fs_auth {|{"a1": {"type":"api","key":"k1"}}|};
      exists_cred "a1" [])
    None;
  apply_case "apply_explicit_dir"
    (fun () ->
      completed_seq [ completed_except "20260805200742_import_legacy_credentials" ];
      Mig_fs.add_dir "/other";
      Mig_fs.add_file "/other/auth.json"
        {|{"a1": {"type":"api","key":"k1"}}|};
      exists_cred "a1" [])
    (Some (root ^ "/other"))

let case_units () =
  run_case "concat_cases" (fun () -> ()) (fun () ->
      let pairs =
        [
          ("", "x"); (".", "x"); ("a/", "x"); ("a", "/x"); ("a", "");
          ("/", "x"); ("a//", "x"); ("", "/x"); ("data", "auth.json");
          ("data/", "blobs");
        ]
      in
      List.iter
        (fun (a, b) ->
          line ("val " ^ esc a ^ "|" ^ esc b ^ "=" ^ esc (Filename.concat a b)))
        pairs);
  run_case "basename_cases" (fun () -> ()) (fun () ->
      List.iter
        (fun p ->
          line ("val " ^ esc p ^ "=" ^ esc (Filename.basename p)))
        [ ""; "/"; "a"; "a/b"; "a/b/"; "/a/b"; "a//b"; "//"; "a/b//"; "."; ".."; "a/." ]);
  run_case "legacy_method_cases" (fun () -> ()) (fun () ->
      List.iter
        (fun id ->
          line ("val " ^ esc id ^ "=" ^ esc (Migrations.legacy_method_id id)))
        [ "openai"; "github-copilot"; "opencode"; "xai"; "OpenAI"; "openai2"; "" ]);
  run_case "strip_slashes_cases" (fun () -> ()) (fun () ->
      List.iter
        (fun v ->
          line ("val " ^ esc v ^ "=" ^ esc (Migrations.strip_trailing_slashes v)))
        [ "a/b/"; "/"; "a"; "///"; "a///b///"; "" ]);
  run_case "sql_text_cases" (fun () -> ()) (fun () ->
      List.iter
        (fun v -> line ("val " ^ esc v ^ "=" ^ esc (Sqlite_store.sql_text v)))
        [ ""; "a"; "a'b"; "\x00\xff"; "2026" ]);
  run_case "completed_ids_filter"
    (fun () ->
      q [ "id" ] "FROM \"migration\""
        [ [ s "a" ]; [ n ]; [ s "b"; s "c" ]; []; [ s "" ] ])
    (fun () ->
      match Migrations.completed_ids (ctx ()) with
      | Ok ids -> List.iter (fun id -> line ("val " ^ esc id)) ids
      | Error e -> print_res (Error e));
  run_case "table_columns_filter"
    (fun () ->
      pragma "t" [ [ s "a" ]; [ n ]; [ s "b"; s "c" ]; []; [ s "" ] ])
    (fun () ->
      match Migrations.table_columns (ctx ()) "t" with
      | Ok cols -> List.iter (fun c -> line ("val " ^ esc c)) cols
      | Error e -> print_res (Error e));
  run_case "exists_row_err"
    (fun () -> q_err [ "1" ] "FROM x" "exists boom")
    (fun () ->
      match Migrations.exists_row (ctx ()) [ "1" ] "FROM x" with
      | Ok b -> line ("val " ^ if b then "true" else "false")
      | Error e -> print_res (Error e));
  unit_case "run_statements_empty" (fun () -> ())
    (fun c -> Migrations.run_statements c []);
  run_case "hash_file_direct"
    (fun () ->
      fs_data ();
      Mig_fs.add_file "/data/f1" "abc";
      Mig_fs.add_dir "/data/d1")
    (fun () ->
      List.iter
        (fun p ->
          let tag =
            try "ok:" ^ Migrations.hash_file (root ^ p)
            with
            | Sys_error _ -> "sys_error"
            | Unix.Unix_error (e, _, _) -> "unix:" ^ Unix.tag_of_error e
          in
          line ("val " ^ esc p ^ "=" ^ esc tag))
        [ "/data/f1"; "/data/missing"; "/data/d1" ]);
  run_case "copy_file_direct"
    (fun () ->
      fs_data ();
      Mig_fs.add_file "/data/f1" "abc";
      Mig_fs.add_dir "/data/d1";
      Mig_fs.add { (Mig_fs.blank "/data/ro" 1 "") with readonly = true })
    (fun () ->
      let attempt from_path to_path =
        let tag =
          try
            Migrations.copy_file (root ^ from_path) (root ^ to_path);
            (* sync the fact table with the real copy *)
            (match Mig_fs.find to_path with
             | Some _ -> ()
             | None ->
                 if Sys.file_exists (root ^ to_path) then
                   Mig_fs.put
                     (Mig_fs.blank to_path 0 (Mig_fs.read_real to_path)));
            "ok"
          with Sys_error _ ->
            (if Sys.file_exists (root ^ to_path)
                && Option.is_none (Mig_fs.find to_path)
             then
               Mig_fs.put
                 (Mig_fs.blank to_path 0 (Mig_fs.read_real to_path)));
            "sys_error"
        in
        line ("val " ^ esc from_path ^ ">" ^ esc to_path ^ "=" ^ tag)
      in
      attempt "/data/f1" "/data/f2";
      attempt "/data/missing" "/data/f3";
      attempt "/data/f1" "/data/ro/f4";
      attempt "/data/d1" "/data/f5");
  run_case "link_once_direct"
    (fun () ->
      fs_data ();
      Mig_fs.add_file "/data/f1" "abc";
      Mig_fs.add_file "/data/f2" "old";
      Mig_fs.add
        { (Mig_fs.blank "/data/f3" 0 "xyz") with link_err = "EACCES" };
      Mig_fs.add
        { (Mig_fs.blank "/data/f5" 0 "xyz") with link_err = "EACCES" };
      Mig_fs.rename_fails := [ ("/data/f6.f5.part", "/data/f6", "EPERM") ])
    (fun () ->
      let attempt from_path to_path =
        let tag =
          try
            Migrations.link_once (root ^ from_path) (root ^ to_path);
            "ok"
          with
          | Sys_error _ -> "sys_error"
          | Unix.Unix_error (e, _, _) -> "unix:" ^ Unix.tag_of_error e
        in
        line ("val " ^ esc from_path ^ ">" ^ esc to_path ^ "=" ^ tag)
      in
      attempt "/data/f1" "/data/f2";
      attempt "/data/f1" "/data/f4";
      attempt "/data/f3" "/data/f4b";
      attempt "/data/f5" "/data/f6");
  run_case "read_file_opt_direct"
    (fun () ->
      fs_data ();
      Mig_fs.add_file "/data/f1" "hello";
      Mig_fs.add_dir "/data/d1";
      Mig_fs.add
        { (Mig_fs.blank "/data/u1" 0 "x") with unreadable = true })
    (fun () ->
      List.iter
        (fun p ->
          let v =
            match Migrations.read_file_opt (root ^ p) with
            | Some c -> "+" ^ esc c
            | None -> "-"
          in
          line ("val " ^ esc p ^ "=" ^ v))
        [ "/data/f1"; "/data/missing"; "/data/d1"; "/data/u1" ]);
  run_case "readdir_direct"
    (fun () ->
      fs_data ();
      Mig_fs.add_dir "/data/blobs";
      Mig_fs.add_file "/data/blobs/a" "1";
      Mig_fs.add_dir "/data/blobs/sub";
      Mig_fs.add_file "/data/blobs/sub/b" "2")
    (fun () ->
      let attempt p =
        let tag =
          try
            let names = Array.to_list (Sys.readdir (root ^ p)) in
            "ok:" ^ String.concat "," (List.map esc names)
          with Sys_error _ -> "sys_error"
        in
        line ("val " ^ esc p ^ "=" ^ tag)
      in
      attempt "/data/blobs";
      attempt "/data/missing";
      attempt "/data/blobs/a")

let () =
  case_registry ();
  case_exec_transform ();
  case_exec_fail ();
  case_workspace_name ();
  case_session_metadata ();
  case_loose ();
  case_import ();
  case_blob_id ();
  case_blob_catalog ();
  case_blob_hash ();
  case_cleanup ();
  case_session_asset ();
  case_execute_apply_one ();
  case_apply ();
  case_apply_dirs ();
  case_units ()
