open Ocaml_opencode_lib

let _assert_eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %s, got %s" name expected actual)

let contains haystack needle =
  let len = String.length needle in
  let rec loop i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || loop (i + 1))
  in
  loop 0

(* --- catalog dateCosts / CompiledSnapshot --- *)

let catalog_json =
  Json.parse_exn
    {|{
  "acme": {
    "id": "acme", "name": "Acme", "env": ["ACME_KEY"],
    "models": {
      "m1": {
        "id": "m1", "type": "chat", "name": "M1",
        "release_date": "2026-01-01",
        "modalities": {"input": ["text"], "output": ["text"]},
        "capabilities": {"tools": {"supported": true},
                         "reasoning": {"supported": false}},
        "limit": {"context": 1000, "output": 100},
        "cost": {
          "text": {
            "input": {"price": 10, "cache": {"read": 1, "write": 2},
              "overrides": [
                {"when": {"context": {"gt": 200000}}, "price": 20,
                 "cache": {"read": 2}},
                {"when": {"service_tier": {"equals": "priority"}},
                 "price": 15}]},
            "output": {"price": 30,
              "overrides": [
                {"when": {"context": {"gt": 200000}}, "price": 40}]}
          },
          "multipliers": [
            {"when": {"date": {"lt": "2027-01-01"}}, "factor": 0.5},
            {"when": {"service_tier": {"equals": "priority"},
                      "date": {"lt": "2027-01-01"}}, "factor": 2},
            {"when": {"service_tier": {"equals": "priority"}}, "factor": 3}
          ]
        },
        "api": {"chat-completions": {
          "base_url": "https://acme.example/v1",
          "sdk": {"aisdk": "@ai-sdk/openai-compatible"}}}
      }
    }
  }
}|}

let model_of catalog =
  match catalog with
  | [ snapshot ] -> (
      match snapshot.Models_catalog.models with
      | [ model ] -> model
      | _ -> failwith "models")
  | _ -> failwith "catalog"

let () =
  (* decodeSnapshot: promotion resolved for today, price stays base,
     context override becomes a tier. *)
  let catalog =
    Models_catalog.decode_catalog ~today:"2026-06-01" catalog_json
  in
  let model = model_of catalog in
  assert (model.promotion = Some (0.5, "2027-01-01"));
  assert (List.length model.cost = 2);
  let tier = List.nth model.cost 1 in
  assert (tier.tier_size = Some 200000);
  assert (tier.input = 20. && tier.output = 40. && tier.cache_read = 2.);
  assert (tier.cache_write = 2.);
  (* after the promotion ends: none *)
  let later =
    model_of (Models_catalog.decode_catalog ~today:"2027-06-01" catalog_json)
  in
  assert (later.promotion = None);
  (* view strips promotions unless asked *)
  assert ((model_of (Models_catalog.view catalog)).promotion = None);
  assert (
    (model_of (Models_catalog.view ~promotions:true catalog)).promotion
    = Some (0.5, "2027-01-01"));
  (* compile: placeholder promotion, cases recorded *)
  let compiled_catalog, date_costs =
    Models_catalog.decode_catalog_for_compile ~today:"2026-06-01"
      catalog_json
  in
  assert ((model_of compiled_catalog).promotion = None);
  assert (List.length date_costs = 1);
  let override = List.hd date_costs in
  assert (override.provider_id = "acme" && override.model_id = "m1");
  assert (List.length override.cases = 2);
  (* apply for a day inside the window and after it *)
  let applied =
    model_of
      (Models_catalog.apply_date_costs ~today:"2026-06-01" compiled_catalog
         date_costs)
  in
  assert (applied.promotion = Some (0.5, "2027-01-01"));
  assert ((List.hd applied.cost).input = 10.);
  let applied_later =
    model_of
      (Models_catalog.apply_date_costs ~today:"2027-06-01" compiled_catalog
         date_costs)
  in
  assert (applied_later.promotion = None);
  (* dateCosts JSON round-trip *)
  let json = Models_catalog.date_costs_to_json date_costs in
  assert (contains (Json.to_string json) "\"providerID\":\"acme\"");
  (match Models_catalog.date_costs_of_json json with
   | Some round -> assert (List.length round = 1)
   | None -> failwith "date_costs round trip");
  (* compiled snapshot JSON shape *)
  let compiled : Models_catalog.compiled_snapshot =
    { base = "AAAA"; date_costs }
  in
  (match
     Models_catalog.compiled_snapshot_of_json
       (Models_catalog.compiled_snapshot_to_json compiled)
   with
   | Some round -> assert (round.base = "AAAA")
   | None -> failwith "compiled round trip");
  (* modeCost: dated tier multiplier collected, fallback placeholder;
     applied case scales; undated fallback after the window *)
  let source_cost =
    Json.find "cost"
      (match Json.find "acme" catalog_json with
       | Some provider -> (
           match Json.find "models" provider with
           | Some models -> (
               match Json.find "m1" models with
               | Some m -> m
               | None -> failwith "m1")
           | None -> failwith "models")
       | None -> failwith "acme")
  in
  let base = Models_catalog.decode_cost source_cost in
  let placeholder, promotion, mode_dc =
    Models_catalog.mode_cost ~collect:true ~today:"2026-06-01"
      ~provider_id:"acme" ~model_id:"m1-priority" ~source_cost ~base
      ~name:"priority" ~service_tier:None ~mode_cost_json:None
  in
  assert (promotion = None);
  (* fallback is the undated multiplier case (3x) *)
  assert ((List.hd placeholder).input = 30.);
  (match mode_dc with
   | Some dc ->
       let applied =
         Models_catalog.apply_date_costs ~today:"2026-06-01"
           [
             {
               Models_catalog.provider =
                 Models_catalog.empty_provider "acme";
               models =
                 [
                   {
                     (Models_catalog.empty_model "acme" "m1-priority") with
                     cost = placeholder;
                   };
                 ];
               environment = [];
             };
           ]
           [ dc ]
       in
       assert ((List.hd (model_of applied).cost).input = 20.);
       let later =
         Models_catalog.apply_date_costs ~today:"2027-06-01"
           [
             {
               Models_catalog.provider =
                 Models_catalog.empty_provider "acme";
               models =
                 [
                   {
                     (Models_catalog.empty_model "acme" "m1-priority") with
                     cost = placeholder;
                   };
                 ];
               environment = [];
             };
           ]
           [ dc ]
       in
       assert ((List.hd (model_of later).cost).input = 30.)
   | None -> failwith "mode date cost");
  (* cache entry carries dateCosts and applies on read *)
  let entry =
    Models_catalog.make_cache_entry ~date_costs ~updated_at:1.
      ~version:"2.5.1" ~digest:None ~etag:None compiled_catalog
  in
  (match
     Models_catalog.catalog_of_cache_entry ~today:"2026-06-01" entry
   with
   | Some catalog ->
       assert ((model_of catalog).promotion = Some (0.5, "2027-01-01"))
   | None -> failwith "cache entry");
  (* Catalog_fetch compile/decode compiled snapshot *)
  (match Catalog_fetch.compile_snapshot (Json.to_string catalog_json) with
   | Some (Catalog_fetch.Compiled { date_costs = dc_json; _ } as bundled) ->
       assert (contains (Json.to_string dc_json) "acme");
       (match Catalog_fetch.decode_bundled bundled with
        | Some catalog -> assert (List.length catalog = 1)
        | None -> failwith "decode compiled bundled")
   | _ -> failwith "compile_snapshot");

  (* --- v1 transformSession --- *)
  let msg id created updated data : V1_migration.source_message =
    {
      id;
      session_id = "ses_1";
      time_created = created;
      time_updated = updated;
      data;
    }
  in
  let part id message_id data : V1_migration.source_part =
    {
      part_id = id;
      message_id;
      part_session_id = "ses_1";
      part_time_created = 0;
      part_time_updated = 0;
      part_data = data;
    }
  in
  let user id created =
    msg id created created
      (Printf.sprintf
         {|{"role":"user","time":{"created":%d},"agent":"build","model":{"providerID":"acme","modelID":"m1"}}|}
         created)
  in
  let assistant id parent created completed =
    msg id created (created + 10)
      (Printf.sprintf
         {|{"role":"assistant","time":{"created":%d%s},"parentID":"%s","modelID":"m1","providerID":"acme","mode":"build","agent":"build","path":{"cwd":"/w","root":"/w"},"cost":0.5,"tokens":{"input":10,"output":5,"reasoning":1,"cache":{"read":2,"write":3}},"finish":"stop"}|}
         created
         (if completed then Printf.sprintf {|,"completed":%d|} (created + 10)
          else "")
         parent)
  in
  let result =
    V1_migration.transform_session
      ~session:{ id = "ses_1"; agent = None; model = None }
      ~messages:
        [
          user "msg_1" 100;
          assistant "msg_2" "msg_1" 200 true;
          msg "msg_bad" 300 300 {|{"role":"user"}|};
        ]
      ~parts:
        [
          part "prt_1" "msg_1"
            {|{"type":"text","text":"hello"}|};
          part "prt_2" "msg_1"
            {|{"type":"text","text":"note","synthetic":true}|};
          part "prt_3" "msg_2" {|{"type":"text","text":"hi there"}|};
          part "prt_4" "msg_2"
            {|{"type":"tool","callID":"c1","tool":"bash","state":{"status":"completed","input":{"command":"ls"},"output":"done","title":"ls","metadata":{},"time":{"start":210,"end":220}}}|};
          part "prt_5" "msg_gone" {|{"type":"text","text":"orphan"}|};
          part "prt_6" "msg_2" {|{"type":"nope"}|};
        ]
  in
  (* user + synthetic + assistant + system notice (bash renamed) *)
  assert (List.length result.messages = 4);
  assert (result.watermark = 3);
  let types = List.map (fun m -> m.V1_migration.type_) result.messages in
  assert (types = [ "user"; "synthetic"; "assistant"; "system" ]);
  let seqs = List.map (fun m -> m.V1_migration.seq) result.messages in
  assert (seqs = [ 0; 1; 2; 3 ]);
  let notice = List.nth result.messages 3 in
  assert (
    contains (Json.to_string notice.data)
      "The `bash` tool is now `shell`");
  assert (result.session.agent = Some "build");
  assert (result.session.cost = 0.5);
  assert (result.session.tokens_input = 10.);
  let reasons = List.map (fun w -> w.V1_migration.reason) result.warnings in
  assert (List.mem "invalid-message" reasons);
  assert (List.mem "orphan-part" reasons);
  assert (List.mem "invalid-part" reasons);
  (* synthetic id shape: 16-char prefix + 14 base62 *)
  let synthetic = List.nth result.messages 1 in
  assert (String.length synthetic.id = 19);
  assert (String.sub synthetic.id 0 5 = "msg_1");

  (* compaction pairing *)
  let compact =
    V1_migration.transform_session
      ~session:{ id = "ses_1"; agent = Some "build"; model = None }
      ~messages:
        [
          user "msg_1" 100;
          assistant "msg_2" "msg_1" 200 true;
          user "msg_3" 300;
          msg "msg_4" 400 410
            {|{"role":"assistant","time":{"created":400,"completed":410},"parentID":"msg_3","modelID":"m1","providerID":"acme","mode":"build","agent":"build","path":{"cwd":"/w","root":"/w"},"summary":true,"cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}}}|};
        ]
      ~parts:
        [
          part "prt_1" "msg_1" {|{"type":"text","text":"first"}|};
          part "prt_2" "msg_2" {|{"type":"text","text":"answer"}|};
          part "prt_3" "msg_3"
            {|{"type":"compaction","auto":true,"tail_start_id":"msg_1"}|};
          part "prt_4" "msg_4" {|{"type":"text","text":"summary text"}|};
        ]
  in
  let ctypes = List.map (fun m -> m.V1_migration.type_) compact.messages in
  assert (ctypes = [ "user"; "assistant"; "compaction" ]);
  let compaction = List.nth compact.messages 2 in
  assert (contains (Json.to_string compaction.data) "summary text");
  assert (contains (Json.to_string compaction.data) "[User]: first");
  assert (contains (Json.to_string compaction.data) "\"reason\":\"auto\"");

  (* --- run/status over a real database --- *)
  let dir = Filename.temp_file "v1mig" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let db_path = Filename.concat dir "opencode.db" in
  let db =
    match Sqlite_store.open_store ~schema:false db_path with
    | Ok db -> db
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  let exec script =
    match Sqlite_store.exec db script with
    | Ok _ -> ()
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  exec
    {|
CREATE TABLE project (id text PRIMARY KEY, worktree text NOT NULL, vcs text,
  name text, icon_url text, icon_url_override text, icon_color text,
  time_created integer NOT NULL, time_updated integer NOT NULL,
  time_initialized integer, time_active integer DEFAULT 0 NOT NULL,
  sandboxes text NOT NULL, commands text);
CREATE TABLE session (id text PRIMARY KEY, project_id text NOT NULL,
  workspace_id text, parent_id text, slug text NOT NULL,
  directory text NOT NULL, path text, title text, version text NOT NULL,
  share_url text, summary_additions integer, summary_deletions integer,
  summary_files integer, summary_diffs text, metadata text,
  cost real DEFAULT 0 NOT NULL, tokens_input integer DEFAULT 0 NOT NULL,
  tokens_output integer DEFAULT 0 NOT NULL,
  tokens_reasoning integer DEFAULT 0 NOT NULL,
  tokens_cache_read integer DEFAULT 0 NOT NULL,
  tokens_cache_write integer DEFAULT 0 NOT NULL, revert text,
  permission text, agent text, model text, time_created integer NOT NULL,
  time_updated integer NOT NULL, time_compacting integer,
  time_archived integer);
CREATE TABLE session_v2 (id text PRIMARY KEY, project_id text NOT NULL,
  workspace_id text, parent_id text, fork_session_id text,
  fork_boundary text, slug text NOT NULL, directory text NOT NULL,
  path text, title text, version text NOT NULL, share_url text,
  summary_additions integer, summary_deletions integer,
  summary_files integer, summary_diffs text, metadata text,
  cost real DEFAULT 0 NOT NULL, tokens_input integer DEFAULT 0 NOT NULL,
  tokens_output integer DEFAULT 0 NOT NULL,
  tokens_reasoning integer DEFAULT 0 NOT NULL,
  tokens_cache_read integer DEFAULT 0 NOT NULL,
  tokens_cache_write integer DEFAULT 0 NOT NULL, revert text,
  permission text, agent text, model text, time_created integer NOT NULL,
  time_updated integer NOT NULL, time_compacting integer,
  time_archived integer, time_suspended integer);
CREATE TABLE message (id text PRIMARY KEY, session_id text NOT NULL,
  time_created integer NOT NULL, time_updated integer NOT NULL,
  data text NOT NULL);
CREATE TABLE part (id text PRIMARY KEY, message_id text NOT NULL,
  session_id text NOT NULL, time_created integer NOT NULL,
  time_updated integer NOT NULL, data text NOT NULL);
CREATE TABLE session_message (id text PRIMARY KEY, session_id text NOT NULL,
  type text NOT NULL, seq integer NOT NULL, time_created integer NOT NULL,
  time_updated integer NOT NULL, data text NOT NULL);
CREATE TABLE kv (key text PRIMARY KEY, value text NOT NULL,
  time_created integer NOT NULL, time_updated integer NOT NULL);
CREATE TABLE event_sequence (aggregate_id text PRIMARY KEY,
  seq integer NOT NULL, owner_id text);
CREATE TABLE event (id text PRIMARY KEY, aggregate_id text NOT NULL,
  seq integer NOT NULL, type text NOT NULL, data text NOT NULL);
INSERT INTO project (id, worktree, time_created, time_updated, sandboxes)
  VALUES ('proj_1', '/w', 1, 1, '[]');
INSERT INTO session (id, project_id, slug, directory, title, version,
  time_created, time_updated)
  VALUES ('ses_1', 'proj_1', 'slug', '/w', 'Title', '1.0', 100, 500);
INSERT INTO session (id, project_id, slug, directory, version,
  time_created, time_updated)
  VALUES ('ses_2', 'missing', 'slug2', 'relative/dir', '1.0', 100, 600);
INSERT INTO event (id, aggregate_id, seq, type, data)
  VALUES ('evt_1', 'ses_1', 0, 'x', '{}');
|};
  let insert_message (m : V1_migration.source_message) =
    exec
      (Printf.sprintf
         "INSERT INTO message VALUES (%s, %s, %d, %d, %s);"
         (Sqlite_store.sql_text m.id)
         (Sqlite_store.sql_text m.session_id)
         m.time_created m.time_updated (Sqlite_store.sql_text m.data))
  in
  insert_message (user "msg_1" 100);
  insert_message (assistant "msg_2" "msg_1" 200 true);
  exec
    (Printf.sprintf "INSERT INTO part VALUES ('prt_1','msg_1','ses_1',100,100,%s);"
       (Sqlite_store.sql_text {|{"type":"text","text":"hello"}|}));
  exec
    (Printf.sprintf "INSERT INTO part VALUES ('prt_2','msg_2','ses_1',200,210,%s);"
       (Sqlite_store.sql_text {|{"type":"text","text":"hi"}|}));
  (* status required before run *)
  (match V1_migration.status db with
   | Ok V1_migration.Required -> ()
   | _ -> failwith "status required");
  let options =
    {
      (V1_migration.default_options ~data_dir:dir) with
      now_ms = (fun () -> 1_000_000);
    }
  in
  (match V1_migration.run db options with
   | Ok V1_migration.Completed -> ()
   | Ok _ -> failwith "run status"
   | Error e -> failwith (Sqlite_store.error_to_string e));
  (match V1_migration.status db with
   | Ok V1_migration.Completed -> ()
   | _ -> failwith "status completed");
  let query columns rest =
    match Sqlite_store.query db columns rest with
    | Ok rows -> rows
    | Error e -> failwith (Sqlite_store.error_to_string e)
  in
  assert (List.length (query [ "id" ] "FROM session_v2") = 2);
  assert (
    List.length
      (query [ "id" ] "FROM session_message WHERE session_id = 'ses_1'")
    = 2);
  (* missing project reassigned to global, relative directory replaced *)
  (match
     query [ "project_id"; "directory" ]
       "FROM session_v2 WHERE id = 'ses_2'"
   with
   | [ [ Some "global"; Some "/" ] ] -> ()
   | rows ->
       failwith
         (Printf.sprintf "ses_2 row: %d rows" (List.length rows)));
  (* event cleared, watermark recorded, state completed *)
  assert (query [ "id" ] "FROM event" = []);
  (match query [ "seq" ] "FROM event_sequence WHERE aggregate_id = 'ses_1'" with
   | [ [ Some "1" ] ] -> ()
   | _ -> failwith "watermark");
  (match query [ "value" ] "FROM kv WHERE key = 'migration.v1-v2'" with
   | [ [ Some value ] ] -> assert (contains value "completed")
   | _ -> failwith "kv state");
  (* rerun is a no-op *)
  (match V1_migration.run db options with
   | Ok V1_migration.Completed -> ()
   | _ -> failwith "rerun");
  Sqlite_store.close db;
  print_endline "test_v1mig ok"
