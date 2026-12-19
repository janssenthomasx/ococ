(* par103: stats/session long tail.
   Original v2.5.1 differential (dual serve, fresh HOME):
   - stats sessions/subagents are row-driven (core/session/stats.ts):
     an empty session and a synthetic-only session count in neither
     bucket; prompts admitted but not yet executed count nowhere.
   - skill.list is location-scoped (handlers/skill.ts): the envelope
     names the requested location and the rows are that location's
     registry, not the serve directory's static seed.
   - plugin ctx.skill.transform registers into the skill registry
     (core/skill.ts Editor: add replaces by id keeping position,
     update of an absent id is a no-op and forces id back, remove
     deletes, missing content lists as "").
   - Session.requireOpen (session/session.ts): prompt/shell/skill/
     compact on a durably closed codemode worker answer 409
     ConflictError "Session is closed and read-only: <id>";
     synthetic stays admissible and archived sessions stay open.
     isStopping is a process-local count (codemode/agents.ts). *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("test_par103: " ^ name)
let get_ok = function Ok value -> value | Error _ -> failwith "expected Ok"
let obj fields = Json.Object fields
let str value = Json.String value

let marker_session id ?(child = id) ?(structured = Json.Bool false)
    ?(closed = true) ?time_archived () =
  Session.create ?time_archived
    ~metadata:
      [
        ( "codemodeAgent",
          obj
            [
              ("childID", str child);
              ("structured", structured);
              ("kind", str "worker");
              ("closed", Json.Bool closed);
            ] );
      ]
    id

let () =
  (* --- requireOpen closed-state model --- *)
  let closed = marker_session "ses_closed" () in
  check "closed worker not open"
    (not (Codemode_agents_wire.require_open closed));
  check "closed worker detected" (Codemode_agents_wire.is_closed_worker closed);
  let open_worker = marker_session "ses_open" ~closed:false () in
  check "open worker open" (Codemode_agents_wire.require_open open_worker);
  (* inherited marker (childID is another session) is no marker *)
  let inherited =
    marker_session "ses_child" ~child:"ses_parent" ()
  in
  check "inherited marker ignored"
    (Codemode_agents_wire.require_open inherited
    && Codemode_agents_wire.marker_of inherited = None);
  (* malformed marker: structured must be boolean *)
  let malformed =
    marker_session "ses_bad" ~structured:(str "no") ()
  in
  check "malformed marker ignored"
    (Codemode_agents_wire.require_open malformed);
  (* archived stays open *)
  let archived =
    Session.create ~time_archived:(Message.now_ms ()) "ses_archived"
  in
  check "archived open" (Codemode_agents_wire.require_open archived);
  (* stopping counts nest *)
  Codemode_agents_wire.mark_stopping "ses_stop";
  Codemode_agents_wire.mark_stopping "ses_stop";
  check "stopping" (Codemode_agents_wire.is_stopping "ses_stop");
  Codemode_agents_wire.unmark_stopping "ses_stop";
  check "stopping nested still" (Codemode_agents_wire.is_stopping "ses_stop");
  Codemode_agents_wire.unmark_stopping "ses_stop";
  check "stopping drained"
    (not (Codemode_agents_wire.is_stopping "ses_stop"));
  Codemode_agents_wire.unmark_stopping "ses_stop";
  check "stopping underflow safe"
    (not (Codemode_agents_wire.is_stopping "ses_stop"));
  let stopping_session = Session.create "ses_stop2" in
  Codemode_agents_wire.mark_stopping "ses_stop2";
  check "stopping not open"
    (not (Codemode_agents_wire.require_open stopping_session));
  Codemode_agents_wire.unmark_stopping "ses_stop2";
  check "stopping cleared open"
    (Codemode_agents_wire.require_open stopping_session);

  (* --- skill transform editor --- *)
  let editor, get_state = Plugin_transform.skill_editor [] in
  editor.skill_add
    (obj [ ("id", str "alpha"); ("name", str "Alpha") ]);
  check "skill content normalized"
    (Plugin_transform.string_field "content"
       (Option.get (editor.skill_get "alpha"))
     = Some "");
  editor.skill_add
    (obj
       [
         ("id", str "beta");
         ("name", str "Beta");
         ("content", str "body");
       ]);
  editor.skill_add
    (obj
       [
         ("id", str "alpha");
         ("name", str "Alpha2");
         ("content", str "new");
       ]);
  check "skill add replaces keeping position"
    (List.map fst (get_state ()) = [ "alpha"; "beta" ]
    && Plugin_transform.string_field "name"
         (Option.get (editor.skill_get "alpha"))
       = Some "Alpha2");
  editor.skill_update "missing" (fun skill -> skill);
  check "skill update absent no-op" (List.length (get_state ()) = 2);
  editor.skill_update "beta" (fun skill ->
      Plugin_transform.set_field "id" (str "hacked") skill
      |> Plugin_transform.set_field "name" (str "Beta2"));
  check "skill update forces id"
    (Plugin_transform.string_field "id"
       (Option.get (editor.skill_get "beta"))
     = Some "beta"
    && Plugin_transform.string_field "name"
         (Option.get (editor.skill_get "beta"))
       = Some "Beta2");
  editor.skill_remove "alpha";
  check "skill removed"
    (editor.skill_get "alpha" = None && List.length (editor.skill_list ()) = 1);
  editor.skill_add (obj [ ("name", str "NoId") ]);
  check "skill add without id ignored" (List.length (get_state ()) = 1);

  (* --- transform registry: snapshot registers, dispose removes --- *)
  let registry = Plugin_transform.create_registry () in
  let dispose =
    Plugin_transform.apply_snapshot registry
      ~report:(fun state cause -> failwith (state ^ ": " ^ cause))
      (obj
         [
           ( "skill",
             obj
               [
                 ( "plugskill",
                   obj
                     [
                       ("id", str "plugskill");
                       ("name", str "Plug");
                       ("description", str "from plugin");
                       ("path", str "skill://plugskill/SKILL.md");
                       ("content", str "plugin body");
                     ] );
               ] );
         ])
  in
  check "transform skill registered"
    (List.mem_assoc "plugskill" (Plugin_transform.registry_skills registry));
  check "seed json carries skill"
    (match Json.find "skill" (Plugin_transform.registry_seed_json registry) with
     | Some (Json.Object fields) -> List.mem_assoc "plugskill" fields
     | _ -> false);
  check "skill.updated published"
    (List.mem "skill.updated" (Plugin_transform.registry_events registry));
  dispose ();
  check "dispose removes transform skill"
    (not
       (List.mem_assoc "plugskill"
          (Plugin_transform.registry_skills registry)));

  (* --- skill.list location rows --- *)
  let state = Server_gap.make_state ~directory:"/proj" () in
  Server_gap.seed state "skill"
    [ obj [ ("id", str "projskill") ] ];
  Server_gap.set_skill_provider state (fun directory ->
      [ obj [ ("id", str ("skill@" ^ directory)) ] ]);
  let request query : Http_server.request =
    {
      Http_server.method_ = "GET";
      path = "/api/skill";
      query;
      headers = [];
      body = "";
    }
  in
  let ids rows =
    List.filter_map (fun row -> Server_gap.string_field row "id") rows
  in
  check "serve directory rows are the seed"
    (ids (Server_gap.skill_rows state (request [])) = [ "projskill" ]);
  check "other location rows from provider"
    (ids
       (Server_gap.skill_rows state
          (request [ ("location[directory]", "/other") ]))
     = [ "skill@/other" ]);
  check "requested directory from query"
    (Server_gap.requested_directory state
       (request [ ("location[directory]", "/other") ])
     = "/other");
  check "requested directory default"
    (Server_gap.requested_directory state (request []) = "/proj");

  (* --- stats empty-session counting (SQL aggregate) --- *)
  let store = get_ok (Sqlite_store.open_store ":memory:") in
  let dir = Filename.temp_file "par103" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  get_ok (Sqlite_store.upsert_project store ~id:"proj103" ~worktree:dir ());
  let location =
    {
      Sqlite_store.project_id = "proj103";
      directory = dir;
      slug = "s103";
      version = "2.5.1";
      workspace_id = None;
      path = None;
    }
  in
  let empty =
    get_ok (Sqlite_store.create_session store ~title:"empty" ~location ())
  in
  let synthetic_only =
    get_ok
      (Sqlite_store.create_session store ~title:"synthetic" ~location ())
  in
  let active =
    get_ok (Sqlite_store.create_session store ~title:"active" ~location ())
  in
  let insert sid id type_ seq created =
    ignore
      (get_ok
         (Sqlite_store.exec store
            (Printf.sprintf
               "INSERT INTO session_message (id, session_id, type, seq, \
                time_created, time_updated, data) VALUES ('%s', '%s', \
                '%s', %d, %d, %d, '{}');"
               id sid type_ seq created created)))
  in
  insert (Session.id synthetic_only) "msg_syn" "synthetic" 0 100;
  insert (Session.id active) "msg_user" "user" 0 100;
  let ids =
    [ Session.id empty; Session.id synthetic_only; Session.id active ]
  in
  (match
     Sqlite_store.stats_main_usage store ~session_ids:ids ~from_ms:0
       ~to_ms:1000
   with
   | None -> failwith "stats main missing"
   | Some main ->
       check "empty and synthetic-only sessions not counted"
         (main.Sqlite_store.main_sessions = 1);
       check "no subagents" (main.main_subagents = 0);
       check "one prompt" (main.main_prompts = 1));
  (* range excluding the only user message counts nothing *)
  (match
     Sqlite_store.stats_main_usage store ~session_ids:ids ~from_ms:200
       ~to_ms:1000
   with
   | None -> failwith "stats main missing (range)"
   | Some main ->
       check "out-of-range session not counted"
         (main.Sqlite_store.main_sessions = 0 && main.main_prompts = 0));
  print_endline "test_par103 ok"
