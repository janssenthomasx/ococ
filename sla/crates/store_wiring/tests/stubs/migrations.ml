(* Mirror stub for lib/migrations.ml: the applyOnly
   decision procedure (journal creation, Drizzle seeding,
   per-migration transactions in apply order) and the
   legacy auth.json credential import, transcribed from
   the real module. Migration bodies are mirror no-ops
   apart from their journal insert (scripted failures via
   Mirror.set_fail_migrations); the schema they would
   build is unobservable past Store_wiring's reopen with
   the full schema. *)

let ( let* ) = Result.bind

type ctx = { db : Sqlite_store.t; data_dir : string }

type migration = { id : string; foreign_keys : bool }

let all =
  [
    { id = "20260127222353_familiar_lady_ursula"; foreign_keys = true };
    { id = "20260211171708_add_project_commands"; foreign_keys = true };
    { id = "20260213144116_wakeful_the_professor"; foreign_keys = true };
    { id = "20260225215848_workspace"; foreign_keys = true };
    { id = "20260227213759_add_session_workspace_id"; foreign_keys = true };
    { id = "20260228203230_blue_harpoon"; foreign_keys = true };
    { id = "20260303231226_add_workspace_fields"; foreign_keys = true };
    { id = "20260309230000_move_org_to_state"; foreign_keys = true };
    { id = "20260312043431_session_message_cursor"; foreign_keys = true };
    { id = "20260323234822_events"; foreign_keys = true };
    { id = "20260410174513_workspace-name"; foreign_keys = false };
    { id = "20260413175956_chief_energizer"; foreign_keys = true };
    { id = "20260423070820_add_icon_url_override"; foreign_keys = true };
    { id = "20260427172553_slow_nightmare"; foreign_keys = true };
    { id = "20260428004200_add_session_path"; foreign_keys = true };
    { id = "20260501142318_next_venus"; foreign_keys = true };
    { id = "20260504145000_add_sync_owner"; foreign_keys = true };
    { id = "20260507164347_add_workspace_time"; foreign_keys = true };
    { id = "20260510033149_session_usage"; foreign_keys = true };
    { id = "20260511000411_data_migration_state"; foreign_keys = true };
    { id = "20260511173437_session-metadata"; foreign_keys = true };
    { id = "20260601010001_normalize_storage_paths"; foreign_keys = true };
    { id = "20260601202201_amazing_prowler"; foreign_keys = true };
    { id = "20260602002951_lowly_union_jack"; foreign_keys = true };
    { id = "20260602182828_add_project_directories"; foreign_keys = true };
    { id = "20260603001617_session_message_projection_indexes"; foreign_keys = true };
    { id = "20260603040000_session_message_projection_order"; foreign_keys = true };
    { id = "20260603141458_session_input_inbox"; foreign_keys = true };
    { id = "20260603160727_jittery_ezekiel_stane"; foreign_keys = true };
    { id = "20260604172448_event_sourced_session_input"; foreign_keys = false };
    { id = "20260605003541_add_session_context_snapshot"; foreign_keys = true };
    { id = "20260605042240_add_context_epoch_agent"; foreign_keys = true };
    { id = "20260611035744_credential"; foreign_keys = true };
    { id = "20260611192811_lush_chimera"; foreign_keys = true };
    { id = "20260612174303_project_dir_strategy"; foreign_keys = false };
    { id = "20260622142730_simplify_session_context_epoch"; foreign_keys = true };
    { id = "20260622170816_reset_v2_session_state"; foreign_keys = true };
    { id = "20260622202450_simplify_session_input"; foreign_keys = true };
    { id = "20260804233008_loose_psylocke"; foreign_keys = true };
    { id = "20260805200742_import_legacy_credentials"; foreign_keys = true };
    { id = "20260808023530_workspace_domain"; foreign_keys = true };
    { id = "20260811161259_execution_claim_attempts"; foreign_keys = true };
    { id = "20260812181746_session_inbox"; foreign_keys = true };
    { id = "20260812213948_worktree"; foreign_keys = true };
    { id = "20260819222447_session_viewed_state"; foreign_keys = true };
    { id = "20260823191254_nullable_workspace_binding"; foreign_keys = false };
    { id = "20260910120000_clear_v1_session_permission"; foreign_keys = true };
    { id = "20260923013825_project_time_active"; foreign_keys = true };
    { id = "20261007190000_azure_cli_external_credential"; foreign_keys = true };
    { id = "20261010180456_project_time_archived"; foreign_keys = true };
    { id = "20261024002554_session_allowance"; foreign_keys = true };
    { id = "20261024175301_drop_session_allowance"; foreign_keys = true };
    { id = "20261025123711_blob"; foreign_keys = true };
    { id = "20261025154125_drop_session_pending"; foreign_keys = true };
    { id = "20261026223005_schedule"; foreign_keys = true };
    { id = "20261029002625_session_part"; foreign_keys = true };
    { id = "20261029073502_session_time_busy"; foreign_keys = true };
    { id = "20261029165540_schedule_checks"; foreign_keys = true };
    { id = "20261030054400_job"; foreign_keys = true };
    { id = "20261116043204_automation"; foreign_keys = true };
    { id = "20261116181958_automation_event_position"; foreign_keys = true };
    { id = "20261116213417_automation_active_index"; foreign_keys = true };
    { id = "20261119211416_machine"; foreign_keys = true };
    { id = "20261120004954_machine-key"; foreign_keys = true };
    { id = "20261123115523_space"; foreign_keys = true };
    { id = "20261125001949_artifact"; foreign_keys = true };
    { id = "20261125002931_artifact-provider"; foreign_keys = true };
    { id = "20261130201611_blob_catalog"; foreign_keys = true };
    { id = "20261201211559_inbox_wake_on_restart"; foreign_keys = true };
    { id = "20261202041631_blob_hash"; foreign_keys = true };
    { id = "20261202051500_blob_hash_cleanup"; foreign_keys = true };
    { id = "20261203211648_session_parent_time_updated"; foreign_keys = true };
    { id = "20261206024613_codemode_repl"; foreign_keys = true };
    { id = "20261206082423_codemode_repl_metadata"; foreign_keys = true };
    { id = "20261209143635_add_env_secret"; foreign_keys = true };
    { id = "20261209191917_session_media_blobs"; foreign_keys = true };
    { id = "20261210063519_automation_timeout"; foreign_keys = true };
    { id = "20261211112203_session_asset"; foreign_keys = true };
  ]

let ids = List.map (fun migration -> migration.id) all

let exec ctx script =
  match Sqlite_store.exec ctx.db script with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let completed_ids ctx =
  let* rows = Sqlite_store.query ctx.db [ "id" ] "FROM \"migration\"" in
  Ok (List.filter_map (function [ Some id ] -> Some id | _ -> None) rows)

(* strftime('%Y%m%d%H%M%S', created_at / 1000, 'unixepoch')
   for a millisecond epoch text, in UTC. *)
let prefix_of_created_at created_at =
  match Int64.of_string_opt created_at with
  | None -> ""
  | Some ms ->
      let secs = Int64.div ms 1000L in
      let days = Int64.div secs 86400L in
      let rem = Int64.rem secs 86400L in
      let hour = Int64.div rem 3600L in
      let minute = Int64.div (Int64.rem rem 3600L) 60L in
      let second = Int64.rem rem 60L in
      (* civil from days (Howard Hinnant's algorithm) *)
      let z = Int64.add days 719468L in
      let era = Int64.div z 146097L in
      let doe = Int64.sub z (Int64.mul era 146097L) in
      let yoe =
        Int64.div
          (Int64.sub
             (Int64.add doe (Int64.div doe 36524L))
             (Int64.add (Int64.div doe 1460L) (Int64.div doe 146096L)))
          365L
      in
      let y = Int64.add yoe (Int64.mul era 400L) in
      let doy =
        Int64.sub doe
          (Int64.add (Int64.mul 365L yoe)
             (Int64.sub (Int64.div yoe 4L) (Int64.div yoe 100L)))
      in
      let mp = Int64.div (Int64.add (Int64.mul 5L doy) 2L) 153L in
      let day =
        Int64.add
          (Int64.sub doy (Int64.div (Int64.add (Int64.mul 153L mp) 2L) 5L))
          1L
      in
      let month = if mp < 10L then Int64.add mp 3L else Int64.sub mp 9L in
      let year = if month <= 2L then Int64.add y 1L else y in
      Printf.sprintf "%04Ld%02Ld%02Ld%02Ld%02Ld%02Ld" year month day hour
        minute second

let seed_from_drizzle ctx =
  match Sqlite_store.Mirror.drizzle ctx.db.Sqlite_store.path with
  | Sqlite_store.No_drizzle -> Ok ()
  | Sqlite_store.Drizzle_names _ ->
      exec ctx
        ("INSERT OR IGNORE INTO \"migration\" (id, time_completed) \
          SELECT name, "
        ^ Int64.to_string (Message.now_ms ())
        ^ " FROM \"__drizzle_migrations\" WHERE name IS NOT NULL;")
  | Sqlite_store.Drizzle_created entries ->
      List.fold_left
        (fun acc created_at ->
          let* () = acc in
          let prefix = prefix_of_created_at created_at in
          match
            List.find_opt
              (fun migration ->
                String.length migration.id > String.length prefix
                && String.sub migration.id 0 (String.length prefix + 1)
                   = prefix ^ "_")
              all
          with
          | None ->
              Error
                (Sqlite_store.Sqlite_error
                   ("Legacy migration timestamp " ^ created_at
                  ^ " does not match any known migration"))
          | Some migration ->
              exec ctx
                ("INSERT OR IGNORE INTO \"migration\" (id, \
                  time_completed) VALUES ("
                ^ Sqlite_store.sql_text migration.id ^ ", "
                ^ Int64.to_string (Message.now_ms ())
                ^ ");"))
        (Ok ()) entries

let execute ctx migration =
  if List.mem migration.id !(ctx.db.Sqlite_store.disk.Sqlite_store.dfail_migrations)
  then
    Error
      (Sqlite_store.Sqlite_error ("migration failed: " ^ migration.id))
  else Ok ()

let apply_one ctx migration =
  let run () =
    let* () = exec ctx "BEGIN IMMEDIATE;" in
    let result =
      let* () = execute ctx migration in
      exec ctx
        ("INSERT INTO \"migration\" (id, time_completed) VALUES ("
        ^ Sqlite_store.sql_text migration.id ^ ", "
        ^ Int64.to_string (Message.now_ms ())
        ^ ");")
    in
    match result with
    | Ok () -> exec ctx "COMMIT;"
    | Error error ->
        ignore (exec ctx "ROLLBACK;");
        Error error
  in
  if migration.foreign_keys then run ()
  else
    let* () = exec ctx "PRAGMA foreign_keys = OFF;" in
    let result = run () in
    let* () = exec ctx "PRAGMA foreign_keys = ON;" in
    result

let apply ?data_dir db =
  let ctx =
    {
      db;
      data_dir =
        Option.value data_dir
          ~default:(Global_paths.current ()).Global_paths.data;
    }
  in
  let* () =
    exec ctx
      "CREATE TABLE IF NOT EXISTS \"migration\" (id TEXT PRIMARY KEY, \
       time_completed INTEGER NOT NULL);"
  in
  let* completed = completed_ids ctx in
  let* completed =
    if completed = [] then
      let* () = seed_from_drizzle ctx in
      completed_ids ctx
    else Ok completed
  in
  List.fold_left
    (fun acc migration ->
      let* applied = acc in
      if List.mem migration.id completed then Ok applied
      else
        let* () = apply_one ctx migration in
        Ok (applied @ [ migration.id ]))
    (Ok []) all

(* --- legacy credential import --- *)

let wellknown_sources_key = "wellknown:sources"

type legacy_value =
  | Legacy_oauth of {
      refresh : string;
      access : string;
      expires : int;
      account_id : string option;
      enterprise_url : string option;
    }
  | Legacy_key of { key : string; metadata : (string * string) list option }
  | Legacy_wellknown of { key : string; token : string }

let legacy_value_of_json = function
  | Json.Object fields -> (
      let string_field name =
        match Json.find name (Json.Object fields) with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      let optional_string_field name =
        match Json.find name (Json.Object fields) with
        | None -> Some None
        | Some (Json.String value) -> Some (Some value)
        | Some _ -> None
      in
      match string_field "type" with
      | Some "oauth" -> (
          match
            ( string_field "refresh",
              string_field "access",
              Json.find "expires" (Json.Object fields),
              optional_string_field "accountId",
              optional_string_field "enterpriseUrl" )
          with
          | ( Some refresh,
              Some access,
              Some expires_json,
              Some account_id,
              Some enterprise_url ) -> (
              match Json.as_int expires_json with
              | Some expires when expires >= 0 ->
                  Some
                    (Legacy_oauth
                       { refresh; access; expires; account_id; enterprise_url })
              | _ -> None)
          | _ -> None)
      | Some "api" -> (
          let metadata =
            match Json.find "metadata" (Json.Object fields) with
            | None -> Some None
            | Some (Json.Object entries) ->
                let rec collect acc = function
                  | [] -> Some (Some (List.rev acc))
                  | (name, Json.String value) :: rest ->
                      collect ((name, value) :: acc) rest
                  | _ -> None
                in
                collect [] entries
            | Some _ -> None
          in
          match (string_field "key", metadata) with
          | Some key, Some metadata -> Some (Legacy_key { key; metadata })
          | _ -> None)
      | Some "wellknown" -> (
          match (string_field "key", string_field "token") with
          | Some key, Some token -> Some (Legacy_wellknown { key; token })
          | _ -> None)
      | _ -> None)
  | _ -> None

let legacy_method_id integration_id =
  if integration_id = "openai" then "chatgpt-browser"
  else if List.mem integration_id [ "github-copilot"; "opencode"; "xai" ]
  then "device"
  else "oauth"

let strip_trailing_slashes s =
  let rec go i = if i > 0 && s.[i - 1] = '/' then go (i - 1) else i in
  String.sub s 0 (go (String.length s))

let import_legacy_credentials ctx filepath =
  match Sqlite_store.Mirror.auth_file ctx.db filepath with
  | None -> Ok ()
  | Some content -> (
      match Json.parse content with
      | Ok (Json.Object entries) ->
          let origins = ref [] in
          let* () =
            List.fold_left
              (fun acc (id, raw) ->
                let* () = acc in
                match legacy_value_of_json raw with
                | None -> Ok ()
                | Some value ->
                    let integration_id = strip_trailing_slashes id in
                    if integration_id = "" then Ok ()
                    else begin
                      (match value with
                       | Legacy_wellknown _ ->
                           origins := integration_id :: !origins
                       | _ -> ());
                      if
                        Sqlite_store.Mirror.cred_exists_integration ctx.db
                          integration_id
                      then Ok ()
                      else
                        let credential : Credential.value =
                          match value with
                          | Legacy_key { key; metadata } ->
                              Credential.Key
                                {
                                  key;
                                  metadata =
                                    Option.map
                                      (List.map (fun (name, value) ->
                                           (name, Json.String value)))
                                      metadata;
                                }
                          | Legacy_wellknown { token; _ } ->
                              Credential.Key { key = token; metadata = None }
                          | Legacy_oauth
                              {
                                refresh;
                                access;
                                expires;
                                account_id;
                                enterprise_url;
                              } ->
                              let metadata =
                                match (account_id, enterprise_url) with
                                | None, None -> None
                                | _ ->
                                    Some
                                      ((match account_id with
                                        | Some id ->
                                            [ ("accountID", Json.String id) ]
                                        | None -> [])
                                      @
                                      match enterprise_url with
                                      | Some url ->
                                          [ ("enterpriseUrl", Json.String url) ]
                                      | None -> [])
                              in
                              Credential.OAuth
                                {
                                  method_id = legacy_method_id integration_id;
                                  refresh;
                                  access;
                                  expires;
                                  metadata;
                                }
                        in
                        let label =
                          match credential with
                          | Credential.OAuth _ -> "OAuth"
                          | _ -> "API key"
                        in
                        Sqlite_store.Mirror.insert_cred_raw ctx.db
                          ~id:(Credential.create_id ())
                          ~integration:integration_id ~label
                          ~value:(Credential.value_to_string credential)
                          ~created:(Message.now_ms ());
                        Ok ()
                    end)
              (Ok ()) entries
          in
          let origins = List.rev !origins in
          if origins = [] then Ok ()
          else
            let current =
              match Sqlite_store.Mirror.kv_get ctx.db wellknown_sources_key with
              | Some value -> (
                  match Json.parse value with
                  | Ok (Json.Array items) ->
                      List.filter_map
                        (function Json.String s -> Some s | _ -> None)
                        items
                  | _ -> [])
              | None -> []
            in
            let merged =
              List.fold_left
                (fun acc item ->
                  if List.mem item acc then acc else acc @ [ item ])
                [] (current @ origins)
            in
            Sqlite_store.Mirror.kv_set ctx.db wellknown_sources_key
              (Json.to_string
                 (Json.Array (List.map (fun s -> Json.String s) merged)));
            Ok ()
      | _ -> Ok ())
