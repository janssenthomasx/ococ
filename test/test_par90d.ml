(* par90d (security review 2026-12-19, item 4): credential SQLite
   failures must not be swallowed. A failed save/delete/read is an
   explicit error, never a fake success or an empty credential
   list. Original semantics: core/src/credential.ts and
   env-secret.ts orDie on every database error; only a missing
   credential row is a no-op. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par90d: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let get_ok = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let temp_dir () =
  let dir = Filename.temp_file "par90d" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let call state method_ path ?(body = "") () =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf
           "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler:(Server_gap.handler state) request

let secret_value = "par90d-secret-value"

let () =
  (* --- core store: normal round-trip, then every operation
     errors once the credential table is gone --- *)
  let dir = temp_dir () in
  let db = get_ok (Sqlite_store.open_store (Filename.concat dir "opencode.db")) in
  let entry =
    get_ok
      (Sqlite_store.credential_create db ~id:"cred_par90d"
         ~integration_id:"github"
         (Credential.Key { key = secret_value; metadata = None }))
  in
  check "create active" entry.Credential.active;
  check "get round-trip"
    (match get_ok (Sqlite_store.credential_get db "cred_par90d") with
     | Some found -> found.Credential.id = "cred_par90d"
     | None -> false);
  check "missing is Ok None, not an error"
    (get_ok (Sqlite_store.credential_get db "cred_missing") = None);
  ignore (get_ok (Sqlite_store.exec db "DROP TABLE credential;"));
  let expect_error name result =
    match result with
    | Ok _ -> check name false
    | Error error ->
        check (name ^ " error carries no secret")
          (not (contains (Sqlite_store.error_to_string error) secret_value))
  in
  expect_error "get after drop" (Sqlite_store.credential_get db "cred_par90d");
  expect_error "all after drop" (Sqlite_store.credential_all db);
  expect_error "list after drop" (Sqlite_store.credential_list db "github");
  expect_error "active after drop"
    (Sqlite_store.credential_active db "github");
  expect_error "create after drop"
    (Sqlite_store.credential_create db ~integration_id:"github"
       (Credential.Key { key = secret_value; metadata = None }));
  expect_error "update after drop"
    (Sqlite_store.credential_update db "cred_par90d" ~label:"x" ());
  expect_error "activate after drop"
    (Sqlite_store.credential_activate db "cred_par90d");
  expect_error "remove after drop"
    (Sqlite_store.credential_remove db "cred_par90d");
  Sqlite_store.close db;

  (* --- corrupt database file: open fails explicitly --- *)
  let corrupt = Filename.concat dir "corrupt.db" in
  let oc = open_out_bin corrupt in
  output_string oc "this is not a sqlite database at all, really";
  close_out oc;
  check "corrupt open errors"
    (Result.is_error (Sqlite_store.open_store corrupt));

  (* --- server handlers: 500, never 204/200, on DB failure --- *)
  let dir = temp_dir () in
  let db = get_ok (Sqlite_store.open_store (Filename.concat dir "opencode.db")) in
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.attach_db state db;
  Server_gap.set_flags state
    (Json.Object [ ("env_secrets", Json.Bool true) ]);
  let response =
    call state "POST" "/api/credential"
      ~body:
        ("{\"id\":\"cred_par90d\",\"integrationID\":\"github\",\"value\":\
          {\"type\":\"key\",\"key\":\"" ^ secret_value ^ "\"}}")
      ()
  in
  check "credential create 200" (response.status = 200);
  let response = call state "GET" "/api/credential" () in
  check "credential list 200" (response.status = 200);
  check "credential list has row" (contains response.body "cred_par90d");
  let response =
    call state "PUT" "/api/experimental/secret"
      ~body:
        ("{\"name\":\"PAR90D_KEY\",\"value\":\"" ^ secret_value
       ^ "\",\"scope\":\"global\"}")
      ()
  in
  check "secret set 200" (response.status = 200);
  check "secret set hides value" (not (contains response.body secret_value));

  ignore (get_ok (Sqlite_store.exec db "DROP TABLE credential;"));
  let expect_500 name response =
    check (name ^ " is 500") (response.Http_server.status = 500);
    check (name ^ " body carries no secret")
      (not (contains response.body secret_value))
  in
  expect_500 "credential list after drop" (call state "GET" "/api/credential" ());
  expect_500 "credential create after drop"
    (call state "POST" "/api/credential"
       ~body:
         "{\"integrationID\":\"github\",\"value\":{\"type\":\"key\",\
          \"key\":\"x\"}}"
       ());
  expect_500 "credential update after drop"
    (call state "PATCH" "/api/credential/cred_par90d"
       ~body:"{\"label\":\"work\"}" ());
  expect_500 "credential activate after drop"
    (call state "POST" "/api/credential/cred_par90d/activate" ());
  expect_500 "credential remove after drop"
    (call state "DELETE" "/api/credential/cred_par90d" ());

  (* attach over a database whose credential table is gone fails
     loudly instead of serving an empty credential list *)
  let fresh = Server_gap.make_state ~directory:dir () in
  check "attach with broken credential table raises"
    (match Server_gap.attach_db fresh db with
     | () -> false
     | exception Failure message ->
         contains message "failed to load stored credentials");

  ignore (get_ok (Sqlite_store.exec db "DROP TABLE env_secret;"));
  expect_500 "secret list after drop"
    (call state "GET" "/api/experimental/secret" ());
  expect_500 "secret set after drop"
    (call state "PUT" "/api/experimental/secret"
       ~body:"{\"name\":\"OTHER_KEY\",\"value\":\"v\",\"scope\":\"global\"}"
       ());
  expect_500 "secret remove after drop"
    (call state "DELETE" "/api/experimental/secret?name=PAR90D_KEY&scope=global"
       ());
  Sqlite_store.close db;

  (* --- refreshed OAuth credential that cannot be persisted is a
     provider.auth error, not a silent success --- *)
  let now = int_of_float (Unix.gettimeofday () *. 1000.) in
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"opencode"
      (Credential.OAuth
         {
           method_id = "device";
           refresh = "refresh-old";
           access = "access-old";
           expires = now + 60_000;
           metadata = None;
         })
  in
  let env : Oauth_exec.env =
    {
      transport =
        (fun _ ->
          Ok
            {
              Oauth_exec.status = 200;
              headers = [];
              body =
                "{\"access_token\":\"access-new\",\"refresh_token\":\
                 \"refresh-new\",\"expires_in\":3600}";
            });
      user_agent = "opencode/latest/2.5.1/cli";
      now_ms = (fun () -> now);
      sleep_ms = (fun _ -> ());
      getenv = (fun _ -> None);
      save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
      storage_get = (fun _ -> None);
      storage_set = (fun _ _ -> ());
      active_credential = (fun _ -> None);
      command_of = (fun ~integration_id:_ ~method_id:_ -> None);
      litellm_base_url = None;
    }
  in
  let config =
    Runner_provider.create ~catalog:[] ~credentials:store ~oauth_env:env
      ~persist_credential:(fun _ _ -> Error "disk full (simulated)")
      ()
  in
  (match Runner_provider.resolved_credential_value config entry with
   | Ok _ -> check "persist failure errors" false
   | Error error ->
       let text = error.Session_runner.error.Message.message in
       check "persist failure named"
         (contains text "failed to save refreshed credential");
       check "persist failure carries no token"
         (not (contains text "access-new") && not (contains text "refresh-new")))
