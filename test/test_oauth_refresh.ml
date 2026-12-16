open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let oauth access refresh expires =
  Credential.OAuth
    { method_id = "oauth"; refresh; access; expires; metadata = None }

let access_of = function
  | Credential.OAuth { access; _ } -> access
  | _ -> failwith "not oauth"

let () =
  let now = 1_000_000_000 in
  (* expiring: five-minute margin, expires 0 means no lifetime *)
  check "expiring within margin"
    (Oauth_refresh.expiring ~now_ms:now (oauth "a" "r" (now + 4 * 60_000)));
  check "not expiring beyond margin"
    (not
       (Oauth_refresh.expiring ~now_ms:now (oauth "a" "r" (now + 6 * 60_000))));
  check "no lifetime never expires"
    (not (Oauth_refresh.expiring ~now_ms:now (oauth "a" "r" 0)));
  check "key never expires"
    (not
       (Oauth_refresh.expiring ~now_ms:now
          (Credential.Key { key = "k"; metadata = None })));

  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"test" (oauth "old-access" "old-refresh" 1)
  in
  (* saves the refreshed value *)
  let value = oauth "new-access" "new-refresh" max_int in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok value) ()
   with
  | Ok (Oauth_refresh.Refreshed saved) ->
      check "refreshed value returned" (saved = value)
  | _ -> failwith "refresh should succeed");
  check "refreshed value stored"
    (match Credential.get store entry.id with
    | Some stored -> stored.value = value
    | None -> false);

  (* stale false: stored row returned, refresh not called *)
  let calls = ref 0 in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> false)
       ~refresh:(fun _ ->
         incr calls;
         Ok (oauth "x" "y" 2))
       ()
   with
  | Ok (Oauth_refresh.Already_refreshed current) ->
      check "already refreshed returns stored" (access_of current = "new-access")
  | _ -> failwith "stale false should skip");
  check "refresh not called when not stale" (!calls = 0);

  (* row changed while refresh ran: stored row wins *)
  let replaced = oauth "other-access" "other-refresh" 3 in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ ->
         ignore (Credential.update store entry.id ~value:replaced ());
         Ok (oauth "newer-access" "newer-refresh" 2))
       ()
   with
  | Ok (Oauth_refresh.Discarded_changed latest) ->
      check "changed row wins" (latest = replaced)
  | _ -> failwith "changed row should be kept");
  check "changed row stored"
    (match Credential.get store entry.id with
    | Some stored -> stored.value = replaced
    | None -> false);

  (* missing / non-oauth resolve Gone *)
  (match
     Oauth_refresh.refresh store ~id:"cred_missing" ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> failwith "unreachable") ()
   with
  | Ok Oauth_refresh.Gone -> ()
  | _ -> failwith "missing credential should be Gone");
  let key_entry =
    Credential.create store ~integration_id:"key-int"
      (Credential.Key { key = "k"; metadata = None })
  in
  (match
     Oauth_refresh.refresh store ~id:key_entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> failwith "unreachable") ()
   with
  | Ok Oauth_refresh.Gone -> ()
  | _ -> failwith "key credential should be Gone");

  (* failure propagates, store unchanged, later refresh allowed *)
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Error "token endpoint unavailable") ()
   with
  | Error error ->
      check "failure wording"
        (Oauth_refresh.error_message error = "token endpoint unavailable")
  | Ok _ -> failwith "failure should propagate");
  check "store unchanged after failure"
    (match Credential.get store entry.id with
    | Some stored -> stored.value = replaced
    | None -> false);
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok (oauth "after" "after-r" 9)) ()
   with
  | Ok (Oauth_refresh.Refreshed _) -> ()
  | _ -> failwith "later refresh should be allowed");

  (* re-entrant refresh for same id is refused while one runs *)
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ ->
         match
           Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
             ~refresh:(fun _ -> Ok (oauth "inner" "inner-r" 1)) ()
         with
         | Error _ -> Ok (oauth "outer" "outer-r" 10)
         | Ok _ -> failwith "re-entrant refresh should be refused")
       ()
   with
  | Ok (Oauth_refresh.Refreshed saved) ->
      check "outer refresh wins" (access_of saved = "outer")
  | _ -> failwith "outer refresh should succeed");

  (* empty-token renewal notifies Updated *)
  let notified = ref false in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~on_updated:(fun ~integration_id ~credential_id ->
         check "updated ids"
           (integration_id = "test" && credential_id = entry.id);
         notified := true)
       ~refresh:(fun _ -> Ok (oauth "" "" 0)) ()
   with
  | Ok (Oauth_refresh.Refreshed _) -> ()
  | _ -> failwith "empty renewal should save");
  check "empty renewal notified" !notified;

  (* file lock serializes and cleans up *)
  let lock_dir = Filename.temp_file "oauth-lock" "" in
  Sys.remove lock_dir;
  Unix.mkdir lock_dir 0o700;
  ignore (Credential.update store entry.id ~value:(oauth "a" "r" 1) ());
  (match
     Oauth_refresh.refresh store ~lock_dir ~id:entry.id
       ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok (oauth "locked" "locked-r" 2)) ()
   with
  | Ok (Oauth_refresh.Refreshed _) -> ()
  | _ -> failwith "locked refresh should succeed");
  check "lock file exists"
    (Sys.file_exists
       (Filename.concat lock_dir (Oauth_refresh.lock_filename entry.id)));

  (* token endpoint mock *)
  let current = oauth "old" "refresh-me" 1 in
  let sent = ref None in
  let send request =
    sent := Some request;
    Ok
      ( 200,
        {|{"access_token":"fresh","refresh_token":"fresh-r","expires_in":7200,"scope":"read write"}|} )
  in
  (match
     Oauth_refresh.refresh_via_endpoint ~url:"https://issuer/token"
       ~client_id:"client-1" ~resource:"https://api" ~send ~now_ms:now current
   with
  | Ok (Credential.OAuth { access; refresh; expires; metadata; _ }) ->
      check "endpoint access" (access = "fresh");
      check "endpoint refresh" (refresh = "fresh-r");
      check "endpoint expires" (expires = now + 7200 * 1000);
      check "endpoint scopes metadata" (Option.is_some metadata)
  | _ -> failwith "endpoint refresh should succeed");
  (match !sent with
  | Some request ->
      check "request content type"
        (request.content_type = "application/x-www-form-urlencoded");
      check "request body grant"
        (String.length request.body > 0
        && String.sub request.body 0 22 = "grant_type=refresh_tok");
      check "request body refresh token"
        (let needle = "refresh_token=refresh-me" in
         let rec find i =
           i + String.length needle <= String.length request.body
           && (String.sub request.body i (String.length needle) = needle
              || find (i + 1))
         in
         find 0)
  | None -> failwith "request should be sent");

  (* expires_in defaults to 3600 *)
  (match
     Oauth_refresh.refresh_via_endpoint ~url:"https://issuer/token"
       ~client_id:"c"
       ~send:(fun _ -> Ok (200, {|{"access_token":"a","refresh_token":"r"}|}))
       ~now_ms:now current
   with
  | Ok (Credential.OAuth { expires; _ }) ->
      check "default expires_in" (expires = now + 3600 * 1000)
  | _ -> failwith "default expiry refresh should succeed");

  (* invalid_grant replaced by reconnect message; other failures keep status *)
  (match
     Oauth_refresh.refresh_via_endpoint ~url:"https://issuer/token"
       ~client_id:"c"
       ~rejected_message:"This sign-in has expired or was revoked. Connect again."
       ~send:(fun _ -> Ok (400, {|{"error":"invalid_grant"}|}))
       ~now_ms:now current
   with
  | Error message ->
      check "invalid_grant wording"
        (message = "This sign-in has expired or was revoked. Connect again.")
  | Ok _ -> failwith "invalid_grant should fail");
  (match
     Oauth_refresh.refresh_via_endpoint ~url:"https://issuer/token"
       ~client_id:"c" ~send:(fun _ -> Ok (503, "down")) ~now_ms:now current
   with
  | Error message -> check "status wording" (message = "Request failed: 503")
  | Ok _ -> failwith "503 should fail");

  (* external provider cache: reuse until five minutes before expiry *)
  let fetches = ref 0 in
  let provider =
    Oauth_refresh.external_provider ~method_id:"azure-cli"
      ~fetch:(fun _ ->
        incr fetches;
        Ok
          {
            Oauth_refresh.access = "ext-token";
            expires = now + 60 * 60_000;
          })
  in
  (match Oauth_refresh.external_token provider ~now_ms:now None with
  | Ok token -> check "external token" (token.access = "ext-token")
  | Error _ -> failwith "external fetch should succeed");
  (match Oauth_refresh.external_token provider ~now_ms:(now + 30 * 60_000) None with
  | Ok _ -> ()
  | Error _ -> failwith "cached external token should succeed");
  check "external cache hit" (!fetches = 1);
  (match Oauth_refresh.external_token provider ~now_ms:(now + 56 * 60_000) None with
  | Ok _ -> ()
  | Error _ -> failwith "external refetch should succeed");
  check "external refetch near expiry" (!fetches = 2);
  let failing =
    Oauth_refresh.external_provider ~method_id:"azure-cli"
      ~fetch:(fun _ -> Error "Azure CLI returned an invalid token expiration")
  in
  (match Oauth_refresh.external_token failing ~now_ms:now None with
  | Error error ->
      check "external failure wording"
        (Oauth_refresh.error_message error
        = "Azure CLI returned an invalid token expiration")
  | Ok _ -> failwith "external failure should propagate");

  (* resolve: non-oauth as-is; oauth only when expiring with impl *)
  (match
     Oauth_refresh.resolve store ~id:key_entry.id ~refresh_impl:None ()
   with
  | Ok (Some (Credential.Key { key; _ })) -> check "resolve key" (key = "k")
  | _ -> failwith "resolve key should return stored");
  ignore
    (Credential.update store entry.id
       ~value:(oauth "still-good" "r" (now + 60 * 60_000)) ());
  (match
     Oauth_refresh.resolve store ~id:entry.id
       ~now_ms:(fun () -> now)
       ~refresh_impl:(Some (fun _ -> failwith "should not refresh")) ()
   with
  | Ok (Some value) -> check "resolve fresh oauth" (access_of value = "still-good")
  | _ -> failwith "resolve fresh oauth should return stored");
  ignore (Credential.update store entry.id ~value:(oauth "stale" "r" 1) ());
  (match
     Oauth_refresh.resolve store ~id:entry.id
       ~now_ms:(fun () -> now)
       ~refresh_impl:(Some (fun _ -> Ok (oauth "renewed" "r2" (now + 3600_000))))
       ()
   with
  | Ok (Some value) -> check "resolve renewed oauth" (access_of value = "renewed")
  | _ -> failwith "resolve stale oauth should refresh");
  (match Oauth_refresh.resolve store ~id:"cred_missing" ~refresh_impl:None () with
  | Ok None -> ()
  | _ -> failwith "resolve missing should be None");

  print_endline "test_oauth_refresh ok"
