open Ocaml_opencode_lib

(* Ported unit tests, next core batch: command.test.ts,
   logging.test.ts, npm-config.test.ts, kv.test.ts.
   kv invalid-JSON identity-seed case: seed error itself is covered
   by machine identity tests; here the KV miss + row preservation. *)

let get_ok = function Ok value -> value | Error e -> failwith (Sqlite_store.error_to_string e)

let tmpdir () =
  let dir = Filename.temp_file "ut-core3" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

(* ---------- command.test.ts ---------- *)

let () =
  let command = Command_service.create () in
  let calls = ref [] in
  Command_service.transform command (fun editor ->
      editor.add
        {
          name = "goal";
          description = Some "Manage the session goal";
          execute =
            (fun invocation ->
              calls := invocation :: !calls;
              Ok ());
        });
  assert (
    Command_service.get command "goal"
    = Some { Command_service.name = "goal"; description = Some "Manage the session goal" });
  let invocation : Command_service.invocation =
    {
      session_id = "ses_test";
      prompt_text = "ship it";
      prompt_files = [ "file:///tmp/plan.md" ];
      delivery = "steer";
    }
  in
  assert (Command_service.execute command ~name:"goal" invocation = Ok ());
  assert (!calls = [ invocation ]);
  (* replaces commands with later definitions *)
  let command = Command_service.create () in
  Command_service.transform command (fun editor ->
      editor.add { name = "goal"; description = Some "First"; execute = (fun _ -> Ok ()) };
      editor.add { name = "goal"; description = Some "Second"; execute = (fun _ -> Ok ()) });
  assert (
    Command_service.list command
    = [ { Command_service.name = "goal"; description = Some "Second" } ]);
  (* returns callback error messages without stack traces *)
  let command = Command_service.create () in
  Command_service.transform command (fun editor ->
      editor.add
        {
          name = "fail";
          description = None;
          execute = (fun _ -> Error "command failed");
        });
  (match
     Command_service.execute command ~name:"fail"
       { session_id = "ses_test"; prompt_text = ""; prompt_files = []; delivery = "steer" }
   with
  | Error error ->
      assert (Command_service.error_tag error = "Command.ExecutionError");
      assert (Command_service.error_message error = "command failed")
  | Ok () -> assert false);
  (* not found wording from command.ts *)
  (match Command_service.execute command ~name:"nope" invocation with
  | Error error ->
      assert (Command_service.error_tag error = "Command.NotFoundError");
      assert (Command_service.error_message error = "Command not found: nope")
  | Ok () -> assert false)

(* ---------- logging.test.ts ---------- *)

let () =
  let log = (Global_paths.current ()).log in
  assert (Logging.file ~local:true ~channel:"local" () = Filename.concat log "opencode-local.log");
  assert (Logging.file ~local:false ~channel:"next" () = Filename.concat log "opencode.log")

(* ---------- npm-config.test.ts ---------- *)

let () =
  let dir = tmpdir () in
  write (Filename.concat dir ".npmrc") "@acme:registry=https://npm.acme.test/\n";
  assert (
    List.assoc_opt "@acme:registry" (Npm_config.load dir)
    = Some (Json.String "https://npm.acme.test/"));
  write (Filename.concat dir ".npmrc") "ignore-scripts=true\nomit[]=dev\nomit[]=optional\n";
  let config = Npm_config.load dir in
  assert (List.assoc_opt "ignoreScripts" config = Some (Json.Bool true));
  assert (
    List.assoc_opt "omit" config
    = Some (Json.Array [ Json.String "dev"; Json.String "optional" ]));
  write (Filename.concat dir ".npmrc") "registry=https://registry.example.test/\n";
  assert (Npm_config.registry dir = "https://registry.example.test");
  write (Filename.concat dir ".npmrc") "registry=https://registry.example.test\n";
  assert (Npm_config.registry dir = "https://registry.example.test")

(* ---------- kv.test.ts ---------- *)

let () =
  let db = get_ok (Sqlite_store.open_store ":memory:") in
  (* stores, replaces, and removes JSON values *)
  assert (Kv.get db "wellknown:sources" = None);
  Kv.set db "wellknown:sources" (Json.Array [ Json.String "https://example.com" ]);
  assert (
    Kv.get db "wellknown:sources"
    = Some (Json.Array [ Json.String "https://example.com" ]));
  Kv.set db "wellknown:sources"
    (Json.Array [ Json.String "https://example.com"; Json.String "https://example.org" ]);
  assert (
    Kv.get db "wellknown:sources"
    = Some
        (Json.Array
           [ Json.String "https://example.com"; Json.String "https://example.org" ]));
  Kv.remove db "wellknown:sources";
  Kv.remove db "wellknown:sources";
  assert (Kv.get db "wellknown:sources" = None);
  (* invalid JSON is a miss and the damaged row is preserved *)
  ignore (Sqlite_store.exec db "INSERT INTO kv VALUES ('machine.home-key', '{', 0, 0);");
  assert (Kv.get db "machine.home-key" = None);
  (match Sqlite_store.query db [ "value" ] "FROM kv WHERE key = 'machine.home-key'" with
  | Ok [ [ Some "{" ] ] -> ()
  | _ -> assert false);
  (* advances past a page of invalid JSON *)
  ignore (Sqlite_store.exec db "INSERT INTO kv VALUES ('bad:a', '{', 0, 0);");
  Kv.set db "bad:b" (Json.Bool false);
  let page = Kv.scan db ~prefix:"bad:" ~limit:1. () in
  assert (page.entries = [] && page.next = Some "bad:a");
  let page = Kv.scan db ~prefix:"bad:" ?after:page.next () in
  assert (
    page.entries = [ { Kv.key = "bad:b"; value = Json.Bool false } ]
    && page.next = None);
  (* scans prefixes in deterministic pages *)
  let prefix = "scan:%_:/\xe9\x9b\xaa/" in
  List.iter
    (fun (key, order) ->
      Kv.set db key (Json.Object [ ("order", Json.Number (string_of_int order)) ]))
    [
      (prefix ^ "beta", 2);
      (prefix ^ "alpha", 1);
      (prefix ^ "\xc3\xa9clair", 3);
      ("scan:other", 0);
    ];
  let first = Kv.scan db ~prefix ~limit:2. () in
  assert (
    List.map (fun (e : Kv.entry) -> e.key) first.entries
    = [ prefix ^ "alpha"; prefix ^ "beta" ]);
  assert (first.next = Some (prefix ^ "beta"));
  let second = Kv.scan db ~prefix ?after:first.next ~limit:2. () in
  assert (
    List.map (fun (e : Kv.entry) -> e.key) second.entries
    = [ prefix ^ "\xc3\xa9clair" ]);
  assert ((Kv.scan db ~prefix:(prefix ^ "%_") ()).entries = []);
  (* scans every entry under a prefix across pages *)
  List.iter
    (fun key -> Kv.set db ("scan:all/" ^ key) (Json.Object [ ("key", Json.String key) ]))
    [ "delta"; "alpha"; "charlie"; "bravo" ];
  Kv.set db "scan:elsewhere" (Json.Object [ ("key", Json.String "elsewhere") ]);
  assert (
    List.map (fun (e : Kv.entry) -> e.key) (Kv.scan_all db ~limit:2. "scan:all/")
    = [ "scan:all/alpha"; "scan:all/bravo"; "scan:all/charlie"; "scan:all/delta" ]);
  assert (Kv.scan_all db "scan:none/" = []);
  Kv.set db "" (Json.Object [ ("key", Json.String "root") ]);
  assert (
    List.map (fun (e : Kv.entry) -> e.key) (Kv.scan_all db ~limit:1. "")
    = [
        "";
        "bad:b";
        "scan:%_:/\xe9\x9b\xaa/alpha";
        "scan:%_:/\xe9\x9b\xaa/beta";
        "scan:%_:/\xe9\x9b\xaa/\xc3\xa9clair";
        "scan:all/alpha";
        "scan:all/bravo";
        "scan:all/charlie";
        "scan:all/delta";
        "scan:elsewhere";
        "scan:other";
      ]);
  (* gives a lease up only while it is ours *)
  let lease owner = Kv.Leader_lease.make db ~key:"test:lease" ~owner ~ttl:60_000 in
  let a = lease "a" and b = lease "b" in
  assert (Kv.Leader_lease.claim a 1_000);
  assert (Kv.Leader_lease.claim a 2_000);
  assert (not (Kv.Leader_lease.claim b 2_000));
  assert (Kv.Leader_lease.claim b 62_001);
  Kv.Leader_lease.release a;
  assert (Kv.Leader_lease.claim b 62_002);
  Kv.Leader_lease.release b;
  assert (Kv.Leader_lease.claim a 62_003);
  (* defaults, normalizes, and caps scan limits *)
  let prefix = "scan:limits/" in
  for index = 0 to 1000 do
    let key = Printf.sprintf "%s%04d" prefix index in
    Kv.set db key (Json.String key)
  done;
  let default_page = Kv.scan db ~prefix () in
  assert (List.length default_page.entries = 100);
  assert (default_page.next = Some (prefix ^ "0099"));
  let capped = Kv.scan db ~prefix ~limit:10_000. () in
  assert (List.length capped.entries = 1000);
  assert (capped.next = Some (prefix ^ "0999"));
  assert (List.length (Kv.scan db ~prefix ~limit:2.9 ()).entries = 2);
  assert (List.length (Kv.scan db ~prefix ~limit:0. ()).entries = 1);
  assert (List.length (Kv.scan db ~prefix ~limit:(-10.) ()).entries = 1);
  assert (List.length (Kv.scan db ~prefix ~limit:Float.nan ()).entries = 100);
  Sqlite_store.close db;
  print_endline "test_ut_core3 ok"
