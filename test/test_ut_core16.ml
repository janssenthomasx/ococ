open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core16: " ^ name)

(* ---------- logging.test.ts ---------- *)
let () =
  let log = (Global_paths.current ()).log in
  check "logging local file"
    (Logging.file ~local:true ~channel:"local" ()
     = Filename.concat log "opencode-local.log");
  check "logging non-local file"
    (Logging.file ~local:false ~channel:"next" ()
     = Filename.concat log "opencode.log")

(* ---------- util/fs-util.test.ts ---------- *)
let () =
  let failure tag code method_ path : Fs_util.failure =
    { tag; code = Some code; method_; path }
  in
  List.iter
    (fun (tag, code) ->
      let denied method_ path =
        Fs_util.Failed (failure tag code method_ path)
      in
      check ("fs resolve denied " ^ code)
        (Fs_util.resolve ~real_path:(denied "realPath") "/denied/.agents"
         = "/denied/.agents");
      check ("fs read safe denied " ^ code)
        (Fs_util.read_file_string_safe ~read_file:(denied "readFile")
           "/denied/AGENTS.md"
         = None))
    [ ("PermissionDenied", "EACCES"); ("Unknown", "EPERM") ];
  let fatal =
    try
      ignore
        (Fs_util.resolve
           ~real_path:(fun path ->
             Fs_util.Failed (failure "Unknown" "EIO" "realPath" path))
           "/broken");
      false
    with Failure _ -> true
  in
  check "fs resolve other failure fatal" fatal

(* ---------- util/which.test.ts ---------- *)
let () =
  check "which missing"
    (Which_util.which "opencode-missing-command-for-test" = None);
  let dir = Filename.temp_file "ut-core16-which" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let a = Filename.concat dir "a" and b = Filename.concat dir "b" in
  Unix.mkdir a 0o755;
  Unix.mkdir b 0o755;
  let cmd directory name exec =
    let file = Filename.concat directory name in
    let oc = open_out file in
    output_string oc "#!/bin/sh\n";
    close_out oc;
    Unix.chmod file (if exec then 0o755 else 0o644);
    file
  in
  let first = cmd a "dupe" true in
  ignore (cmd b "dupe" true);
  check "which first PATH match"
    (Which_util.which ~env:[ ("PATH", a ^ ":" ^ b) ] "dupe" = Some first);
  ignore (cmd a "noexec" false);
  check "which non-executable null"
    (Which_util.which ~env:[ ("PATH", a) ] "noexec" = None)

(* ---------- util/git-executable.test.ts ---------- *)
let () =
  check "git win32 absolute"
    (Git_executable.resolve_git_executable "win32" (Some "bin/git.exe")
     = Filename.concat (Sys.getcwd ()) "bin/git.exe");
  let calls = ref 0 in
  check "git darwin non-shim"
    (Git_executable.resolve_git_executable
       ~developer_dirs:[ "/Library/Developer/CommandLineTools" ]
       ~exists:(fun _ ->
         incr calls;
         true)
       "darwin" (Some "/opt/homebrew/bin/git")
     = "/opt/homebrew/bin/git"
    && !calls = 0);
  check "git darwin shim resolves"
    (Git_executable.resolve_git_executable
       ~developer_dirs:
         [ "/Applications/Xcode.app/Contents/Developer";
           "/Library/Developer/CommandLineTools" ]
       ~exists:(fun file ->
         file = "/Library/Developer/CommandLineTools/usr/bin/git")
       "darwin" (Some "/usr/bin/git")
     = "/Library/Developer/CommandLineTools/usr/bin/git");
  List.iter
    (fun (dirs, exists, resolved) ->
      check "git darwin fallback"
        (Git_executable.resolve_git_executable ~developer_dirs:dirs ~exists
           "darwin" resolved
         = "git"))
    [
      ( [ "/Applications/Xcode.app/Contents/Developer";
          "/Library/Developer/CommandLineTools" ],
        (fun _ -> false),
        Some "/usr/bin/git" );
      ([ "relative/dir" ], (fun _ -> true), Some "/usr/bin/git");
      ([ "/" ], (fun _ -> true), Some "/usr/bin/git");
      ([ "/Library/Developer/CommandLineTools" ], (fun _ -> true), None);
    ];
  check "git developer dirs custom"
    (Git_executable.darwin_developer_dirs ~developer_dir:"/Custom/Developer"
       ~read_link:(fun _ -> Some "/Library/Developer/CommandLineTools") ()
     = [ "/Custom/Developer" ]);
  check "git developer dirs selected"
    (Git_executable.darwin_developer_dirs ~developer_dir:""
       ~read_link:(fun _ ->
         Some "/Applications/Xcode-beta.app/Contents/Developer") ()
     = [ "/Applications/Xcode-beta.app/Contents/Developer";
         "/Applications/Xcode.app/Contents/Developer";
         "/Library/Developer/CommandLineTools" ]);
  check "git developer dirs default"
    (Git_executable.darwin_developer_dirs ~developer_dir:""
       ~read_link:(fun _ -> None) ()
     = [ "/Applications/Xcode.app/Contents/Developer";
         "/Library/Developer/CommandLineTools" ]);
  check "git linux lookup"
    (Git_executable.resolve_git_executable "linux" (Some "/usr/bin/git")
     = "git");
  check "git win32 unresolved"
    (Git_executable.resolve_git_executable "win32" None = "git")

(* ---------- kv.test.ts ---------- *)
let () =
  let dir = Filename.temp_file "ut-core16-kv" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
  | Error _ -> failwith "test_ut_core16: kv open"
  | Ok db ->
      check "kv miss" (Kv.get db "wellknown:sources" = None);
      Kv.set db "wellknown:sources"
        (Json.Array [ Json.String "https://example.com" ]);
      check "kv get"
        (Kv.get db "wellknown:sources"
         = Some (Json.Array [ Json.String "https://example.com" ]));
      Kv.set db "wellknown:sources"
        (Json.Array
           [ Json.String "https://example.com";
             Json.String "https://example.org" ]);
      Kv.remove db "wellknown:sources";
      Kv.remove db "wellknown:sources";
      check "kv removed" (Kv.get db "wellknown:sources" = None);
      ignore
        (Sqlite_store.exec db
           "INSERT INTO kv VALUES ('machine.home-key', '{', 0, 0);");
      check "kv invalid json miss" (Kv.get db "machine.home-key" = None);
      ignore
        (Sqlite_store.exec db "INSERT INTO kv VALUES ('bad:a', '{', 0, 0);");
      Kv.set db "bad:b" (Json.Bool false);
      let page = Kv.scan db ~prefix:"bad:" ~limit:1. () in
      check "kv scan invalid page"
        (page.entries = [] && page.next = Some "bad:a");
      let page2 = Kv.scan db ~prefix:"bad:" ?after:page.next () in
      check "kv scan after invalid"
        (page2.entries = [ { Kv.key = "bad:b"; value = Json.Bool false } ]
        && page2.next = None);
      let prefix = "scan:%_:/\xe9\x9b\xaa/" in
      List.iter
        (fun (key, order) ->
          Kv.set db key
            (Json.Object [ ("order", Json.Number (string_of_int order)) ]))
        [ (prefix ^ "beta", 2); (prefix ^ "alpha", 1);
          (prefix ^ "\xc3\xa9clair", 3); ("scan:other", 0) ];
      let first = Kv.scan db ~prefix ~limit:2. () in
      check "kv scan prefix page"
        (List.map (fun (e : Kv.entry) -> e.key) first.entries
         = [ prefix ^ "alpha"; prefix ^ "beta" ]
        && first.next = Some (prefix ^ "beta"));
      let second = Kv.scan db ~prefix ?after:first.next ~limit:2. () in
      check "kv scan prefix rest"
        (List.map (fun (e : Kv.entry) -> e.key) second.entries
         = [ prefix ^ "\xc3\xa9clair" ]);
      check "kv scan literal percent"
        ((Kv.scan db ~prefix:(prefix ^ "%_") ()).entries = []);
      (* lease: gives up only while it is ours *)
      let lease owner =
        Kv.Leader_lease.make db ~key:"test:lease" ~owner ~ttl:60_000
      in
      let a = lease "a" and b = lease "b" in
      check "lease a claim" (Kv.Leader_lease.claim a 1_000);
      check "lease a reclaim" (Kv.Leader_lease.claim a 2_000);
      check "lease b blocked" (not (Kv.Leader_lease.claim b 2_000));
      check "lease b after ttl" (Kv.Leader_lease.claim b 62_001);
      Kv.Leader_lease.release a;
      check "lease b survives a release" (Kv.Leader_lease.claim b 62_002);
      Kv.Leader_lease.release b;
      check "lease a after b release" (Kv.Leader_lease.claim a 62_003)

(* ---------- flag.test.ts: Flag.enabled service ---------- *)
let () =
  let document fields =
    Config_load.Document
      {
        path = None;
        info =
          {
            Config.empty with
            extra = [ ("experimental", Json.Object fields) ];
          };
      }
  in
  let entries = ref [ document [ ("artifacts", Json.Bool true) ] ] in
  let notify = ref (fun () -> ()) in
  let flags =
    Flag_service.make
      ~entries:(fun () -> !entries)
      ~channel:"latest"
      ~getenv:(function "OPENCODE_FLAGS" -> Some "media_blob" | _ -> None)
      ~subscribe_updated:(fun callback -> notify := callback)
      ()
  in
  let changes = ref [] in
  Flag_service.on_changes flags (fun keys -> changes := keys :: !changes);
  check "flag current artifacts"
    (List.assoc "artifacts" (Flag_service.current flags)).enabled;
  entries :=
    [ document
        [ ("artifacts", Json.Bool true);
          ("full_codemode", Json.Bool false);
          ("subagent_depth", Json.Number "2") ] ];
  !notify ();
  check "flag no flip no publish" (!changes = []);
  check "flag source refreshed"
    (let state = List.assoc "full_codemode" (Flag_service.current flags) in
     (not state.enabled) && state.source = "config");
  entries :=
    [ document
        [ ("artifacts", Json.Bool false); ("full_codemode", Json.Bool true) ] ];
  !notify ();
  check "flag flips batched"
    (match !changes with
     | [ keys ] ->
         List.sort compare keys = [ "artifacts"; "full_codemode" ]
     | _ -> false);
  !notify ();
  check "flag repeat no publish" (List.length !changes = 1);
  check "flag enabled reads env"
    (Flag_service.enabled flags "media_blob"
    && not (Flag_service.enabled flags "artifacts")
    && Flag_service.enabled flags "full_codemode")

let () = print_endline "test_ut_core16 ok"
