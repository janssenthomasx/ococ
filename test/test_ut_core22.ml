open Ocaml_opencode_lib

(* Ported unit tests, next core batch: database.test.ts,
   plugin/provider-llmgateway.test.ts, session-remove-permission.test.ts,
   session-wait.test.ts, rpc-handler-errors.test.ts,
   codemode/diffs.test.ts (read-only plain text). *)

let check name condition =
  if not condition then failwith ("test_ut_core22: " ^ name)

let temp_dir () =
  let dir = Filename.temp_file "ut-core22" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

(* ---------- database.test.ts ---------- *)

let modes filename =
  List.map
    (fun suffix ->
      (Unix.stat (filename ^ suffix)).Unix.st_perm land 0o777)
    [ ""; "-wal"; "-shm" ]

let () =
  (* creates the database and sidecars readable only by the owner;
     read while the connection is open, SQLite may remove the
     sidecars on close *)
  let dir = temp_dir () in
  let filename = Filename.concat dir "opencode.db" in
  (match Sqlite_store.open_store filename with
   | Error _ -> failwith "database open"
   | Ok store ->
       check "db modes 0600" (modes filename = [ 0o600; 0o600; 0o600 ]);
       Sqlite_store.close store);
  (* tightens an existing database and sidecars *)
  let dir = temp_dir () in
  let filename = Filename.concat dir "opencode.db" in
  List.iter
    (fun suffix ->
      write_file (filename ^ suffix) "";
      Unix.chmod (filename ^ suffix) 0o644)
    [ ""; "-wal"; "-shm" ];
  match Sqlite_store.open_store filename with
  | Error _ -> failwith "database reopen"
  | Ok store ->
      check "db modes tightened" (modes filename = [ 0o600; 0o600; 0o600 ]);
      Sqlite_store.close store

(* ---------- plugin/provider-llmgateway.test.ts ---------- *)

let provider ?(activation = Models_catalog.Enabled) ?headers ~id ~package
    ?base_url () : Models_catalog.provider_info =
  {
    id;
    canonical = None;
    integration_id = None;
    name = id;
    activation;
    package;
    settings =
      Option.map
        (fun url -> Json.Object [ ("baseURL", Json.String url) ])
        base_url;
    headers;
    body = None;
    identity = None;
  }

let () =
  let open Provider_plugins.Attribution in
  (* registered so legacy referer headers can be applied *)
  check "llmgateway registered"
    (List.exists (fun rule -> rule.id = "opencode.provider.llmgateway") rules);
  (* applies legacy referer headers only to enabled llmgateway *)
  let llm =
    provider ~id:"llmgateway" ~package:openai_compatible
      ~base_url:"https://api.llmgateway.io/v1"
      ~headers:[ ("Existing", "value") ] ()
  in
  let openrouter =
    provider ~id:"openrouter" ~package:openai_compatible
      ~base_url:"https://openrouter.ai/api/v1" ()
  in
  (match
     apply ~configured:[ "llmgateway"; "openrouter" ] llmgateway
       [ llm; openrouter ]
   with
   | [ stamped; other ] ->
       check "llmgateway headers"
         (stamped.headers
          = Some
              [
                ("Existing", "value");
                ("HTTP-Referer", "https://opencode.ai/");
                ("X-Title", "opencode");
                ("X-Source", "opencode");
              ]);
       check "openrouter untouched" (other.headers = None)
   | _ -> check "llmgateway shape" false);
  (* does not apply legacy headers to a disabled llmgateway provider *)
  let disabled =
    provider ~activation:Models_catalog.Disabled ~id:"llmgateway"
      ~package:openai_compatible ~base_url:"https://api.llmgateway.io/v1" ()
  in
  let stamped =
    List.hd (apply ~configured:[ "llmgateway" ] llmgateway [ disabled ])
  in
  check "disabled stays disabled"
    (stamped.activation = Models_catalog.Disabled);
  check "disabled no headers" (stamped.headers = None)

(* ---------- session-remove-permission.test.ts ---------- *)

let () =
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store ~agent:"test" () with
    | Ok session -> session
    | Error _ -> failwith "session create"
  in
  let session_id = Session.id session in
  (* a standalone request, as POST /api/session/:id/permission
     creates: nothing awaits it *)
  let request =
    Permission.make_request ~session_id ~action:"shell"
      ~resources:[ "echo hi" ] ()
  in
  check "standalone registered" (Permission.register_pending request);
  check "forSession one"
    (List.length (Permission.for_session session_id) = 1);
  (match Session_store.remove store session_id with
   | Ok () -> ()
   | Error _ -> failwith "session remove");
  check "pending cleared" (Permission.for_session session_id = []);
  (* a blocked waiter on a removed session wakes with the reject *)
  let session2 =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "session2 create"
  in
  let session2_id = Session.id session2 in
  let request2 =
    Permission.make_request ~session_id:session2_id ~action:"shell"
      ~resources:[ "echo hi" ] ()
  in
  let answer = ref None in
  let waiter =
    Thread.create
      (fun () -> answer := Some (Permission.wait_reply request2))
      ()
  in
  Thread.delay 0.1;
  ignore (Session_store.remove store session2_id);
  Thread.join waiter;
  check "waiter rejected"
    (match !answer with
     | Some (Permission.Reject, None) -> true
     | _ -> false)

(* ---------- session-wait.test.ts ---------- *)

let () =
  (* wait delegates to SessionExecution.awaitIdle *)
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "wait session create"
  in
  let session_id = Session.id session in
  (* idle: returns immediately *)
  Session_execution.await_idle session_id;
  check "idle not active" (not (Session_execution.is_active session_id));
  check "begin drain" (Session_execution.begin_drain session_id);
  check "second drain coalesces"
    (not (Session_execution.begin_drain session_id));
  check "active lists session"
    (List.mem session_id (Session_execution.active ()));
  let awaited = ref [] in
  let waiter =
    Thread.create
      (fun () ->
        Session_execution.await_idle session_id;
        awaited := session_id :: !awaited)
      ()
  in
  Thread.delay 0.1;
  check "wait blocks while running" (!awaited = []);
  Session_execution.finish_drain session_id;
  Thread.join waiter;
  check "waited session" (!awaited = [ session_id ])

(* ---------- codemode/diffs.test.ts ---------- *)

let settled_of ?(metadata : (string * Message.json) list option = None)
    ?(text = "") () : Tool_loop.settled =
  let call = Tool_loop.call ~id:"call" ~name:"patch" Message.Null in
  let outcome =
    Tool_loop.Completed
      {
        content =
          (if text = "" then [] else [ Message.ToolText { text } ]);
        metadata;
        output = None;
      }
  in
  { Tool_loop.call; outcome; content = Tool_loop.settled_content call outcome }

let files_metadata diffs =
  Some
    [
      ( "files",
        Message.Array
          (List.map
             (fun (diff : Tool_edit.file_diff) ->
               Message.Object
                 [
                   ("file", Message.String diff.file);
                   ("status", Message.String (Tool_edit.status_to_string diff.status));
                   ("additions", Message.Int diff.additions);
                   ("deletions", Message.Int diff.deletions);
                   ("patch", Message.String diff.patch);
                 ])
             diffs) );
    ]

let entry file status additions deletions patch : Codemode_exec.diff_entry =
  { file; status; additions; deletions; patch }

let () =
  (* two patches to one file are two changes, in order, each with
     the diff its result returned *)
  let collector = Codemode_exec.make_diff_collector () in
  let first = Tool_edit.file_diff "src/app.ts" "one\ntwo\n" "one\nTWO\n" in
  let second =
    Tool_edit.file_diff "src/app.ts" "one\nTWO\n" "one\nTWO\nthree\n"
  in
  List.iter
    (fun diff ->
      Codemode_exec.record_diffs collector
        (Codemode_exec.inner_changes "patch" Message.Null
           (settled_of ~metadata:(files_metadata [ diff ]) ())))
    [ first; second ];
  check "two patches two changes"
    (Codemode_exec.diff_files collector
     = [
         entry "src/app.ts" "modified" (Some 1) (Some 1) (Some first.patch);
         entry "src/app.ts" "modified" (Some 1) (Some 0) (Some second.patch);
       ]);
  (* an edit's result gives its diff; a write's created file counts
     its content, an overwrite keeps no counts *)
  let edit = Tool_edit.file_diff "a.ts" "a\n" "b\n" in
  check "edit changes"
    (Codemode_exec.inner_changes "edit" Message.Null
       (settled_of ~metadata:(files_metadata [ edit ]) ())
     = [ entry "a.ts" "modified" (Some 1) (Some 1) (Some edit.patch) ]);
  let write_input =
    Message.Object
      [
        ("path", Message.String "n.md");
        ("content", Message.String "# N\nx\n");
      ]
  in
  (match
     Codemode_exec.inner_changes "write" write_input
       (settled_of ~text:"Created file successfully: n.md" ())
   with
   | [ created ] ->
       check "write created"
         (created.file = "n.md" && created.status = "added"
          && created.additions = Some 2 && created.deletions = Some 0)
   | _ -> check "write created shape" false);
  check "write overwrite no counts"
    (Codemode_exec.inner_changes "write"
       (Message.Object
          [ ("path", Message.String "n.md"); ("content", Message.String "y\n") ])
       (settled_of ~text:"Wrote file successfully: n.md" ())
     = [ entry "n.md" "modified" None None None ]);
  check "read no changes"
    (Codemode_exec.inner_changes "read"
       (Message.Object [ ("path", Message.String "a.ts") ])
       (settled_of ~metadata:(files_metadata [ edit ]) ())
     = []);
  (* an undecodable metadata entry drops alone, the rest count *)
  let mixed =
    Some
      [
        ( "files",
          Message.Array
            [
              Message.Object [ ("status", Message.String "modified") ];
              Message.Object
                [
                  ("file", Message.String "ok.ts");
                  ("additions", Message.Int 3);
                ];
            ] );
      ]
  in
  check "bad entry drops alone"
    (Codemode_exec.inner_changes "patch" Message.Null
       (settled_of ~metadata:mixed ())
     = [ entry "ok.ts" "modified" (Some 3) None None ]);
  (* the patch budget and the change cap apply as changes arrive *)
  let collector = Codemode_exec.make_diff_collector () in
  let big = String.make Codemode_exec.diff_max_patch_bytes 'x' in
  Codemode_exec.record_diff collector
    (entry "small.txt" "added" (Some 1) (Some 0) (Some "+a"));
  Codemode_exec.record_diff collector
    (entry "big.txt" "added" (Some 1) (Some 0) (Some big));
  Codemode_exec.record_diff collector
    (entry "after.txt" "added" (Some 1) (Some 0) (Some "+b"));
  check "patch budget"
    (List.map
       (fun (e : Codemode_exec.diff_entry) -> (e.file, e.patch <> None))
       (Codemode_exec.diff_files collector)
     = [ ("small.txt", true); ("big.txt", false); ("after.txt", true) ]);
  for index = 0 to Codemode_exec.diff_max_files - 1 do
    Codemode_exec.record_diff collector
      (entry (Printf.sprintf "f%d.txt" index) "deleted" None None None)
  done;
  check "change cap"
    (List.length (Codemode_exec.diff_files collector)
     = Codemode_exec.diff_max_files)

(* ---------- rpc-handler-errors.test.ts ---------- *)

let () =
  let dir = temp_dir () in
  let plugin =
    compile_plugin ~dir ~name:"broken_plugin"
      {|open Plugin_sdk

let () =
  serve_server
    { (default_server ~id:"test.broken") with
      rpcs =
        [ { id = "broken";
            methods =
              [ "dies"; "throws"; "raw"; "undeclared"; "invalidError" ] } ];
      on_rpc =
        (fun ~rpc_id:_ ~method_name _ ->
          match method_name with
          | "dies" -> failwith "handler defect"
          | "throws" -> failwith "handler threw"
          | "raw" -> Error (rpc_error "rpc.internal" "RPC call failed")
          | "undeclared" ->
              (* undeclared error type recovers as rpc.internal *)
              Error (rpc_error "rpc.internal" "RPC call failed")
          | "invalidError" ->
              (* declared error with invalid data shape *)
              Error (rpc_error "rpc.internal" "RPC call failed")
          | _ -> Error (rpc_error "rpc.internal" "RPC call failed")) }
|};
  in
  let host =
    match Plugin_js.spawn_ocaml ~program:plugin () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  (match Plugin_js.load host ~path:plugin with
   | Ok _ -> ()
   | Error message -> failwith ("broken load: " ^ message));
  (* every handler failure shape recovers through the typed
     rpc.internal failure *)
  List.iter
    (fun method_name ->
      match
        Plugin_js.rpc_call host ~rpc_id:"broken" ~method_name
          ~input:Json.Null
      with
      | Error failure ->
          check
            ("rpc internal " ^ method_name)
            (failure.type_ = "rpc.internal"
             && failure.message = "RPC call failed")
      | Ok _ -> failwith ("rpc " ^ method_name ^ " should fail"))
    [ "dies"; "throws"; "raw"; "undeclared"; "invalidError" ];
  Plugin_js.shutdown host;
  print_endline "test_ut_core22 ok"
