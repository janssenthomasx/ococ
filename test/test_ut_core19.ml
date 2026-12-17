open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core19: " ^ name)

(* ---------- command.test.ts ---------- *)
let () =
  let service = Command_service.create () in
  let calls = ref [] in
  Command_service.transform service (fun editor ->
      editor.add
        {
          Command_service.name = "goal";
          description = Some "Manage the session goal";
          execute =
            (fun invocation ->
              calls := invocation :: !calls;
              Ok ());
        });
  check "command get"
    (Command_service.get service "goal"
    = Some
        {
          Command_service.name = "goal";
          description = Some "Manage the session goal";
        });
  let invocation =
    {
      Command_service.session_id = "ses_test";
      prompt_text = "ship it";
      prompt_files = [ "file:///tmp/plan.md" ];
      delivery = "steer";
    }
  in
  check "command execute"
    (Command_service.execute service ~name:"goal" invocation = Ok ());
  check "command invocation delivered" (!calls = [ invocation ]);
  (* replaces commands with later definitions *)
  let service = Command_service.create () in
  Command_service.transform service (fun editor ->
      editor.add
        {
          Command_service.name = "goal";
          description = Some "First";
          execute = (fun _ -> Ok ());
        };
      editor.add
        {
          Command_service.name = "goal";
          description = Some "Second";
          execute = (fun _ -> Ok ());
        });
  check "command replace list"
    (Command_service.list service
    = [ { Command_service.name = "goal"; description = Some "Second" } ]);
  (* callback error messages without stack traces *)
  let service = Command_service.create () in
  Command_service.transform service (fun editor ->
      editor.add
        {
          Command_service.name = "fail";
          description = None;
          execute = (fun _ -> Error "command failed");
        });
  (match
     Command_service.execute service ~name:"fail"
       {
         Command_service.session_id = "ses_test";
         prompt_text = "";
         prompt_files = [];
         delivery = "steer";
       }
   with
  | Error error ->
      check "command error tag"
        (Command_service.error_tag error = "Command.ExecutionError");
      check "command error message"
        (Command_service.error_message error = "command failed")
  | Ok () -> failwith "command error expected")

(* ---------- repository.test.ts ---------- *)
let () =
  let reference = Repository.parse_remote "owner/repo" in
  check "repo host" (reference.host = "github.com");
  check "repo path" (reference.path = "owner/repo");
  check "repo segments" (reference.segments = [ "owner"; "repo" ]);
  check "repo name" (reference.repo = "repo");
  check "repo remote" (reference.remote = "https://github.com/owner/repo.git");
  check "repo label" (reference.label = "owner/repo");
  check "repo cache path"
    (Repository.cache_path "/cache" reference ()
    = "/cache/github.com/owner/repo");
  check "repo cache branch"
    (Repository.cache_path "/cache" reference ~branch:"main" ()
    = "/cache/github.com/owner/repo@main");
  check "repo cache branch slash encoded"
    (Repository.cache_path "/cache" reference ~branch:"feature/x" ()
    = "/cache/github.com/owner/repo@feature%2Fx");
  check "repo cache identity"
    (Repository.cache_identity reference = "github.com/owner/repo");
  let gitlab = Repository.parse_remote "gitlab.com/group/repo" in
  check "gitlab host" (gitlab.host = "gitlab.com");
  check "gitlab path" (gitlab.path = "group/repo");
  check "gitlab remote" (gitlab.remote = "https://gitlab.com/group/repo.git");
  check "gitlab label" (gitlab.label = "gitlab.com/group/repo");
  let scp = Repository.parse_remote "git@github.com:owner/repo.git" in
  check "scp host" (scp.host = "github.com");
  check "scp path" (scp.path = "owner/repo");
  check "scp remote" (scp.remote = "git@github.com:owner/repo.git");
  check "scp label" (scp.label = "owner/repo");
  check "port cache path"
    (Repository.cache_path "/cache"
       (Repository.parse_remote "ssh://git@example.com:2222/owner/repo")
       ()
    = "/cache/example.com/2222/owner/repo");
  (* local file repositories distinct from remote *)
  let local_path = Filename.concat (Sys.getcwd ()) "repo.git" in
  let file_ref = Repository.parse ("file://" ^ local_path) in
  (match file_ref with
  | Some reference ->
      check "file host" (reference.host = "file");
      check "file protocol" (reference.protocol = Some "file:");
      check "file label" (reference.label = local_path);
      check "file is_file" (Repository.is_file reference);
      check "file not remote" (not (Repository.is_remote reference))
  | None -> failwith "file reference expected");
  check "parse_remote rejects local"
    (try
       ignore (Repository.parse_remote ("file://" ^ local_path));
       false
     with Repository.Unsupported_local _ -> true);
  (* unsafe references and branches *)
  let invalid input =
    try
      ignore (Repository.parse_remote input);
      false
    with Repository.Invalid_reference _ -> true
  in
  check "invalid not-a-repo" (invalid "not-a-repo");
  check "invalid traversal" (invalid "git@github.com:../../../etc/passwd");
  List.iter
    (fun input -> check ("invalid host segment " ^ input) (invalid input))
    [
      "..:repo";
      "git@..:repo";
      "../owner/repo";
      "ssh://../repo";
      "ssh://..:22/repo";
      "https://%2e%2e/owner/repo";
      ".:repo";
    ];
  Repository.validate_branch "feature/docs.v1";
  let invalid_branch branch =
    try
      Repository.validate_branch branch;
      false
    with Repository.Invalid_branch _ -> true
  in
  check "branch leading dash" (invalid_branch "-bad");
  check "branch double dot" (invalid_branch "bad..branch");
  check "branch space" (invalid_branch "bad branch");
  (* cache identity independent of input spelling *)
  let shorthand = Repository.parse_remote "owner/repo" in
  check "same https spelling"
    (Repository.same shorthand
       (Repository.parse_remote "https://github.com/owner/repo.git"));
  check "same host spelling"
    (Repository.same shorthand (Repository.parse_remote "github.com/owner/repo"))

(* ---------- storage-failure.test.ts (pure mapping) ---------- *)
let () =
  check "storage full"
    (Http_server.storage_failure_message "SQLITE_FULL: database or disk is full"
    = Some "Storage is full");
  check "storage busy extended"
    (Http_server.storage_failure_message "database is locked (517)"
    = Some "Storage is in use by another process");
  check "constraint not storage"
    (Http_server.storage_failure_message "UNIQUE constraint failed: probe.id"
    = None);
  check "missing table not storage"
    (Http_server.storage_failure_message "no such table: missing" = None)

(* ---------- tool-todo.test.ts ---------- *)
let () =
  check "todo absent unless enabled"
    (not (Tool_task.Todo.available ~enabled:false));
  check "todo present when enabled" (Tool_task.Todo.available ~enabled:true);
  let todos =
    [
      { Tool_task.Todo.content = "Write tests"; status = In_progress };
      { Tool_task.Todo.content = "Ship it"; status = Pending };
      { Tool_task.Todo.content = "Read the code"; status = Completed };
      { Tool_task.Todo.content = "Rewrite everything"; status = Cancelled };
    ]
  in
  check "todo summary"
    (Tool_task.Todo.summarize todos
    = "Todos updated: 1/4 completed, 1 in progress, 1 pending, 1 cancelled. \
       In progress: \"Write tests\"")

let () = print_endline "test_ut_core19 ok"
