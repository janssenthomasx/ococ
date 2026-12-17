(* serve-mode regression: starting the v1 migration beside the
   server must not break waitpid for the rest of the process
   (SIGCHLD must not be ignored), and worktree git capture must
   tolerate an already-reaped child instead of raising ECHILD. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_serve_fix: " ^ name)

let () =
  (* run_capture works normally *)
  let code, stdout, _ =
    Worktree.run_capture ~cwd:"/tmp" [| "git"; "--version" |]
  in
  check "git version exit" (code = 0);
  check "git version output" (String.length stdout > 0);
  (* start_v1_migration double-forks; afterwards waitpid still works *)
  let dir = Filename.temp_file "opencode-serve-fix-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let db_path = Filename.concat dir "opencode.db" in
  let channel = open_out_bin db_path in
  close_out channel;
  Cli_wire.start_v1_migration ~db_path ~data_dir:dir;
  let pid =
    Unix.create_process "true" [| "true" |] Unix.stdin Unix.stdout
      Unix.stderr
  in
  let _, status = Unix.waitpid [] pid in
  check "waitpid after migration" (status = Unix.WEXITED 0);
  let code, _, _ =
    Worktree.run_capture ~cwd:"/tmp" [| "git"; "--version" |]
  in
  check "run_capture after migration" (code = 0);
  (* even if some other subsystem ignores SIGCHLD, run_capture must
     not raise ECHILD *)
  Sys.set_signal Sys.sigchld Sys.Signal_ignore;
  let _code, stdout, _ =
    Worktree.run_capture ~cwd:"/tmp" [| "git"; "--version" |]
  in
  check "run_capture under SIGCHLD ignore" (String.length stdout > 0);
  Sys.set_signal Sys.sigchld Sys.Signal_default;
  print_endline "test_serve_fix ok"
