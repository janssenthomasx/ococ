open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let allow _ = Ok ()

let input command =
  { Tool_bash.command; workdir = None; timeout = None; background = None }

let () =
  assert (Tool_bash.name = "shell");
  assert (Tool_bash.id = "opencode.tool.shell");
  assert (Tool_bash.default_timeout_ms = 120_000);
  assert (Tool_bash.max_timeout_ms = 600_000);
  (* permission requests: shell action, subcommand resources, save patterns *)
  let requests =
    Tool_bash.permission_requests ~cwd:"/tmp/project"
      (input "git status && ls -la | head")
  in
  (match requests with
   | [ request ] ->
       assert (request.Tool_bash.action = "shell");
       assert (
         request.resources = [ "git status"; "ls -la"; "head" ]);
       assert (
         request.save = Some [ "git status *"; "ls *"; "head *" ])
   | _ -> assert false);
  (* external workdir asks external_directory first *)
  let requests =
    Tool_bash.permission_requests ~cwd:"/tmp/project"
      {
        (input "ls") with
        Tool_bash.workdir = Some "/etc";
      }
  in
  (match requests with
   | first :: _ -> assert (first.Tool_bash.action = "external_directory")
   | [] -> assert false);
  (* simple command, combined output, exit code *)
  let cwd = Filename.get_temp_dir_name () in
  (match Tool_bash.execute ~authorize:allow ~cwd (input "printf hello; printf err >&2") with
   | Ok output ->
       assert (output.Tool_bash.status = Tool_bash.Completed);
       assert (output.exit_code = Some 0);
       assert (contains output.output "hello");
       assert (contains output.output "err");
       assert (not output.truncated)
   | Error message -> failwith message);
  (* non-zero exit and model notice *)
  (match Tool_bash.execute ~authorize:allow ~cwd (input "exit 3") with
   | Ok output ->
       assert (output.exit_code = Some 3);
       let content = Tool_bash.to_model_content output 120_000 in
       assert (List.mem "(no output)" content);
       assert (List.mem "Exit code: 3" content)
   | Error message -> failwith message);
  (* no output success *)
  (match Tool_bash.execute ~authorize:allow ~cwd (input "true") with
   | Ok output ->
       assert (
         Tool_bash.to_model_content output 120_000
         = [ "(no output, exit code 0)" ])
   | Error message -> failwith message);
  (* workdir honoured and validated *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd
       { (input "pwd") with Tool_bash.workdir = Some "/tmp" }
   with
   | Ok output -> assert (contains output.output "/tmp")
   | Error message -> failwith message);
  (match
     Tool_bash.execute ~authorize:allow ~cwd
       { (input "pwd") with Tool_bash.workdir = Some "/no-such-dir-xyz" }
   with
   | Error message ->
       assert (message = "Working directory does not exist: /no-such-dir-xyz")
   | Ok _ -> assert false);
  (* authorize denial stops execution *)
  (match
     Tool_bash.execute
       ~authorize:(fun _ -> Error "Permission denied: shell")
       ~cwd (input "echo should-not-run")
   with
   | Error message -> assert (message = "Permission denied: shell")
   | Ok _ -> assert false);
  (* foreground timeout moves to background *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd
       { (input "sleep 2") with Tool_bash.timeout = Some 100 }
   with
   | Ok output ->
       assert (output.status = Tool_bash.Running);
       assert (output.exit_code = None);
       assert (contains output.output "moved to the background");
       assert (contains output.output "did not finish within its timeout of 0.1 seconds")
   | Error message -> failwith message);
  (* truncation keeps ends with cut note *)
  let big = String.concat "" (List.init 3000 (fun i -> Printf.sprintf "line %d\n" i)) in
  let text, truncated =
    Tool_bash.truncate_output ~full_output_path:"/tmp/sh_x.out" big
  in
  assert truncated;
  assert (contains text "line 0");
  assert (contains text "line 2999");
  assert (contains text "full output saved to /tmp/sh_x.out");
  print_endline "test_tool_bash ok"
