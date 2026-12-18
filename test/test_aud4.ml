open Ocaml_opencode_lib

let allow _ = Ok ()

let input command =
  { Tool_bash.command; workdir = None; timeout = None; background = None }

let () =
  (* V4: spawn failure must not move the parent process cwd *)
  let before = Sys.getcwd () in
  let raised =
    try
      ignore
        (Tool_bash.execute ~authorize:allow ~cwd:"/tmp"
           ~shell:"/nonexistent/shell"
           { (input "true") with Tool_bash.workdir = Some "/tmp" });
      false
    with Unix.Unix_error (Unix.ENOENT, _, _) -> true
  in
  assert raised;
  assert (Sys.getcwd () = before);
  (* workdir still honoured via child chdir *)
  (match
     Tool_bash.execute ~authorize:allow ~cwd:"/"
       { (input "pwd") with Tool_bash.workdir = Some "/tmp" }
   with
   | Ok output -> assert (String.trim output.Tool_bash.output = "/tmp")
   | Error message -> failwith message);
  assert (Sys.getcwd () = before);
  (* V5: cancelling a background shell kills its whole process
     group, not just the shell *)
  let pid_file = Filename.temp_file "aud4_child_" ".pid" in
  Sys.remove pid_file;
  let command =
    Printf.sprintf "sleep 30 & echo $! > %s; wait" pid_file
  in
  (match
     Tool_bash.execute ~authorize:allow ~cwd:"/tmp"
       ~session_id:"aud4-session"
       { (input command) with Tool_bash.background = Some true }
   with
   | Ok output -> (
       assert (output.Tool_bash.status = Tool_bash.Running);
       let shell_id = Option.get output.Tool_bash.shell_id in
       let rec wait_pid_file tries =
         if Sys.file_exists pid_file then
           int_of_string (String.trim ((let ic = open_in pid_file in let v = really_input_string ic (in_channel_length ic) in close_in ic; v)))
         else if tries = 0 then failwith "child pid file never appeared"
         else begin
           Unix.sleepf 0.05;
           wait_pid_file (tries - 1)
         end
       in
       let child_pid = wait_pid_file 40 in
       (try Unix.kill child_pid 0 with _ -> assert false);
       ignore (Background_jobs.cancel "aud4-session" shell_id);
       Unix.sleepf 0.3;
       let child_dead =
         try
           Unix.kill child_pid 0;
           false
         with Unix.Unix_error (Unix.ESRCH, _, _) -> true
       in
       assert child_dead;
       Sys.remove pid_file)
   | Error message -> failwith message);
  (* V6: upstream general has no subagent deny (only question
     deny); explore does. Keep 1:1. *)
  let agents = Agent.builtins ~home:"/home/tester" () in
  let find id = List.find (fun (a : Agent.info) -> a.id = id) agents in
  let decide agent =
    Permission.evaluate_all
      (Permission.from_rules [ (find agent).permissions ])
      "subagent" [ "*" ]
  in
  assert (decide "general" = Permission.Allow);
  assert (decide "explore" = Permission.Deny);
  print_endline "test_aud4 ok"
