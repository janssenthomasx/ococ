open Ocaml_opencode_lib

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec go i = i + m <= n && (String.sub text i m = needle || go (i + 1)) in
  m = 0 || go 0

let authorize _ = Ok ()

let shell_input command ?timeout ?background () : Tool_bash.input =
  { command; workdir = None; timeout; background }

let () =
  (* signal names: OCaml Sys codes, not OS numbers *)
  assert (Tool_bash.signal_name Sys.sigterm = "SIGTERM");
  assert (Tool_bash.signal_name Sys.sigkill = "SIGKILL");
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp"
       (shell_input "kill -TERM $$" ())
   with
   | Ok output ->
       assert (output.signal = Some "SIGTERM");
       let content = Tool_bash.to_model_content output 120000 in
       assert (List.exists (fun t -> contains t "Exit code: 143 (SIGTERM)") content)
   | Error message -> failwith message);
  (* foreground cancel kills the group and settles interrupted *)
  let started = Unix.gettimeofday () in
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp"
       ~cancelled:(fun () -> Unix.gettimeofday () -. started > 0.2)
       (shell_input "echo hi; sleep 30" ())
   with
   | Error message ->
       assert (contains message "Command interrupted by the user (shell ID:");
       assert (contains message "hi");
       assert (Unix.gettimeofday () -. started < 5.0)
   | Ok _ -> failwith "cancelled shell completed");
  (* cancel before start *)
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~cancelled:(fun () -> true)
       (shell_input "echo hi" ())
   with
   | Error message ->
       assert (message = "Command interrupted by the user before it started.")
   | Ok _ -> failwith "pre-cancelled shell ran");
  (* background explicit timeout stops the command; job completed
     with timeout notice *)
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~session_id:"ses_par46"
       (shell_input "echo bg; sleep 30" ~timeout:300 ~background:true ())
   with
   | Ok output ->
       assert (output.status = Tool_bash.Running);
       let id = Option.get output.shell_id in
       let deadline = Unix.gettimeofday () +. 5.0 in
       let rec wait () =
         match Background_jobs.find "ses_par46" id with
         | Some job when job.Background_jobs.status <> Background_jobs.Running ->
             job
         | _ ->
             assert (Unix.gettimeofday () < deadline);
             Unix.sleepf 0.05;
             wait ()
       in
       let job = wait () in
       assert (job.status = Background_jobs.Completed);
       assert (contains job.body "Command timed out after 0.3 seconds");
       assert (contains job.body "bg")
   | Error message -> failwith message);
  (* background non-zero exit: completed + Exit code notice *)
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~session_id:"ses_par46"
       (shell_input "echo out; exit 3" ~background:true ())
   with
   | Ok output ->
       let id = Option.get output.shell_id in
       let deadline = Unix.gettimeofday () +. 5.0 in
       let rec wait () =
         match Background_jobs.find "ses_par46" id with
         | Some job when job.Background_jobs.status <> Background_jobs.Running ->
             job
         | _ ->
             assert (Unix.gettimeofday () < deadline);
             Unix.sleepf 0.05;
             wait ()
       in
       let job = wait () in
       assert (job.status = Background_jobs.Completed);
       assert (contains job.body "Exit code: 3")
   | Error message -> failwith message);
  (* cert failure phrases from sqrequest are not retryable *)
  assert (
    not
      (Provider_transport.retryable_of ~problem:"network" ~status:None
         ~headers:[] ~message:"certificate chain verification failed (X509_V_ERR 21)"
         ~code:None));
  assert (
    not
      (Provider_transport.retryable_of ~problem:"network" ~status:None
         ~headers:[] ~message:"certificate does not match host example.com"
         ~code:None));
  (* subagent permission three states raise the tool-loop tunnels *)
  let policy effect =
    Permission.from_rules
      [ [ { Permission.action = "subagent"; resource = "*"; effect } ] ]
  in
  let request : Tool_task.permission_request =
    { action = "subagent"; resources = [ "explore" ]; save = Some [ "explore" ] }
  in
  (match
     Cli.authorize_subagent ~policy:(policy Permission.Deny)
       ~session_id:"ses_par46" request
   with
   | _ -> failwith "deny authorized"
   | exception Tool_loop.Blocked_call _ -> ());
  (match
     Cli.authorize_subagent ~policy:(policy Permission.Ask)
       ~session_id:"ses_par46"
       ~ask:(fun _ -> (Permission.Reject, Some "use plan instead"))
       request
   with
   | _ -> failwith "corrected authorized"
   | exception Tool_loop.Corrected_call feedback ->
       assert (feedback = "use plan instead"));
  (match
     Cli.authorize_subagent ~policy:(policy Permission.Ask)
       ~session_id:"ses_par46" ~ask:(fun _ -> (Permission.Reject, None))
       request
   with
   | _ -> failwith "declined authorized"
   | exception Tool_loop.Declined_call -> ());
  print_endline "test_par46 ok"
