(* bghang: shell spawn must not hang under thread churn, and
   foreground/background long commands must settle. *)

open Ocaml_opencode_lib

let authorize _ = Ok ()

let input ?background ?timeout command : Tool_bash.input =
  { command; workdir = None; timeout; background }

let () =
  (* allocation churn threads, like catalog/discovery/plugin poll
     in the live TUI *)
  let stop = Atomic.make false in
  let churn =
    List.init 8 (fun _ ->
        Thread.create
          (fun () ->
            let acc = ref [] in
            while not (Atomic.get stop) do
              acc := String.make 4096 'x' :: !acc;
              if List.length !acc > 64 then acc := [];
              Thread.yield ()
            done)
          ())
  in
  (* parallel foreground shells, like parallel tool calls *)
  let results = Array.make 16 None in
  let workers =
    List.init 16 (fun i ->
        Thread.create
          (fun () ->
            for round = 1 to 10 do
              let cmd =
                Printf.sprintf "echo out-%d-%d; sleep 0.05" i round
              in
              match
                Tool_bash.execute ~authorize ~cwd:"/tmp"
                  ~session_id:"ses_bghang" (input cmd)
              with
              | Ok out ->
                  if out.exit_code <> Some 0 then
                    results.(i) <- Some "bad exit"
              | Error message -> results.(i) <- Some message
            done)
          ())
  in
  List.iter Thread.join workers;
  Atomic.set stop true;
  List.iter Thread.join churn;
  Array.iter
    (function Some message -> failwith ("parallel shell: " ^ message) | None -> ())
    results;
  (* background long command settles and notifies via job list *)
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~session_id:"ses_bghang"
       (input ~background:true "echo bg-start; sleep 0.3; echo bg-done")
   with
   | Ok out ->
       assert (out.status = Tool_bash.Running);
       let deadline = Unix.gettimeofday () +. 10.0 in
       let rec wait () =
         let jobs = Background_jobs.list "ses_bghang" in
         match
           List.find_opt
             (fun (j : Background_jobs.job) -> Some j.id = out.shell_id)
             jobs
         with
         | Some job when job.status <> Background_jobs.Running ->
             assert (job.status = Background_jobs.Completed);
             assert (String.length job.body > 0)
         | _ ->
             if Unix.gettimeofday () > deadline then
               failwith "background job did not settle in 10s"
             else begin
               Unix.sleepf 0.1;
               wait ()
             end
       in
       wait ()
   | Error message -> failwith message);
  (* foreground output flood: pipe/file must not block the child *)
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~session_id:"ses_bghang"
       (input ~timeout:20000 "yes flood-line | head -n 200000; echo flood-done")
   with
   | Ok out ->
       assert (out.exit_code = Some 0);
       assert out.truncated
   | Error message -> failwith message);
  (* updated hook re-entering the registry must not deadlock:
     refresh/list used to poll+notify under the registry mutex *)
  Background_jobs.updated_hook :=
    Some
      (fun _ ->
        ignore (Background_jobs.list "ses_bghang");
        ignore (Background_jobs.all_running ()));
  (match
     Tool_bash.execute ~authorize ~cwd:"/tmp" ~session_id:"ses_bghang"
       (input ~background:true "sleep 0.2; echo reenter-done")
   with
   | Ok out ->
       let deadline = Unix.gettimeofday () +. 10.0 in
       let rec wait () =
         match
           Background_jobs.find "ses_bghang"
             (Option.value out.shell_id ~default:"")
         with
         | Some job when job.status <> Background_jobs.Running -> ()
         | _ ->
             if Unix.gettimeofday () > deadline then
               failwith "re-entrant hook job did not settle in 10s"
             else begin
               Unix.sleepf 0.1;
               wait ()
             end
       in
       wait ()
   | Error message -> failwith message);
  Background_jobs.updated_hook := None;
  (* deterministic: a job settling inside list refresh, whose
     updated hook re-enters list -- deadlocked when refresh and
     notify ran under the registry mutex *)
  let reentered = Atomic.make 0 in
  Background_jobs.updated_hook :=
    Some
      (fun _ ->
        ignore (Background_jobs.list "ses_reenter");
        Atomic.incr reentered);
  let job =
    Background_jobs.register ~session_id:"ses_reenter"
      ~kind:Background_jobs.Shell ~id:"sh_reenter"
      ~poll:(fun () -> Some (Background_jobs.Completed, "done"))
      ()
  in
  let done_flag = Atomic.make false in
  let worker =
    Thread.create
      (fun () ->
        ignore (Background_jobs.list "ses_reenter");
        Atomic.set done_flag true)
      ()
  in
  let deadline = Unix.gettimeofday () +. 10.0 in
  while (not (Atomic.get done_flag)) && Unix.gettimeofday () < deadline do
    Unix.sleepf 0.05
  done;
  if not (Atomic.get done_flag) then
    failwith "list refresh deadlocked on re-entrant updated hook";
  Thread.join worker;
  assert (job.status = Background_jobs.Completed);
  assert (Atomic.get reentered > 0);
  Background_jobs.updated_hook := None;
  print_endline "test_bghang ok"
