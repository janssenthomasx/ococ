open Ocaml_opencode_lib

(* Regression: TUI permanent freeze around the 60s catalog
   refresh / model switch (~1/7). Root cause class: lock-order
   inversion -- the drive ticker holds the state lock and takes
   draw_mutex, while draw() holds draw_mutex and rendering tab
   status took the state lock via drive_running. The registry
   now has its own leaf mutex, so drive_running must answer
   while another thread holds the state lock. Also: a fetch
   child that closes stdout but never exits must not block
   Http_engine.collect in waitpid forever (catalog refresh
   thread froze with it). *)

let check name cond =
  if not cond then failwith ("FAIL " ^ name)
  else Printf.printf "ok %s\n%!" name

let () =
  (* drive_running does not wait on the state lock *)
  let session_id = "ses_refreshhang" in
  let flag = Tui_app.drive_claim session_id in
  check "claim" (flag <> None);
  let holding = ref false in
  let holder =
    Thread.create
      (fun () ->
        Tui_app.with_state_lock (fun () ->
            holding := true;
            Thread.delay 2.0))
      ()
  in
  while not !holding do
    Thread.delay 0.01
  done;
  let started = Unix.gettimeofday () in
  let running = Tui_app.drive_running session_id in
  let elapsed = Unix.gettimeofday () -. started in
  check "drive_running true under state lock" running;
  check "drive_running not blocked by state lock" (elapsed < 0.5);
  (* interrupt also leaf-locked *)
  let started = Unix.gettimeofday () in
  Tui_app.drive_interrupt session_id;
  check "drive_interrupt not blocked"
    (Unix.gettimeofday () -. started < 0.5);
  check "interrupt flag set"
    (match flag with Some flag -> !flag | None -> false);
  Thread.join holder;
  Tui_app.drive_release session_id;
  check "released" (not (Tui_app.drive_running session_id));

  (* concurrent claim/running/release churn completes *)
  let done_count = ref 0 in
  let threads =
    List.init 8 (fun i ->
        Thread.create
          (fun () ->
            for _ = 1 to 200 do
              let id = Printf.sprintf "ses_churn_%d" (i mod 3) in
              ignore (Tui_app.drive_running id);
              match Tui_app.drive_claim id with
              | Some _ -> Tui_app.drive_release id
              | None -> ()
            done;
            incr done_count)
          ())
  in
  List.iter Thread.join threads;
  check "registry churn" (!done_count = 8);

  (* Http_engine.collect: child closes stdout, never exits *)
  let dir = Filename.temp_file "refreshhang" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "fake-curl" in
  let channel = open_out script in
  output_string channel "#!/bin/sh\nexec 1>&-\nsleep 30\n";
  close_out channel;
  Unix.chmod script 0o755;
  let started = Unix.gettimeofday () in
  let result =
    Http_engine.request ~curl_path:script ~method_:"GET"
      ~url:"http://127.0.0.1:9/" ~headers:[] ~body:None ~redirects:0
      ~curl_argv:(fun _config -> [ script ])
      ~deadline:(Unix.gettimeofday () +. 5.0)
      ()
  in
  let elapsed = Unix.gettimeofday () -. started in
  check "collect returns" (Result.is_ok result);
  check "collect bounded despite wedged child" (elapsed < 10.0);
  Printf.printf "collect elapsed %.2fs\n%!" elapsed;

  (* catalog get concurrent with invalidate/release_transient
     (refresh thread state writes) completes and stays coherent *)
  let cache_dir = Filename.concat dir "cache" in
  Unix.mkdir cache_dir 0o755;
  let options =
    {
      (Catalog_fetch.default_options ~app_version:"test"
         ~user_agent:"test" ~cache_dir) with
      Catalog_fetch.fetch_enabled = false;
    }
  in
  let fetch = Catalog_fetch.create options in
  let errors = ref 0 in
  let threads =
    List.init 6 (fun i ->
        Thread.create
          (fun () ->
            try
              for _ = 1 to 20 do
                if i mod 3 = 0 then Catalog_fetch.invalidate fetch
                else if i mod 3 = 1 then
                  Catalog_fetch.release_transient fetch
                else
                  match Catalog_fetch.get fetch with
                  | Ok catalog ->
                      if catalog = [] then incr errors
                  | Error _ -> incr errors
              done
            with _ -> incr errors)
          ())
  in
  List.iter Thread.join threads;
  check "catalog concurrent get/invalidate" (!errors = 0);
  (match Catalog_fetch.get fetch with
   | Ok catalog -> check "catalog still loads" (catalog <> [])
   | Error _ -> check "catalog still loads" false);
  Printf.printf "test_refreshhang PASS\n%!"
