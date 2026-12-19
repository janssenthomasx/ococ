(* emberhang: shell tool must settle after the command exits,
   even when a daemon it spawned keeps writing the output file;
   stdin-waiting commands get EOF; a foreground timeout moves
   to background promptly so the next model request can start. *)

open Ocaml_opencode_lib

let authorize _ = Ok ()

let input ?background ?timeout command : Tool_bash.input =
  { command; workdir = None; timeout; background }

let timed label f =
  let t0 = Unix.gettimeofday () in
  let result = f () in
  let dt = Unix.gettimeofday () -. t0 in
  if dt > 10. then
    failwith (Printf.sprintf "%s took %.1fs" label dt);
  result

let () =
  (* stdin is /dev/null: read gets EOF, does not hang *)
  (match
     timed "stdin-eof" (fun () ->
         Tool_bash.execute ~authorize ~cwd:"/tmp"
           ~session_id:"ses_emberhang"
           (input "read x; echo got-$x"))
   with
   | Ok out -> assert (out.exit_code = Some 0)
   | Error message -> failwith ("stdin-eof: " ^ message));
  (* daemon left writing the output file after shell exit *)
  let pidfile =
    Filename.temp_file "emberhang-daemon-" ".pid"
  in
  (match
     timed "daemon-writer" (fun () ->
         Tool_bash.execute ~authorize ~cwd:"/tmp"
           ~session_id:"ses_emberhang"
           (input
              (Printf.sprintf
                 "(echo $$ > %s; while true; do echo x; done) & echo done"
                 pidfile)))
   with
   | Ok out -> assert (out.exit_code = Some 0)
   | Error message -> failwith ("daemon-writer: " ^ message));
  (try
     let ic = open_in pidfile in
     let pid = int_of_string (String.trim (input_line ic)) in
     close_in ic;
     Unix.kill pid Sys.sigkill
   with _ -> ());
  (try Sys.remove pidfile with _ -> ());
  (* foreground timeout backgrounds promptly *)
  (match
     timed "fg-timeout" (fun () ->
         Tool_bash.execute ~authorize ~cwd:"/tmp"
           ~session_id:"ses_emberhang"
           (input ~timeout:1000 "sleep 5; echo late"))
   with
   | Ok out -> assert (out.status = Tool_bash.Running)
   | Error message -> failwith ("fg-timeout: " ^ message));
  print_endline "test_emberhang ok"
