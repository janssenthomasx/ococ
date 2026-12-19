(* Terminal restore: sequence completeness + signal paths.
   A crash/kill mid-TUI must turn off mouse tracking, bracketed
   paste, alt screen and the kitty keyboard stack, or the shell
   prompt floods with SGR mouse reports. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("termrestore: " ^ name)

let contains hay needle =
  let n = String.length hay and m = String.length needle in
  let rec go i = i + m <= n && (String.sub hay i m = needle || go (i + 1)) in
  go 0

(* Run [f] in a child with stdout redirected to a pipe; return
   what it wrote and its wait status. *)
let run_child f =
  let read_fd, write_fd = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
      Unix.close read_fd;
      Unix.dup2 write_fd Unix.stdout;
      Unix.close write_fd;
      f ();
      exit 0
  | pid ->
      Unix.close write_fd;
      let buf = Buffer.create 1024 in
      let chunk = Bytes.create 1024 in
      let rec drain () =
        match Unix.read read_fd chunk 0 1024 with
        | 0 -> ()
        | n ->
            Buffer.add_subbytes buf chunk 0 n;
            drain ()
      in
      drain ();
      Unix.close read_fd;
      let _, status = Unix.waitpid [] pid in
      (Buffer.contents buf, status)

let () =
  let seq = Tui_notty.restore_sequence in
  List.iter
    (fun mode ->
      check ("sequence has " ^ mode) (contains seq ("\027[?" ^ mode ^ "l")))
    [ "1000"; "1002"; "1003"; "1005"; "1015"; "1006"; "2004"; "1004";
      "2026"; "1049" ];
  check "kitty pop" (contains seq "\027[<u");
  check "cursor style reset" (contains seq "\027[0 q");
  check "cursor show" (contains seq "\027[?25h");
  check "sgr reset" (contains seq "\027[0m");
  (* SIGTERM while active: restore written, death by signal. *)
  let out, status =
    run_child (fun () ->
        Tui_notty.install_term_restore ();
        Tui_notty.term_restore_set_active true;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        Unix.sleep 5)
  in
  check "sigterm writes restore" (contains out seq);
  check "sigterm status"
    (match status with Unix.WSIGNALED s -> s = Sys.sigterm | _ -> false);
  (* Crash signal while active: same restore, core-dump death. *)
  let out, status =
    run_child (fun () ->
        Tui_notty.install_term_restore ();
        Tui_notty.term_restore_set_active true;
        Unix.kill (Unix.getpid ()) Sys.sigsegv;
        Unix.sleep 5)
  in
  check "sigsegv writes restore" (contains out seq);
  check "sigsegv status"
    (match status with Unix.WSIGNALED s -> s = Sys.sigsegv | _ -> false);
  (* Inactive (editor suspend / non-TUI): handler stays silent. *)
  let out, _ =
    run_child (fun () ->
        Tui_notty.install_term_restore ();
        Tui_notty.term_restore_set_active false;
        Unix.kill (Unix.getpid ()) Sys.sigterm;
        Unix.sleep 5)
  in
  check "inactive writes nothing" (not (contains out seq));
  print_endline "test_termrestore ok"
