let () =
  (* Writing to a pipe whose reader exited (curl/sqrequest
     child, closed stdout) must surface as EPIPE, not kill
     the process with SIGPIPE (audit test_tool_web rc=141). *)
  Sys.set_signal Sys.sigpipe Sys.Signal_ignore;
  (* Memory red line (low-spec machines, RSS far under 1G):
     trade a little CPU for a smaller major heap. Defaults are
     space_overhead=120 / max_overhead=500; space_overhead=80
     collects sooner. max_overhead stays at the 500 default:
     at 200, once the catalog singleton fix shrank the live
     set, free/live exceeded 200% at almost every major cycle
     and the runtime ran a stop-the-world compaction each
     time (35-60ms every ~5s idle, ~60 compactions per stream
     -- stutter R1). 500 still compacts when the heap is
     genuinely bloated, and the catalog refresh path compacts
     explicitly when heap > 2x live. *)
  Gc.set
    {
      (Gc.get ()) with
      Gc.space_overhead = 80;
      Gc.max_overhead = 500;
    };
  Ocaml_opencode_lib.Memdiag.start ();
  (* The same binary is the opencode-pty daemon when spawned as one
     (argv0 opencode-pty, or the marker the daemon transport sets when
     it execs itself): opencode-pty daemon --runtime-dir <root>
     --name <id>. *)
  let argv = Sys.argv in
  let is_daemon =
    Array.length argv > 1
    && argv.(1) = "daemon"
    && (Filename.basename argv.(0) = "opencode-pty"
       || Sys.getenv_opt "OPENCODE_PTY_DAEMON_CHILD" = Some "1")
  in
  if is_daemon then
    exit
      (Ocaml_opencode_lib.Pty.Persistent.daemon_main
         (Array.to_list argv |> List.tl))
  else exit (Ocaml_opencode_lib.Cli.run argv)
