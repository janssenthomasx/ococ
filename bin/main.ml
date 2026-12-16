let () =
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
