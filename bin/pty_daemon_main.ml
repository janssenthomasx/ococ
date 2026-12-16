let () =
  exit
    (Ocaml_opencode_lib.Pty.Persistent.daemon_main
       (Array.to_list Sys.argv |> List.tl))
