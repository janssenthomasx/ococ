let version = "0.1.0-segment3"

let help_text =
  String.concat "\n"
    [
      "ocaml-opencode " ^ version;
      "";
      "Usage: ocaml-opencode [command]";
      "";
      "Commands:";
      "  run                     Start a session loop (REPL)";
      "  --help, -h, help        Show this help";
      "  --version, -v, version  Show version";
      "";
      "In a session: /help /history /clear /exit.";
      "Streaming turn and read-only tool are next segments. See README.md.";
      "";
    ]

let run argv =
  match Array.to_list argv with
  | [ _ ] | _ :: ("--help" | "-h" | "help") :: _ ->
      print_string help_text;
      0
  | _ :: ("--version" | "-v" | "version") :: _ ->
      print_endline ("ocaml-opencode " ^ version);
      0
  | _ :: "run" :: _ -> Repl.run ()
  | _ :: cmd :: _ ->
      Printf.eprintf "ocaml-opencode: unknown command %s\n" cmd;
      Printf.eprintf "Try: ocaml-opencode --help\n";
      2
  | [] -> 2
