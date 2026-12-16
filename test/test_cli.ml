open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let () =
  (* Help/version mirror opencode v2.5.1 *)
  assert (contains Cli.root_help "OpenCode command line interface");
  assert (contains Cli.root_help "opencode <subcommand> [flags] [<directory>]");
  assert (contains Cli.root_help "mini               Start the minimal interactive interface");
  assert (contains Cli.root_help "run                Run OpenCode with a message");
  assert (contains Cli.run_help "provider/model#variant");
  assert (contains Cli.mini_help "Start the minimal interactive interface");
  assert (Cli.run [| "opencode"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "--version" |] = 0);
  assert (Cli.run [| "opencode"; "run"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "mini"; "--help" |] = 0);
  assert (Cli.run [| "opencode"; "run"; "--badflag"; "xyz" |] = 1);
  assert (Cli.run [| "opencode"; "no-such-dir-or-command-xyz" |] = 1);
  print_endline "test_cli ok"
