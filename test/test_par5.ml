open Ocaml_opencode_lib

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i = i + n <= h && (String.sub hay i n = needle || go (i + 1)) in
  n = 0 || go 0

let () =
  (* top-level `login` is a hidden alias for auth login in the
     original (not listed in root SUBCOMMANDS) with its own help *)
  assert (contains Cli.login_help "Connect an integration (alias for auth login)");
  assert (contains Cli.login_help "opencode login [flags] [<target>]");
  assert (contains Cli.login_help "--method string    Authentication method ID");
  assert (not (contains Cli.root_help "\n  login "));
  assert (Cli.completions_help_for [ "login" ] = Cli.login_help);
  assert (Cli.completions_help_for [ "auth"; "login" ] = Cli.auth_login_help);
  print_endline "test_par5 ok"
