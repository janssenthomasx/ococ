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
  assert (contains Cli.help_text "ocaml-opencode");
  assert (contains Cli.help_text "--help");
  assert (Cli.run [| "ocaml-opencode"; "--version" |] = 0);
  assert (Cli.run [| "ocaml-opencode"; "no-such-command" |] = 2);
  print_endline "test_cli ok"
