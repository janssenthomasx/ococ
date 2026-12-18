open Ocaml_opencode_lib

(* par33 CLI deep scan vs original v2.5.1: short-cluster
   help/version occurrences and inline values, wizard bool
   validation / --no-wizard presence / duplicates, parent
   command [--] positionals, root --session schema. *)

let contains hay needle =
  let n = String.length needle and h = String.length hay in
  let rec go i =
    i + n <= h && (String.sub hay i n = needle || go (i + 1))
  in
  n = 0 || go 0

let run args =
  let tmp = Filename.temp_file "par33" ".txt" in
  let oc = open_out tmp in
  let old_out = Unix.dup Unix.stdout in
  let old_err = Unix.dup Unix.stderr in
  Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stdout;
  Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stderr;
  let code = try Cli.run args with _ -> -1 in
  flush stdout;
  flush stderr;
  Unix.dup2 old_out Unix.stdout;
  Unix.dup2 old_err Unix.stderr;
  close_out oc;
  let ic = open_in tmp in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  Sys.remove tmp;
  (code, text)

let () =
  (* cluster occurrences: each char counts, inline value is
     the last char's *)
  assert (Cli.scan_help_version `Help [ "-hh" ] = (2, []));
  assert (Cli.scan_help_version `Version [ "-vv" ] = (2, []));
  assert (Cli.scan_help_version `Help [ "-hv=true" ] = (1, []));
  assert (Cli.scan_help_version `Help [ "-hc=bogus" ] = (1, []));
  assert (fst (Cli.scan_help_version `Help [ "-vh=bogus" ]) = 0);
  assert (snd (Cli.scan_help_version `Help [ "-vh=bogus" ]) <> []);
  assert (Cli.scan_help_version `Help [ "-hv=false"; "--help" ] = (2, []));
  assert (Cli.scan_help_version `Help [ "--"; "-h" ] = (0, []));
  let code, text = run [| "opencode"; "-hh" |] in
  assert (code = 1 && contains text "2 occurrences");
  let code, text = run [| "opencode"; "-hv=true" |] in
  assert (code = 0 && contains text "DESCRIPTION");
  let code, text = run [| "opencode"; "run"; "-vh=bogus" |] in
  assert (code = 1 && contains text "Invalid value for flag --help");
  (* wizard validation (help/version still win) *)
  let code, text = run [| "opencode"; "--wizard=bogus" |] in
  assert (code = 1 && contains text "Invalid value for flag --wizard");
  let code, text = run [| "opencode"; "--wizard=" |] in
  assert (code = 1 && contains text "Missing value for flag --wizard");
  let code, text = run [| "opencode"; "run"; "--wizard=bogus" |] in
  assert (code = 1 && contains text "Run OpenCode with a message");
  let code, text = run [| "opencode"; "--wizard"; "--wizard" |] in
  assert (code = 1 && contains text "2 occurrences");
  let code, text = run [| "opencode"; "--no-wizard=true" |] in
  assert (code = 1 && contains text "omit the value");
  let code, text = run [| "opencode"; "--wizard=bogus"; "--help" |] in
  assert (code = 0 && contains text "DESCRIPTION");
  (* parent command [--]: positionals, never subcommands *)
  let code, text = run [| "opencode"; "auth"; "--"; "list" |] in
  assert (code = 1 && contains text "Unexpected positional argument: \"list\"");
  let code, text = run [| "opencode"; "auth"; "--"; "a"; "b" |] in
  assert (code = 1 && contains text "Unexpected positional arguments");
  let code, text = run [| "opencode"; "auth"; "--" |] in
  assert (code = 0 && contains text "manage integrations");
  let code, text = run [| "opencode"; "debug"; "--"; "--help" |] in
  assert (code = 1 && contains text "Unexpected positional argument");
  (* root --session schema, after positional validation *)
  let code, text = run [| "opencode"; "-s"; "foo" |] in
  assert (code = 1 && contains text "Expected a string starting with \"ses\"");
  let code, text = run [| "opencode"; "--session=" |] in
  assert (code = 1 && contains text "UnexpectedStatus: 500");
  let code, text = run [| "opencode"; "-s"; "foo"; "a"; "b" |] in
  assert (code = 1 && contains text "Unexpected positional argument: \"b\"");
  print_endline "test_par33 ok"
