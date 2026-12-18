open Ocaml_opencode_lib

let () =
  (* wizard spec derives from help text *)
  let desc, flags, args, subs = Cli.wizard_parse_help Cli.debug_paths_help in
  assert (desc = "Show global paths (data, config, cache, state)");
  assert (flags = []);
  assert (subs = []);
  (match args with
  | [ arg ] ->
      assert (arg.Cli.wname = "name");
      assert (arg.Cli.woptional);
      assert (Cli.wizard_label arg = "Name")
  | _ -> assert false);
  let _, _, _, subs = Cli.wizard_parse_help Cli.root_help in
  assert (List.length subs >= 18);
  assert (List.mem_assoc "models" subs);
  let _, flags, _, _ = Cli.wizard_parse_help Cli.run_help in
  assert (List.exists (fun p -> p.Cli.wname = "model") flags);
  assert (
    List.exists
      (fun p -> p.Cli.wname = "format" && p.Cli.wchoices = [ "default"; "json" ])
      flags);
  (* shell quoting like Effect *)
  assert (Cli.wizard_shell_word "--format" = "--format");
  assert (Cli.wizard_shell_word "a b" = "'a b'");
  assert (Cli.wizard_shell_word "" = "''");
  assert (Cli.wizard_shell_word "it's" = "'it'\"'\"'s'");
  print_endline "test_par1 ok"
