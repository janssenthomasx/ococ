let first_line text =
  match String.index_opt text '\n' with
  | Some i -> String.sub text 0 i
  | None -> text
let () =
  Printf.printf "version %s\n" Cli.version;
  Printf.printf "channel %s\n" Cli.app_channel;
  Printf.printf "root-help %d %s\n" (String.length Cli.root_help)
    (first_line Cli.root_help);
  Printf.printf "run-help %d %s\n" (String.length Cli.run_help)
    (first_line Cli.run_help);
  Printf.printf "lev %d %d %d %d\n" (Cli.levenshtein "kitten" "sitting")
    (Cli.levenshtein "" "abc") (Cli.levenshtein "abc" "abc")
    (Cli.levenshtein "flaw" "lawn");
  Printf.printf "suggest %s\n"
    (String.concat ","
       (Cli.suggestions [ "--model"; "--agent"; "--format" ] "--modle"));
  Printf.printf "suggest-none %s\n"
    (String.concat ","
       (Cli.suggestions [ "--model"; "--agent" ] "--xyzzy"));
  Printf.printf "unknown %s\n"
    (String.concat "|"
       (String.split_on_char '\n'
          (Cli.unknown_subcommand ~command:"opencode"
             ~candidates:[ "run"; "mini"; "models" ] "rn")));
  Printf.printf "unexpected %s\n" (Cli.unexpected_positionals [ "a"; "b" ]);
  Printf.printf "strip %s\n" (Cli.strip_dashes "---model")
