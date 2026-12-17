(* audit6: validation errors precede positional arity errors,
   matching the original binary (stats --year 1000 extra reports
   the year schema error, not the extra positional; debug paths
   bogus extra reports the invalid <name> choice). *)
let () =
  let run args =
    let tmp = Filename.temp_file "audit6" ".txt" in
    let oc = open_out tmp in
    let old_out = Unix.dup Unix.stdout in
    let old_err = Unix.dup Unix.stderr in
    Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stdout;
    Unix.dup2 (Unix.descr_of_out_channel oc) Unix.stderr;
    let code =
      try Ocaml_opencode_lib.Cli.run args
      with _ -> -1
    in
    flush stdout;
    flush stderr;
    Unix.dup2 old_out Unix.stdout;
    Unix.dup2 old_err Unix.stderr;
    close_out oc;
    let ic = open_in tmp in
    let text =
      really_input_string ic (in_channel_length ic)
    in
    close_in ic;
    Sys.remove tmp;
    (code, text)
  in
  let contains hay needle =
    let n = String.length needle and h = String.length hay in
    let rec go i =
      i + n <= h && (String.sub hay i n = needle || go (i + 1))
    in
    go 0
  in
  let code, text = run [| "opencode"; "stats"; "--year"; "1000"; "extra" |] in
  assert (code = 1);
  assert (contains text "Invalid value for flag --year");
  let code, text =
    run [| "opencode"; "debug"; "paths"; "bogus"; "extra" |]
  in
  assert (code = 1);
  assert (contains text "Invalid value for argument <name>");
  let code, text =
    run [| "opencode"; "debug"; "paths"; "home"; "extra" |]
  in
  assert (code = 1);
  assert (contains text "Unexpected positional argument");
  print_endline "test_audit6 ok"
