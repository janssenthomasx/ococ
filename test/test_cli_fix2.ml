open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let expect_error name flag text expected =
  match Cli.parse_int_flag flag text with
  | Ok n -> failwith (Printf.sprintf "%s: unexpected Ok %d" name n)
  | Error message -> check name (message = expected)

let () =
  let dir = Filename.temp_file "lion-cli-fix2-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  Unix.putenv "HOME" dir;
  Unix.putenv "OPENCODE_DB" (Filename.concat dir "opencode.db");
  Unix.putenv "OPENCODE_CONFIG_DIR" (Filename.concat dir "config");
  Unix.putenv "XDG_CACHE_HOME" (Filename.concat dir "cache");
  Unix.putenv "XDG_DATA_HOME" (Filename.concat dir "data");
  Unix.putenv "XDG_STATE_HOME" (Filename.concat dir "state");
  Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "1";
  Unix.putenv "OPENCODE_FLAGS" "";
  (* Integer-flag schema range errors echo the normalized number,
     not the raw token (verified against the original binary:
     +0, 0e3, -0, 0.0 report "0"; +70000 reports "70000"). The
     finite/integer errors keep echoing the raw token. *)
  expect_error "max-count +0" "--max-count" "+0"
    "Invalid value for flag --max-count: \"0\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "max-count 0e3" "--max-count" "0e3"
    "Invalid value for flag --max-count: \"0\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "max-count -0" "--max-count" "-0"
    "Invalid value for flag --max-count: \"0\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "max-count 0.0" "--max-count" "0.0"
    "Invalid value for flag --max-count: \"0\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "port +70000" "--port" "+70000"
    "Invalid value for flag --port: \"70000\". Expected: Schema \
     validation failed: Expected a value between 0 and 65535";
  expect_error "year +10000" "--year" "+10000"
    "Invalid value for flag --year: \"10000\". Expected: Schema \
     validation failed: Expected a value between 1970 and 9999";
  expect_error "days -1.0" "--days" "-1.0"
    "Invalid value for flag --days: \"-1\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 0";
  expect_error "max-count +1.5 raw" "--max-count" "+1.5"
    "Invalid value for flag --max-count: \"+1.5\". Expected an integer";
  expect_error "max-count 1.50 raw" "--max-count" "1.50"
    "Invalid value for flag --max-count: \"1.50\". Expected an integer";
  (* Non-TTY immediate errors instead of hanging in context load /
     service start (exit 1 each). *)
  check "auth login --method bogus no tty"
    (Cli.run [| "opencode"; "auth"; "login"; "--method"; "bogus" |] = 1);
  check "auth login no args no tty"
    (Cli.run [| "opencode"; "auth"; "login" |] = 1);
  check "auth export unknown no tty"
    (Cli.run [| "opencode"; "auth"; "export"; "unknownxyz" |] = 1);
  check "auth export known empty"
    (Cli.run [| "opencode"; "auth"; "export"; "openai" |] = 0);
  check "auth export no target"
    (Cli.run [| "opencode"; "auth"; "export" |] = 0);
  check "session delete non-ses"
    (Cli.run [| "opencode"; "session"; "delete"; "foo" |] = 1);
  check "session delete SES uppercase"
    (Cli.run [| "opencode"; "session"; "delete"; "SES_foo" |] = 1);
  check "session delete empty"
    (Cli.run [| "opencode"; "session"; "delete"; "" |] = 1);
  check "machine remove unknown machines disabled"
    (Cli.run [| "opencode"; "machine"; "remove"; "unknownxyz" |] = 1);
  check "machine list machines disabled"
    (Cli.run [| "opencode"; "machine"; "list" |] = 1);
  check "machine remove standalone refused first"
    (Cli.run
       [| "opencode"; "machine"; "remove"; "--standalone"; "unknownxyz" |]
     = 1);
  print_endline "test_cli_fix2 ok"
