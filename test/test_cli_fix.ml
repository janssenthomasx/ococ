open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let expect_ok name flag text expected =
  match Cli.parse_int_flag flag text with
  | Ok n -> check name (n = expected)
  | Error message -> failwith (name ^ ": unexpected error: " ^ message)

let expect_error name flag text expected =
  match Cli.parse_int_flag flag text with
  | Ok n -> failwith (Printf.sprintf "%s: unexpected Ok %d" name n)
  | Error message -> check name (message = expected)

let () =
  let dir = Filename.temp_file "lion-cli-fix-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  Unix.putenv "HOME" dir;
  Unix.putenv "OPENCODE_DB" (Filename.concat dir "opencode.db");
  Unix.putenv "OPENCODE_CONFIG_DIR" (Filename.concat dir "config");
  Unix.putenv "XDG_CACHE_HOME" (Filename.concat dir "cache");
  Unix.putenv "OPENCODE_DISABLE_MODELS_FETCH" "1";
  (* Integer flags: finite-number parse, safe-integer check, then
     the per-flag schema range (commands.ts Flag.Int schemas). *)
  expect_ok "max-count plain" "--max-count" "5" 5;
  expect_ok "max-count plus" "--max-count" "+5" 5;
  expect_ok "max-count leading zeros" "--max-count" "007" 7;
  expect_ok "max-count exponent" "--max-count" "1e3" 1000;
  expect_ok "days zero" "--days" "0" 0;
  expect_ok "port zero" "--port" "0" 0;
  expect_ok "port max" "--port" "65535" 65535;
  expect_ok "replay-limit negative parses" "--replay-limit" "-1" (-1);
  expect_error "max-count zero" "--max-count" "0"
    "Invalid value for flag --max-count: \"0\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "max-count negative" "--max-count" "-1"
    "Invalid value for flag --max-count: \"-1\". Expected: Schema \
     validation failed: Expected a value greater than or equal to 1";
  expect_error "limit zero" "--limit" "0"
    "Invalid value for flag --limit: \"0\". Expected: Schema validation \
     failed: Expected a value greater than or equal to 1";
  expect_error "days negative" "--days" "-1"
    "Invalid value for flag --days: \"-1\". Expected: Schema validation \
     failed: Expected a value greater than or equal to 0";
  expect_error "year low" "--year" "1969"
    "Invalid value for flag --year: \"1969\". Expected: Schema \
     validation failed: Expected a value between 1970 and 9999";
  expect_error "year high" "--year" "10000"
    "Invalid value for flag --year: \"10000\". Expected: Schema \
     validation failed: Expected a value between 1970 and 9999";
  expect_error "port negative" "--port" "-1"
    "Invalid value for flag --port: \"-1\". Expected: Schema validation \
     failed: Expected a value between 0 and 65535";
  expect_error "port high" "--port" "70000"
    "Invalid value for flag --port: \"70000\". Expected: Schema \
     validation failed: Expected a value between 0 and 65535";
  expect_error "max-count fraction" "--max-count" "1.5"
    "Invalid value for flag --max-count: \"1.5\". Expected an integer";
  expect_error "max-count dot fraction" "--max-count" ".5"
    "Invalid value for flag --max-count: \".5\". Expected an integer";
  expect_error "limit fraction exponent" "--limit" "5e-1"
    "Invalid value for flag --limit: \"5e-1\". Expected an integer";
  expect_error "port overflow" "--port" "99999999999999999999"
    "Invalid value for flag --port: \"99999999999999999999\". Expected \
     an integer";
  expect_error "max-count unsafe" "--max-count" "9007199254740993"
    "Invalid value for flag --max-count: \"9007199254740993\". Expected \
     an integer";
  expect_error "max-count alpha" "--max-count" "abc"
    "Invalid value for flag --max-count: \"abc\". Expected a string \
     representing a finite number";
  expect_error "max-count hex" "--max-count" "0x10"
    "Invalid value for flag --max-count: \"0x10\". Expected a string \
     representing a finite number";
  expect_error "max-count trailing dot" "--max-count" "5."
    "Invalid value for flag --max-count: \"5.\". Expected a string \
     representing a finite number";
  expect_error "max-count infinity" "--max-count" "Infinity"
    "Invalid value for flag --max-count: \"Infinity\". Expected a \
     string representing a finite number";
  (* mini/auth switch without a TTY fail immediately (exit 1)
     instead of hanging in context load. *)
  check "mini no tty" (Cli.run [| "opencode"; "mini" |] = 1);
  check "mini replay-limit zero no tty"
    (Cli.run [| "opencode"; "mini"; "--replay-limit"; "0" |] = 1);
  check "auth switch unknown no tty"
    (Cli.run [| "opencode"; "auth"; "switch"; "nope" |] = 1);
  check "auth switch no args no tty"
    (Cli.run [| "opencode"; "auth"; "switch" |] = 1);
  check "auth logout unknown no tty"
    (Cli.run [| "opencode"; "auth"; "logout"; "nope" |] = 1);
  check "session list max-count zero"
    (Cli.run [| "opencode"; "session"; "list"; "--max-count"; "0" |] = 1);
  check "stats limit fraction"
    (Cli.run [| "opencode"; "stats"; "--limit"; "1.5" |] = 1);
  (* run --agent validation precedes model resolution/transport:
     an unknown agent fails before the transport ever runs. *)
  let store = Session_store.create_store () in
  let out = Buffer.create 256 in
  let err = Buffer.create 256 in
  let sink =
    {
      Run_cmd.stdout = Buffer.add_string out;
      stderr = Buffer.add_string err;
      is_tty = false;
    }
  in
  let transport_called = ref false in
  let options =
    match
      Run_cmd.parse [ "--agent"; "nope"; "-m"; "nope/nope"; "hi" ]
    with
    | Ok options -> options
    | Error message -> failwith message
  in
  let outcome =
    Run_cmd.execute ~store
      ~transport:(fun _ _ ->
        transport_called := true;
        Error "Model unavailable: nope/nope")
      ~sink
      ~validate_agent:(fun agent ->
        Error (Printf.sprintf "Agent not found: %S" agent))
      options
  in
  check "run unknown agent exit" (outcome.Run_cmd.exit_code = 1);
  check "run unknown agent before transport" (not !transport_called);
  check "run unknown agent message"
    (let text = Buffer.contents err in
     let needle = "Agent not found: \"nope\"" in
     let n = String.length needle and len = String.length text in
     let rec go i =
       i + n <= len && (String.sub text i n = needle || go (i + 1))
     in
     go 0);
  print_endline "test_cli_fix ok"
