open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let () =
  (* Negative numeric tokens are positionals, never flag clusters
     (verified against the original binary). *)
  check "negative -1" (Cli.negative_numeric "-1");
  check "negative -1.5" (Cli.negative_numeric "-1.5");
  check "negative -.5" (Cli.negative_numeric "-.5");
  check "negative -1e3" (Cli.negative_numeric "-1e3");
  check "negative -0" (Cli.negative_numeric "-0");
  check "not negative -1a" (not (Cli.negative_numeric "-1a"));
  check "not negative -a1" (not (Cli.negative_numeric "-a1"));
  check "not negative --1" (not (Cli.negative_numeric "--1"));
  check "not negative -" (not (Cli.negative_numeric "-"));
  check "run negative" (Run_cmd.negative_numeric "-2.5");
  (* run: a boolean flag consumes a following boolean literal, so
     --thinking true leaves no message; -1 is the message. *)
  (match Run_cmd.parse [ "--thinking"; "true" ] with
   | Ok options ->
       check "run thinking consumes true"
         (options.thinking && options.message = [])
   | Error _ -> failwith "run thinking true parse");
  (match Run_cmd.parse [ "-c"; "true" ] with
   | Ok options ->
       check "run -c consumes true" (options.continue_ && options.message = [])
   | Error _ -> failwith "run -c true parse");
  (match Run_cmd.parse [ "-1" ] with
   | Ok options -> check "run -1 message" (options.message = [ "-1" ])
   | Error _ -> failwith "run -1 parse");
  (match Run_cmd.parse [ "--no-thinking"; "false" ] with
   | Ok _ -> failwith "run --no-thinking false accepted"
   | Error message ->
       check "run negated space wording"
         (String.length message > 0
         && not (String.contains message '=')));
  (* parse_spec arity beats flag validation. *)
  (match
     Cli.parse_spec ~command:"opencode api" ~value_flags:[] ~bool_flags:[]
       [ "--log-level"; "bogus" ]
   with
   | Ok _ -> failwith "api arity accepted"
   | Error message ->
       check "api missing before validation"
         (message
          = "\n  Missing required argument: operation | method path"));
  (match
     Cli.parse_spec ~command:"opencode stats" ~value_flags:[]
       ~bool_flags:[ "--models" ] [ "--models"; "false"; "extra" ]
   with
   | Ok _ -> failwith "stats extra accepted"
   | Error message ->
       check "stats bool consumed, extra positional"
         (message = "\n  Unexpected positional argument: \"extra\""));
  (match
     Cli.parse_spec ~command:"opencode stats" ~value_flags:[]
       ~bool_flags:[ "--models" ] [ "-1" ]
   with
   | Ok _ -> failwith "stats -1 accepted"
   | Error message ->
       check "stats -1 positional"
         (message = "\n  Unexpected positional argument: \"-1\""));
  (* Embedded identity ignores runtime env. *)
  check "version embedded" (Cli.version = "2.5.1");
  check "channel embedded" (Cli.app_channel = "latest");
  (* OPENCODE_PRINT_LOGS=1 starting/failed line shapes. *)
  Unix.putenv "OPENCODE_PRINT_LOGS" "1";
  Cli.print_logs_start [ "--version" ];
  check "print logs state set" (!Cli.print_logs_state <> None);
  let args = Cli.log_args [ "debug"; "paths" ] in
  check "log args escaped" (args = "[\\\"debug\\\",\\\"paths\\\"]");
  print_endline "test_audit3 ok"
