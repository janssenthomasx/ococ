open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("dbglog: " ^ name)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  n > 0 && go 0

let read_file path =
  let ic = open_in path in
  let buf = Buffer.create 1024 in
  (try
     while true do
       Buffer.add_string buf (input_line ic);
       Buffer.add_char buf '\n'
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let tmpdir () =
  let dir = Filename.temp_file "dbglog" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let () =
  (* Redaction unit checks (no log file needed). *)
  let secret = "sk-liveSECRET123456" in
  let redacted =
    Debug_log.redact
      ("Authorization: Bearer " ^ secret ^ " api_key=" ^ secret
     ^ " token: abc123xyz plain text")
  in
  check "secret redacted" (not (contains redacted secret));
  check "bearer value redacted" (not (contains redacted "abc123xyz"));
  check "plain text kept" (contains redacted "plain text");
  check "redacted marker" (contains redacted "[redacted]");

  (* Default off: no file, enabled=false. *)
  let home = tmpdir () in
  Unix.putenv "OPENCODE_TEST_HOME" home;
  Unix.putenv "XDG_DATA_HOME" (Filename.concat home ".local/share");
  Unix.putenv "OPENCODE_DEBUG_LOG" "0";
  Debug_log.reset_for_test ();
  Debug_log.init ~args:[ "run" ] ~version:"2.5.1" ();
  check "default off" (not (Debug_log.enabled ()));
  check "no path when off" (Debug_log.path () = None);
  Debug_log.log "should not be written";

  (* --log-level debug turns it on, file under data/log/. *)
  Debug_log.reset_for_test ();
  Debug_log.init ~args:[ "run"; "--log-level"; "debug" ] ~version:"2.5.1" ();
  check "log-level debug on" (Debug_log.enabled ());
  let path =
    match Debug_log.path () with
    | Some path -> path
    | None -> failwith "dbglog: no log path"
  in
  check "log dir is data/log"
    (contains path (Filename.concat "opencode" "log"));
  check "log file exists" (Sys.file_exists path);
  Debug_log.logf "provider error message=Free usage limit reached %s" secret;
  let content = read_file path in
  check "version logged" (contains content "version=2.5.1");
  check "os/wsl logged" (contains content "wsl=");
  check "error text logged"
    (contains content "Free usage limit reached");
  check "secret not in file" (not (contains content secret));

  (* OPENCODE_DEBUG_LOG=1 also turns it on. *)
  Debug_log.reset_for_test ();
  Unix.putenv "OPENCODE_DEBUG_LOG" "1";
  Debug_log.init ~args:[] ~version:"2.5.1" ();
  check "env on" (Debug_log.enabled ());
  check "env path" (Debug_log.path () <> None);
  Debug_log.reset_for_test ();
  Unix.putenv "OPENCODE_DEBUG_LOG" "0";

  (* args parsing shapes. *)
  check "args debug" (Debug_log.args_enabled [ "--log-level"; "debug" ]);
  check "args all" (Debug_log.args_enabled [ "--log-level=all" ]);
  check "args info off"
    (not (Debug_log.args_enabled [ "--log-level"; "info" ]));
  check "args none off" (not (Debug_log.args_enabled []));
  print_endline "test_dbglog ok"
