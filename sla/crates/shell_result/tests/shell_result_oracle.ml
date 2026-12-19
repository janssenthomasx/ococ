(* Differential oracle for shell_result: drives the real
   lib/shell_result.ml (+ lib/json.ml) over the same cases as
   the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)

let opt_line label = function
  | Some value -> line label value
  | None -> line label "<none>"

let canon = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "num:" ^ raw
  | Json.String s -> "str:" ^ s
  | Json.Array _ -> "arr"
  | Json.Object _ -> "obj"

let meta_s meta =
  String.concat ","
    (List.map (fun (k, v) -> k ^ ":" ^ canon v) meta)

let bool_s b = if b then "true" else "false"
let opt_i = function Some n -> string_of_int n | None -> "<none>"
let opt_s = function Some s -> s | None -> "<none>"

let info id status exit signal : Shell_result.info =
  {
    id;
    status;
    command = "ls -la";
    cwd = "/tmp";
    shell = "/bin/bash";
    file = "/tmp/out.txt";
    exit;
    signal;
  }

let cap output truncated killed : Shell_result.capture option =
  Some { output; truncated; killed }

let out_s (o : Shell_result.output) =
  Printf.sprintf "out=%s|trunc=%s|exit=%s|sig=%s|to=%s|killed=%s" o.output
    (bool_s o.truncated) (opt_i o.exit) (opt_s o.signal) (bool_s o.timeout)
    (opt_s o.killed)

let notice_case label output timeout_ms =
  opt_line label (Shell_result.notice ?timeout_ms output)

let int_case label result =
  let v = Shell_result.interrupted result in
  line label (Printf.sprintf "o=%s|n=%s|m=%s" v.output v.notice v.message)

let notif_case label (n : Shell_result.notification) =
  line label (Printf.sprintf "t=%s|m=%s" n.text (meta_s n.metadata))

let () =
  opt_line "no_output_0" (Some (Shell_result.no_output (Some 0)));
  opt_line "no_output_3" (Some (Shell_result.no_output (Some 3)));
  opt_line "no_output_none" (Some (Shell_result.no_output None));

  let un = Shell_result.unavailable in
  line "unavailable"
    (Printf.sprintf "%s|%d|%d" un.unavailable_output un.cursor un.size);

  let r1 : Shell_result.result =
    { info = info "s1" "completed" (Some 0) None; capture = cap "hello\n" false None }
  in
  line "output_r1" (out_s (Shell_result.output r1));
  let r2 : Shell_result.result =
    { info = info "s2" "timeout" None (Some "SIGTERM"); capture = None }
  in
  line "output_r2" (out_s (Shell_result.output r2));
  let r3 : Shell_result.result =
    {
      info = info "s3" "killed" None (Some "SIGKILL");
      capture = cap "partial" true (Some "killed by user");
    }
  in
  line "output_r3" (out_s (Shell_result.output r3));

  int_case "int_r1" r1;
  int_case "int_r2" r2;
  int_case "int_r3" r3;
  let r4 : Shell_result.result =
    { info = info "s4" "running" None None; capture = cap "" false None }
  in
  int_case "int_r4" r4;
  let r5 : Shell_result.result =
    { info = info "s5" "running" None None; capture = cap "abc\n\n" false None }
  in
  int_case "int_r5" r5;
  let r6 : Shell_result.result =
    { info = info "s6" "completed" (Some 0) None; capture = cap "no-newline" false None }
  in
  int_case "int_r6" r6;

  line "sig_kill" (opt_i (Shell_result.signal_number "SIGKILL"));
  line "sig_iot" (opt_i (Shell_result.signal_number "SIGIOT"));
  line "sig_poll" (opt_i (Shell_result.signal_number "SIGPOLL"));
  line "sig_lower" (opt_i (Shell_result.signal_number "sigterm"));
  line "sig_bogus" (opt_i (Shell_result.signal_number "SIGBOGUS"));
  line "sig_empty" (opt_i (Shell_result.signal_number ""));

  line "exitcode_0" (Shell_result.exit_code (Shell_result.output r1));
  line "exitcode_sigterm" (Shell_result.exit_code (Shell_result.output r2));
  line "exitcode_sigkill" (Shell_result.exit_code (Shell_result.output r3));
  let r7 : Shell_result.result =
    { info = info "s7" "completed" None (Some "SIGBOGUS"); capture = None }
  in
  line "exitcode_bogus" (Shell_result.exit_code (Shell_result.output r7));
  let r8 : Shell_result.result =
    { info = info "s8" "completed" None None; capture = None }
  in
  line "exitcode_none" (Shell_result.exit_code (Shell_result.output r8));

  notice_case "notice_ok" (Shell_result.output r1) None;
  notice_case "notice_timeout_1500" (Shell_result.output r2) (Some 1500);
  notice_case "notice_timeout_2000" (Shell_result.output r2) (Some 2000);
  notice_case "notice_timeout_none" (Shell_result.output r2) None;
  notice_case "notice_timeout_0" (Shell_result.output r2) (Some 0);
  notice_case "notice_timeout_123456" (Shell_result.output r2) (Some 123456);
  notice_case "notice_timeout_1234567" (Shell_result.output r2) (Some 1234567);
  notice_case "notice_timeout_100" (Shell_result.output r2) (Some 100);
  notice_case "notice_timeout_1" (Shell_result.output r2) (Some 1);
  notice_case "notice_timeout_999999" (Shell_result.output r2) (Some 999999);
  notice_case "notice_timeout_1234565" (Shell_result.output r2) (Some 1234565);
  notice_case "notice_timeout_1234575" (Shell_result.output r2) (Some 1234575);
  notice_case "notice_timeout_2500" (Shell_result.output r2) (Some 2500);
  notice_case "notice_timeout_100000000" (Shell_result.output r2) (Some 100000000);
  notice_case "notice_killed" (Shell_result.output r3) None;
  let r9 : Shell_result.result =
    { info = info "s9" "completed" (Some 2) None; capture = cap "err\n" false None }
  in
  notice_case "notice_exit2" (Shell_result.output r9) None;
  notice_case "notice_sigonly" (Shell_result.output r7) None;

  line "meta_r1" (meta_s (Shell_result.metadata (Shell_result.output r1)));
  line "meta_r2" (meta_s (Shell_result.metadata (Shell_result.output r2)));
  line "meta_r3" (meta_s (Shell_result.metadata (Shell_result.output r3)));
  line "meta_r9" (meta_s (Shell_result.metadata (Shell_result.output r9)));

  line "utf16_ascii" (string_of_int (Shell_result.utf16_length "hello"));
  line "utf16_empty" (string_of_int (Shell_result.utf16_length ""));
  line "utf16_mixed"
    (string_of_int
       (Shell_result.utf16_length "a\xc3\xa9\xe4\xb8\xad\xf0\x9f\x98\x80"));
  line "bgmeta_r1"
    (meta_s (Shell_result.background_metadata (Shell_result.output r1)));
  let r10 : Shell_result.result =
    { info = info "s10" "completed" (Some 0) None; capture = cap "" false None }
  in
  line "bgmeta_empty"
    (meta_s (Shell_result.background_metadata (Shell_result.output r10)));

  line "render" (Shell_result.background_render "a=\"1\"" "body");

  notif_case "notif_plain"
    (Shell_result.notification ~shell_id:"s1" ~command:"ls" ~state:"completed"
       ~text:"done" ());
  notif_case "notif_job"
    (Shell_result.notification ~shell_id:"s1" ~job_id:"job9" ~command:"ls -la"
       ~state:"completed" ~text:"done" ~output:(Shell_result.output r1) ());
  notif_case "notif_nojob_out"
    (Shell_result.notification ~shell_id:"s2" ~command:"sleep 9" ~state:"timeout"
       ~text:"t" ~output:(Shell_result.output r2) ());

  notif_case "user_r1" (Shell_result.user_notification r1);
  notif_case "user_r3" (Shell_result.user_notification r3);
  notif_case "user_r9" (Shell_result.user_notification r9);
  notif_case "user_r10" (Shell_result.user_notification r10);
  notif_case "user_r8" (Shell_result.user_notification r8)
