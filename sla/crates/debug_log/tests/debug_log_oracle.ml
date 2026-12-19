(* Differential oracle for debug_log: drives the real
   lib/debug_log.ml (with a Global_paths stub pinning the log
   dir) over the same cases as the SLA harness. stderr is
   redirected to a scratch file so announce lines can be
   canonicalized. *)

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
let bool_line label b = line label (if b then "true" else "false")

let stderr_path = "/tmp/ococ-dl-oracle-stderr.txt"
let log_dir = "/tmp/ococ-dl-oracle-log"

let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  with Sys_error _ -> ""

let stderr_text () =
  flush stderr;
  read_file stderr_path

let mask_digits s =
  let buf = Buffer.create (String.length s) in
  let in_digits = ref false in
  String.iter
    (fun c ->
      if c >= '0' && c <= '9' then begin
        if not !in_digits then Buffer.add_char buf 'D';
        in_digits := true
      end
      else begin
        Buffer.add_char buf c;
        in_digits := false
      end)
    s;
  Buffer.contents buf

let mask_after s key replacement =
  let n = String.length s and m = String.length key in
  let rec find i =
    if i + m > n then None
    else if String.sub s i m = key then Some i
    else find (i + 1)
  in
  match find 0 with
  | None -> s
  | Some i ->
      let start = i + m in
      let stop = ref start in
      while !stop < n && s.[!stop] <> ' ' do
        incr stop
      done;
      String.sub s 0 start ^ replacement ^ String.sub s !stop (n - !stop)

let norm_line s =
  s |> fun s -> mask_after s "exe=" "<exe>"
  |> fun s -> mask_after s "pid=" "<pid>"
  |> fun s -> mask_after s "ostype=" "?"
  |> fun s -> mask_after s "osrelease=" "?"
  |> fun s -> mask_after s "wsl_distro=" "?"

let strip_clock s =
  if String.length s > 13 then String.sub s 13 (String.length s - 13) else s

let log_lines path =
  read_file path |> String.split_on_char '\n'
  |> List.filter (fun l -> l <> "")
  |> List.map strip_clock

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then begin
      Array.iter
        (fun name -> rm_rf (Filename.concat path name))
        (Sys.readdir path);
      Unix.rmdir path
    end
    else Sys.remove path

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m > 0 && go 0

(* Formula oracle for os_description with injected facts (the
   real one reads /proc and env; contains_ci is the real one). *)
let os_desc os_type ostype osrelease wsl_distro wsl_interop =
  let wsl =
    Debug_log.contains_ci osrelease "microsoft"
    || Debug_log.contains_ci osrelease "wsl"
    || wsl_distro <> None || wsl_interop
  in
  Printf.sprintf "os_type=%s ostype=%s osrelease=%s wsl=%b%s" os_type
    (if ostype = "" then "?" else ostype)
    (if osrelease = "" then "?" else osrelease)
    wsl
    (match wsl_distro with Some d -> " wsl_distro=" ^ d | None -> "")

let () =
  (* Redirect stderr to a scratch file for announce checks. *)
  let fd =
    Unix.openfile stderr_path
      [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
      0o644
  in
  Unix.dup2 fd Unix.stderr;
  rm_rf log_dir;

  bool_line "env_none" (Debug_log.env_enabled ());
  let env_case label value =
    Unix.putenv "OPENCODE_DEBUG_LOG" value;
    bool_line label (Debug_log.env_enabled ())
  in
  env_case "env_1" "1";
  env_case "env_true" "true";
  env_case "env_TRUE" "TRUE";
  env_case "env_yes" "yes";
  env_case "env_0" "0";
  env_case "env_True" "True";
  env_case "env_empty" "";
  env_case "env_space1" " 1";

  bool_line "args_none" (Debug_log.args_enabled []);
  bool_line "args_debug" (Debug_log.args_enabled [ "--log-level"; "debug" ]);
  bool_line "args_ALL" (Debug_log.args_enabled [ "--log-level"; "ALL" ]);
  bool_line "args_trace" (Debug_log.args_enabled [ "--log-level"; "trace" ]);
  bool_line "args_info" (Debug_log.args_enabled [ "--log-level"; "info" ]);
  bool_line "args_eq_debug" (Debug_log.args_enabled [ "--log-level=debug" ]);
  bool_line "args_eq_empty" (Debug_log.args_enabled [ "--log-level=" ]);
  bool_line "args_bare" (Debug_log.args_enabled [ "--log-level" ]);
  bool_line "args_late"
    (Debug_log.args_enabled [ "--help"; "--log-level"; "all" ]);
  bool_line "args_first_wins"
    (Debug_log.args_enabled [ "--log-level"; "info"; "--log-level=debug" ]);
  bool_line "args_prefix_only" (Debug_log.args_enabled [ "--log-levelx=debug" ]);

  bool_line "ci_hit" (Debug_log.contains_ci "Hello World" "world");
  bool_line "ci_miss" (Debug_log.contains_ci "Hello" "z");
  bool_line "ci_empty_needle" (Debug_log.contains_ci "Hello" "");
  bool_line "ci_empty_hay" (Debug_log.contains_ci "" "a");
  bool_line "ci_exact" (Debug_log.contains_ci "AbC" "aBc");

  let redact_case label text = line label (Debug_log.redact text) in
  redact_case "red_plain" "hello world";
  redact_case "red_bearer" "Authorization: Bearer abc123XYZ";
  redact_case "red_bearer_lower" "bearer token.value-1_2";
  redact_case "red_sk" "key sk-abc123 end";
  redact_case "red_sk_mid" "xsk-abc";
  redact_case "red_ghp" "ghp_ABC123 rest";
  redact_case "red_pat" "github_pat_11ABC rest";
  redact_case "red_akia" "AKIAIOSFODNN7EXAMPLE end";
  redact_case "red_token_eq" "token=abc123&x=1";
  redact_case "red_token_colon" "token: abc123";
  redact_case "red_token_quoted" "\"token\": \"abc123\"";
  redact_case "red_tokens_word" "tokens are nice";
  redact_case "red_password" "password=hunter2 done";
  redact_case "red_apikey" "api_key: 'xyz-9'";
  redact_case "red_xapikey" "x-api-key: abc";
  redact_case "red_secret_no_value" "secret: ";
  redact_case "red_secret_punct" "secret: !bang";
  redact_case "red_auth" "authorization=Basic abc";
  redact_case "red_refresh" "refresh_token=zzz access_token=yyy";
  redact_case "red_bearer_no_token" "Bearer ";
  redact_case "red_sk_bare" "sk-";
  redact_case "red_upper_key" "TOKEN=ABC";
  redact_case "red_mixed" "a sk-live-1 b token: t2 c";

  line "trunc_short" (Debug_log.truncate "abc");
  line "trunc_exact" (Debug_log.truncate ~max:5 "abcde");
  line "trunc_over" (Debug_log.truncate ~max:5 "abcdef");
  line "trunc_zero" (Debug_log.truncate ~max:0 "abc");

  line "ts1" (Printf.sprintf "%04d%02d%02d-%02d%02d%02d" 2026 12 19 12 0 0);
  line "ts2" (Printf.sprintf "%04d%02d%02d-%02d%02d%02d" 2026 1 2 3 4 5);
  line "clock1" (Printf.sprintf "%02d:%02d:%02d.%03d" 1 2 3 4);
  line "clock2" (Printf.sprintf "%02d:%02d:%02d.%03d" 23 59 58 987);
  let clock_ms now =
    string_of_int (int_of_float ((now -. floor now) *. 1000.))
  in
  line "clock_ms1" (clock_ms 1000.1239);
  line "clock_ms2" (clock_ms 1000.9999);
  line "clock_ms3" (clock_ms 1000.0);

  line "os_plain" (norm_line (os_desc "Unix" "Linux" "6.8.0" None false));
  line "os_wsl_rel"
    (norm_line (os_desc "Unix" "Linux" "5.15-microsoft-standard" None false));
  line "os_wsl_distro"
    (norm_line (os_desc "Unix" "Linux" "6.8.0" (Some "Ubuntu") false));
  line "os_empty" (norm_line (os_desc "Unix" "" "" None false));
  line "os_interop" (norm_line (os_desc "Unix" "Linux" "6.8.0" None true));

  (* State machine scenarios. *)
  Unix.putenv "OPENCODE_DEBUG_LOG" "";
  Debug_log.reset_for_test ();
  bool_line "st_unset_enabled_noenv" (Debug_log.enabled ());
  Debug_log.init ();
  line "st_init_off"
    (match Debug_log.path () with Some _ -> "on" | None -> "off");
  Unix.putenv "OPENCODE_DEBUG_LOG" "1";
  bool_line "st_off_enabled" (Debug_log.enabled ());
  line "st_off_path"
    (match Debug_log.path () with Some p -> p | None -> "<none>");

  Debug_log.reset_for_test ();
  rm_rf log_dir;
  Debug_log.init ~version:"9.9" ();
  let path1 = Option.value (Debug_log.path ()) ~default:"" in
  line "st_init_on" (if path1 = "" then "off" else "on");
  line "st_on_basename" (mask_digits (Filename.basename path1));
  bool_line "st_on_enabled" (Debug_log.enabled ());
  let err1 = stderr_text () in
  let announce1 =
    err1 |> String.split_on_char '\n'
    |> List.find_opt (fun l -> contains l "opencode: debug log: ")
    |> Option.value ~default:""
  in
  line "st_on_announce" (mask_digits (announce1 ^ "\n"));
  let lines1 = log_lines path1 in
  line "st_on_lines"
    (String.concat "~" (List.map norm_line lines1));
  Debug_log.log "hello token=abc123 end";
  let lines2 = log_lines path1 in
  line "log_line1" (List.nth lines2 (List.length lines2 - 1));
  Debug_log.init ~version:"9.9" ();
  let path1b = Option.value (Debug_log.path ()) ~default:"" in
  line "st_init_again_path" (mask_digits (Filename.basename path1b));
  line "st_init_again_lines"
    (string_of_int (List.length (log_lines path1) - List.length lines2));

  Debug_log.reset_for_test ();
  rm_rf log_dir;
  Unix.putenv "OPENCODE_DEBUG_LOG" "0";
  let err_before = stderr_text () in
  Debug_log.init ~args:[ "--log-level"; "debug" ] ();
  line "st_args_on"
    (match Debug_log.path () with Some _ -> "on" | None -> "off");
  let err_after = stderr_text () in
  let delta =
    String.sub err_after (String.length err_before)
      (String.length err_after - String.length err_before)
  in
  line "st_args_announce" delta;

  Debug_log.reset_for_test ();
  rm_rf log_dir;
  let oc = open_out log_dir in
  close_out oc;
  Unix.putenv "OPENCODE_DEBUG_LOG" "1";
  Debug_log.init ();
  line "st_open_fail"
    (match Debug_log.path () with Some _ -> "on" | None -> "off");
  let err2 = stderr_text () in
  let fail_line =
    err2 |> String.split_on_char '\n'
    |> List.find_opt (fun l -> contains l "cannot open")
    |> Option.value ~default:""
  in
  line "st_open_fail_announce"
    (if contains fail_line "Not a directory" then
       "opencode: debug log disabled, cannot open <file>: Not a directory"
     else "opencode: debug log disabled, cannot open <other>");

  Debug_log.reset_for_test ();
  rm_rf log_dir;
  Unix.putenv "OPENCODE_TRANSPORT" "sq";
  Unix.putenv "OPENCODE_SQREQUEST" "/bin/sq";
  Debug_log.ensure ();
  let path5 = Option.value (Debug_log.path ()) ~default:"" in
  line "st_ensure_on" (if path5 = "" then "off" else "on");
  line "st_ensure_lines"
    (String.concat "~" (List.map norm_line (log_lines path5)))
