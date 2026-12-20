(* Differential oracle for credential_chain: runs the real
   lib/credential_chain.ml (oracle_src verbatim) against a
   scripted Http_engine stub, a real temp HOME tree, real
   /bin/sh credential_process commands and a fake openssl
   on PATH that records argv/stdin/key-file. The SLA
   harness mirrors every case against the injected
   CcWorld. *)

let esc = Http_engine.esc

let root =
  let dir = Filename.temp_file "cc-oracle-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let rec mkdir_p path =
  if path <> "" && path <> "/" && not (Sys.file_exists path) then begin
    mkdir_p (Filename.dirname path);
    Unix.mkdir path 0o755
  end

let write_file path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file_opt path =
  try
    let ic = open_in_bin path in
    let buf = Buffer.create 256 in
    (try
       while true do
         Buffer.add_channel buf ic 4096
       done
     with End_of_file -> ());
    close_in ic;
    Some (Buffer.contents buf)
  with _ -> None

(* Fake openssl: records argv (one per line), stdin, the
   key file contents and mode; prints fixed signature
   bytes; exit code from CC_OPENSSL_EXIT. *)
let () =
  mkdir_p (root ^ "/bin");
  mkdir_p (root ^ "/emptybin");
  write_file (root ^ "/bin/openssl")
    ("#!/bin/sh\n"
    ^ "printf '%s\\n' \"$@\" > \"$CC_OPENSSL_ARGV\"\n"
    ^ "cat > \"$CC_OPENSSL_STDIN\"\n"
    ^ "cp \"$4\" \"$CC_OPENSSL_KEY\" 2>/dev/null\n"
    ^ "stat -c %a \"$4\" > \"$CC_OPENSSL_MODE\" 2>/dev/null\n"
    ^ "printf 'SIG\\373\\377 bytes'\n"
    ^ "exit ${CC_OPENSSL_EXIT:-0}\n");
  Unix.chmod (root ^ "/bin/openssl") 0o755

let case_no = ref 0
let http_printed = ref 0
let home = ref ""
let env : (string * string) list ref = ref []
let getenv name = List.assoc_opt name !env
let runlog_path = root ^ "/runlog"
let openssl_argv_path = root ^ "/openssl_argv"
let openssl_stdin_path = root ^ "/openssl_stdin"
let openssl_key_path = root ^ "/openssl_key"
let openssl_mode_path = root ^ "/openssl_mode"

let begin_case name =
  incr case_no;
  home := Printf.sprintf "%s/case%d/home" root !case_no;
  mkdir_p !home;
  env := [ ("HOME", !home) ];
  Http_engine.reset ();
  http_printed := 0;
  List.iter
    (fun path -> try Sys.remove path with _ -> ())
    [ runlog_path; openssl_argv_path; openssl_stdin_path; openssl_key_path;
      openssl_mode_path ];
  Unix.putenv "PATH" (root ^ "/bin:/usr/bin:/bin");
  Unix.putenv "CC_OPENSSL_ARGV" openssl_argv_path;
  Unix.putenv "CC_OPENSSL_STDIN" openssl_stdin_path;
  Unix.putenv "CC_OPENSSL_KEY" openssl_key_path;
  Unix.putenv "CC_OPENSSL_MODE" openssl_mode_path;
  Unix.putenv "CC_OPENSSL_EXIT" "0";
  Printf.printf "case %s\n" name

let set_env key value = env := (key, value) :: !env
let home_path rel = !home ^ "/" ^ rel
let write_home rel content = write_file (home_path rel) content

let collected raw stderr status : Http_engine.collected =
  { raw; stderr; status; timed_out = false; too_large = false;
    engine = "stub" }

let http_raw raw = Http_engine.push (Ok (collected raw "" (Unix.WEXITED 0)))

let http_ok status body =
  http_raw
    (Printf.sprintf "HTTP/1.1 %d Status\r\ncontent-length: %d\r\n\r\n%s"
       status (String.length body) body)

let http_err message = Http_engine.push (Error message)

let http_nonzero raw stderr =
  Http_engine.push (Ok (collected raw stderr (Unix.WEXITED 7)))

(* Canonicalize volatile substrings in log lines:
   SigV4 datetime + signature, JWT assertion. *)
let replace_all text needle replacement =
  if needle = "" then text
  else
    let n = String.length needle and len = String.length text in
    let buf = Buffer.create len in
    let rec go i =
      if i + n <= len && String.sub text i n = needle then begin
        Buffer.add_string buf replacement;
        go (i + n)
      end
      else if i < len then begin
        Buffer.add_char buf text.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

let is_digit c = c >= '0' && c <= '9'
let is_hex c =
  is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let canonicalize line =
  let len = String.length line in
  let buf = Buffer.create len in
  let rec go i =
    if i < len then
      if i + 16 <= len
         && is_digit line.[i] && is_digit line.[i + 1]
         && is_digit line.[i + 2] && is_digit line.[i + 3]
         && is_digit line.[i + 4] && is_digit line.[i + 5]
         && is_digit line.[i + 6] && is_digit line.[i + 7]
         && line.[i + 8] = 'T'
         && is_digit line.[i + 9] && is_digit line.[i + 10]
         && is_digit line.[i + 11] && is_digit line.[i + 12]
         && is_digit line.[i + 13] && is_digit line.[i + 14]
         && line.[i + 15] = 'Z'
      then begin
        Buffer.add_string buf "<dt>";
        go (i + 16)
      end
      else if i + 13 + 64 <= len
              && String.sub line i 13 = "Signature\\x3d"
              && (let ok = ref true in
                  for j = 0 to 63 do
                    if not (is_hex line.[i + 13 + j]) then ok := false
                  done;
                  !ok)
      then begin
        Buffer.add_string buf "Signature\\x3d<sig>";
        go (i + 13 + 64)
      end
      else if i + 10 <= len && line.[i] = '/'
              && is_digit line.[i + 1] && is_digit line.[i + 2]
              && is_digit line.[i + 3] && is_digit line.[i + 4]
              && is_digit line.[i + 5] && is_digit line.[i + 6]
              && is_digit line.[i + 7] && is_digit line.[i + 8]
              && line.[i + 9] = '/'
      then begin
        Buffer.add_string buf "/<date>/";
        go (i + 10)
      end
      else begin
        Buffer.add_char buf line.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents buf

let assertion_replacement = ref ""

let print_http_log () =
  let lines = !Http_engine.log in
  let fresh =
    List.filteri (fun i _ -> i >= !http_printed) lines
  in
  http_printed := List.length lines;
  List.iter
    (fun line ->
      let line =
        if !assertion_replacement <> "" then
          replace_all line !assertion_replacement "<assertion>"
        else line
      in
      Printf.printf "%s\n" (canonicalize line))
    fresh;
  assertion_replacement := ""

let print_run_log () =
  (match read_file_opt runlog_path with
   | Some text ->
       List.iter
         (fun line ->
           if line <> "" then
             Printf.printf "%s\n"
               (replace_all line runlog_path "<runlog>"))
         (String.split_on_char '\n' text)
   | None -> ());
  match read_file_opt openssl_argv_path with
  | Some argv_text ->
      let argv =
        String.split_on_char '\n' argv_text
        |> List.filter (fun s -> s <> "")
      in
      let argv =
        "openssl"
        :: List.map
             (fun arg ->
               if
                 let needle = "opencode-cred-" in
                 let n = String.length needle in
                 let rec find i =
                   i + n <= String.length arg
                   && (String.sub arg i n = needle || find (i + 1))
                 in
                 find 0
               then "<tmp>"
               else arg)
             argv
      in
      let stdin_text =
        Option.value (read_file_opt openssl_stdin_path) ~default:""
      in
      ignore stdin_text;
      Printf.printf "run argv=[%s] input=<signing-input>\n"
        (String.concat ";" (List.map esc argv))
  | None -> ()

let print_cred cred =
  match cred with
  | None -> Printf.printf "cred=-\n"
  | Some (c : Provider_bedrock.credentials) ->
      Printf.printf "cred=%s|%s|%s|%s\n" (esc c.region)
        (esc c.access_key_id) (esc c.secret_access_key)
        (match c.session_token with Some t -> esc t | None -> "-")

let finish_cred cred =
  print_cred cred;
  print_http_log ();
  print_run_log ()

let finish_token token =
  (match token with
   | None -> Printf.printf "token=-\n"
   | Some t -> Printf.printf "token=%s\n" (esc t));
  print_http_log ();
  print_run_log ()

let line label value = Printf.printf "%s=%s\n" label (esc value)
let line_opt label = function
  | None -> Printf.printf "%s=-\n" label
  | Some value -> line label value

(* credential_process command that records its canonical
   run line, then runs [real]. *)
let process_command real =
  let command =
    Printf.sprintf "printf '%%s\\n' \"$CC_LINE\" >> %s; %s" runlog_path real
  in
  let canonical =
    Printf.sprintf "run argv=[/bin/sh;-c;%s] input=" (esc command)
  in
  Unix.putenv "CC_LINE" canonical;
  command

let base64url_decode text =
  let value_of c =
    if c >= 'A' && c <= 'Z' then Char.code c - 65
    else if c >= 'a' && c <= 'z' then Char.code c - 71
    else if c >= '0' && c <= '9' then Char.code c + 4
    else if c = '-' then 62
    else if c = '_' then 63
    else -1
  in
  let buf = Buffer.create (String.length text) in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      let v = value_of c in
      if v >= 0 then begin
        acc := (!acc lsl 6) lor v;
        bits := !bits + 6;
        if !bits >= 8 then begin
          bits := !bits - 8;
          Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
        end
      end)
    text;
  Buffer.contents buf

(* After a service_account flow: decode the recorded JWT,
   print header exactly and claims with iat/exp reduced to
   their difference; arm assertion canonicalization. *)
let print_jwt () =
  match read_file_opt openssl_stdin_path with
  | None -> Printf.printf "jwt=-\n"
  | Some signing_input -> (
      assertion_replacement :=
        signing_input ^ "."
        ^ Credential_chain.base64url "SIG\xfb\xff bytes";
      match String.split_on_char '.' signing_input with
      | [ header_b64; claims_b64 ] ->
          line "jwt_header" (base64url_decode header_b64);
          let claims_text = base64url_decode claims_b64 in
          (match Json.parse claims_text with
           | Ok json ->
               let get name =
                 match Json.find name json with
                 | Some (Json.String s) -> s
                 | Some (Json.Number n) -> n
                 | _ -> "-"
               in
               let iat = int_of_string (get "iat") in
               let exp = int_of_string (get "exp") in
               Printf.printf "jwt_claims=%s|%s|%s|exp-iat=%d\n"
                 (esc (get "iss")) (esc (get "scope")) (esc (get "aud"))
                 (exp - iat)
           | Error _ -> Printf.printf "jwt_claims=parse-error\n");
          let key_text =
            Option.value (read_file_opt openssl_key_path) ~default:"-"
          in
          line "temp_key" key_text;
          let mode =
            Option.value (read_file_opt openssl_mode_path) ~default:"-"
            |> String.trim
          in
          Printf.printf "temp_mode=%s\n" mode;
          let key_path =
            match read_file_opt openssl_argv_path with
            | Some text -> (
                match String.split_on_char '\n' text with
                | _ :: _ :: _ :: path :: _ -> path
                | _ -> "")
            | None -> ""
          in
          Printf.printf "temp_removed=%d\n"
            (if key_path <> "" && not (Sys.file_exists key_path) then 1
             else 0)
      | _ -> Printf.printf "jwt=malformed\n")

let region = "us-east-1"

(* ---------- pure helpers ---------- *)

let () =
  begin_case "pure-encode";
  line "url1" (Credential_chain.url_encode "a b/c~d_e.f-g");
  line "url2" (Credential_chain.url_encode "AZaz09-_.~");
  line "url3" (Credential_chain.url_encode "!*'()+,;:@[]");
  line "url4" (Credential_chain.url_encode "\xc3\xa9\x00\xff");
  line "form"
    (Credential_chain.form_encode
       [ ("a b", "x&y"); ("k", ""); ("=", "=") ]);
  line "b64_0" (Credential_chain.base64url "");
  line "b64_1" (Credential_chain.base64url "f");
  line "b64_2" (Credential_chain.base64url "fo");
  line "b64_3" (Credential_chain.base64url "foo");
  line "b64_4" (Credential_chain.base64url "foob");
  line "b64_bin" (Credential_chain.base64url "\xfb\xff\xfe");
  line "b64_hello" (Credential_chain.base64url "hello?");
  line_opt "xml1"
    (Credential_chain.xml_field "<a><Token>abc</Token></a>" "Token");
  line_opt "xml2" (Credential_chain.xml_field "<Token>abc" "Token");
  line_opt "xml3" (Credential_chain.xml_field "no tags" "Token");
  line_opt "xml4"
    (Credential_chain.xml_field "<Token></Token><Token>x</Token>" "Token");
  line_opt "xml5"
    (Credential_chain.xml_field "<Token2>x</Token2>" "Token")

let () =
  begin_case "pure-aws-json";
  let of_json text =
    match Json.parse text with
    | Ok json -> Credential_chain.aws_of_json ~region json
    | Error _ -> None
  in
  print_cred
    (of_json
       {|{"AccessKeyId":"AK","SecretAccessKey":"SK","Token":"TK"}|});
  print_cred
    (of_json
       {|{"accessKeyId":"ak2","secretAccessKey":"sk2","sessionToken":"st2"}|});
  print_cred
    (of_json
       {|{"AccessKeyId":"AK","accessKeyId":"ak2","SecretAccessKey":"SK","SessionToken":"ST"}|});
  print_cred (of_json {|{"AccessKeyId":"","SecretAccessKey":"SK"}|});
  print_cred (of_json {|{"AccessKeyId":"AK"}|});
  print_cred (of_json {|{"AccessKeyId":42,"SecretAccessKey":"SK"}|});
  print_cred (of_json {|["not","object"]|});
  print_cred
    (Credential_chain.aws_of_sts_xml ~region
       "<AssumeRoleResponse><AccessKeyId>AK</AccessKeyId>\
        <SecretAccessKey>SK</SecretAccessKey>\
        <SessionToken>ST</SessionToken></AssumeRoleResponse>");
  print_cred
    (Credential_chain.aws_of_sts_xml ~region
       "<AccessKeyId>AK</AccessKeyId><SecretAccessKey>SK</SecretAccessKey>");
  print_cred
    (Credential_chain.aws_of_sts_xml ~region "<AccessKeyId>AK</AccessKeyId>");
  print_cred
    (Credential_chain.aws_of_sts_xml ~region
       "<AccessKeyId></AccessKeyId><SecretAccessKey></SecretAccessKey>")

let () =
  begin_case "pure-endpoint-env-home";
  line "sts_default" (Credential_chain.sts_endpoint getenv region);
  set_env "AWS_ENDPOINT_URL" "https://generic.example";
  line "sts_generic" (Credential_chain.sts_endpoint getenv region);
  set_env "AWS_ENDPOINT_URL_STS" "https://sts.example";
  line "sts_specific" (Credential_chain.sts_endpoint getenv region);
  set_env "AWS_ENDPOINT_URL_STS" "";
  line "sts_empty_specific" (Credential_chain.sts_endpoint getenv region);
  line_opt "env_missing" (Credential_chain.env getenv "NOPE");
  set_env "EMPTY_VAR" "";
  line_opt "env_empty" (Credential_chain.env getenv "EMPTY_VAR");
  set_env "FULL_VAR" "value";
  line_opt "env_full" (Credential_chain.env getenv "FULL_VAR");
  line "home_set" (if Credential_chain.home getenv = !home then "home" else "?");
  env := [];
  line "home_unset" (Credential_chain.home getenv);
  set_env "HOME" "";
  line "home_empty" (Credential_chain.home getenv)

let () =
  begin_case "pure-ini";
  write_home "credentials"
    ("# comment\n"
    ^ "[default]\n"
    ^ "aws_access_key_id = AK-DEF\n"
    ^ "aws_secret_access_key=SK-DEF\n"
    ^ "; another comment\n"
    ^ "noequals line\n"
    ^ "dup = first\n"
    ^ "dup = second\n"
    ^ "[profile dev]\n"
    ^ "aws_access_key_id = AK-DEV-CRED\n"
    ^ "[dev]\n"
    ^ "aws_access_key_id = AK-DEV\n"
    ^ "empty =\n"
    ^ "= novalue-key\n"
    ^ "[ spaced ]\n"
    ^ "k = v\n"
    ^ "[unclosed\n"
    ^ "k2 = v2\n");
  write_home "config"
    ("[default]\n"
    ^ "aws_access_key_id = AK-CFG-DEF\n"
    ^ "region = eu-west-1\n"
    ^ "[profile dev]\n"
    ^ "aws_access_key_id = AK-CFG-DEV\n"
    ^ "aws_secret_access_key = SK-CFG-DEV\n"
    ^ "[profile]\n"
    ^ "k = profile-no-space\n"
    ^ "[profile  double]\n"
    ^ "k = double-space\n");
  let show label pairs =
    Printf.printf "%s=[%s]\n" label
      (String.concat ";"
         (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) pairs))
  in
  show "ini_cred_default"
    (Credential_chain.ini_profile ~config_file:false "default"
       (home_path "credentials"));
  show "ini_cred_dev"
    (Credential_chain.ini_profile ~config_file:false "dev"
       (home_path "credentials"));
  show "ini_cred_profile_dev"
    (Credential_chain.ini_profile ~config_file:false "profile dev"
       (home_path "credentials"));
  show "ini_cred_spaced"
    (Credential_chain.ini_profile ~config_file:false "spaced"
       (home_path "credentials"));
  show "ini_cred_unclosed"
    (Credential_chain.ini_profile ~config_file:false "unclosed"
       (home_path "credentials"));
  show "ini_cfg_default"
    (Credential_chain.ini_profile ~config_file:true "default"
       (home_path "config"));
  show "ini_cfg_dev"
    (Credential_chain.ini_profile ~config_file:true "dev"
       (home_path "config"));
  show "ini_cfg_profile"
    (Credential_chain.ini_profile ~config_file:true "profile"
       (home_path "config"));
  show "ini_cfg_double"
    (Credential_chain.ini_profile ~config_file:true "double"
       (home_path "config"));
  show "ini_missing"
    (Credential_chain.ini_profile ~config_file:false "default"
       (home_path "does-not-exist"));
  set_env "AWS_SHARED_CREDENTIALS_FILE" (home_path "credentials");
  set_env "AWS_CONFIG_FILE" (home_path "config");
  show "profile_values_dev"
    (Credential_chain.aws_profile_values getenv "dev");
  show "profile_values_default"
    (Credential_chain.aws_profile_values getenv "default")

let () =
  begin_case "pure-sign";
  line "sha_abc" (Provider_bedrock.sha256_hex "abc");
  line "sha_empty" (Provider_bedrock.sha256_hex "");
  line "sha_long"
    (Provider_bedrock.sha256_hex (String.make 200 'x'));
  let cred : Provider_bedrock.credentials =
    { region = "eu-west-1"; access_key_id = "AKIDEXAMPLE";
      secret_access_key = "wJalrXUtnFEMI/K7MDENG+bPxRfiCYEXAMPLEKEY";
      session_token = None }
  in
  let show label headers =
    Printf.printf "%s=[%s]\n" label
      (String.concat ";"
         (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) headers))
  in
  show "sign_basic"
    (Provider_bedrock.sign_request ~url:"https://sts.eu-west-1.amazonaws.com"
       ~headers:[ ("content-type", "application/x-www-form-urlencoded") ]
       ~body:"Action=AssumeRole&Version=2011-06-15" ~credentials:cred
       ~datetime:"20231114T221320Z" ~service:"sts" ());
  show "sign_token_query"
    (Provider_bedrock.sign_request
       ~url:"https://example.com/pa th/%2Fseg?b=2&a=1%202&a=0"
       ~headers:
         [ ("Content-Type", " text/plain "); ("x-custom", "v");
           ("host", "override.example") ]
       ~body:"" ~credentials:{ cred with session_token = Some "TOKEN" }
       ~datetime:"20240101T000000Z" ~service:"svc" ());
  show "sign_no_path"
    (Provider_bedrock.sign_request ~url:"http://169.254.170.2"
       ~headers:[] ~body:"x" ~credentials:cred
       ~datetime:"20240101T000000Z" ())

let () =
  begin_case "pure-well-known";
  env := [ ("HOME", "/home/test") ];
  line "wk_default" (Credential_chain.google_well_known_file getenv);
  set_env "APPDATA" "/appdata";
  line "wk_appdata" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "/cloudsdk";
  line "wk_cloudsdk" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "~";
  line "wk_tilde" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "~/gcloud";
  line "wk_tilde_slash" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "~other";
  line "wk_tilde_other" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "~/";
  line "wk_tilde_root" (Credential_chain.google_well_known_file getenv);
  set_env "CLOUDSDK_CONFIG" "/trailing/";
  line "wk_trailing" (Credential_chain.google_well_known_file getenv)

(* ---------- http parsing / curl argv ---------- *)

let http_case label ?(timeout = 10) ?(headers = []) ?body ~meth url =
  let result =
    Credential_chain.http ~timeout ~headers ?body ~meth url
  in
  (match result with
   | Ok (status, text) ->
       Printf.printf "%s=ok:%d:%s\n" label status (esc text)
   | Error message -> Printf.printf "%s=err:%s\n" label (esc message));
  print_http_log ()

let () =
  begin_case "http-parse";
  http_ok 200 "hello";
  http_case "h200" ~meth:"GET" "https://example.com/a";
  http_raw "HTTP/1.1 404 Not Found\ncontent-type: text/plain\n\nmissing";
  http_case "h404_lf" ~meth:"GET" "https://example.com/b";
  http_raw
    "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\nfinal";
  http_case "h100_skip" ~meth:"POST" ~body:"payload"
    "https://example.com/c";
  http_raw
    ("HTTP/1.1 200 Connection established\r\n\r\n"
    ^ "HTTP/1.1 201 Created\r\n\r\nmade");
  http_case "h_connect_skip" ~meth:"GET" "https://example.com/d";
  http_raw "garbage without newline";
  http_case "h_no_newline" ~meth:"GET" "https://example.com/e";
  http_raw "HTTP/1.1 abc Weird\r\n\r\nbody";
  http_case "h_bad_code" ~meth:"GET" "https://example.com/f";
  http_raw "HTTP/1.1 200 OK\r\nno-header-end";
  http_case "h_no_header_end" ~meth:"GET" "https://example.com/g";
  http_raw "200\r\n\r\nbody";
  http_case "h_one_part" ~meth:"GET" "https://example.com/h";
  http_raw "HTTP/1.1 0x10 Hex\r\n\r\nhexbody";
  http_case "h_hex_code" ~meth:"GET" "https://example.com/i";
  http_raw "HTTP/1.1 +200 Plus\r\n\r\nplusbody";
  http_case "h_plus_code" ~meth:"GET" "https://example.com/j";
  http_err "spawn failed";
  http_case "h_engine_err" ~meth:"GET" "https://example.com/k";
  http_nonzero "curl: (7) failed" "stderr text";
  http_case "h_nonzero_raw" ~meth:"GET" "https://example.com/l";
  http_nonzero "" "only stderr";
  http_case "h_nonzero_stderr" ~meth:"GET" "https://example.com/m"

let () =
  begin_case "http-curl-argv";
  http_ok 200 "x";
  http_case "c_get" ~meth:"GET" "https://example.com/";
  http_ok 200 "x";
  http_case "c_post_body" ~meth:"POST" ~body:"a=b"
    ~headers:[ ("content-type", "application/x-www-form-urlencoded");
               ("x-one", "1") ]
    "https://example.com/submit";
  http_ok 200 "x";
  http_case "c_post_empty" ~meth:"POST" "https://example.com/empty";
  http_ok 200 "x";
  http_case "c_put_empty" ~meth:"PUT" "https://example.com/empty";
  http_ok 200 "x";
  http_case "c_patch_lower" ~meth:"patch" "https://example.com/empty";
  http_ok 200 "x";
  http_case "c_delete_empty" ~meth:"DELETE" "https://example.com/empty";
  http_ok 200 "x";
  http_case "c_timeout" ~timeout:2 ~meth:"GET" "https://example.com/slow"

(* ---------- AWS chain ---------- *)

let aws_chain ?profile () =
  Credential_chain.aws_default_chain ~getenv ~region ?profile ()

let () =
  begin_case "aws-env";
  set_env "AWS_ACCESS_KEY_ID" "AK-ENV";
  set_env "AWS_SECRET_ACCESS_KEY" "SK-ENV";
  set_env "AWS_SESSION_TOKEN" "TK-ENV";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-env-empty-secret-falls-through";
  set_env "AWS_ACCESS_KEY_ID" "AK-ENV";
  set_env "AWS_SECRET_ACCESS_KEY" "";
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-sso-success";
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "sso_start_url = https://sso.example/start\n"
    ^ "sso_account_id = 123456789012\n"
    ^ "sso_role_name = Admin Role\n"
    ^ "sso_region = eu-central-1\n");
  mkdir_p (home_path ".aws/sso/cache");
  write_home ".aws/sso/cache/aaa.txt" "not json";
  write_home ".aws/sso/cache/bbb.json" {|{"startUrl":"https://other","accessToken":"wrong"}|};
  write_home ".aws/sso/cache/ccc.json" "not json either";
  write_home ".aws/sso/cache/ddd.json"
    {|{"startUrl":"https://sso.example/start","accessToken":"sso-token"}|};
  http_ok 200
    {|{"roleCredentials":{"accessKeyId":"AK-SSO","secretAccessKey":"SK-SSO","sessionToken":"TK-SSO"}}|};
  finish_cred (aws_chain ())

let () =
  begin_case "aws-sso-no-cache-then-shared";
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "sso_start_url = https://sso.example/start\n"
    ^ "sso_account_id = 123456789012\n"
    ^ "sso_role_name = Admin\n"
    ^ "aws_access_key_id = AK-SHARED\n"
    ^ "aws_secret_access_key = SK-SHARED\n");
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-web-identity";
  write_home "token.txt" "  jwt-token\n";
  set_env "AWS_WEB_IDENTITY_TOKEN_FILE" (home_path "token.txt");
  set_env "AWS_ROLE_ARN" "arn:aws:iam::123456789012:role/Web";
  http_ok 200
    ("<AssumeRoleWithWebIdentityResponse><AccessKeyId>AK-WEB</AccessKeyId>"
    ^ "<SecretAccessKey>SK-WEB</SecretAccessKey>"
    ^ "<SessionToken>TK-WEB</SessionToken></AssumeRoleWithWebIdentityResponse>");
  finish_cred (aws_chain ())

let () =
  begin_case "aws-web-identity-custom-session-endpoint-fail";
  write_home "token.txt" "jwt";
  set_env "AWS_WEB_IDENTITY_TOKEN_FILE" (home_path "token.txt");
  set_env "AWS_ROLE_ARN" "arn:aws:iam::1:role/Web";
  set_env "AWS_ROLE_SESSION_NAME" "my session";
  set_env "AWS_ENDPOINT_URL_STS" "https://sts.custom.example/";
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  http_ok 403 "<Error>denied</Error>";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-shared-static-profile-env";
  write_home ".aws/credentials"
    ("[dev]\n"
    ^ "aws_access_key_id = AK-DEV\n"
    ^ "aws_secret_access_key = SK-DEV\n"
    ^ "aws_session_token = TK-DEV\n");
  set_env "AWS_PROFILE" "dev";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-shared-config-profile-arg";
  write_home ".aws/config"
    ("[profile prod]\n"
    ^ "aws_access_key_id = AK-PROD\n"
    ^ "aws_secret_access_key = SK-PROD\n");
  finish_cred (aws_chain ~profile:"prod" ())

let () =
  begin_case "aws-static-assume-role";
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "aws_access_key_id = AK-STATIC\n"
    ^ "aws_secret_access_key = SK-STATIC\n"
    ^ "aws_session_token = TK-STATIC\n"
    ^ "role_arn = arn:aws:iam::123456789012:role/Assumed\n"
    ^ "role_session_name = sess\n"
    ^ "external_id = ext-1\n"
    ^ "mfa_serial = arn:aws:iam::123456789012:mfa/user\n");
  http_ok 200
    ("<AssumeRoleResponse><AccessKeyId>AK-ASSUMED</AccessKeyId>"
    ^ "<SecretAccessKey>SK-ASSUMED</SecretAccessKey>"
    ^ "<SessionToken>TK-ASSUMED</SessionToken></AssumeRoleResponse>");
  finish_cred (aws_chain ())

let () =
  begin_case "aws-static-assume-fails-fallback";
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "aws_access_key_id = AK-STATIC\n"
    ^ "aws_secret_access_key = SK-STATIC\n"
    ^ "role_arn = arn:aws:iam::1:role/Assumed\n");
  http_err "network down";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-credential-process";
  let command =
    process_command
      "printf '{\"AccessKeyId\":\"AK-PROC\",\"SecretAccessKey\":\"SK-PROC\",\"SessionToken\":\"TK-PROC\"}'"
  in
  write_home ".aws/credentials"
    ("[default]\ncredential_process = " ^ command ^ "\n");
  finish_cred (aws_chain ())

let () =
  begin_case "aws-credential-process-fail";
  let command = process_command "printf 'oops'; exit 3" in
  write_home ".aws/credentials"
    ("[default]\ncredential_process = " ^ command ^ "\n");
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-credential-process-bad-json";
  let command = process_command "printf 'not json'" in
  write_home ".aws/credentials"
    ("[default]\ncredential_process = " ^ command ^ "\n");
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-source-profile-assume";
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "role_arn = arn:aws:iam::123456789012:role/Chained\n"
    ^ "source_profile = base\n"
    ^ "[base]\n"
    ^ "aws_access_key_id = AK-BASE\n"
    ^ "aws_secret_access_key = SK-BASE\n");
  http_ok 200
    ("<AssumeRoleResponse><AccessKeyId>AK-CHAINED</AccessKeyId>"
    ^ "<SecretAccessKey>SK-CHAINED</SecretAccessKey></AssumeRoleResponse>");
  finish_cred (aws_chain ())

let () =
  begin_case "aws-source-profile-depth";
  let buf = Buffer.create 512 in
  for i = 0 to 7 do
    Printf.bprintf buf "[p%d]\nrole_arn = arn:aws:iam::1:role/R%d\nsource_profile = p%d\n"
      i i (i + 1)
  done;
  Buffer.add_string buf
    "[p8]\naws_access_key_id = AK-DEEP\naws_secret_access_key = SK-DEEP\n";
  write_home ".aws/credentials" (Buffer.contents buf);
  set_env "AWS_PROFILE" "p0";
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-container-full-uri-token-env";
  set_env "AWS_CONTAINER_CREDENTIALS_FULL_URI"
    "http://169.254.170.2/v2/credentials/abc";
  set_env "AWS_CONTAINER_AUTHORIZATION_TOKEN" "container-token";
  http_ok 200
    {|{"AccessKeyId":"AK-CONT","SecretAccessKey":"SK-CONT","Token":"TK-CONT"}|};
  finish_cred (aws_chain ())

let () =
  begin_case "aws-container-relative-token-file";
  write_home "container-token.txt" "  file-token\n";
  set_env "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI" "/v2/credentials/xyz";
  set_env "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE"
    (home_path "container-token.txt");
  http_ok 200 {|{"AccessKeyId":"AK-CONT2","SecretAccessKey":"SK-CONT2"}|};
  finish_cred (aws_chain ())

let () =
  begin_case "aws-imds-success";
  http_ok 200 "imds-token\n";
  http_ok 200 "my-role\n";
  http_ok 200
    {|{"AccessKeyId":"AK-IMDS","SecretAccessKey":"SK-IMDS","Token":"TK-IMDS"}|};
  finish_cred (aws_chain ())

let () =
  begin_case "aws-imds-token-fails-custom-endpoint";
  set_env "AWS_EC2_METADATA_SERVICE_ENDPOINT" "http://127.0.0.1:9999";
  http_ok 404 "no token";
  http_ok 200 "role2";
  http_ok 200 {|{"AccessKeyId":"AK-IMDS2","SecretAccessKey":"SK-IMDS2"}|};
  finish_cred (aws_chain ())

let () =
  begin_case "aws-imds-disabled";
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ())

let () =
  begin_case "aws-imds-role-fails";
  http_err "timeout";
  http_ok 404 "no role";
  finish_cred (aws_chain ())

(* ---------- Google ADC ---------- *)

let google_token () = Credential_chain.google_adc_token ~getenv ()

let authorized_user_json =
  {|{"type":"authorized_user","client_id":"cid","client_secret":"csecret","refresh_token":"rtoken"}|}

let () =
  begin_case "google-authorized-user-env-file";
  write_home "adc.json" authorized_user_json;
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.auth","expires_in":3600}|};
  finish_token (google_token ())

let () =
  begin_case "google-authorized-user-missing-field-metadata";
  write_home "adc.json"
    {|{"type":"authorized_user","client_id":"cid","client_secret":"csecret"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.meta"}|};
  finish_token (google_token ())

let () =
  begin_case "google-service-account";
  write_home "adc.json"
    {|{"type":"service_account","client_email":"svc@proj.iam.gserviceaccount.com","private_key":"-----BEGIN PRIVATE KEY-----\nFAKEKEY\n-----END PRIVATE KEY-----\n","private_key_id":"kid-1"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.sa"}|};
  let token = google_token () in
  print_jwt ();
  finish_token token

let () =
  begin_case "google-service-account-custom-uri-no-kid";
  write_home "adc.json"
    {|{"type":"service_account","client_email":"svc@example.com","private_key":"KEYDATA","token_uri":"https://oauth2.example/token"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.sa2"}|};
  let token = google_token () in
  print_jwt ();
  finish_token token

let () =
  begin_case "google-service-account-openssl-fails";
  write_home "adc.json"
    {|{"type":"service_account","client_email":"svc@example.com","private_key":"KEYDATA"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  Unix.putenv "CC_OPENSSL_EXIT" "1";
  set_env "NO_GCE_CHECK" "true";
  let token = google_token () in
  print_jwt ();
  finish_token token

let () =
  begin_case "google-service-account-openssl-missing";
  write_home "adc.json"
    {|{"type":"service_account","client_email":"svc@example.com","private_key":"KEYDATA"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  Unix.putenv "PATH" (root ^ "/emptybin");
  set_env "NO_GCE_CHECK" "true";
  finish_token (google_token ())

let () =
  begin_case "google-impersonated";
  write_home "adc.json"
    ({|{"type":"impersonated_service_account","service_account_impersonation_url":"https://iamcredentials.googleapis.com/v1/projects/-/serviceAccounts/target@proj.iam.gserviceaccount.com:generateAccessToken","source_credentials":|}
    ^ authorized_user_json ^ "}");
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.source"}|};
  http_ok 200 {|{"access_token":"ya29.impersonated"}|};
  finish_token (google_token ())

let () =
  begin_case "google-external-file";
  write_home "subject.txt" "  subject-jwt\n";
  write_home "adc.json"
    (Printf.sprintf
       {|{"type":"external_account","audience":"//iam.googleapis.com/projects/123/locations/global/workloadIdentityPools/pool/providers/prov","subject_token_type":"urn:ietf:params:oauth:token-type:jwt","credential_source":{"file":"%s"}}|}
       (home_path "subject.txt"));
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.external"}|};
  finish_token (google_token ())

let () =
  begin_case "google-external-url-text";
  write_home "adc.json"
    {|{"type":"external_account","audience":"aud","subject_token_type":"urn:ietf:params:oauth:token-type:jwt","token_url":"https://sts.example/v1/token","credential_source":{"url":"https://metadata.example/token","headers":{"Metadata":"true","X-Num":42}}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 "  url-subject\n";
  http_ok 200 {|{"access_token":"ya29.exturl"}|};
  finish_token (google_token ())

let () =
  begin_case "google-external-url-json";
  write_home "adc.json"
    {|{"type":"external_account","audience":"aud","subject_token_type":"urn:ietf:params:oauth:token-type:id_token","credential_source":{"url":"https://metadata.example/token","format":"json","subject_token_field_name":"id_token"}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"id_token":"json-subject","other":1}|};
  http_ok 200 {|{"access_token":"ya29.extjson"}|};
  finish_token (google_token ())

let () =
  begin_case "google-external-url-json-missing-field";
  write_home "adc.json"
    {|{"type":"external_account","audience":"aud","subject_token_type":"t","credential_source":{"url":"https://metadata.example/token","format":"json","subject_token_field_name":"id_token"}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  set_env "NO_GCE_CHECK" "true";
  http_ok 200 {|{"other":"x"}|};
  finish_token (google_token ())

let () =
  begin_case "google-unknown-type";
  write_home "adc.json" {|{"type":"mystery","client_id":"cid"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  set_env "NO_GCE_CHECK" "true";
  finish_token (google_token ())

let () =
  begin_case "google-well-known-file";
  write_home ".config/gcloud/application_default_credentials.json"
    authorized_user_json;
  http_ok 200 {|{"access_token":"ya29.wellknown"}|};
  finish_token (google_token ())

let () =
  begin_case "google-cloudsdk-config";
  write_home "gcloudcfg/application_default_credentials.json"
    authorized_user_json;
  set_env "CLOUDSDK_CONFIG" "~/gcloudcfg";
  http_ok 200 {|{"access_token":"ya29.cloudsdk"}|};
  finish_token (google_token ())

let () =
  begin_case "google-metadata-default";
  http_ok 200 {|{"access_token":"ya29.gce"}|};
  finish_token (google_token ())

let () =
  begin_case "google-metadata-host-variants";
  set_env "GCE_METADATA_HOST" "169.254.169.254";
  http_ok 200 {|{"access_token":"ya29.host1"}|};
  finish_token (google_token ());
  Http_engine.reset ();
  http_printed := 0;
  set_env "GCE_METADATA_HOST" "https://metadata.example:8443";
  http_ok 200 {|{"access_token":"ya29.host2"}|};
  finish_token (google_token ());
  Http_engine.reset ();
  http_printed := 0;
  set_env "GCE_METADATA_HOST" "https:/";
  http_ok 200 {|{"access_token":"ya29.host3"}|};
  finish_token (google_token ())

let () =
  begin_case "google-metadata-disabled";
  set_env "NO_GCE_CHECK" "true";
  finish_token (google_token ())

let () =
  begin_case "google-token-endpoint-non200";
  write_home "adc.json" authorized_user_json;
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  set_env "NO_GCE_CHECK" "true";
  http_ok 400 {|{"error":"invalid_grant"}|};
  finish_token (google_token ())

let () =
  begin_case "google-token-missing-in-response";
  write_home "adc.json" authorized_user_json;
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  set_env "NO_GCE_CHECK" "true";
  http_ok 200 {|{"expires_in":3600}|};
  finish_token (google_token ())

let () =
  begin_case "google-adc-file-bad-json-metadata";
  write_home "adc.json" "{not json";
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  http_ok 200 {|{"access_token":"ya29.fallback"}|};
  finish_token (google_token ())

let () =
  begin_case "read-file-face";
  write_home "plain.txt" "contents here";
  line_opt "read_ok"
    (Credential_chain.read_file (home_path "plain.txt"));
  line_opt "read_missing"
    (Credential_chain.read_file (home_path "nope.txt"));
  line_opt "read_dir" (Credential_chain.read_file !home)

(* ---------- extra failure branches ---------- *)

let () =
  begin_case "extra-http-status-grammar";
  http_raw "HTTP/1.1 2_00 Underscore\r\n\r\nunder";
  http_case "x_underscore" ~meth:"GET" "https://example.com/u";
  http_raw "HTTP/1.1 9999999999999999999 Big\r\n\r\nbig";
  http_case "x_overflow" ~meth:"GET" "https://example.com/v";
  http_raw "HTTP/1.1  200 DoubleSpace\r\n\r\nds";
  http_case "x_double_space" ~meth:"GET" "https://example.com/w";
  http_raw "HTTP/1.1 199 Early\r\n\r\nHTTP/1.1 200 OK\r\n\r\nafter199";
  http_case "x_199_skip" ~meth:"GET" "https://example.com/x";
  http_raw "HTTP/1.1 200 established\r\n\r\nnotskipped";
  http_case "x_established_short" ~meth:"GET" "https://example.com/y"

let () =
  begin_case "extra-aws-failures";
  (* SSO portal non-200, then shared static wins. *)
  write_home ".aws/credentials"
    ("[default]\n"
    ^ "sso_start_url = https://sso.example/start\n"
    ^ "sso_account_id = 1\n"
    ^ "sso_role_name = Admin\n"
    ^ "aws_access_key_id = AK-FALLBACK\n"
    ^ "aws_secret_access_key = SK-FALLBACK\n");
  mkdir_p (home_path ".aws/sso/cache");
  write_home ".aws/sso/cache/tok.json"
    {|{"startUrl":"https://sso.example/start","accessToken":"tok"}|};
  http_ok 403 "denied";
  finish_cred (aws_chain ());
  (* Web identity token file missing. *)
  Http_engine.reset ();
  http_printed := 0;
  env := [ ("HOME", !home) ];
  set_env "AWS_SHARED_CREDENTIALS_FILE" (home_path "none-cred");
  set_env "AWS_CONFIG_FILE" (home_path "none-config");
  set_env "AWS_WEB_IDENTITY_TOKEN_FILE" (home_path "no-token.txt");
  set_env "AWS_ROLE_ARN" "arn:aws:iam::1:role/Web";
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  finish_cred (aws_chain ());
  (* Container token file missing + http failure. *)
  Http_engine.reset ();
  http_printed := 0;
  env := [ ("HOME", !home) ];
  set_env "AWS_SHARED_CREDENTIALS_FILE" (home_path "none-cred");
  set_env "AWS_CONFIG_FILE" (home_path "none-config");
  set_env "AWS_CONTAINER_CREDENTIALS_FULL_URI" "http://169.254.170.2/creds";
  set_env "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE" (home_path "nope.txt");
  set_env "AWS_EC2_METADATA_DISABLED" "true";
  http_ok 500 "boom";
  finish_cred (aws_chain ());
  (* IMDS credentials body not json. *)
  Http_engine.reset ();
  http_printed := 0;
  env := [ ("HOME", !home) ];
  set_env "AWS_SHARED_CREDENTIALS_FILE" (home_path "none-cred");
  set_env "AWS_CONFIG_FILE" (home_path "none-config");
  http_ok 200 "tok";
  http_ok 200 "role";
  http_ok 200 "not json";
  finish_cred (aws_chain ())

let () =
  begin_case "extra-google-failures";
  (* Impersonated source fails. *)
  write_home "adc.json"
    {|{"type":"impersonated_service_account","service_account_impersonation_url":"https://iam.example/gen","source_credentials":{"type":"authorized_user","client_id":"cid"}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc.json");
  set_env "NO_GCE_CHECK" "true";
  finish_token (google_token ());
  (* External account without file or url. *)
  Http_engine.reset ();
  http_printed := 0;
  write_home "adc2.json"
    {|{"type":"external_account","audience":"aud","subject_token_type":"t","credential_source":{}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc2.json");
  finish_token (google_token ());
  (* External url fetch fails. *)
  Http_engine.reset ();
  http_printed := 0;
  write_home "adc3.json"
    {|{"type":"external_account","audience":"aud","subject_token_type":"t","credential_source":{"url":"https://metadata.example/token"}}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc3.json");
  http_err "dns failed";
  finish_token (google_token ());
  (* Service account missing email. *)
  Http_engine.reset ();
  http_printed := 0;
  write_home "adc4.json"
    {|{"type":"service_account","private_key":"KEY"}|};
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc4.json");
  finish_token (google_token ());
  (* Authorized user token POST engine error. *)
  Http_engine.reset ();
  http_printed := 0;
  write_home "adc5.json" authorized_user_json;
  set_env "GOOGLE_APPLICATION_CREDENTIALS" (home_path "adc5.json");
  http_err "connection reset";
  finish_token (google_token ())
