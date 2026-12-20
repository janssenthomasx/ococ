(* http_server oracle: real lib/http_server.ml + real json/protocol/
   server_auth/server9; scripted stubs for Provider_bedrock (extracted
   real sha256/hmac/base64), Openapi, Web_bundle, Global_paths,
   Which_util. fd surface via Unix.socketpair / loopback listen.
   Output: label=value lines, values escaped (\\ \n \r \t \xNN). *)

module H = Http_server

let () = Printexc.record_backtrace false

(* The native server runtime ignores SIGPIPE (writes raise EPIPE);
   the bytecode oracle must opt in so fd_write_epipe exercises the
   EPIPE path instead of dying on the signal. *)
let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if c = '\n' then Buffer.add_string buf "\\n"
      else if c = '\r' then Buffer.add_string buf "\\r"
      else if c = '\t' then Buffer.add_string buf "\\t"
      else if code >= 0x20 && code < 0x7f then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" code)
    s;
  Buffer.contents buf

let p label value =
  Printf.printf "%s=%s\n" label (esc value);
  flush stdout
let pi label value = p label (string_of_int value)
let pb label value = p label (if value then "true" else "false")
let po label = function None -> p label "none" | Some v -> p label ("some:" ^ v)
let sha s = Provider_bedrock.sha256_hex s
let psha label s =
  p label (Printf.sprintf "len=%d sha=%s" (String.length s) (sha s))

let show_pairs pairs =
  String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) pairs)

let show_response (r : H.response) =
  Printf.sprintf "status=%d headers=[%s] body=%s" r.status
    (show_pairs r.headers) (esc r.body)

let show_response_sha (r : H.response) =
  Printf.sprintf "status=%d headers=[%s] bodylen=%d bodysha=%s" r.status
    (show_pairs r.headers) (String.length r.body) (sha r.body)

let show_request (r : H.request) =
  Printf.sprintf "method=%s path=%s query=[%s] headers=[%s] body=%s"
    r.method_ r.path (show_pairs r.query) (show_pairs r.headers)
    (esc r.body)

let req ?(method_ = "GET") ?(query = []) ?(headers = []) ?(body = "") path :
    H.request =
  { H.method_; path; query; headers; body }

(* scripted handler *)
type action =
  | ARespond of int * (string * string) list * string
  | ANone
  | AFail of string
  | ASys of string
  | AUnix

let rules : (string * action) list ref = ref []
let handler_log : string list ref = ref []

let handler (request : H.request) (route : Protocol.route) params =
  handler_log :=
    Printf.sprintf "%s %s op=%s params=[%s]" request.method_ request.path
      route.Protocol.operation (show_pairs params)
    :: !handler_log;
  match List.assoc_opt route.Protocol.operation !rules with
  | Some (ARespond (status, headers, body)) ->
      Some { H.status; headers; body }
  | Some AFail msg -> failwith msg
  | Some ASys msg -> raise (Sys_error msg)
  | Some AUnix -> raise (Unix.Unix_error (Unix.EPIPE, "write", ""))
  | Some ANone | None -> None

let reset_handler () =
  rules := [];
  handler_log := []

let show_log label =
  p label (String.concat "|" (List.rev !handler_log))

let defect_lines : string list ref = ref []
let () = H.defect_log := fun line -> defect_lines := line :: !defect_lines

let show_defect_log label =
  p label (String.concat "|" (List.rev !defect_lines));
  defect_lines := []

let tmp_root =
  match Sys.getenv_opt "HS_TMP" with Some d -> d | None -> "/tmp/hs-oracle"

let mkdir_p dir =
  let rec go d =
    if d <> "" && d <> "/" && not (Sys.file_exists d) then begin
      go (Filename.dirname d);
      try Unix.mkdir d 0o755 with _ -> ()
    end
  in
  go dir

let write_file path content =
  mkdir_p (Filename.dirname path);
  let ch = open_out_bin path in
  output_string ch content;
  close_out ch

let () =
  (* ---- percent / query / target ---- *)
  let pct_cases =
    [ ""; "abc"; "a+b"; "%41%42"; "%4"; "%zz"; "%"; "a%2fb"; "%C3%A9";
      "100%"; "%4g"; "++"; "%25"; "x%00y" ]
  in
  List.iteri
    (fun i s -> p (Printf.sprintf "pct%d" i) (H.percent_decode s))
    pct_cases;
  let pct_path_cases =
    [ ""; "/"; "/api/info"; "/%61pi/info"; "/%61uth/x"; "/a%2Fb";
      "/a%5Cb"; "/a%3Fb"; "/a%23b"; "/a+b"; "/%41pi"; "/x/%61pi";
      "/api%2finfo"; "relative"; "/%zz"; "/a%2fb/c"; "/%61%70%69";
      "/auth%2fx"; "//api"; "/%2e%2e/x" ]
  in
  List.iteri
    (fun i s -> p (Printf.sprintf "pctpath%d" i) (H.percent_decode_path s))
    pct_path_cases;
  let query_cases =
    [ ""; "a=1&b=2"; "a"; "a="; "=v"; "a=1&&b=2"; "a+b=c+d"; "a=%41";
      "a=1&a=2"; "a=b=c"; "&"; "a=%zz"; "x=1;y=2" ]
  in
  List.iteri
    (fun i s -> p (Printf.sprintf "query%d" i) (show_pairs (H.parse_query s)))
    query_cases;
  let target_cases =
    [ "/api/info"; "/api/info#frag"; "/api/info?a=1#frag"; "/x?";
      "/x?#f"; "#only"; ""; "/a#b?c=1"; "/x?a=1&b" ]
  in
  List.iteri
    (fun i s ->
      let path, query = H.split_target s in
      p (Printf.sprintf "target%d" i) (path ^ " | " ^ show_pairs query))
    target_cases;
  let trim_cases = [ ""; "  x  "; "\tx\t"; "x\r"; " \t "; "a b"; "\rx" ] in
  List.iteri
    (fun i s -> p (Printf.sprintf "trim%d" i) (H.trim s))
    trim_cases;
  let r0 =
    req ~query:[ ("a", "1"); ("a", "2") ]
      ~headers:[ ("x-test", "v"); ("host", "h") ] "/p"
  in
  po "header_hit" (H.header r0 "X-TEST");
  po "header_miss" (H.header r0 "nope");
  po "query_hit" (H.query_param r0 "a");
  po "query_miss" (H.query_param r0 "z");

  (* ---- chunked decode ---- *)
  let chunk_cases =
    [ "0\r\n\r\n"; "3\r\nabc\r\n0\r\n\r\n"; "3;ext=1\r\nabc\r\n0\r\n";
      "A\r\n0123456789\r\n0\r\n"; "a\n0123456789\n0\n";
      "zz\r\nabc\r\n"; "5\r\nabc\r\n"; ""; "3\r\nabc";
      "3\r\nabc\r\n0\r\nX-T: 1\r\n\r\n"; " 3 \r\nabc\r\n0\r\n";
      "-1\r\nabc\r\n"; "3\r\nabcXX0\r\n\r\n"; "0\n"; "10\r\nshort" ]
  in
  List.iteri
    (fun i s ->
      match H.decode_chunked s with
      | Ok body -> p (Printf.sprintf "chunk%d" i) ("ok:" ^ body)
      | Error e -> p (Printf.sprintf "chunk%d" i) ("err:" ^ e))
    chunk_cases;

  (* ---- parse_request ---- *)
  let parse_cases =
    [ "GET /api/info HTTP/1.1\r\nHost: example\r\n\r\n";
      "GET /api/info?a=1&b=x+y HTTP/1.1\r\nHost: h\r\nX-A: 1\r\nX-A: 2\r\nCookie: a=1\r\nCookie: b=2\r\n\r\n";
      "GET /x HTTP/1.0\r\n\r\n";
      "GET /x HTTP/1.1\r\n\r\n";
      "GET /x HTTP/2.0\r\nHost: h\r\n\r\n";
      "GET /x\r\nHost: h\r\n\r\n";
      "GET  /x  HTTP/1.1\r\nHost: h\r\n\r\n";
      "get /x HTTP/1.1\r\nHost: h\r\n\r\n";
      "GET /x HTTP/1.1\r\nBadLine\r\n\r\n";
      "GET /x HTTP/1.1\r\nBad Name: v\r\nHost: h\r\n\r\n";
      "GET /x HTTP/1.1\r\n: v\r\nHost: h\r\n\r\n";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\nContent-Length: 3\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\nContent-Length: 4\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: -1\r\n\r\n";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3.5\r\n\r\n";
      "POST /x HTTP/1.1\r\nHost: h\r\nContent-Length: 5\r\n\r\nabc";
      "POST /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\nabcdef";
      "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n";
      "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: gzip, chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n";
      "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: Chunked\r\n\r\nzz\r\n";
      "POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: identity\r\nContent-Length: 2\r\n\r\nab";
      "GET /x HTTP/1.1\r\nHost: h\r\nX-Raw-Path: /spoof\r\n\r\n";
      "GET /api/info#frag HTTP/1.1\r\nHost: h\r\n\r\n";
      "GET /%61pi/info HTTP/1.1\r\nHost: h\r\n\r\n";
      "GET /a%2Fb?x=%41 HTTP/1.1\r\nHost: h\r\n\r\n";
      "";
      "GET /x HTTP/1.1\r\nHost: h\r\n";
      "GET /x HTTP/1.1\nHost: h\n\n";
      "\r\n\r\n";
      "GET /x HTTP/1.1\r\nHost: h\r\nX-Empty:\r\nX-Space:   v  \r\n\r\n";
      "POST /x HTTP/1.1\r\nHost: h\r\n\r\nrawbody-no-cl";
      "GET /x HTTP/1.1\r\nHOST: h\r\n\r\n";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 03\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: +3\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 0x3\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3_0\r\n\r\nabc";
      "GET /x HTTP/1.1\r\nHost: h\r\nContent-Length: 999999999999999999999\r\n\r\nabc";
      "OPTIONS * HTTP/1.1\r\nHost: h\r\n\r\n";
      "GET http://example.com/api/info HTTP/1.1\r\nHost: h\r\n\r\n" ]
  in
  List.iteri
    (fun i s ->
      match H.parse_request s with
      | Ok r -> p (Printf.sprintf "parse%d" i) ("ok:" ^ show_request r)
      | Error e -> p (Printf.sprintf "parse%d" i) ("err:" ^ e))
    parse_cases;

  (* ---- js_number ---- *)
  let num_cases =
    [ ""; " "; "0"; "-0"; "42"; " 42 "; "+42"; "3.14"; ".5"; "5.";
      "1e3"; "1E-3"; "1e+3"; "0x1F"; "0Xff"; "0b101"; "0o17"; "-0x10";
      "0x"; "0xg"; "0b2"; "Infinity"; "+Infinity"; "-Infinity"; "inf";
      "INF"; "infinity"; "nan"; "NaN"; "1_000"; "1x"; "12px"; "1e999";
      "-1e999"; "1e-999"; "0.1"; "9007199254740993"; "0x20000000000001";
      "."; "e3"; "1e"; "+"; "-"; "007"; "0.30000000000000004"; "5e-324";
      "2.5e-324"; "1.7976931348623157e308"; "0b"; " 0x10 "; "1.e3";
      ".e3"; "0o8"; "123456789012345678901234567890" ]
  in
  List.iteri
    (fun i s ->
      match H.js_number_of_string s with
      | None -> p (Printf.sprintf "num%d" i) "none"
      | Some v ->
          p (Printf.sprintf "num%d" i)
            (Printf.sprintf "bits=%016Lx" (Int64.bits_of_float v)))
    num_cases;

  (* ---- json / error responses ---- *)
  p "json_resp" (show_response (H.json_response (Json.Object [ ("a", Json.Number "1") ])));
  p "json_resp201" (show_response (H.json_response ~status:201 (Json.String "x")));
  p "err_known" (show_response (H.error_response "ForbiddenError" "no"));
  p "err_unknown" (show_response (H.error_response "WeirdTag" "msg"));
  p "err_esc" (show_response (H.error_response "UnknownError" "a\"b\nc"));
  let storage_cases =
    [ "database is locked"; "Database Table Is Locked!"; "SQLITE_BUSY (5)";
      "sqlite_locked"; "attempt to write a readonly database";
      "read-only file system"; "SQLITE_READONLY"; "disk I/O error";
      "sqlite_ioerr"; "database disk image is malformed";
      "file is not a database"; "sqlite_corrupt"; "sqlite_notadb";
      "database or disk is full"; "sqlite_full";
      "unable to open database file"; "sqlite_cantopen";
      "some other failure"; ""; "locked database is" ]
  in
  List.iteri
    (fun i s -> po (Printf.sprintf "storage%d" i) (H.storage_failure_message s))
    storage_cases;
  p "defect_fail"
    (show_response
       (H.defect_response (req ~method_:"POST" "/api/x") (Failure "boom")));
  show_defect_log "defect_fail_log";
  p "defect_storage"
    (show_response
       (H.defect_response (req "/api/y") (Failure "database is locked")));
  show_defect_log "defect_storage_log";
  p "defect_sys"
    (show_response
       (H.defect_response (req "/api/z") (Sys_error "disk I/O error")));
  show_defect_log "defect_sys_log";
  p "encode_fail"
    (show_response
       (H.encode_failure_response ~kind:"json" ~endpoint:"ep"
          ~route:"GET /api/x" ~reason:"bad shape"));
  show_defect_log "encode_fail_log";
  let long_reason = String.make 1030 'r' in
  p "encode_fail_long"
    (show_response
       (H.encode_failure_response ~kind:"k" ~endpoint:"e" ~route:"r"
          ~reason:long_reason));
  show_defect_log "encode_fail_long_log";
  let exact_reason = String.make 1024 'r' in
  ignore
    (H.encode_failure_response ~kind:"k" ~endpoint:"e" ~route:"r"
       ~reason:exact_reason);
  show_defect_log "encode_fail_exact_log";

  (* ---- base64 / credentials / auth ---- *)
  let b64_cases =
    [ ""; "TWFu"; "TWE="; "TQ=="; "TWFuZA=="; "TW Fu\nZA=="; "!!!";
      "T"; "TQ"; "TWE"; "b3BlbmNvZGU6c2VjcmV0"; "b3BlbmNvZGU="; "Og==";
      "####"; "TWFu####" ]
  in
  List.iteri
    (fun i s -> po (Printf.sprintf "b64_%d" i) (H.base64_decode s))
    b64_cases;
  let cred_cases =
    [ req "/p";
      req ~headers:[ ("authorization", "Basic b3BlbmNvZGU6c2VjcmV0") ] "/p";
      req ~headers:[ ("authorization", "basic b3BlbmNvZGU6c2VjcmV0") ] "/p";
      req ~headers:[ ("authorization", "Basic  b3BlbmNvZGU6c2VjcmV0") ] "/p";
      req ~headers:[ ("authorization", "Basic\tb3BlbmNvZGU6c2VjcmV0") ] "/p";
      req ~headers:[ ("authorization", "Bearer xyz") ] "/p";
      req ~headers:[ ("authorization", "Basic") ] "/p";
      req ~headers:[ ("authorization", "Basic !!!") ] "/p";
      req ~headers:[ ("authorization", "Basic Og==") ] "/p";
      req ~headers:[ ("authorization", "Basic dXNlcg==") ] "/p";
      req ~query:[ ("auth_token", "b3BlbmNvZGU6c2VjcmV0") ]
        ~headers:[ ("authorization", "Basic dXNlcg==") ] "/p";
      req ~query:[ ("auth_token", "") ]
        ~headers:[ ("authorization", "Basic b3BlbmNvZGU6c2VjcmV0") ] "/p";
      req ~query:[ ("auth_token", "!!!") ] "/p" ]
  in
  List.iteri
    (fun i r ->
      let u, pw = H.credential_of_request r in
      p (Printf.sprintf "cred%d" i) (u ^ "|" ^ pw))
    cred_cases;
  pb "auth_none" (H.authorized (req "/p"));
  pb "auth_empty_pw" (H.authorized ~password:"" (req "/p"));
  pb "auth_ok"
    (H.authorized ~password:"secret"
       (req ~headers:[ ("authorization", "Basic b3BlbmNvZGU6c2VjcmV0") ] "/p"));
  pb "auth_bad_user"
    (H.authorized ~password:"secret"
       (req ~headers:[ ("authorization", "Basic dXNlcjpwYXNz") ] "/p"));
  pb "auth_bad_pw"
    (H.authorized ~password:"secret"
       (req ~headers:[ ("authorization", "Basic b3BlbmNvZGU6d3Jvbmc=") ] "/p"));
  pb "auth_none_req" (H.authorized ~password:"secret" (req "/p"));
  (* session token as password (Server_auth accepts session anywhere) *)
  let session_token =
    match
      Server_auth.issue_session
        { Server_auth.password = Some "secret"; username = "opencode" }
        ~now_ms:1_700_000_000_000
    with
    | Some t -> t
    | None -> "none"
  in
  p "session_token_len" (string_of_int (String.length session_token));
  let session_b64 =
    Provider_bedrock.base64_encode ("opencode:" ^ session_token)
  in
  pb "auth_session_pw"
    (H.authorized ~password:"secret"
       (req ~headers:[ ("authorization", "Basic " ^ session_b64) ] "/p"));
  (* cookie auth *)
  H.set_server_port 4096;
  let cookie_req cookie =
    req ~headers:[ ("host", "localhost:9999"); ("cookie", cookie) ] "/p"
  in
  pb "cookie_ok"
    (H.authorized ~password:"secret"
       (cookie_req ("opencode_session_4096=" ^ session_token)));
  pb "cookie_wrong_port"
    (H.authorized ~password:"secret"
       (cookie_req ("opencode_session_9999=" ^ session_token)));
  pb "cookie_multi"
    (H.authorized ~password:"secret"
       (cookie_req ("a=1; opencode_session_4096=" ^ session_token ^ "; b=2")));
  pb "cookie_bad_token"
    (H.authorized ~password:"secret"
       (cookie_req "opencode_session_4096=12345.bogus"));
  pb "cookie_no_eq"
    (H.authorized ~password:"secret" (cookie_req "opencode_session_4096"));
  pb "cookie_empty_val"
    (H.authorized ~password:"secret" (cookie_req "opencode_session_4096="));
  pb "cookie_other_pw"
    (H.authorized ~password:"other"
       (cookie_req ("opencode_session_4096=" ^ session_token)));
  (* port from host when server_port unset: fresh value via host header *)
  H.server_port := None;
  pb "cookie_host_port"
    (H.authorized ~password:"secret"
       (req
          ~headers:
            [ ("host", "example.com:4096");
              ("cookie", "opencode_session_4096=" ^ session_token) ]
          "/p"));
  pb "cookie_host_noport"
    (H.authorized ~password:"secret"
       (req
          ~headers:
            [ ("host", "example.com");
              ("cookie", "opencode_session_4096=" ^ session_token) ]
          "/p"));
  pb "cookie_no_host"
    (H.authorized ~password:"secret"
       (req ~headers:[ ("cookie", "opencode_session_4096=" ^ session_token) ] "/p"));
  pb "cookie_host_badport"
    (H.authorized ~password:"secret"
       (req
          ~headers:
            [ ("host", "example.com:abc");
              ("cookie", "opencode_session_4096=" ^ session_token) ]
          "/p"));
  pb "cookie_host_ipv6"
    (H.authorized ~password:"secret"
       (req
          ~headers:
            [ ("host", "[::1]:4096");
              ("cookie", "opencode_session_4096=" ^ session_token) ]
          "/p"));
  p "unauth_plain" (show_response (H.unauthorized (req "/p")));
  p "unauth_navigate"
    (show_response
       (H.unauthorized (req ~headers:[ ("sec-fetch-mode", "navigate") ] "/p")));
  p "unauth_fetch"
    (show_response
       (H.unauthorized (req ~headers:[ ("sec-fetch-mode", "cors") ] "/p")));
  p "unauth_no_cors_mode"
    (show_response
       (H.unauthorized (req ~headers:[ ("sec-fetch-mode", "no-cors") ] "/p")));

  (* ---- events / SSE ---- *)
  p "event_frame"
    (H.event_frame (Json.Object [ ("type", Json.String "x") ]));
  p "heartbeat" H.heartbeat_frame;
  p "sse_headers" (show_pairs H.sse_headers);
  p "event_resp1" (show_response (H.event_response (req "/api/event")));
  p "event_resp2"
    (show_response
       (H.event_response (req ~query:[ ("types", "a,b") ] "/api/event")));
  p "event_resp3" (show_response (H.event_response (req "/api/event")));
  let am_cases =
    [ "/api/agent"; "/api/agent/abc"; "/api/event"; "/nope"; "/api/session";
      "/auth/connect/xyz"; "/api/experimental/artifacts/1"; "/api/agent/" ]
  in
  List.iteri
    (fun i path ->
      p (Printf.sprintf "allowed%d" i) (String.concat "," (H.allowed_methods path)))
    am_cases;

  (* ---- openapi ---- *)
  Openapi.document := None;
  psha "openapi_generated" (H.openapi_response ()).body;
  p "openapi_generated_head"
    (String.sub (H.openapi_response ()).body 0 160);
  p "openapi_generated_status" (string_of_int (H.openapi_response ()).status);
  Openapi.document := Some "{\"custom\":true}";
  p "openapi_custom" (show_response (H.openapi_response ()));
  Openapi.document := None;
  ()

let () =
  (* ---- web pathname ---- *)
  let wp_cases =
    [ "/"; ""; "/index.html"; "/a/b/../c"; "/a/./b"; "/a//b"; "/a/b/";
      "/.."; "/."; "/a/.."; "/a/."; "/%2e%2e/x"; "/a/%2E/b";
      "/a/.%2e/b"; "/a/%2e./b"; "/a\\b\\c"; "\\\\host\\path";
      "/\\host/path"; "//host/path"; "http://example.com/a/b";
      "https://example.com"; "http://example.com"; "HTTP://EXAMPLE.COM/X";
      "/a b/c"; "/a<b>"; "/caf\xc3\xa9"; "/a%20b"; "/x?y"; "/a^b`c{d}";
      "relative/path"; "/a/../../b"; "/....//x"; "http:///x";
      "https://h/a/../b"; "/a/%2e%2e/%2e%2e/b"; "/trailing/.." ]
  in
  List.iteri
    (fun i s -> p (Printf.sprintf "webpath%d" i) (H.web_pathname s))
    wp_cases;

  (* ---- web UI ---- *)
  let show_web label r =
    match H.web_ui_response r with
    | None -> p label "none"
    | Some resp -> p label ("some:" ^ show_response resp)
  in
  let show_web_sha label r =
    match H.web_ui_response r with
    | None -> p label "none"
    | Some resp -> p label ("some:" ^ show_response_sha resp)
  in
  (* default stub bundle: index.html=STUB-INDEX app.js=STUB-JS *)
  show_web "web_root" (req "/");
  show_web "web_index" (req "/index.html");
  show_web "web_appjs" (req "/app.js");
  show_web "web_spa" (req "/some/spa/route");
  show_web "web_api_none" (req "/api/agent");
  show_web "web_api_root_none" (req "/api");
  show_web "web_auth_none" (req "/auth/connect/x");
  show_web "web_openapi_none" (req "/openapi.json");
  show_web "web_doubleslash"
    (req ~headers:[ ("x-raw-path", "//api/agent") ] "//api/agent");
  show_web "web_missing_static" (req "/_assets/missing.js");
  show_web "web_missing_static2" (req "/sw.js");
  show_web "web_head" (req ~method_:"HEAD" "/app.js");
  show_web "web_post" (req ~method_:"POST" "/app.js");
  show_web "web_post_spa" (req ~method_:"POST" "/spa");
  show_web_sha "web_favicon" (req "/favicon.ico");
  show_web_sha "web_favicon_head" (req ~method_:"HEAD" "/favicon.ico");
  show_web "web_favicon_post" (req ~method_:"POST" "/favicon.ico");
  (* etag from app.js *)
  let etag =
    match H.web_ui_response (req "/app.js") with
    | Some r -> Option.value (List.assoc_opt "etag" r.headers) ~default:"?"
    | None -> "?"
  in
  p "web_etag" etag;
  show_web "web_inm_hit" (req ~headers:[ ("if-none-match", etag) ] "/app.js");
  show_web "web_inm_weak"
    (req ~headers:[ ("if-none-match", "W/" ^ etag) ] "/app.js");
  show_web "web_inm_star" (req ~headers:[ ("if-none-match", "*") ] "/app.js");
  show_web "web_inm_miss"
    (req ~headers:[ ("if-none-match", "\"other\"") ] "/app.js");
  show_web "web_inm_list"
    (req ~headers:[ ("if-none-match", "\"x\", " ^ etag) ] "/app.js");
  (* raw-path classification *)
  show_web "web_raw_encoded_api"
    (req ~headers:[ ("x-raw-path", "/%61pi/info") ] "/%61pi/info");
  show_web "web_raw_backslash"
    (req ~headers:[ ("x-raw-path", "/assets\\app.js") ] "/assets\\app.js");
  show_web "web_raw_dotseg"
    (req ~headers:[ ("x-raw-path", "/x/../app.js") ] "/x/../app.js");
  show_web "web_raw_abs"
    (req ~headers:[ ("x-raw-path", "http://h/app.js") ] "/app.js");
  show_web "web_raw_authority"
    (req ~headers:[ ("x-raw-path", "/\\evil/app.js") ] "/app.js");
  (* custom bundle with brotli + theme script *)
  let themed_index =
    "<html><head><script id=\"oc-theme-preload-script\">var t=1;</script></head><body>x</body></html>"
  in
  H.register_web_assets
    ~files:
      [ ("index.html", themed_index); ("app.js", "APPJS");
        ("style.css", "CSS"); ("favicon.ico", "ICONBYTES") ]
    ~brotli:[ ("app.js", "BRBYTES") ];
  show_web "web2_root" (req "/");
  show_web "web2_appjs_plain" (req "/app.js");
  show_web "web2_appjs_br"
    (req ~headers:[ ("accept-encoding", "gzip, br") ] "/app.js");
  show_web "web2_appjs_br_q0"
    (req ~headers:[ ("accept-encoding", "br;q=0") ] "/app.js");
  show_web "web2_css_br"
    (req ~headers:[ ("accept-encoding", "br") ] "/style.css");
  show_web "web2_index_br"
    (req ~headers:[ ("accept-encoding", "br") ] "/index.html");
  show_web "web2_favicon" (req "/favicon.ico");
  let br_etag =
    match
      H.web_ui_response (req ~headers:[ ("accept-encoding", "br") ] "/app.js")
    with
    | Some r -> Option.value (List.assoc_opt "etag" r.headers) ~default:"?"
    | None -> "?"
  in
  p "web2_br_etag" br_etag;
  show_web "web2_inm_br"
    (req
       ~headers:[ ("accept-encoding", "br"); ("if-none-match", br_etag) ]
       "/app.js");
  (* theme script with src= -> no hash *)
  H.register_web_assets
    ~files:
      [ ( "index.html",
          "<script src=\"x.js\" id=\"oc-theme-preload-script\">var t=2;</script>" ) ]
    ~brotli:[];
  show_web "web3_src_theme" (req "/");
  (* shell fallback from Openapi.web_shell_text when bundle has no index
     but disk provides one (bundle_available via disk) *)
  Openapi.shell := Some "CUSTOM-SHELL";
  H.register_web_assets ~files:[ ("app.js", "ONLYJS") ] ~brotli:[];
  show_web "web4_noindex" (req "/");
  (* no bundle at all *)
  H.register_web_assets ~files:[] ~brotli:[];
  show_web "web5_root" (req "/");
  show_web "web5_head" (req ~method_:"HEAD" "/");
  show_web "web5_post" (req ~method_:"POST" "/");
  show_web "web5_static" (req "/app.js");
  show_web "web5_static_post" (req ~method_:"POST" "/app.js");
  show_web_sha "web5_favicon" (req "/favicon.ico");
  show_web "web5_spa" (req "/deep/route");
  Openapi.shell := None;
  (* disk roots *)
  let disk_root = Filename.concat tmp_root "webdisk" in
  write_file (Filename.concat disk_root "index.html") "DISK-INDEX";
  write_file (Filename.concat disk_root "app.js") "DISK-JS";
  write_file (Filename.concat disk_root "sub/deep.txt") "DEEP";
  write_file (Filename.concat disk_root "x.br") "BRFILE";
  write_file (Filename.concat disk_root "x.map") "MAPFILE";
  write_file (Filename.concat tmp_root "secret.txt") "SECRET";
  H.register_web_assets ~files:[ ("index.html", "EMB-INDEX"); ("app.js", "EMB-JS") ] ~brotli:[];
  H.register_web_disk_root disk_root;
  show_web "disk_index" (req "/");
  show_web "disk_appjs" (req "/app.js");
  show_web "disk_deep" (req "/sub/deep.txt");
  show_web "disk_missing_static" (req "/_assets/no.js");
  show_web "disk_br_refused" (req "/x.br");
  show_web "disk_map_refused" (req "/x.map");
  show_web "disk_escape" (req ~headers:[ ("x-raw-path", "/../secret.txt") ] "/secret.txt");
  show_web "disk_dotseg" (req ~headers:[ ("x-raw-path", "/sub/../app.js") ] "/app.js");
  po "disk_asset_direct" (H.web_disk_asset "app.js");
  po "disk_asset_escape" (H.web_disk_asset "../secret.txt");
  po "disk_asset_dotdot_mid" (H.web_disk_asset "sub/../app.js");
  po "disk_asset_dir" (H.web_disk_asset "sub");
  po "disk_asset_empty" (H.web_disk_asset "");
  po "disk_asset_br" (H.web_disk_asset "x.br");
  (* explicit root without index: embedded wins, disk fills gaps *)
  let gap_root = Filename.concat tmp_root "webgap" in
  write_file (Filename.concat gap_root "gap.txt") "GAPFILE";
  H.register_web_disk_root gap_root;
  show_web "gap_index" (req "/");
  show_web "gap_file" (req "/gap.txt");
  show_web "gap_appjs" (req "/app.js");
  (* env root *)
  Unix.putenv "OPENCODE_WEB_DIR" disk_root;
  H.register_web_disk_root "";
  show_web "env_index" (req "/");
  H.load_web_bundle_from_env ();
  show_web "env_loaded_index" (req "/");
  H.register_web_disk_root "  ";
  Unix.putenv "OPENCODE_WEB_DIR" "";
  show_web "env_empty_index" (req "/");
  (* sibling default root beside executable *)
  let exe_dir = Filename.dirname Sys.executable_name in
  write_file (Filename.concat exe_dir "web/index.html") "SIB-INDEX";
  write_file (Filename.concat exe_dir "web/sib.txt") "SIBFILE";
  H.register_web_assets ~files:[ ("index.html", "EMB-INDEX") ] ~brotli:[];
  show_web "sib_index" (req "/");
  show_web "sib_file" (req "/sib.txt");
  H.register_web_assets ~files:[] ~brotli:[];
  show_web "sib_only_index" (req "/");
  show_web "sib_only_file" (req "/sib.txt");
  (* restore default stub bundle *)
  H.register_web_assets ~files:Web_bundle.files ~brotli:[];
  H.register_web_disk_root "";
  Unix.putenv "OPENCODE_WEB_DIR" "";
  pb "bundle_available_default" (H.web_bundle_available ());
  H.register_web_assets ~files:[] ~brotli:[];
  (* sibling still provides index -> available *)
  pb "bundle_available_sib" (H.web_bundle_available ());
  H.register_web_assets ~files:Web_bundle.files ~brotli:[];
  psha "favicon_ico" H.favicon_ico;

  (* ---- CORS ---- *)
  let cors_cases =
    [ "http://localhost:3000"; "http://localhost:"; "http://localhost";
      "http://127.0.0.1:8080"; "http://127.0.0.1"; "oc://renderer";
      "oc://renderer/x"; "tauri://localhost"; "http://tauri.localhost";
      "https://tauri.localhost"; "https://opencode.ai";
      "https://app.opencode.ai"; "https://a.b.opencode.ai";
      "https://opencode.ai.evil.com"; "https://evilopencode.ai";
      "https://.opencode.ai"; "https://-bad.opencode.ai";
      "https://bad_host.opencode.ai"; "http://opencode.ai";
      "https://opencode.ai:443"; "https://APP.opencode.ai"; "";
      "https://a.opencode.ai/path"; "http://localhost:3000.evil" ]
  in
  List.iteri
    (fun i o -> pb (Printf.sprintf "cors%d" i) (H.cors_origin_allowed o))
    cors_cases;
  H.set_cors_origins [ "https://custom.example" ];
  pb "cors_custom" (H.cors_origin_allowed "https://custom.example");
  pb "cors_custom_no" (H.cors_origin_allowed "https://other.example");
  H.set_cors_origins [];
  p "cors_headers_ok"
    (show_pairs (H.cors_headers (req ~headers:[ ("origin", "http://localhost:1") ] "/p")));
  p "cors_headers_bad"
    (show_pairs (H.cors_headers (req ~headers:[ ("origin", "https://evil.com") ] "/p")));
  p "cors_headers_none" (show_pairs (H.cors_headers (req "/p")));
  p "preflight_plain" (show_response (H.preflight_response (req ~method_:"OPTIONS" "/p")));
  p "preflight_headers"
    (show_response
       (H.preflight_response
          (req ~method_:"OPTIONS"
             ~headers:
               [ ("origin", "http://localhost:2");
                 ("access-control-request-headers", "X-Custom, Content-Type") ]
             "/p")));
  p "preflight_bad_origin"
    (show_response
       (H.preflight_response
          (req ~method_:"OPTIONS"
             ~headers:[ ("origin", "https://evil.com") ] "/p")));

  (* ---- payload / content-type ---- *)
  let payload_cases =
    [ "session.create"; "experimental.session.create"; "session.get";
      "experimental.blob.create"; "blob.create"; "fs.write";
      "experimental.fs.write"; "experimentalx.session.create";
      "experimental."; "voice.session"; "rpc.call"; "" ]
  in
  List.iteri
    (fun i op -> pb (Printf.sprintf "payload%d" i) (H.route_has_payload op))
    payload_cases;
  let route_of op =
    match
      List.find_opt (fun (r : Protocol.route) -> r.operation = op) Protocol.routes
    with
    | Some r -> r
    | None -> List.hd Protocol.routes
  in
  let uct label op headers body =
    match H.unsupported_content_type (req ~headers ~body "/p") (route_of op) with
    | None -> p label "none"
    | Some r -> p label ("some:" ^ show_response r)
  in
  uct "uct_none" "session.create" [] "{}";
  uct "uct_json" "session.create" [ ("content-type", "application/json") ] "{}";
  uct "uct_json_charset" "session.create"
    [ ("content-type", "application/json; charset=utf-8") ] "{}";
  uct "uct_json_case" "session.create" [ ("content-type", "Application/JSON") ] "{}";
  uct "uct_text" "session.create" [ ("content-type", "text/plain") ] "{}";
  uct "uct_text_params" "session.create"
    [ ("content-type", "text/plain; x=1") ] "{}";
  uct "uct_blob" "experimental.blob.create" [ ("content-type", "image/png") ] "x";
  uct "uct_fswrite" "experimental.fs.write" [ ("content-type", "text/plain") ] "x";
  uct "uct_empty_body" "session.create" [ ("content-type", "text/plain") ] "";
  uct "uct_no_payload" "session.get" [ ("content-type", "text/plain") ] "{}";
  uct "uct_spaces" "session.create" [ ("content-type", " text/plain ; x=1") ] "{}";

  (* ---- request site ---- *)
  let site label headers path =
    pb label (H.request_site_rejected (req ~headers path))
  in
  site "site_none" [] "/api/agent";
  site "site_same_origin" [ ("sec-fetch-site", "same-origin") ] "/api/agent";
  site "site_cross_nav"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/agent";
  site "site_same_nav"
    [ ("sec-fetch-site", "same-site"); ("sec-fetch-mode", "navigate") ]
    "/api/agent";
  site "site_cross_no_origin" [ ("sec-fetch-site", "cross-site") ] "/api/agent";
  site "site_cross_evil"
    [ ("sec-fetch-site", "cross-site"); ("origin", "https://evil.com");
      ("host", "localhost:4096") ]
    "/api/agent";
  site "site_cross_samehost"
    [ ("sec-fetch-site", "cross-site");
      ("origin", "http://localhost:4096"); ("host", "localhost:4096") ]
    "/api/agent";
  site "site_cross_allowed"
    [ ("sec-fetch-site", "cross-site"); ("origin", "http://localhost:3000");
      ("host", "example.com") ]
    "/api/agent";
  site "site_cross_nonapi"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ] "/spa";
  site "site_cross_apish"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/apish/x";
  site "site_cross_api_root"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ] "/api";
  site "site_artifact_view"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/experimental/artifacts/abc/view";
  site "site_artifact_view_sub"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/experimental/artifacts/abc/view/deep";
  site "site_artifact_other"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/experimental/artifacts/abc";
  site "site_artifact_empty_id"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/experimental/artifacts//view";
  site "site_artifact_viewx"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/api/experimental/artifacts/abc/viewx";
  site "site_upper_path"
    [ ("sec-fetch-site", "cross-site"); ("sec-fetch-mode", "navigate") ]
    "/API/AGENT";
  site "site_origin_path"
    [ ("sec-fetch-site", "cross-site");
      ("origin", "http://localhost:4096/some/path");
      ("host", "localhost:4096") ]
    "/api/agent";
  site "site_origin_no_scheme"
    [ ("sec-fetch-site", "cross-site"); ("origin", "localhost:4096");
      ("host", "localhost:4096") ]
    "/api/agent";
  site "site_origin_no_host"
    [ ("sec-fetch-site", "cross-site"); ("origin", "https://evil.com") ]
    "/api/agent";
  ()

let () =
  (* ---- handle / handle_inner ---- *)
  let run_handle label ?password r =
    p label (show_response (H.handle ?password ~handler r));
    show_log (label ^ "_log");
    show_defect_log (label ^ "_defect");
    reset_handler ()
  in
  let run_handle_sha label ?password r =
    p label (show_response_sha (H.handle ?password ~handler r));
    show_log (label ^ "_log");
    show_defect_log (label ^ "_defect");
    reset_handler ()
  in
  reset_handler ();
  rules := [ ("agent.list", ARespond (200, [ ("x-h", "v") ], "AGENTS")) ];
  run_handle "h_agent" (req "/api/agent");
  rules := [ ("agent.get", ARespond (200, [], "ONE")) ];
  run_handle "h_agent_get" (req "/api/agent/abc%20def");
  run_handle "h_agent_get_enc" (req "/api/agent/a%2Fb");
  rules := [ ("agent.list", ANone) ];
  run_handle "h_no_handler" (req "/api/agent");
  run_handle "h_event" (req "/api/event");
  rules := [ ("event.subscribe", ARespond (200, [], "CUSTOM")) ];
  run_handle "h_event_custom" (req "/api/event");
  rules := [ ("agent.list", AFail "kaboom") ];
  run_handle "h_defect" (req "/api/agent");
  rules := [ ("agent.list", AFail "database is locked") ];
  run_handle "h_defect_storage" (req "/api/agent");
  rules := [ ("agent.list", ASys "unable to open database file") ];
  run_handle "h_defect_sys" (req "/api/agent");
  rules := [ ("agent.list", AUnix) ];
  run_handle "h_defect_unix" (req "/api/agent");
  run_handle "h_404_api" (req "/api/nope");
  run_handle "h_404_root" (req "/nope");
  run_handle "h_shell" (req "/");
  run_handle "h_shell_spa" (req "/deep/spa");
  run_handle "h_openapi" (req "/openapi.json");
  Openapi.document := Some "{\"doc\":1}";
  run_handle "h_openapi_custom" (req "/openapi.json");
  Openapi.document := None;
  run_handle "h_method_api" (req ~method_:"DELETE" "/api/agent");
  run_handle "h_method_connect" (req ~method_:"DELETE" "/auth/connect/xyz");
  run_handle "h_method_post_agent" (req ~method_:"POST" "/api/agent");
  run_handle "h_doubleslash"
    (req ~headers:[ ("x-raw-path", "//api/agent") ] "//api/agent");
  run_handle "h_doubleslash_auth" ~password:"secret"
    (req ~headers:[ ("x-raw-path", "//api/agent") ] "//api/agent");
  (* auth *)
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_auth_missing" ~password:"secret" (req "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_auth_fetch" ~password:"secret"
    (req ~headers:[ ("sec-fetch-mode", "cors") ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_auth_ok" ~password:"secret"
    (req ~headers:[ ("authorization", "Basic b3BlbmNvZGU6c2VjcmV0") ]
       "/api/agent");
  run_handle "h_auth_shell_open" ~password:"secret" (req "/");
  run_handle "h_auth_404" ~password:"secret" (req "/api/nope");
  run_handle "h_auth_openapi" ~password:"secret" (req "/openapi.json");
  (* pairing connect *)
  rules := [ ("server.connect", ARespond (200, [], "PAIRED")) ];
  run_handle "h_connect" ~password:"secret" (req "/auth/connect/abc123");
  rules := [ ("server.connect", ARespond (200, [], "PAIRED")) ];
  run_handle "h_connect_head" ~password:"secret"
    (req ~method_:"HEAD" "/auth/connect/abc123");
  run_handle "h_connect_post" ~password:"secret"
    (req ~method_:"POST" "/auth/connect/abc123");
  run_handle "h_connect_slash" ~password:"secret" (req "/auth/connect/abc/");
  run_handle "h_connect_extra" ~password:"secret"
    (req "/auth/connect/abc/def");
  run_handle "h_connect_extra_auth" ~password:"secret"
    (req ~headers:[ ("authorization", "Basic b3BlbmNvZGU6c2VjcmV0") ]
       "/auth/connect/abc/def");
  run_handle "h_connect_empty" ~password:"secret" (req "/auth/connect/");
  rules := [ ("server.connect", ANone) ];
  run_handle "h_connect_none" ~password:"secret" (req "/auth/connect/abc");
  (* location directory *)
  let existing_dir = tmp_root in
  mkdir_p existing_dir;
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_missing"
    (req ~query:[ ("location[directory]", "/nonexistent-dir-xyz") ]
       "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_ok"
    (req ~query:[ ("location[directory]", existing_dir) ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_header_missing"
    (req ~headers:[ ("x-opencode-directory", "%2Fnonexistent-dir-xyz") ]
       "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_header_ok"
    (req ~headers:[ ("x-opencode-directory", existing_dir) ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_empty_query"
    (req ~query:[ ("location[directory]", "") ]
       ~headers:[ ("x-opencode-directory", "/nonexistent-dir-xyz") ]
       "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "OK")) ];
  run_handle "h_loc_file_not_dir"
    (req ~query:[ ("location[directory]", Filename.concat tmp_root "secret.txt") ]
       "/api/agent");
  (* non-location group ignores directory: session routes are server.session? *)
  rules := [ ("event.subscribe", ARespond (200, [], "EV")) ];
  run_handle "h_loc_event_group"
    (req ~query:[ ("location[directory]", "/nonexistent-dir-xyz") ]
       "/api/event");
  (* content-type 415 through handle *)
  rules := [ ("session.create", ARespond (201, [], "CREATED")) ];
  run_handle "h_415"
    (req ~method_:"POST" ~headers:[ ("content-type", "text/plain") ]
       ~body:"{}" "/api/session");
  rules := [ ("session.create", ARespond (201, [], "CREATED")) ];
  run_handle "h_415_json_ok"
    (req ~method_:"POST" ~headers:[ ("content-type", "application/json") ]
       ~body:"{}" "/api/session");
  (* HEAD semantics *)
  rules := [ ("agent.list", ARespond (200, [ ("content-length", "999") ], "AGENTS")) ];
  run_handle "h_head_api" (req ~method_:"HEAD" "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], "")) ];
  run_handle "h_head_empty" (req ~method_:"HEAD" "/api/agent");
  run_handle "h_head_shell" (req ~method_:"HEAD" "/");
  run_handle "h_head_404" (req ~method_:"HEAD" "/api/nope");
  run_handle "h_head_spa" (req ~method_:"HEAD" "/spa/route");
  rules := [ ("agent.list", AFail "head boom") ];
  run_handle "h_head_defect" (req ~method_:"HEAD" "/api/agent");
  (* OPTIONS / site rejection *)
  run_handle "h_options" (req ~method_:"OPTIONS" "/api/agent");
  run_handle "h_options_auth" ~password:"secret"
    (req ~method_:"OPTIONS" ~headers:[ ("origin", "http://localhost:5") ]
       "/api/agent");
  run_handle "h_site_reject"
    (req
       ~headers:
         [ ("sec-fetch-site", "cross-site");
           ("sec-fetch-mode", "navigate"); ("origin", "https://evil.com") ]
       "/api/agent");
  run_handle "h_site_reject_cors"
    (req
       ~headers:
         [ ("sec-fetch-site", "cross-site");
           ("sec-fetch-mode", "navigate");
           ("origin", "http://localhost:5") ]
       "/api/agent");
  (* vary / cors overwrite *)
  rules :=
    [ ( "agent.list",
        ARespond
          ( 200,
            [ ("access-control-allow-origin", "https://stale.example");
              ("vary", "Accept") ],
            "OK" ) ) ];
  run_handle "h_cors_overwrite"
    (req ~headers:[ ("origin", "http://localhost:7") ] "/api/agent");
  rules := [ ("agent.list", ARespond (404, [], "")) ];
  run_handle "h_vary_404empty" (req "/api/agent");
  rules := [ ("agent.list", ARespond (404, [], "nope")) ];
  run_handle "h_vary_404body" (req "/api/agent");
  rules := [ ("agent.list", ARespond (200, [ ("vary", "Origin") ], "OK")) ];
  run_handle "h_vary_existing" (req "/api/agent");
  (* gzip through handle *)
  let big_body = String.make 2048 'x' in
  Which_util.gzip_path :=
    (match Sys.getenv_opt "HS_FAKE_GZIP" with
     | Some p -> Some p
     | None -> None);
  rules := [ ("agent.list", ARespond (200, [], big_body)) ];
  run_handle_sha "h_gzip"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], big_body)) ];
  run_handle_sha "h_gzip_q0"
    (req ~headers:[ ("accept-encoding", "gzip;q=0") ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], big_body)) ];
  run_handle_sha "h_gzip_head"
    (req ~method_:"HEAD" ~headers:[ ("accept-encoding", "gzip") ]
       "/api/agent");
  rules :=
    [ ( "agent.list",
        ARespond (200, [ ("cache-control", "no-transform") ], big_body) ) ];
  run_handle_sha "h_gzip_notransform"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  rules :=
    [ ( "agent.list",
        ARespond (200, [ ("content-encoding", "br") ], big_body) ) ];
  run_handle_sha "h_gzip_encoded"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  rules := [ ("agent.list", ARespond (204, [], big_body)) ];
  run_handle_sha "h_gzip_204"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], String.make 1023 'y')) ];
  run_handle_sha "h_gzip_tiny"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  rules := [ ("agent.list", ARespond (200, [], String.make 1024 'y')) ];
  run_handle_sha "h_gzip_exact"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  Which_util.gzip_path := None;
  rules := [ ("agent.list", ARespond (200, [], big_body)) ];
  run_handle_sha "h_gzip_unavailable"
    (req ~headers:[ ("accept-encoding", "gzip") ] "/api/agent");
  (* gzip direct *)
  Which_util.gzip_path :=
    (match Sys.getenv_opt "HS_FAKE_GZIP" with
     | Some p -> Some p
     | None -> None);
  (match H.gzip_body "hello gzip world" with
   | None -> p "gzip_direct" "none"
   | Some b -> psha "gzip_direct" b);
  (match H.gzip_body "" with
   | None -> p "gzip_empty" "none"
   | Some b -> psha "gzip_empty" b);
  (match H.gzip_body (String.make 70000 'z') with
   | None -> p "gzip_big" "none"
   | Some b -> psha "gzip_big" b);
  Which_util.gzip_path :=
    (match Sys.getenv_opt "HS_FAKE_GZIP_FAIL" with
     | Some p -> Some p
     | None -> None);
  (match H.gzip_body "hello" with
   | None -> p "gzip_fail" "none"
   | Some b -> psha "gzip_fail" b);
  Which_util.gzip_path := Some "/nonexistent/gzip-xyz";
  (match H.gzip_body "hello" with
   | None -> p "gzip_missing_bin" "none"
   | Some b -> psha "gzip_missing_bin" b);
  Which_util.gzip_path := None;
  (match H.gzip_body "hello" with
   | None -> p "gzip_none" "none"
   | Some b -> psha "gzip_none" b);
  let gz_cases =
    [ None; Some "gzip"; Some "GZIP"; Some "gzip;q=0"; Some "gzip;q=0.0";
      Some "gzip;q=0.00"; Some "gzip;q=0.000"; Some "gzip;q=0.5";
      Some "br, gzip"; Some "xgzip"; Some "gzipx"; Some " gzip ";
      Some "deflate"; Some "gzip; q=0"; Some "gzip;q=0.0000";
      Some "br;q=1, gzip;q=0" ]
  in
  List.iteri
    (fun i ae ->
      let headers =
        match ae with None -> [] | Some v -> [ ("accept-encoding", v) ]
      in
      pb (Printf.sprintf "acceptgz%d" i) (H.accepts_gzip (req ~headers "/p")))
    gz_cases;
  (* compress_response direct *)
  Which_util.gzip_path :=
    (match Sys.getenv_opt "HS_FAKE_GZIP" with
     | Some p -> Some p
     | None -> None);
  let comp label headers resp =
    p label
      (show_response_sha
         (H.compress_response (req ~headers "/p") resp))
  in
  comp "comp_ok" [ ("accept-encoding", "gzip") ]
    { H.status = 200; headers = [ ("content-length", "5") ]; body = big_body };
  comp "comp_304" [ ("accept-encoding", "gzip") ]
    { H.status = 304; headers = []; body = big_body };
  comp "comp_cc_case" [ ("accept-encoding", "gzip") ]
    { H.status = 200;
      headers = [ ("cache-control", "NO-TRANSFORM") ];
      body = big_body };
  comp "comp_cc_sub" [ ("accept-encoding", "gzip") ]
    { H.status = 200;
      headers = [ ("cache-control", "x-no-transform-y") ];
      body = big_body };
  Which_util.gzip_path := None;

  (* ---- reason / keep-alive / render ---- *)
  let codes =
    [ 100; 200; 201; 204; 206; 301; 302; 304; 307; 308; 400; 401; 403;
      404; 405; 409; 413; 415; 416; 422; 431; 500; 501; 502; 503; 199;
      418; 999; 0; -1 ]
  in
  List.iteri
    (fun i c -> p (Printf.sprintf "reason%d" i) (H.reason c))
    codes;
  let ka_cases =
    [ req "/p";
      req ~headers:[ ("x-http-version", "HTTP/1.1") ] "/p";
      req ~headers:[ ("x-http-version", "HTTP/1.0") ] "/p";
      req
        ~headers:
          [ ("x-http-version", "HTTP/1.0"); ("connection", "keep-alive") ]
        "/p";
      req
        ~headers:
          [ ("x-http-version", "HTTP/1.1"); ("connection", "close") ] "/p";
      req
        ~headers:
          [ ("x-http-version", "HTTP/1.0"); ("connection", "close") ] "/p";
      req ~headers:[ ("connection", "Keep-Alive, something") ] "/p";
      req ~headers:[ ("connection", "keep-alive, close") ] "/p";
      req ~headers:[ ("connection", "closed") ] "/p";
      req ~headers:[ ("x-http-version", "HTTP/1.0"); ("connection", "upgrade") ] "/p" ]
  in
  List.iteri
    (fun i r -> pb (Printf.sprintf "keepalive%d" i) (H.keep_alive_of_request r))
    ka_cases;
  p "render_basic"
    (H.render_response { H.status = 200; headers = []; body = "hi" });
  p "render_keepalive"
    (H.render_response ~keep_alive:true
       { H.status = 404; headers = [ ("x-a", "1") ]; body = "" });
  p "render_filtered"
    (H.render_response
       { H.status = 200;
         headers =
           [ ("x-http-version", "HTTP/1.1");
             ("x-original-method", "HEAD"); ("content-type", "text/plain") ];
         body = "b" });
  p "render_existing_date_cl"
    (H.render_response
       { H.status = 201;
         headers =
           [ ("date", "Wed, 01 Jan 2025 00:00:00 GMT");
             ("content-length", "42") ];
         body = "xyz" });
  p "render_unknown_status"
    (H.render_response { H.status = 418; headers = []; body = "" });
  p "render_binary"
    (H.render_response { H.status = 200; headers = []; body = "\x00\xff\x01" });
  p "date_format_len" (string_of_int (String.length (H.http_date_now ())));
  ()

(* ---- fd surface: read_request / handle_client / listen / serve_n ---- *)

let write_all_fd fd s =
  let bytes = Bytes.of_string s in
  let rec go off =
    if off < Bytes.length bytes then
      go (off + Unix.write fd bytes off (Bytes.length bytes - off))
  in
  go 0

let read_to_eof fd =
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec go () =
    match Unix.select [ fd ] [] [] 5.0 with
    | [], _, _ -> Buffer.contents buf ^ "<TIMEOUT>"
    | _ ->
        let n = Unix.read fd chunk 0 (Bytes.length chunk) in
        if n = 0 then Buffer.contents buf
        else begin
          Buffer.add_subbytes buf chunk 0 n;
          go ()
        end
  in
  go ()

let read_some fd timeout =
  match Unix.select [ fd ] [] [] timeout with
  | [], _, _ -> ""
  | _ ->
      let chunk = Bytes.create 4096 in
      let n = Unix.read fd chunk 0 (Bytes.length chunk) in
      Bytes.sub_string chunk 0 n

let run_client label ?password script =
  handler_log := [];
  let server_fd, client_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let thread =
    Thread.create
      (fun () -> H.handle_client ?password ~handler server_fd)
      ()
  in
  let received = script client_fd in
  (try Unix.close client_fd with _ -> ());
  Thread.join thread;
  p label received;
  show_log (label ^ "_log");
  show_defect_log (label ^ "_defect");
  reset_handler ()

let () =
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_simple" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
      read_to_eof c);
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_keepalive_eof" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\n\r\n";
      let first = read_some c 5.0 in
      Unix.shutdown c Unix.SHUTDOWN_SEND;
      first ^ read_to_eof c);
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_pipelined" (fun c ->
      write_all_fd c
        ("GET /api/agent HTTP/1.1\r\nHost: h\r\n\r\n"
         ^ "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n");
      read_to_eof c);
  rules := [ ("session.create", ARespond (201, [], "CREATED")) ];
  run_client "fd_chunked_trailers" (fun c ->
      write_all_fd c
        ("POST /api/session HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\nContent-Type: application/json\r\n\r\n"
         ^ "2\r\n{}\r\n0\r\nX-Trailer: 1\r\n\r\n"
         ^ "GET /api/session HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n");
      read_to_eof c);
  rules := [ ("session.create", ARespond (201, [], "CREATED")) ];
  run_client "fd_expect100" (fun c ->
      write_all_fd c
        "POST /api/session HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\nContent-Type: application/json\r\nExpect: 100-continue\r\n\r\n";
      let interim = read_some c 5.0 in
      write_all_fd c "{}";
      Unix.shutdown c Unix.SHUTDOWN_SEND;
      interim ^ "|" ^ read_to_eof c);
  run_client "fd_malformed" (fun c ->
      write_all_fd c "GARBAGE\r\n\r\n";
      read_to_eof c);
  run_client "fd_oversize" (fun c ->
      write_all_fd c
        ("GET /x HTTP/1.1\r\nHost: h\r\nX-Big: " ^ String.make 20000 'a'
         ^ "\r\n\r\n");
      read_to_eof c);
  run_client "fd_oversize_noterm" (fun c ->
      write_all_fd c ("GET /x HTTP/1.1\r\nX-Big: " ^ String.make 20000 'a');
      read_to_eof c);
  run_client "fd_truncated_body" (fun c ->
      write_all_fd c
        "POST /api/session HTTP/1.1\r\nHost: h\r\nContent-Length: 10\r\n\r\nabc";
      Unix.shutdown c Unix.SHUTDOWN_SEND;
      read_to_eof c);
  run_client "fd_partial_headers_eof" (fun c ->
      write_all_fd c "GET /x HTTP/1.1\r\nHost: h\r\n";
      Unix.shutdown c Unix.SHUTDOWN_SEND;
      read_to_eof c);
  run_client "fd_empty_eof" (fun c ->
      Unix.shutdown c Unix.SHUTDOWN_SEND;
      read_to_eof c);
  rules := [ ("agent.list", AFail "fd boom") ];
  run_client "fd_defect" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
      read_to_eof c);
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_auth" ~password:"secret" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
      read_to_eof c);
  run_client "fd_http10" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.0\r\n\r\n";
      read_to_eof c);
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_http10_keepalive" (fun c ->
      write_all_fd c
        ("GET /api/agent HTTP/1.0\r\nConnection: keep-alive\r\n\r\n"
         ^ "GET /api/agent HTTP/1.0\r\n\r\n");
      read_to_eof c);
  (* upgrade hook takes over *)
  let upgrade_log : string list ref = ref [] in
  H.upgrade_hook :=
    (fun (request : H.request) fd ->
      upgrade_log := (request.method_ ^ " " ^ request.path) :: !upgrade_log;
      if request.path = "/upgrade" then begin
        write_all_fd fd "UPGRADED";
        Unix.close fd;
        true
      end
      else false);
  run_client "fd_upgrade" (fun c ->
      write_all_fd c "GET /upgrade HTTP/1.1\r\nHost: h\r\n\r\n";
      read_to_eof c);
  p "fd_upgrade_log" (String.concat "|" (List.rev !upgrade_log));
  upgrade_log := [];
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_upgrade_pass" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
      read_to_eof c);
  p "fd_upgrade_pass_log" (String.concat "|" (List.rev !upgrade_log));
  (* upgrade hook raising -> outer defect with empty request *)
  H.upgrade_hook := (fun _ _ -> failwith "hook exploded");
  run_client "fd_upgrade_raise" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\n\r\n";
      read_to_eof c);
  H.upgrade_hook := (fun _ _ -> false);
  (* client vanishes before the response write: EPIPE is dropped *)
  rules := [ ("agent.list", ARespond (200, [], "AGENTS")) ];
  run_client "fd_write_epipe" (fun c ->
      write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\n\r\n";
      Unix.close c;
      "<closed>");
  (* headers timeout: partial headers, server drops after 60s *)
  run_client "fd_headers_timeout" (fun c ->
      write_all_fd c "GET /x HTTP/1.1\r\nHost: h\r\n";
      let buf = Buffer.create 64 in
      let chunk = Bytes.create 4096 in
      let rec go () =
        match Unix.select [ c ] [] [] 75.0 with
        | [], _, _ -> Buffer.contents buf ^ "<TIMEOUT>"
        | _ ->
            let n = Unix.read c chunk 0 (Bytes.length chunk) in
            if n = 0 then Buffer.contents buf
            else begin
              Buffer.add_subbytes buf chunk 0 n;
              go ()
            end
      in
      go ());
  (* read_request direct *)
  let direct_read label script =
    let server_fd, client_fd =
      Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
    in
    script client_fd;
    let result =
      try
        let raw = H.read_request server_fd in
        "ok:" ^ raw
      with
      | H.Header_too_large -> "header_too_large"
      | End_of_file -> "eof"
      | Unix.Unix_error (e, _, _) -> "unix:" ^ Unix.error_message e
      | exn -> "exn:" ^ Printexc.to_string exn
    in
    p label result;
    let leftover = H.take_leftover server_fd in
    p (label ^ "_leftover") leftover;
    (try Unix.close server_fd with _ -> ());
    try Unix.close client_fd with _ -> ()
  in
  direct_read "rr_simple" (fun c ->
      write_all_fd c "GET /x HTTP/1.1\r\nHost: h\r\n\r\nEXTRA";
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_cl_leftover" (fun c ->
      write_all_fd c
        "POST /x HTTP/1.1\r\nHost: h\r\nContent-Length: 3\r\n\r\nabcdef";
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_chunked_leftover" (fun c ->
      write_all_fd c
        ("POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n"
         ^ "2\r\nab\r\n0\r\n\r\nNEXT");
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_chunked_malformed" (fun c ->
      write_all_fd c
        ("POST /x HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n"
         ^ "zz\r\nabc\r\n");
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_eof_empty" (fun c -> Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_eof_partial" (fun c ->
      write_all_fd c "GET /x HTTP/1.1\r\n";
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  direct_read "rr_oversize" (fun c ->
      write_all_fd c ("GET /x HTTP/1.1\r\nX: " ^ String.make 17000 'b' ^ "\r\n\r\n");
      Unix.shutdown c Unix.SHUTDOWN_SEND);
  (* stash/take leftover direct *)
  let lfd, _cfd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  H.stash_leftover lfd "stashed";
  p "leftover_take" (H.take_leftover lfd);
  p "leftover_take2" (H.take_leftover lfd);
  H.stash_leftover lfd "x";
  H.stash_leftover lfd "";
  p "leftover_cleared" (H.take_leftover lfd);
  Unix.close lfd;
  Unix.close _cfd;
  pi "max_header_bytes" H.max_header_bytes;
  p "headers_timeout" (Printf.sprintf "%g" H.headers_timeout_seconds);
  p "request_timeout" (Printf.sprintf "%g" H.request_timeout_seconds);
  (* listen / port / serve_n *)
  let listen_fd = H.listen ~host:"127.0.0.1" ~port:0 () in
  let bound_port = H.port_of_socket listen_fd in
  pb "listen_port_positive" (bound_port > 0);
  rules := [ ("agent.list", ARespond (200, [], "SERVED")) ];
  let serve_thread =
    Thread.create (fun () -> H.serve_n ~handler listen_fd 2) ()
  in
  let connect_and_ask () =
    let c = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.connect c (Unix.ADDR_INET (Unix.inet_addr_loopback, bound_port));
    write_all_fd c "GET /api/agent HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
    let r = read_to_eof c in
    Unix.close c;
    r
  in
  p "serve_n_first" (connect_and_ask ());
  p "serve_n_second" (connect_and_ask ());
  Thread.join serve_thread;
  show_log "serve_n_log";
  Unix.close listen_fd;
  let listen_localhost = H.listen ~host:"localhost" ~port:0 () in
  pb "listen_localhost" (H.port_of_socket listen_localhost > 0);
  Unix.close listen_localhost;
  let listen_bracket =
    try
      let fd = H.listen ~host:"[::1]" ~port:0 () in
      let ok = H.port_of_socket fd > 0 in
      Unix.close fd;
      if ok then "ok" else "zero"
    with exn -> "exn:" ^ Printexc.to_string exn
  in
  p "listen_bracket_ipv6" listen_bracket;
  let listen_bad =
    try
      let fd = H.listen ~host:"nonexistent.invalid" ~port:0 () in
      Unix.close fd;
      "ok"
    with
    | Failure msg -> "failure:" ^ msg
    | Unix.Unix_error (e, _, _) -> "unix:" ^ Unix.error_message e
    | exn -> "exn:" ^ Printexc.to_string exn
  in
  p "listen_unresolvable" listen_bad;
  let listen_taken =
    let fd1 = H.listen ~host:"127.0.0.1" ~port:0 () in
    let port = H.port_of_socket fd1 in
    let result =
      try
        let fd2 = H.listen ~host:"127.0.0.1" ~port () in
        Unix.close fd2;
        "ok"
      with Unix.Unix_error (e, _, _) -> "unix:" ^ Unix.error_message e
    in
    Unix.close fd1;
    result
  in
  p "listen_addr_in_use" listen_taken;
  let pair_a, pair_b = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  pi "port_of_unix_socket" (H.port_of_socket pair_a);
  Unix.close pair_a;
  Unix.close pair_b;
  print_endline "ORACLE-DONE"
