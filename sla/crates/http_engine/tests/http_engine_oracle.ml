(* Oracle for http_engine: real lib/http_engine.ml +
   lib/sqrequest.ml + lib/json.ml, with a no-op Debug_log stub.
   Process cases spawn real /bin/sh children with deterministic
   output shapes (single small writes, sleeps only to keep a
   child alive for kill paths). *)
open Http_engine

let show label value = Printf.printf "== %s ==\n%s\n--\n" label value

let show_status status =
  match status with
  | Unix.WEXITED n -> Printf.sprintf "exited:%d" n
  | Unix.WSIGNALED n -> Printf.sprintf "signaled:%d" n
  | Unix.WSTOPPED n -> Printf.sprintf "stopped:%d" n

let show_headers headers =
  String.concat "," (List.map (fun (n, v) -> n ^ "=" ^ v) headers)

let show_split label raw =
  let text =
    match (try split_head raw with Invalid_argument _ -> raise Exit) with
    | None -> "none"
    | Some (code, headers, body) ->
        Printf.sprintf "%d|%s|%s" code (show_headers headers) body
    | exception Exit -> "raised"
  in
  show label text

let show_parse_head label raw =
  let text =
    match parse_head raw with
    | None -> "none"
    | Some (`Interim rest) -> "interim:" ^ rest
    | Some (`Bad line) -> "bad:" ^ line
    | Some (`Head h) ->
        Printf.sprintf "head:%d|%s|%s|%s" h.status h.reason
          (show_headers h.headers) h.prefix
  in
  show label text

let show_engine engine =
  match engine with
  | Sqrequest.Sqrequest path -> "sqrequest:" ^ path
  | Sqrequest.Curl -> "curl"

let normalize_fd_path path =
  if String.length path > 8 && String.sub path 0 8 = "/dev/fd/" then
    "/dev/fd/N"
  else path

let show_collected label (c : collected) =
  show (label ^ "-raw") c.raw;
  show (label ^ "-stderr") c.stderr;
  show (label ^ "-status") (show_status c.status);
  show (label ^ "-exit") (string_of_int (exit_code c.status));
  show (label ^ "-timed-out") (string_of_bool c.timed_out);
  show (label ^ "-too-large") (string_of_bool c.too_large);
  show (label ^ "-engine")
    (match c.engine with Sqrequest.Sqrequest _ -> "sqrequest" | Curl -> "curl")

let sh_argv script _config = [ "/bin/sh"; "-c"; script ]

let spawn_sh ?stdin_text ?(body = None) script =
  spawn ~curl_path:"/bin/sh" ?stdin_text ~method_:"GET"
    ~url:"https://example.test/" ~headers:[] ~body ~redirects:0
    ~curl_argv:(sh_argv script) ()

let collect_sh label ?deadline ?cap ?stdin_text ?body script =
  match spawn_sh ?stdin_text ?body script with
  | Error e -> show label ("spawn-error:" ^ e)
  | Ok spawned -> show_collected label (collect ?deadline ?cap spawned)

let show_head_result label result =
  let text =
    match result with
    | Ok h ->
        Printf.sprintf "head:%d|%s|%s|%s" h.status h.reason
          (show_headers h.headers) h.prefix
    | Error Timeout -> "error:timeout"
    | Error (Eof_without_head msg) -> "error:eof:" ^ msg
  in
  show label text

let show_chunk label result =
  let text =
    match result with
    | Ok (Some bytes) -> "some:" ^ bytes
    | Ok None -> "none"
    | Error Timeout -> "error:timeout"
    | Error (Eof_without_head msg) -> "error:eof:" ^ msg
  in
  show label text

let () =
  (* int_of_string_opt *)
  let ints =
    [
      "0"; "-0"; "+0"; "007"; "0x10"; "0XFF"; "0o17"; "0O17"; "0b101";
      "0B101"; "1_000"; "1_"; "_1"; "0x_1"; "0x1_"; "0x1_0"; " 1"; "1 ";
      "+ 1"; "-"; "0x"; "0b2"; "0o8"; "4611686018427387903";
      "4611686018427387904"; "-4611686018427387904"; "-4611686018427387905";
      "0x3FFFFFFFFFFFFFFF"; "0x4000000000000000"; "-0x4000000000000000";
      "18446744073709551615"; "1e3"; "0xG"; "00x10"; "2_00"; "200_";
      "-5"; "+200"; "0xC8"; "0xFFFFFFFFFFFFFFFF"; "0x8000000000000000";
    ]
  in
  List.iteri
    (fun i s ->
      show (Printf.sprintf "int-%d" i)
        (match int_of_string_opt s with
         | None -> "none"
         | Some n -> string_of_int n))
    ints;
  (* curl_escape *)
  let escapes =
    [
      "plain"; "say \"hi\""; "back\\slash"; "line1\nline2"; "car\rriage";
      "tab\there"; ""; "a\"b\\c\nd\re"; "\001\031\127"; "caf\195\169";
    ]
  in
  List.iteri
    (fun i s -> show (Printf.sprintf "esc-%d" i) (curl_escape s))
    escapes;
  (* curl_config *)
  show "cfg-0" (curl_config []);
  show "cfg-1" (curl_config [ ("A", "1") ]);
  show "cfg-2"
    (curl_config [ ("X-A", "v \"q\" \\ \n"); ("B", "2"); ("We\"ird", "x") ]);
  (* sq_headers *)
  let show_sqh label headers =
    show label
      (String.concat "," (List.map (fun (n, v) -> n ^ "=" ^ v) (sq_headers headers)))
  in
  show_sqh "sqh-0" [];
  show_sqh "sqh-1"
    [
      ("Content-Length", "5"); ("CONTENT-LENGTH", "6"); ("content-length ", "7");
      ("X-A", "b");
    ];
  show_sqh "sqh-2"
    [
      ("Expect", ""); ("expect", "  "); ("EXPECT", "100-continue");
      ("Expect", "\t");
    ];
  show_sqh "sqh-3" [ ("X-A", "1"); ("X-A", "2"); ("Accept", "*/*") ];
  (* json_escape *)
  let jescapes =
    [ "plain"; "a\"b"; "a\\b"; "a\nb\rc\td"; "\000\001\031"; "\127\128\255"; "" ]
  in
  List.iteri
    (fun i s -> show (Printf.sprintf "jesc-%d" i) (Sqrequest.json_escape s))
    jescapes;
  (* sq_meta *)
  show "meta-0" (sq_meta ~method_:"GET" ~url:"https://x.test/a" ~headers:[] ~redirects:0);
  show "meta-1"
    (sq_meta ~method_:"POST" ~url:"https://x.test/a?b=\"c\""
       ~headers:[ ("Content-Type", "text/plain"); ("Content-Length", "9"); ("Expect", "") ]
       ~redirects:3);
  show "meta-2"
    (sq_meta ~method_:"PUT" ~url:"https://x.test/\n" ~headers:[ ("X-A", "1"); ("X-A", "2") ]
       ~redirects:(-1));
  (* exit_code *)
  let exits =
    [
      Unix.WEXITED 0; Unix.WEXITED 3; Unix.WEXITED 255; Unix.WSIGNALED 9;
      Unix.WSIGNALED 15; Unix.WSTOPPED 19;
    ]
  in
  List.iteri
    (fun i s -> show (Printf.sprintf "exit-%d" i) (string_of_int (exit_code s)))
    exits;
  (* split_head / parse_head *)
  let raws =
    [
      "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nX-A:  b \r\n\r\nBODY";
      "HTTP/1.1 404 Not Found\nX-A: b\n\nnope";
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\nB";
      "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\n\r\nHTTP/1.1 200 OK\r\n\r\nB";
      "HTTP/1.1 200 Connection established\r\n\r\nHTTP/1.1 301 Moved\r\nLocation: /x\r\n\r\n";
      "HTTP/1.1 200 CONNECTION ESTABLISHED\r\n\r\nHTTP/1.1 200 OK\r\n\r\nB";
      "HTTP/1.1 200 Connection established-ish\r\n\r\nB";
      "HTTP/1.1 200 OK\r\nX-A: b";
      "";
      "\r\n\r\n";
      "HTTP/1.1 abc OK\r\n\r\n";
      "HTTP/1.1 0xC8 OK\r\n\r\nB";
      "HTTP/1.1 +200 OK\r\n\r\nB";
      "HTTP/1.1 2_00 OK\r\n\r\nB";
      "HTTP/1.1 200_ OK\r\n\r\nB";
      "HTTP/1.1 99999999999999999999 OK\r\n\r\nB";
      "HTTP/1.1  200 OK\r\n\r\nB";
      "HTTP/1.1 204\r\n\r\n";
      "HTTP/1.1 200 OK\r\nGarbageLine\r\nX-A: b\r\n\r\nB";
      "HTTP/1.1 200 OK\r\nX-Empty:\r\nX-A: b:c\r\n X-B : d \r\n\r\nB";
      "HTTP/1.1 200 OK\r\nX-A: 1\r\nX-A: 2\r\n\r\nB";
      "HTTP/1.1 99 Weird\r\n\r\nB";
      "HTTP/1.1 600 Strange\r\n\r\nB";
      "HTTP/1.1 200 OK\r\n\r\nB\r\n\r\nC";
      "HTTP/1.1 200 OK\nX-A: b\n\nB\n\nC";
      "HTTP/1.1 200 OK\r\nX-A: b\n\nB";
      "HTTP/1.1 -5 Neg\r\n\r\nB";
      "HTTP/1.1 404 Not Found Here\r\n\r\n";
      "GARBAGE\r\n\r\n";
      "HTTP/1.1 200";
      "HTTP/1.1 100 Continue\r\n\r\nREST";
      "HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\n\r\n" ^ String.make 100 'B';
      "HTTP/1.1 200 Connection established\r\n\r\nHTTP/1.1 301 Moved\r\nLocation: /x\r\n\r\n" ^ String.make 100 'C';
    ]
  in
  List.iteri
    (fun i raw -> show_split (Printf.sprintf "split-%d" i) raw)
    raws;
  List.iteri
    (fun i raw -> show_parse_head (Printf.sprintf "phead-%d" i) raw)
    raws
  ;
  (* resolve (env-controlled) *)
  let saved_path = Sys.getenv_opt "PATH" in
  let sq_script = Filename.temp_file "sqreq-oracle" ".sh" in
  let oc = open_out sq_script in
  output_string oc "#!/bin/sh\nprintf 'argv:%s\\n' \"$*\"\ncat\n";
  close_out oc;
  Unix.chmod sq_script 0o755;
  let empty_dir = Filename.temp_file "sqreq-empty" "" in
  Sys.remove empty_dir;
  Unix.mkdir empty_dir 0o755;
  let set_env transport sqenv path =
    Unix.putenv "OPENCODE_TRANSPORT" transport;
    Unix.putenv "OPENCODE_SQREQUEST" sqenv;
    Unix.putenv "PATH" path
  in
  let show_resolve label curl_path =
    let engine = Sqrequest.resolve ~curl_path in
    let text =
      match engine with
      | Sqrequest.Curl -> "curl"
      | Sqrequest.Sqrequest path when path = sq_script -> "sqrequest:script"
      | Sqrequest.Sqrequest path -> "sqrequest:" ^ path
    in
    show label text
  in
  set_env "sqrequest" sq_script empty_dir;
  show_resolve "resolve-0" "/usr/bin/curl";
  set_env "curl" sq_script empty_dir;
  show_resolve "resolve-1" "curl";
  set_env " CURL " sq_script empty_dir;
  show_resolve "resolve-2" "curl";
  set_env "sqrequest" sq_script empty_dir;
  show_resolve "resolve-3" "curl";
  set_env "sqrequest" "" empty_dir;
  show_resolve "resolve-4" "curl";
  set_env "" sq_script empty_dir;
  show_resolve "resolve-5" "curl";
  set_env "bogus" "" empty_dir;
  show_resolve "resolve-6" "curl";
  set_env "SqRequest" sq_script empty_dir;
  show_resolve "resolve-7" "curl";
  (match saved_path with Some p -> Unix.putenv "PATH" p | None -> ());
  Unix.putenv "OPENCODE_TRANSPORT" "";
  Unix.putenv "OPENCODE_SQREQUEST" "";
  (* spawn shapes *)
  let recorded = ref ("", "") in
  let recording_argv config head =
    recorded := (config, head);
    [ "/bin/sh"; "-c"; "printf spawned" ]
  in
  (match
     spawn ~curl_path:"/bin/sh" ~method_:"GET" ~url:"https://x.test/"
       ~headers:[ ("X-A", "b") ] ~body:(Some "payload") ~redirects:0
       ~curl_argv:(fun config -> recording_argv config "") ()
   with
   | Error e -> show "spawn-0" ("error:" ^ e)
   | Ok spawned ->
       show "spawn-0-config" (normalize_fd_path (fst !recorded));
       show "spawn-0-head" (snd !recorded);
       show_collected "spawn-0" (collect spawned));
  (match
     spawn_stream ~curl_path:"/bin/sh" ~method_:"GET" ~url:"https://x.test/"
       ~headers:[] ~body:None ~redirects:0 ~curl_argv:recording_argv ()
   with
   | Error e -> show "spawn-1" ("error:" ^ e)
   | Ok spawned ->
       show "spawn-1-config" (normalize_fd_path (fst !recorded));
       show "spawn-1-head" (normalize_fd_path (snd !recorded));
       show_collected "spawn-1" (collect spawned));
  (match
     spawn ~curl_path:"/nonexistent/opencode-curl-xyz" ~method_:"GET"
       ~url:"https://x.test/" ~headers:[] ~body:None ~redirects:0
       ~curl_argv:(fun _ -> [ "x" ]) ()
   with
   | Error e -> show "spawn-2" ("error:" ^ e)
   | Ok _ -> show "spawn-2" "ok");
  (match
     spawn ~curl_path:"/tmp" ~method_:"GET" ~url:"https://x.test/"
       ~headers:[] ~body:None ~redirects:0 ~curl_argv:(fun _ -> [ "x" ]) ()
   with
   | Error e -> show "spawn-3" ("error:" ^ e)
   | Ok _ -> show "spawn-3" "ok");
  (* config pipe content *)
  (match
     spawn ~curl_path:"/bin/sh" ~method_:"POST" ~url:"https://x.test/"
       ~headers:[ ("X-A", "b \"q\""); ("Content-Type", "text/plain") ]
       ~body:None ~redirects:0
       ~curl_argv:(fun config -> [ "/bin/sh"; "-c"; "cat " ^ config ])
       ()
   with
   | Error e -> show "spawn-4" ("error:" ^ e)
   | Ok spawned -> show_collected "spawn-4" (collect spawned));
  (* sqrequest engine spawn *)
  Unix.putenv "OPENCODE_SQREQUEST" sq_script;
  Unix.putenv "OPENCODE_TRANSPORT" "";
  (match
     spawn ~method_:"POST" ~url:"https://x.test/a"
       ~headers:
         [ ("Content-Type", "text/plain"); ("Content-Length", "999"); ("Expect", "") ]
       ~body:(Some "BODY") ~redirects:3
       ~curl_argv:(fun _ -> [ "unused" ])
       ()
   with
   | Error e -> show "spawn-5" ("error:" ^ e)
   | Ok spawned -> show_collected "spawn-5" (collect spawned));
  Unix.putenv "OPENCODE_SQREQUEST" "";
  (* collect cases *)
  collect_sh "collect-0"
    "printf 'HTTP/1.1 200 OK\\r\\nContent-Length: 5\\r\\n\\r\\nhello'";
  collect_sh "collect-1" "printf out; printf errtext >&2; exit 3";
  collect_sh "collect-2" ~cap:10
    "head -c 100 /dev/zero | tr '\\0' 'a'; sleep 5";
  collect_sh "collect-3" ~cap:6 "printf abcdef";
  collect_sh "collect-4" ~cap:0 "printf x; sleep 5";
  collect_sh "collect-5" ~deadline:(Unix.gettimeofday () -. 1.0) "sleep 5";
  collect_sh "collect-6" ~deadline:(Unix.gettimeofday () +. 0.3) "sleep 5";
  collect_sh "collect-7" ~deadline:(Unix.gettimeofday () +. 30.0) "printf hi";
  collect_sh "collect-8" "printf aaa; sleep 0.1; printf bbb";
  collect_sh "collect-9" ~body:(Some "payload-body") "cat";
  collect_sh "collect-10" ~stdin_text:"override-text" ~body:(Some "ignored") "cat";
  collect_sh "collect-11" "cat";
  (* request *)
  (match
     request ~curl_path:"/bin/sh" ~method_:"GET" ~url:"https://x.test/"
       ~headers:[] ~body:None ~redirects:0
       ~curl_argv:(sh_argv "printf 'HTTP/1.1 200 OK\\r\\n\\r\\nhello'")
       ()
   with
   | Error e -> show "request-0" ("error:" ^ e)
   | Ok c ->
       show_collected "request-0" c;
       show_split "request-0-split" c.raw);
  (* read_head cases *)
  let read_head_sh label ?deadline script =
    match spawn_sh script with
    | Error e -> show label ("spawn-error:" ^ e)
    | Ok spawned ->
        show_head_result label (read_head ?deadline spawned);
        kill spawned
  in
  read_head_sh "rhead-0" "printf 'HTTP/1.1 200 OK\\r\\nX-A: b\\r\\n\\r\\nBODY'";
  read_head_sh "rhead-1"
    "printf 'HTTP/1.1 100 Continue\\r\\n\\r\\nHTTP/1.1 200 OK\\r\\n\\r\\nB'";
  read_head_sh "rhead-2"
    "printf 'HTTP/1.1 200 Connection established\\r\\n\\r\\nHTTP/1.1 404 Not Found\\r\\n\\r\\nnope'";
  read_head_sh "rhead-3" "printf 'GARBAGE\\r\\n\\r\\n'";
  read_head_sh "rhead-4" "printf 'HTTP/1.1 xyz OK\\r\\n\\r\\n'";
  read_head_sh "rhead-5" "printf 'HTTP/1.1 200'; printf 'child-err' >&2";
  read_head_sh "rhead-6"
    "printf 'HTTP/1.1 200 OK\\r\\nX-A:'; sleep 0.2; printf ' b\\r\\n\\r\\nBODY'";
  read_head_sh "rhead-7" ~deadline:(Unix.gettimeofday () -. 1.0) "sleep 5";
  read_head_sh "rhead-8" "head -c 1100000 /dev/zero | tr '\\0' 'a'";
  (* read_head then read_chunk on one pipe *)
  (match spawn_sh "printf 'HTTP/1.1 200 OK\\r\\n\\r\\n0123456789'" with
   | Error e -> show "rhead-9" ("spawn-error:" ^ e)
   | Ok spawned ->
       show_head_result "rhead-9" (read_head spawned);
       show_chunk "rhead-9-chunk" (read_chunk spawned);
       kill spawned);
  (* read_chunk slices *)
  (match spawn_sh "printf abcdefghij" with
   | Error e -> show "rchunk-0" ("spawn-error:" ^ e)
   | Ok spawned ->
       show_chunk "rchunk-0" (read_chunk ~max:4 spawned);
       show_chunk "rchunk-1" (read_chunk ~max:4 spawned);
       show_chunk "rchunk-2" (read_chunk ~max:4 spawned);
       show_chunk "rchunk-3" (read_chunk ~max:4 spawned);
       kill spawned);
  (* finish_stream *)
  (match spawn_sh "printf x; printf err7 >&2; exit 7" with
   | Error e -> show "finish-0" ("spawn-error:" ^ e)
   | Ok spawned ->
       show_chunk "finish-0-chunk" (read_chunk spawned);
       show_chunk "finish-0-eof" (read_chunk spawned);
       let status, stderr = finish_stream spawned in
       show "finish-0-status" (show_status status);
       show "finish-0-stderr" stderr);
  (* spawn_stream head pipe *)
  (match
     spawn_stream ~curl_path:"/bin/sh" ~method_:"GET" ~url:"https://x.test/"
       ~headers:[] ~body:None ~redirects:0
       ~curl_argv:(fun config head ->
         [
           "/bin/sh";
           "-c";
           "printf 'HTTP/1.1 200 OK\\r\\nX-H: 1\\r\\n\\r\\n' > \"$2\"; printf BODY";
           "sh";
           config;
           head;
         ])
       ()
   with
   | Error e -> show "stream-0" ("error:" ^ e)
   | Ok spawned ->
       show_head_result "stream-0-head" (read_head spawned);
       show_chunk "stream-0-chunk" (read_chunk spawned);
       show_chunk "stream-0-eof" (read_chunk spawned);
       let status, stderr = finish_stream spawned in
       show "stream-0-status" (show_status status);
       show "stream-0-stderr" stderr);
  (* abort_stream *)
  (match spawn_sh "sleep 5" with
   | Error e -> show "abort-0" ("spawn-error:" ^ e)
   | Ok spawned ->
       abort_stream spawned;
       let alive =
         try
           Unix.kill spawned.pid 0;
           true
         with Unix.Unix_error (Unix.ESRCH, _, _) -> false
       in
       show "abort-0" (if alive then "alive" else "dead"));
  Sys.remove sq_script;
  Unix.rmdir empty_dir
