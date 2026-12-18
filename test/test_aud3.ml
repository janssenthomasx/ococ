open Ocaml_opencode_lib

(* Audit P1 security: S1/S2/P5/V3/S3/S5 regressions. *)

let check name cond = if not cond then failwith ("aud3: " ^ name)

let () =
  (* V3: deep JSON errors instead of stack overflow *)
  let deep n =
    String.make n '[' ^ String.make n ']'
  in
  (match Json.parse (deep 400) with
   | Ok _ -> ()
   | Error e -> failwith ("400 deep should parse: " ^ Json.error_to_string e));
  (match Json.parse (deep 600) with
   | Ok _ -> failwith "600 deep should be rejected"
   | Error _ -> ());
  (match Json.parse (deep 100000) with
   | Ok _ -> failwith "100k deep should be rejected"
   | Error _ -> ());
  let deep_obj =
    String.concat "" (List.init 600 (fun _ -> "{\"a\":"))
    ^ "1"
    ^ String.make 600 '}'
  in
  (match Json.parse deep_obj with
   | Ok _ -> failwith "deep object should be rejected"
   | Error _ -> ());

  (* S5: constant-time compare semantics *)
  check "ct equal" (Server_auth.ct_equal "abc" "abc");
  check "ct unequal" (not (Server_auth.ct_equal "abc" "abd"));
  check "ct length" (not (Server_auth.ct_equal "abc" "abcd"));
  check "ct empty" (Server_auth.ct_equal "" "");
  let config =
    { Server_auth.password = Some "secret"; username = "opencode" }
  in
  check "auth ok"
    (Server_auth.authorized ~username:"opencode" ~password:"secret" config);
  check "auth bad pass"
    (not
       (Server_auth.authorized ~username:"opencode" ~password:"secrex"
          config));
  check "auth bad user"
    (not
       (Server_auth.authorized ~username:"opencodf" ~password:"secret"
          config));
  let token =
    Option.get (Server_auth.issue_session config ~now_ms:1_700_000_000_000)
  in
  check "session verify" (Server_auth.verify_session token config);
  let tampered =
    let b = Bytes.of_string token in
    let i = Bytes.length b - 1 in
    Bytes.set b i (if Bytes.get b i = 'A' then 'B' else 'A');
    Bytes.to_string b
  in
  check "session tampered rejected"
    (not (Server_auth.verify_session tampered config));

  (* S3: symlink escaping the project is external *)
  let tmp = Filename.temp_file "aud3" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o755;
  let outside = Filename.temp_file "aud3-out" "" in
  Sys.remove outside;
  Unix.mkdir outside 0o755;
  Unix.symlink outside (tmp ^ "/escape");
  Unix.mkdir (tmp ^ "/actual") 0o755;
  Unix.symlink (tmp ^ "/actual") (tmp ^ "/linked");
  let context : File_access.context =
    {
      directory = tmp;
      project_directory = tmp;
      home = "/home/tester";
      environment_id = "local";
      type_following =
        (fun path ->
          try
            Some
              (if (Unix.stat path).Unix.st_kind = Unix.S_DIR then
                 File_access.Directory
               else File_access.File)
          with Unix.Unix_error _ -> None);
      exists = Sys.file_exists;
      ready = true;
    }
  in
  let escaped = File_access.resolve context "escape/new.txt" in
  check "symlink escape external" (escaped.external_directory <> None);
  let inside = File_access.resolve context "linked/new.txt" in
  check "symlink inside internal" (inside.external_directory = None);
  let plain = File_access.resolve context "actual/new.txt" in
  check "plain internal" (plain.external_directory = None);

  (* S2/P5: an idle connection must not block a second client,
     and an oversized header is rejected. *)
  let server = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket server in
  let handler _request _route _params =
    Some (Http_server.json_response (Json.Object [ ("ok", Json.Bool true) ]))
  in
  let serve_thread =
    Thread.create
      (fun () -> Http_server.serve_n ~handler server 2)
      ()
  in
  let connect port =
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    Unix.setsockopt_float fd Unix.SO_RCVTIMEO 5.0;
    Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
    fd
  in
  let idle = connect port in
  (* partial header, then silence: slowloris *)
  ignore (Unix.write idle (Bytes.of_string "GET / HTTP/1.1\r\nhost: localhost\r\n") 0 16);
  let client = connect port in
  let request = "GET /openapi.json HTTP/1.1\r\nhost: localhost\r\nhost: x\r\n\r\n" in
  ignore
    (Unix.write client (Bytes.of_string request) 0 (String.length request));
  let buf = Bytes.create 4096 in
  let n = Unix.read client buf 0 (Bytes.length buf) in
  check "second client served despite idle" (n > 0);
  check "second client 200"
    (String.sub (Bytes.to_string buf) 0 12 = "HTTP/1.1 200");
  Unix.close client;
  Unix.close idle;
  Thread.join serve_thread;
  Unix.close server;

  (* oversized header rejected, not scanned quadratically *)
  let server = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket server in
  let serve_thread =
    Thread.create (fun () -> Http_server.serve_n ~handler server 1) ()
  in
  let client = connect port in
  let big =
    "GET / HTTP/1.1\r\nhost: localhost\r\nx-pad: " ^ String.make (128 * 1024) 'a' ^ "\r\n\r\n"
  in
  (try
     ignore (Unix.write client (Bytes.of_string big) 0 (String.length big))
   with Unix.Unix_error _ -> ());
  let n =
    try Unix.read client buf 0 (Bytes.length buf)
    with Unix.Unix_error _ -> 0
  in
  check "oversized header answered or dropped" (n >= 0);
  if n > 0 then
    check "oversized header 431"
      (String.sub (Bytes.to_string buf) 0 12 = "HTTP/1.1 431");
  Unix.close client;
  Thread.join serve_thread;
  Unix.close server;
  print_endline "test_aud3 ok"
