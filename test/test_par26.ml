(* par26: sqrequest proxy environment, cross-origin redirect
   Authorization stripping, GET/HEAD body rejection, and the
   TLS HelloRetryRequest cookie echo. Spawns the built sqrequest
   binary against local fork servers; skips loudly when the
   binary is absent (same convention as test_sqhttp). The
   CONNECT-tunnel-to-real-TLS subtest additionally needs
   python3 + openssl and skips without them. *)

let check name cond =
  if not cond then failwith ("par26: " ^ name)

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub hay i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let contains_ci hay needle =
  contains (String.lowercase_ascii hay)
    (String.lowercase_ascii needle)

let find_binary () =
  let candidates =
    (match Sys.getenv_opt "SQREQUEST_BIN" with
     | Some p -> [ p ]
     | None -> [])
    @ [
        Filename.concat
          (Filename.dirname Sys.executable_name)
          "../sqrequest/sqrequest.exe";
        "sqrequest/sqrequest";
        "_build/default/sqrequest/sqrequest.exe";
      ]
  in
  List.find_opt
    (fun p ->
      try
        Unix.access p [ Unix.X_OK ];
        true
      with Unix.Unix_error _ -> false)
    candidates

let write_all fd s =
  let b = Bytes.unsafe_of_string s in
  let rec go off =
    if off < Bytes.length b then
      go (off + Unix.write fd b off (Bytes.length b - off))
  in
  go 0

let read_all fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 65536 in
  let rec go () =
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      go ()
    end
  in
  go ();
  Buffer.contents buf

(* Read one HTTP head (up to CRLFCRLF); returns head + leftover. *)
let read_head fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec go () =
    let s = Buffer.contents buf in
    let rec find i =
      if i + 4 > String.length s then None
      else if String.sub s i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        ( String.sub s 0 i,
          String.sub s (i + 4) (String.length s - i - 4) )
    | None ->
        let n = Unix.read fd chunk 0 (Bytes.length chunk) in
        if n = 0 then (Buffer.contents buf, "")
        else begin
          Buffer.add_subbytes buf chunk 0 n;
          go ()
        end
  in
  go ()

let respond fd status headers body =
  write_all fd
    (Printf.sprintf "HTTP/1.1 %s\r\n%sContent-Length: %d\r\n\r\n%s"
       status
       (headers
        |> List.map (fun (k, v) -> k ^ ": " ^ v ^ "\r\n")
        |> String.concat "")
       (String.length body) body)

let listen_loopback () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt fd Unix.SO_REUSEADDR true;
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen fd 16;
  let port =
    match Unix.getsockname fd with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> failwith "par26: no port"
  in
  (fd, port)

(* Fork a server handling connections with [handler fd]; the
   handler runs in the child and may record into [capture] files
   the parent reads afterwards. Returns (port, pid). *)
let server_pids = ref []

let fork_server_on listen_fd port handler =
  match Unix.fork () with
  | 0 ->
      (try
         while true do
           let fd, _ = Unix.accept listen_fd in
           (try handler fd with _ -> ());
           (try Unix.close fd with _ -> ())
         done
       with _ -> ());
      exit 0
  | pid ->
      Unix.close listen_fd;
      server_pids := pid :: !server_pids;
      (port, pid)

let fork_server handler =
  let listen_fd, port = listen_loopback () in
  fork_server_on listen_fd port handler

let kill pid =
  (try Unix.kill pid Sys.sigkill with _ -> ());
  ignore (Unix.waitpid [] pid)

let proxy_env_names =
  [ "http_proxy"; "HTTP_PROXY"; "https_proxy"; "HTTPS_PROXY";
    "all_proxy"; "ALL_PROXY"; "no_proxy"; "NO_PROXY" ]

(* Run sqrequest --curl-compat with a proxy-clean environment
   plus [extra_env]; returns (exit_code, stdout, stderr). *)
let run_sq binary ~extra_env ~meta ~body =
  let base_env =
    Unix.environment () |> Array.to_list
    |> List.filter (fun kv ->
           match String.index_opt kv '=' with
           | Some i ->
               not
                 (List.mem
                    (String.sub kv 0 i)
                    proxy_env_names)
           | None -> true)
  in
  let env = Array.of_list (extra_env @ base_env) in
  let in_r, in_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process_env binary
      [| binary; "--curl-compat" |]
      env in_r out_w err_w
  in
  Unix.close in_r;
  Unix.close out_w;
  Unix.close err_w;
  write_all in_w (meta ^ "\n" ^ body);
  Unix.close in_w;
  let stdout = read_all out_r in
  Unix.close out_r;
  let stderr = read_all err_r in
  Unix.close err_r;
  let _, status = Unix.waitpid [] pid in
  let code =
    match status with Unix.WEXITED n -> n | _ -> -1
  in
  (code, stdout, stderr)

let meta url meth headers =
  Printf.sprintf "{\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s}}"
    url meth headers

let () =
  match find_binary () with
  | None ->
      print_string
        "test_par26: sqrequest binary not found, skipping\n"
  | Some binary ->
      at_exit (fun () ->
          List.iter
            (fun pid ->
              try Unix.kill pid Sys.sigkill with _ -> ())
            !server_pids);
      let tmp =
        Filename.temp_file "par26" "" |> fun f ->
        Unix.unlink f;
        Unix.mkdir f 0o755;
        f
      in
      let capture_path name = Filename.concat tmp name in
      let record name text =
        let oc =
          open_out_gen
            [ Open_append; Open_creat; Open_text ]
            0o644 (capture_path name)
        in
        output_string oc text;
        output_string oc "\n@@@\n";
        close_out oc
      in
      let captured name =
        try
          let ic = open_in (capture_path name) in
          let s = read_all (Unix.descr_of_in_channel ic) in
          close_in ic;
          s
        with _ -> ""
      in
      (* --- plain origin server: echo + redirects --- *)
      let origin_listen, origin_port_v = listen_loopback () in
      let other_listen, other_port_v = listen_loopback () in
      let other_port = ref other_port_v in
      let origin_handler fd =
        let head, _ = read_head fd in
        record "origin" head;
        let path =
          match String.split_on_char ' ' head with
          | _ :: p :: _ -> p
          | _ -> "/"
        in
        match path with
        | "/redir-cross" ->
            respond fd "302 Found"
              [ ( "Location",
                  Printf.sprintf "http://127.0.0.1:%d/target"
                    !other_port ) ]
              ""
        | "/redir-same" ->
            respond fd "302 Found" [ ("Location", "/target") ] ""
        | "/redir-protorel" ->
            respond fd "302 Found"
              [ ( "Location",
                  Printf.sprintf "//127.0.0.1:%d/target"
                    !other_port ) ]
              ""
        | _ -> respond fd "200 OK" [] "origin-ok"
      in
      let other_handler fd =
        let head, _ = read_head fd in
        record "other" head;
        respond fd "200 OK" [] "other-ok"
      in
      let p1, pid1 =
        fork_server_on origin_listen origin_port_v origin_handler
      in
      let p2, pid2 =
        fork_server_on other_listen other_port_v other_handler
      in
      ignore p2;
      let origin_url path =
        Printf.sprintf "http://127.0.0.1:%d%s" p1 path
      in
      (* --- GET/HEAD with a body: rejected, nothing sent --- *)
      List.iter
        (fun meth ->
          let code, _out, err =
            run_sq binary ~extra_env:[]
              ~meta:(meta (origin_url "/echo") meth "")
              ~body:"payload"
          in
          check (meth ^ " body exit") (code <> 0);
          check (meth ^ " body message")
            (contains err "cannot have body"))
        [ "GET"; "HEAD" ];
      check "GET/HEAD body never reached origin"
        (captured "origin" = "");
      (* --- cross-origin redirect strips Authorization,
             same-origin keeps it --- *)
      let auth_headers = "\"Authorization\":\"Bearer sekrit\"" in
      let code, out, _ =
        run_sq binary ~extra_env:[]
          ~meta:(meta (origin_url "/redir-cross") "GET" auth_headers)
          ~body:""
      in
      check "cross redirect exit" (code = 0);
      check "cross redirect body" (contains out "other-ok");
      check "cross-origin Authorization stripped"
        (not (contains_ci (captured "other") "authorization"));
      check "first hop carried Authorization"
        (contains_ci (captured "origin") "bearer sekrit");
      let code, out, _ =
        run_sq binary ~extra_env:[]
          ~meta:(meta (origin_url "/redir-same") "GET" auth_headers)
          ~body:""
      in
      check "same redirect exit" (code = 0);
      check "same redirect body" (contains out "origin-ok");
      (* origin capture holds cross hop + same hop 1 + same
         hop 2; all three carry Authorization iff the
         same-origin hop kept it *)
      let count_occurrences hay needle =
        let hay = String.lowercase_ascii hay in
        let rec go i acc =
          if i + String.length needle > String.length hay then acc
          else if String.sub hay i (String.length needle) = needle
          then go (i + 1) (acc + 1)
          else go (i + 1) acc
        in
        go 0 0
      in
      check "same-origin Authorization kept"
        (count_occurrences (captured "origin") "bearer sekrit" = 3);
      (* protocol-relative Location is cross-origin too *)
      let code, out, _ =
        run_sq binary ~extra_env:[]
          ~meta:
            (meta (origin_url "/redir-protorel") "GET" auth_headers)
          ~body:""
      in
      check "proto-relative redirect exit" (code = 0);
      check "proto-relative redirect body" (contains out "other-ok");
      check "proto-relative Authorization stripped"
        (not (contains_ci (captured "other") "authorization"));
      (* --- http proxy: absolute-form + Proxy-Authorization --- *)
      let proxy_handler fd =
        let head, _ = read_head fd in
        record "proxy" head;
        respond fd "200 OK" [] "via-proxy"
      in
      let proxy_port, proxy_pid = fork_server proxy_handler in
      let code, out, _ =
        run_sq binary
          ~extra_env:
            [ Printf.sprintf
                "http_proxy=http://user:p%%40ss@127.0.0.1:%d"
                proxy_port ]
          ~meta:
            (meta "http://example.invalid:8080/path?q=1" "GET" "")
          ~body:""
      in
      check "http proxy exit" (code = 0);
      check "http proxy body" (contains out "via-proxy");
      let proxy_cap = captured "proxy" in
      check "proxy absolute-form target"
        (contains proxy_cap
           "GET http://example.invalid:8080/path?q=1 HTTP/1.1");
      check "proxy Host is origin"
        (contains_ci proxy_cap "host: example.invalid:8080");
      (* user:p@ss -> Basic dXNlcjpwQHNz *)
      check "proxy authorization basic"
        (contains_ci proxy_cap
           "proxy-authorization: basic dxnlcjpwqhnz");
      (* --- NO_PROXY bypass (exact, CIDR, port) and ALL_PROXY
             fallback + socks ignored --- *)
      let dead_proxy = "http://127.0.0.1:9" in
      List.iter
        (fun (name, extra) ->
          let code, out, err =
            run_sq binary ~extra_env:extra
              ~meta:(meta (origin_url "/echo") "GET" "")
              ~body:""
          in
          check (name ^ " exit") (code = 0);
          check (name ^ " body")
            (contains out "origin-ok" || contains err "origin-ok"))
        [ ( "no_proxy exact",
            [ "http_proxy=" ^ dead_proxy; "no_proxy=127.0.0.1" ] );
          ( "no_proxy cidr",
            [ "http_proxy=" ^ dead_proxy;
              "NO_PROXY=127.0.0.0/8" ] );
          ( "no_proxy star",
            [ "http_proxy=" ^ dead_proxy; "no_proxy=*" ] );
          ( "all_proxy socks ignored",
            [ "all_proxy=socks5://127.0.0.1:9" ] ) ];
      (* no_proxy with the wrong port does not bypass *)
      let code, _out, _err =
        run_sq binary
          ~extra_env:
            [ "http_proxy=" ^ dead_proxy;
              Printf.sprintf "no_proxy=127.0.0.1:%d" (p1 + 1) ]
          ~meta:(meta (origin_url "/echo") "GET" "")
          ~body:""
      in
      check "no_proxy wrong port still proxies (fails)" (code <> 0);
      (* ALL_PROXY fallback for http when http_proxy unset *)
      let code, out, _ =
        run_sq binary
          ~extra_env:
            [ Printf.sprintf "ALL_PROXY=http://127.0.0.1:%d"
                proxy_port ]
          ~meta:(meta "http://example.invalid/all" "GET" "")
          ~body:""
      in
      check "all_proxy fallback exit" (code = 0);
      check "all_proxy fallback body" (contains out "via-proxy");
      (* --- https CONNECT refusal: ERR_PROXY_TUNNEL --- *)
      let refuse_handler fd =
        let head, _ = read_head fd in
        record "connect" head;
        respond fd "407 Proxy Authentication Required" [] "no"
      in
      let refuse_port, refuse_pid = fork_server refuse_handler in
      let code, _out, err =
        run_sq binary
          ~extra_env:
            [ Printf.sprintf
                "https_proxy=http://proxyuser:proxypass@127.0.0.1:%d"
                refuse_port ]
          ~meta:(meta "https://example.invalid:8443/x" "GET" "")
          ~body:""
      in
      check "connect refuse exit" (code <> 0);
      check "connect refuse code" (contains err "ERR_PROXY_TUNNEL");
      let connect_cap = captured "connect" in
      check "connect authority"
        (contains connect_cap
           "CONNECT example.invalid:8443 HTTP/1.1");
      (* proxyuser:proxypass -> Basic cHJveHl1c2VyOnByb3h5cGFzcw== *)
      check "connect proxy authorization"
        (contains_ci connect_cap
           "proxy-authorization: basic chjvehl1c2vyonbyb3h5cgfzcw==");
      kill refuse_pid;
      kill proxy_pid;
      (* --- HRR cookie echo: fake TLS server sends a
             HelloRetryRequest with a cookie + P-256 key_share,
             captures CH2, then closes --- *)
      let hrr_random =
        "\xCF\x21\xAD\x74\xE5\x9A\x61\x11\xBE\x1D\x8C\x02\x1E\x65\
         \xB8\x91\xC2\xA2\x11\x16\x7A\xBB\x8C\x5E\x07\x9E\x09\xE2\
         \xC8\xA8\x33\x9C"
      in
      let read_record fd =
        let header = Bytes.create 5 in
        let rec exact buf off len =
          if len > 0 then begin
            let n = Unix.read fd buf off len in
            if n = 0 then failwith "eof";
            exact buf (off + n) (len - n)
          end
        in
        exact header 0 5;
        let len =
          (Char.code (Bytes.get header 3) lsl 8)
          lor Char.code (Bytes.get header 4)
        in
        let payload = Bytes.create len in
        exact payload 0 len;
        Bytes.to_string payload
      in
      let session_id_of ch =
        (* CH: type(1) len(3) version(2) random(32) sid vec8 *)
        let sid_len = Char.code ch.[38] in
        String.sub ch 39 sid_len
      in
      let hrr_handler fd =
        let ch1 = read_record fd in
        record "ch1_sid" (session_id_of ch1);
        let cookie = "par26-cookie-value" in
        let ext ty data =
          String.make 1 (Char.chr (ty lsr 8))
          ^ String.make 1 (Char.chr (ty land 0xff))
          ^ String.make 1 (Char.chr (String.length data lsr 8))
          ^ String.make 1 (Char.chr (String.length data land 0xff))
          ^ data
        in
        let extensions =
          ext 43 "\x03\x04"
          ^ ext 51 "\x00\x17"
          ^ ext 44
              (String.make 1 (Char.chr (String.length cookie lsr 8))
               ^ String.make 1
                   (Char.chr (String.length cookie land 0xff))
               ^ cookie)
        in
        let body =
          "\x03\x03" ^ hrr_random
          ^ String.make 1 (Char.chr (String.length (session_id_of ch1)))
          ^ session_id_of ch1
          ^ "\x13\x01" ^ "\x00"
          ^ String.make 1 (Char.chr (String.length extensions lsr 8))
          ^ String.make 1 (Char.chr (String.length extensions land 0xff))
          ^ extensions
        in
        let msg =
          "\x02"
          ^ String.make 1 (Char.chr (String.length body lsr 16))
          ^ String.make 1
              (Char.chr ((String.length body lsr 8) land 0xff))
          ^ String.make 1 (Char.chr (String.length body land 0xff))
          ^ body
        in
        write_all fd
          ("\x16\x03\x03"
           ^ String.make 1 (Char.chr (String.length msg lsr 8))
           ^ String.make 1 (Char.chr (String.length msg land 0xff))
           ^ msg);
        let ch2 = read_record fd in
        record "ch2" ch2;
        record "ch2_sid" (session_id_of ch2)
      in
      let hrr_port, hrr_pid = fork_server hrr_handler in
      let _code, _out, _err =
        run_sq binary
          ~extra_env:[ "SQREQUEST_PSK=0" ]
          ~meta:
            (meta
               (Printf.sprintf "https://127.0.0.1:%d/" hrr_port)
               "GET" "")
          ~body:""
      in
      Unix.sleepf 0.2;
      kill hrr_pid;
      let ch2 = captured "ch2" in
      check "hrr ch2 received" (String.length ch2 > 100);
      check "hrr cookie echoed in ch2"
        (contains ch2 "par26-cookie-value");
      check "hrr cookie extension type 44 present"
        (contains ch2 "\x00\x2c\x00\x14\x00\x12par26-cookie-value");
      check "hrr session id reused"
        (captured "ch1_sid" <> ""
         && captured "ch1_sid" = captured "ch2_sid");
      (* --- CONNECT tunnel to a real TLS origin (openssl
             s_server), when openssl is available --- *)
      if Sys.command "command -v openssl >/dev/null 2>&1" = 0 then begin
        let sh fmt =
          Printf.ksprintf
            (fun cmd ->
              if Sys.command cmd <> 0 then
                failwith ("par26 tunnel setup: " ^ cmd))
            fmt
        in
        sh
          "cd %s && openssl req -x509 -newkey rsa:2048 \
           -keyout ca.key -out ca.pem -days 2 -nodes \
           -subj /CN=par26-ca 2>/dev/null"
          tmp;
        sh
          "cd %s && printf 'subjectAltName=DNS:localhost\\n\
           extendedKeyUsage=serverAuth\\n' > ext.cnf && \
           openssl req -newkey rsa:2048 -keyout leaf.key \
           -out leaf.csr -nodes -subj /CN=localhost \
           2>/dev/null && openssl x509 -req -in leaf.csr \
           -CA ca.pem -CAkey ca.key -CAcreateserial \
           -out leaf.pem -days 2 -extfile ext.cnf 2>/dev/null"
          tmp;
        let tls_listen, tls_port = listen_loopback () in
        Unix.close tls_listen;
        let log_fd =
          Unix.openfile (capture_path "s_server.log")
            [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
            0o644
        in
        let tls_pid =
          Unix.create_process "openssl"
            [| "openssl"; "s_server"; "-cert";
               Filename.concat tmp "leaf.pem"; "-key";
               Filename.concat tmp "leaf.key"; "-accept";
               string_of_int tls_port; "-www"; "-naccept"; "1" |]
            Unix.stdin log_fd log_fd
        in
        Unix.close log_fd;
        server_pids := tls_pid :: !server_pids;
        Unix.sleepf 0.5;
        (* forwarding proxy: CONNECT -> 200 -> byte tunnel *)
        let tunnel_handler fd =
          let head, leftover = read_head fd in
          record "tunnel_connect" head;
          write_all fd
            "HTTP/1.1 200 Connection Established\r\n\r\n";
          let upstream =
            Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0
          in
          Unix.connect upstream
            (Unix.ADDR_INET (Unix.inet_addr_loopback, tls_port));
          if leftover <> "" then write_all upstream leftover;
          let buf = Bytes.create 16384 in
          let rec pump () =
            let ready, _, _ =
              Unix.select [ fd; upstream ] [] [] 10.0
            in
            List.iter
              (fun src ->
                let dst = if src = fd then upstream else fd in
                let n = Unix.read src buf 0 (Bytes.length buf) in
                if n = 0 then raise Exit;
                let rec go off =
                  if off < n then
                    go (off + Unix.write dst buf off (n - off))
                in
                go 0)
              ready;
            if ready <> [] then pump ()
          in
          (try pump () with Exit -> ());
          (try Unix.close upstream with _ -> ())
        in
        let tunnel_port, tunnel_pid = fork_server tunnel_handler in
        let code, out, err =
          run_sq binary
            ~extra_env:
              [ Printf.sprintf "https_proxy=http://127.0.0.1:%d"
                  tunnel_port;
                "SQREQUEST_CA_FILE="
                ^ Filename.concat tmp "ca.pem" ]
            ~meta:
              (meta
                 (Printf.sprintf "https://localhost:%d/" tls_port)
                 "GET" "")
            ~body:""
        in
        check "connect tunnel exit" (code = 0);
        check "connect tunnel tls body"
          (contains out "200" && String.length out > 100);
        ignore err;
        check "connect tunnel authority"
          (contains (captured "tunnel_connect")
             (Printf.sprintf "CONNECT localhost:%d HTTP/1.1"
                tls_port));
        kill tunnel_pid;
        kill tls_pid
      end
      else
        print_string
          "test_par26: openssl absent, tunnel subtest skipped\n";
      kill pid1;
      kill pid2;
      print_string "test_par26 ok\n"
