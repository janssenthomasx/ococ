(* TLS 1.2 fallback (ECDHE+AEAD) against openssl s_server -tls1_2.
   Spawns the built sqrequest binary; discovery like test_sqhttp
   ($SQREQUEST_BIN, else dune build output next to this test).
   Skips loudly when sqrequest or openssl is absent. CBC and
   static-RSA suites must fail with the explicit unsupported
   error; TLS 1.3 must keep working. *)

let check name condition =
  if not condition then failwith ("tls12: " ^ name)

let find_binary () =
  let candidates =
    (match Sys.getenv_opt "SQREQUEST_BIN" with
     | Some p -> [ p ]
     | None -> [])
    @ [
        Filename.concat
          (Filename.dirname Sys.executable_name)
          "../sqrequest/sqrequest.exe";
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

let read_file path =
  try
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    s
  with _ -> ""

let contains hay needle =
  let n = String.length needle and m = String.length hay in
  let rec go i =
    i + n <= m && (String.sub hay i n = needle || go (i + 1))
  in
  n = 0 || go 0

let () =
  match find_binary () with
  | None -> print_endline "test_tls12 skipped: no sqrequest binary"
  | Some sq ->
      if Sys.command "openssl version >/dev/null 2>&1" <> 0 then
        print_endline "test_tls12 skipped: no openssl"
      else begin
        let dir = Filename.temp_file "tls12-" "" in
        Unix.unlink dir;
        Unix.mkdir dir 0o755;
        let sh fmt =
          Printf.ksprintf
            (fun cmd ->
               if Sys.command cmd <> 0 then
                 failwith ("tls12 setup: " ^ cmd))
            fmt
        in
        sh
          "cd %s && openssl req -x509 -newkey rsa:2048 -keyout ca.key \
           -out ca.pem -days 2 -nodes -subj /CN=test-ca 2>/dev/null"
          dir;
        let mkcert name keygen =
          sh
            "cd %s && printf 'subjectAltName=DNS:localhost\\n\
             extendedKeyUsage=serverAuth\\n' > ext.cnf && openssl req \
             -newkey %s -keyout %s.key -out %s.csr -nodes \
             -subj /CN=localhost 2>/dev/null && openssl x509 -req -in \
             %s.csr -CA ca.pem -CAkey ca.key -CAcreateserial -out \
             %s.pem -days 2 -extfile ext.cnf 2>/dev/null"
            dir keygen name name name name
        in
        mkcert "rsa" "rsa:2048";
        mkcert "ec256" "ec -pkeyopt ec_paramgen_curve:P-256";
        mkcert "ec384" "ec -pkeyopt ec_paramgen_curve:P-384";
        let port = ref 18600 in
        let run_case ~cert ~args =
          incr port;
          let p = !port in
          let server_log =
            Unix.openfile
              (Filename.concat dir "server.log")
              [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
              0o644
          in
          let server_pid =
            Unix.create_process "openssl"
              (Array.of_list
                 ([ "openssl"; "s_server"; "-cert";
                    Filename.concat dir (cert ^ ".pem"); "-key";
                    Filename.concat dir (cert ^ ".key"); "-accept";
                    string_of_int p; "-www"; "-naccept"; "1" ]
                  @ args))
              Unix.stdin server_log server_log
          in
          Unix.close server_log;
          Unix.sleepf 0.5;
          let out_path = Filename.concat dir "out" in
          let err_path = Filename.concat dir "err" in
          let meta =
            Printf.sprintf
              "{\"url\":\"https://localhost:%d/\",\"method\":\"GET\",\
               \"headers\":{}}\n"
              p
          in
          let cmd =
            Printf.sprintf
              "printf %%s %s | SQREQUEST_CA_FILE=%s timeout 15 %s \
               --curl-compat >%s 2>%s"
              (Filename.quote meta)
              (Filename.quote (Filename.concat dir "ca.pem"))
              (Filename.quote sq) (Filename.quote out_path)
              (Filename.quote err_path)
          in
          let rc = Sys.command cmd in
          (try Unix.kill server_pid Sys.sigterm with _ -> ());
          (try ignore (Unix.waitpid [] server_pid) with _ -> ());
          (rc, read_file out_path, read_file err_path)
        in
        let expect_ok label cert args =
          let rc, out, err = run_case ~cert ~args in
          check
            (label ^ " rc/err: " ^ err)
            (rc = 0 && contains out "HTTP/1.1 200")
        in
        let expect_err label cert args needle =
          let rc, _out, err = run_case ~cert ~args in
          check (label ^ " err: " ^ err) (rc <> 0 && contains err needle)
        in
        expect_ok "rsa aes128-gcm x25519" "rsa"
          [ "-tls1_2"; "-cipher"; "ECDHE-RSA-AES128-GCM-SHA256";
            "-curves"; "X25519" ];
        expect_ok "rsa chacha p384" "rsa"
          [ "-tls1_2"; "-cipher"; "ECDHE-RSA-CHACHA20-POLY1305";
            "-curves"; "P-384" ];
        expect_ok "ec256 aes128-gcm p256" "ec256"
          [ "-tls1_2"; "-cipher"; "ECDHE-ECDSA-AES128-GCM-SHA256";
            "-curves"; "P-256" ];
        expect_ok "ec384 aes256-gcm p384" "ec384"
          [ "-tls1_2"; "-cipher"; "ECDHE-ECDSA-AES256-GCM-SHA384";
            "-curves"; "P-384" ];
        expect_err "cbc unsupported" "rsa"
          [ "-tls1_2"; "-cipher"; "ECDHE-RSA-AES128-SHA"; "-curves";
            "X25519" ]
          "only ECDHE+AEAD suites are supported";
        expect_err "static rsa unsupported" "rsa"
          [ "-tls1_2"; "-cipher"; "AES128-GCM-SHA256"; "-curves";
            "X25519" ]
          "only ECDHE+AEAD suites are supported";
        expect_ok "tls1.3 regression" "rsa" [ "-tls1_3" ];
        print_endline "test_tls12 ok"
      end
