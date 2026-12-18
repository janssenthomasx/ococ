(* PSK session resumption (tls1): sqrequest resident host against a
   local TLS 1.3 server issuing NewSessionTickets (python3 ssl =
   OpenSSL; openssl s_server cannot serve 3 sequential ticket
   connections from one process with a framed HTTP response).
   Conn 1 full handshake, conn 2+ resumed (server reports
   session_reused); with SQREQUEST_PSK=0 nothing resumes.
   Skips when python3/openssl or the sqrequest binary is absent. *)

let check name cond =
  if not cond then failwith ("tls1: " ^ name)

let sqrequest_bin () =
  let candidates =
    [ "../sqrequest/sqrequest.exe";
      "_build/default/sqrequest/sqrequest.exe" ]
  in
  List.find_opt Sys.file_exists candidates

let have cmd =
  Sys.command (Printf.sprintf "command -v %s >/dev/null 2>&1" cmd) = 0

let server_py =
  {|import ssl, socket, threading, sys
port = int(sys.argv[1]); cert = sys.argv[2]; key = sys.argv[3]
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.minimum_version = ssl.TLSVersion.TLSv1_3
ctx.load_cert_chain(cert, key)
ls = socket.socket()
ls.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
ls.bind(('127.0.0.1', port)); ls.listen(5)
print('ready', flush=True)
def handle(c):
    try:
        s = ctx.wrap_socket(c, server_side=True)
        print('reused=%s' % s.session_reused, flush=True)
        data = b''
        while b'\r\n\r\n' not in data:
            chunk = s.recv(4096)
            if not chunk: break
            data += chunk
        s.sendall(b'HTTP/1.1 200 OK\r\ncontent-length: 9\r\n'
                  b'connection: close\r\n\r\nhello-psk')
        s.close()
    except Exception as e:
        print('error %r' % (e,), flush=True)
while True:
    c, _ = ls.accept()
    threading.Thread(target=handle, args=(c,), daemon=True).start()
|}

let free_port () =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind fd (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let port =
    match Unix.getsockname fd with
    | Unix.ADDR_INET (_, p) -> p
    | _ -> failwith "tls1: getsockname"
  in
  Unix.close fd;
  port

let write_file path body =
  let oc = open_out path in
  output_string oc body;
  close_out oc

(* Three sequential requests through one resident sqrequest host;
   returns the server log lines. *)
let run_scenario ~dir ~bin ~port ~psk =
  let cert = Filename.concat dir "cert.pem" in
  let key = Filename.concat dir "key.pem" in
  let log_path = Filename.concat dir "server.log" in
  let log_fd =
    Unix.openfile log_path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
      0o644
  in
  let server_pid =
    Unix.create_process "python3"
      [| "python3"; Filename.concat dir "server.py";
         string_of_int port; cert; key |]
      Unix.stdin log_fd log_fd
  in
  Unix.close log_fd;
  Unix.sleepf 0.7;
  let env =
    Array.of_list
      (("SQREQUEST_CA_FILE=" ^ cert)
       :: (if psk then [] else [ "SQREQUEST_PSK=0" ])
       @ Array.to_list (Unix.environment ()))
  in
  let in_r, in_w = Unix.pipe () in
  let out_r, out_w = Unix.pipe () in
  List.iter Unix.set_close_on_exec [ in_r; in_w; out_r; out_w ];
  let host_pid =
    Unix.create_process_env bin [| bin |] env in_r out_w Unix.stderr
  in
  Unix.close in_r;
  Unix.close out_w;
  let ic = Unix.in_channel_of_descr out_r in
  let oc = Unix.out_channel_of_descr in_w in
  let request id =
    Printf.fprintf oc
      "{\"id\":%d,\"url\":\"https://localhost:%d/\",\"method\":\"GET\",\
       \"headers\":{},\"body_len\":0}\n"
      id port;
    flush oc;
    let body = Buffer.create 64 in
    let rec loop () =
      let line = input_line ic in
      (* frame types by substring; chunk payload follows raw *)
      let has sub =
        let n = String.length line and m = String.length sub in
        let rec go i =
          i + m <= n && (String.sub line i m = sub || go (i + 1))
        in
        go 0
      in
      if has "\"type\":\"chunk\"" then begin
        let len =
          let key = "\"len\":" in
          let i =
            let rec find i =
              if String.sub line i (String.length key) = key then i
              else find (i + 1)
            in
            find 0
          in
          int_of_string
            (String.sub line (i + String.length key)
               (String.length line - i - String.length key - 1))
        in
        let buf = Bytes.create len in
        really_input ic buf 0 len;
        Buffer.add_bytes body buf;
        loop ()
      end
      else if has "\"type\":\"end\"" then Buffer.contents body
      else if has "\"type\":\"error\"" then
        failwith ("tls1: sqrequest error frame: " ^ line)
      else loop ()
    in
    loop ()
  in
  let bodies = List.map request [ 1; 2; 3 ] in
  close_out oc;
  close_in ic;
  ignore (Unix.waitpid [] host_pid);
  Unix.sleepf 0.3;
  (try Unix.kill server_pid Sys.sigterm with _ -> ());
  ignore (Unix.waitpid [] server_pid);
  let ic = open_in log_path in
  let lines = ref [] in
  (try
     while true do
       lines := input_line ic :: !lines
     done
   with End_of_file -> ());
  close_in ic;
  (bodies, List.rev !lines)

let () =
  match sqrequest_bin () with
  | None -> print_endline "test_tls1 skipped (no sqrequest binary)"
  | Some bin ->
      if not (have "python3" && have "openssl") then
        print_endline "test_tls1 skipped (no python3/openssl)"
      else begin
        ignore (Unix.alarm 60);
        let dir = Filename.temp_file "tls1-" "" in
        Unix.unlink dir;
        Unix.mkdir dir 0o755;
        write_file (Filename.concat dir "server.py") server_py;
        let rc =
          Sys.command
            (Printf.sprintf
               "openssl req -x509 -newkey rsa:2048 -keyout %s/key.pem \
                -out %s/cert.pem -days 1 -nodes -subj /CN=localhost \
                -addext subjectAltName=DNS:localhost >/dev/null 2>&1"
               dir dir)
        in
        check "certgen" (rc = 0);
        let bodies, log =
          run_scenario ~dir ~bin ~port:(free_port ()) ~psk:true
        in
        check "bodies" (bodies = [ "hello-psk"; "hello-psk"; "hello-psk" ]);
        let reused =
          List.filter
            (fun l ->
               String.length l >= 7 && String.sub l 0 7 = "reused=")
            log
        in
        check
          ("resume pattern: " ^ String.concat "," log)
          (reused = [ "reused=False"; "reused=True"; "reused=True" ]);
        let bodies, log =
          run_scenario ~dir ~bin ~port:(free_port ()) ~psk:false
        in
        check "psk0 bodies"
          (bodies = [ "hello-psk"; "hello-psk"; "hello-psk" ]);
        let reused =
          List.filter
            (fun l ->
               String.length l >= 7 && String.sub l 0 7 = "reused=")
            log
        in
        check
          ("psk0 pattern: " ^ String.concat "," log)
          (reused = [ "reused=False"; "reused=False"; "reused=False" ]);
        print_endline "test_tls1 ok"
      end
