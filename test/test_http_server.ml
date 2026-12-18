open Ocaml_opencode_lib

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let handler _request route params =
  match route.Protocol.operation with
  | "server.info" ->
      Some
        (Http_server.json_response
           (Json.Object [ ("healthy", Json.Bool true) ]))
  | "session.get" ->
      Some
        (Http_server.json_response
           (Json.Object
              [
                ( "id",
                  Json.String
                    (Option.value (List.assoc_opt "sessionID" params)
                       ~default:"") );
              ]))
  | _ -> None

let request port raw =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  Http_server.write_all fd raw;
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = Unix.read fd chunk 0 (Bytes.length chunk) in
    if n > 0 then begin
      Buffer.add_subbytes buf chunk 0 n;
      loop ()
    end
  in
  loop ();
  Unix.close fd;
  Buffer.contents buf

let () =
  (* Auth semantics from middleware/authorization.ts *)
  let req =
    match
      Http_server.parse_request "GET /api/info HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\r\n"
    with
    | Ok r -> r
    | Error e -> failwith e
  in
  let denied = Http_server.handle ~password:"secret" ~handler req in
  assert (denied.Http_server.status = 401);
  assert (contains denied.body "\"_tag\":\"UnauthorizedError\"");
  assert (contains denied.body "Authentication required");
  assert (List.mem_assoc "www-authenticate" denied.headers);
  let authed_req =
    match
      Http_server.parse_request
        "GET /api/info?auth_token=b3BlbmNvZGU6c2VjcmV0 HTTP/1.1\r\nhost: localhost\r\nHost: x\r\n\r\n"
    with
    | Ok r -> r
    | Error e -> failwith e
  in
  let allowed = Http_server.handle ~password:"secret" ~handler authed_req in
  assert (allowed.status = 200);
  (* Loopback server *)
  let server = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket server in
  assert (port > 0);
  match Unix.fork () with
  | 0 ->
      Http_server.serve_n ~handler server 4;
      exit 0
  | pid ->
      let info =
        request port "GET /api/info HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"
      in
      assert (contains info "HTTP/1.1 200 OK");
      assert (contains info "\"healthy\":true");
      let missing =
        request port "GET /api/nope HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"
      in
      assert (contains missing "HTTP/1.1 404 Not Found");
      let wrong_method =
        request port
          "DELETE /api/info HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
      in
      assert (contains wrong_method "HTTP/1.1 404 Not Found");
      let event =
        request port "GET /api/event HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n"
      in
      assert (contains event "content-type: text/event-stream");
      assert (contains event "cache-control: no-cache, no-transform");
      assert (contains event "data: {");
      assert (contains event "\"type\":\"server.connected\"");
      let _, status = Unix.waitpid [] pid in
      assert (status = Unix.WEXITED 0);
      Unix.close server;
      print_endline "test_http_server ok"
