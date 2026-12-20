let line label value = Printf.printf "%s=%s\n%!" label value

let parse_line label input =
  match Json.parse input with
  | Ok value -> line label (Json.to_string value)
  | Error error ->
      line label
        (Printf.sprintf "%s@%d:%d:%d" error.Json.message error.Json.line
           error.Json.column error.Json.offset)

let harness : Drive_ui.harness =
  {
    Drive_ui.capture = (fun () -> Json.Object [ ("cap", Json.Number "1") ]);
    state = (fun () -> Json.Object [ ("st", Json.Bool true) ]);
    snapshot = (fun () -> Json.Array [ Json.Number "1"; Json.Number "2" ]);
    matches = (fun text -> text = "hello");
    execute =
      (fun method_ params ->
        match method_ with
        | "ui.type" -> Ok (Json.Object [ ("typed", Json.Bool true) ])
        | "ui.press" -> Error "press failed"
        | _ -> Ok params);
  }

let server =
  Drive_ui.start ~endpoint:"ws://127.0.0.1:0" ~version:"9.9" harness

let dispatch_line label input =
  let sent = ref [] in
  Drive_ui.dispatch server (fun text -> sent := text :: !sent) input;
  let sent = List.rev !sent in
  line label (string_of_int (List.length sent) ^ "|" ^ String.concat ";;" sent)

let endpoint_line label endpoint =
  match Drive_ui.parse_endpoint endpoint with
  | port -> line label (string_of_int port)
  | exception Failure message -> line label ("err:" ^ message)

let header_line label headers name =
  match Drive_ui.header_value headers name with
  | Some value -> line label ("[" ^ value ^ "]")
  | None -> line label "none"

let client_frame ?(fin = true) opcode payload =
  let out = Buffer.create 64 in
  Buffer.add_char out (Char.chr ((if fin then 128 else 0) lor opcode));
  let len = String.length payload in
  if len < 126 then Buffer.add_char out (Char.chr (128 + len))
  else begin
    Buffer.add_char out (Char.chr 254);
    Buffer.add_char out (Char.chr (len lsr 8));
    Buffer.add_char out (Char.chr (len land 255))
  end;
  Buffer.add_char out '\x01';
  Buffer.add_char out '\x02';
  Buffer.add_char out '\x03';
  Buffer.add_char out '\x04';
  String.iteri
    (fun i c -> Buffer.add_char out (Char.chr (Char.code c lxor ((i mod 4) + 1))))
    payload;
  Buffer.contents out

let unmasked_frame payload =
  let out = Buffer.create 16 in
  Buffer.add_char out (Char.chr 129);
  Buffer.add_char out (Char.chr (String.length payload));
  Buffer.add_string out payload;
  Buffer.contents out

let escape_stream s =
  let out = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      match c with
      | '\r' -> Buffer.add_string out "\\r"
      | '\n' -> Buffer.add_string out "\\n"
      | c when c >= ' ' && c < '\x7f' -> Buffer.add_char out c
      | c -> Printf.bprintf out "\\x%02x" (Char.code c))
    s;
  Buffer.contents out

let hs_headers key =
  "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nUpgrade: websocket\r\n\
   Sec-WebSocket-Key: " ^ key ^ "\r\n\r\n"

let serve_line label actions =
  let client_fd, server_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let server_thread =
    Thread.create
      (fun () ->
        (try Drive_ui.serve_client server server_fd with _ -> ());
        (try Unix.close server_fd with _ -> ()))
      ()
  in
  List.iter
    (fun action ->
      match action with
      | `Write text ->
          ignore (Unix.write client_fd (Bytes.of_string text) 0 (String.length text))
      | `Shutdown -> Unix.shutdown client_fd Unix.SHUTDOWN_SEND)
    actions;
  let received = Buffer.create 256 in
  let buf = Bytes.create 4096 in
  let closed = ref false in
  let deadline = Unix.gettimeofday () +. 10.0 in
  while (not !closed) && Unix.gettimeofday () < deadline do
    let ready, _, _ = Unix.select [ client_fd ] [] [] 0.5 in
    if ready <> [] then begin
      match Unix.read client_fd buf 0 (Bytes.length buf) with
      | 0 -> closed := true
      | n -> Buffer.add_subbytes received buf 0 n
      | exception Unix.Unix_error _ -> closed := true
    end
  done;
  (try Unix.close client_fd with _ -> ());
  ignore (Thread.join server_thread);
  line label (escape_stream (Buffer.contents received) ^ "|closed")

let () =
  parse_line "p01" "{}";
  parse_line "p02" "[]";
  parse_line "p03" "null";
  parse_line "p04" "true";
  parse_line "p05" "false";
  parse_line "p06" "123";
  parse_line "p07" "-1.5e+10";
  parse_line "p08" "\"hi\"";
  parse_line "p09" "{\"a\":1,\"b\":[true,null]}";
  parse_line "p10" "  { \"a\" : 1 }  ";
  parse_line "p11" "{\"a\":1,}";
  parse_line "p12" "[1,2,]";
  parse_line "p13" "// comment\n42";
  parse_line "p14" "/* c */ 42";
  parse_line "p15" "/* unterminated";
  parse_line "p16" "\xef\xbb\xbf{}";
  parse_line "p17" "{\"a\":1,\"a\":2}";
  parse_line "p18" "{\"a\":1,\"b\":2,\"a\":3}";
  parse_line "p19" "\"a\\nb\"";
  parse_line "p20" "\"\\u0041\\u00e9\"";
  parse_line "p21" "\"\\ud83d\\ude00\"";
  parse_line "p22" "\"\\ud800\"";
  parse_line "p23" "\"\\udc00\"";
  parse_line "p24" "\"\\ud800x\"";
  parse_line "p25" "\"\\ud800\\u0041\"";
  parse_line "p26" "\"\\x\"";
  parse_line "p27" "\"\\u00g1\"";
  parse_line "p28" "\"\\u041\"";
  parse_line "p29" "\"abc";
  parse_line "p30" "\"a\x01b\"";
  parse_line "p31" "01";
  parse_line "p32" "1.";
  parse_line "p33" "1e";
  parse_line "p34" "1e+";
  parse_line "p35" "-";
  parse_line "p36" "-x";
  parse_line "p37" "+1";
  parse_line "p38" ".5";
  parse_line "p39" "tru";
  parse_line "p40" "nulL";
  parse_line "p41" "{";
  parse_line "p42" "{\"a\"}";
  parse_line "p43" "{\"a\":1";
  parse_line "p44" "[1";
  parse_line "p45" "[1 2]";
  parse_line "p46" "{a:1}";
  parse_line "p47" "";
  parse_line "p48" "   ";
  parse_line "p49" "42 43";
  parse_line "p50" "[1,2";
  parse_line "p51" "\"\\ud83d\\ude00x\"";
  parse_line "p52" (String.make 513 '[' ^ String.make 513 ']');
  parse_line "p53" (String.make 512 '[' ^ String.make 512 ']');
  parse_line "p54" "{\"a\":/*c*/1}";
  parse_line "p55" "[1//x\n,2]";
  parse_line "p56" "\"a/b\"";
  parse_line "p57" "\"\\/\"";
  parse_line "p58" "0.5";
  parse_line "p59" "-0";
  parse_line "p60" "1E5";
  parse_line "p61" "{\"\":0}";
  parse_line "p62" "[[[[1]]]]";
  parse_line "p63" "{\"a\":{\"b\":{\"c\":[]}}}";
  parse_line "p64" "\"\\b\\f\\r\\t\"";
  parse_line "p65" "\"\\u0001\"";
  line "t01" (Json.to_string (Json.Object [ ("k\"y", Json.String "v\\al\n") ]));
  line "t02"
    (Json.to_string
       (Json.Object
          [
            ("arr", Json.Array [ Json.Number "1.50e+03"; Json.Bool false; Json.Null ]);
            ("empty_obj", Json.Object []);
            ("empty_arr", Json.Array []);
          ]));
  line "t03" (Json.to_string (Json.String "a\x01\x1f\x7f\x08\x0cb"));
  dispatch_line "d01"
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[1],\"requiredCapabilities\":[\"ui.type\",\"ui.state\"]}}";
  dispatch_line "d02"
    "{\"id\":2,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"core\",\"offeredVersions\":[1]}}";
  dispatch_line "d03"
    "{\"id\":3,\"method\":\"simulation.handshake\",\"params\":{\"offeredVersions\":[1]}}";
  dispatch_line "d04"
    "{\"id\":4,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":5,\"offeredVersions\":[1]}}";
  dispatch_line "d05"
    "{\"id\":5,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[2]}}";
  dispatch_line "d06"
    "{\"id\":6,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\"}}";
  dispatch_line "d07"
    "{\"id\":7,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[\"1\"]}}";
  dispatch_line "d08"
    "{\"id\":8,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[1],\"requiredCapabilities\":[\"ui.type\",\"ui.nope\",\"ui.alsono\"]}}";
  dispatch_line "d09"
    "{\"id\":9,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[1],\"requiredCapabilities\":[1,\"ui.nope\",null]}}";
  dispatch_line "d10" "{\"id\":\"abc\",\"method\":\"ui.capture\"}";
  dispatch_line "d11" "{\"method\":\"ui.state\"}";
  dispatch_line "d12" "{\"id\":null,\"method\":\"ui.snapshot\"}";
  dispatch_line "d13" "{\"id\":13,\"method\":\"ui.matches\",\"params\":{\"text\":\"hello\"}}";
  dispatch_line "d14" "{\"id\":14,\"method\":\"ui.matches\",\"params\":{\"text\":\"bye\"}}";
  dispatch_line "d15" "{\"id\":15,\"method\":\"ui.matches\",\"params\":{}}";
  dispatch_line "d16" "{\"id\":16,\"method\":\"ui.matches\",\"params\":{\"text\":\"unknown\"}}";
  dispatch_line "d17" "{\"id\":17,\"method\":\"ui.recording.finish\"}";
  dispatch_line "d18" "{\"id\":18,\"method\":\"ui.type\",\"params\":{\"text\":\"x\"}}";
  dispatch_line "d19" "{\"id\":19,\"method\":\"ui.press\",\"params\":{}}";
  dispatch_line "d20" "{\"id\":20,\"method\":\"ui.enter\",\"params\":{\"k\":1}}";
  dispatch_line "d21" "{\"id\":21,\"method\":\"ui.click.semantic\",\"params\":{}}";
  dispatch_line "d22" "{\"id\":22,\"method\":\"foo.bar\"}";
  dispatch_line "d23" "{\"id\":23}";
  dispatch_line "d24" "{\"id\":24,\"method\":5}";
  dispatch_line "d25" "{oops";
  dispatch_line "d26" "not json";
  dispatch_line "d27" "";
  dispatch_line "d28" "{\"id\":28,\"method\":\"ui.capture\"}";
  dispatch_line "d29" "{\"id\":29,\"method\":\"simulation.handshake\"}";
  dispatch_line "d30" "{\"id\":0,\"method\":\"ui.state\"}";
  dispatch_line "d31" "[1,2]";
  dispatch_line "d32" "\"x\"";
  dispatch_line "d33" "{\"id\":33,\"method\":\"ui.arrow\",\"params\":[1]}";
  dispatch_line "d34" "{\"id\":1,\"id\":2,\"method\":\"ui.state\"}";
  dispatch_line "d35"
    "{\"id\":35,\"method\":\"simulation.handshake\",\"params\":{\"expectedRole\":\"ui\",\"offeredVersions\":[2,1]}}";
  dispatch_line "d36" "{\"id\":36,\"method\":\"ui.resize\",\"params\":{}}";
  endpoint_line "e01" "ws://127.0.0.1:8080";
  endpoint_line "e02" "ws://127.0.0.1:0";
  endpoint_line "e03" "ws://127.0.0.1:8080/path";
  endpoint_line "e04" "ws://127.0.0.1:";
  endpoint_line "e05" "ws://127.0.0.1";
  endpoint_line "e06" "http://127.0.0.1:80";
  endpoint_line "e07" "ws://127.0.0.1:abc";
  endpoint_line "e08" "ws://127.0.0.1:1_0";
  endpoint_line "e09" "ws://127.0.0.1:0x10";
  endpoint_line "e10" "ws://127.0.0.1:0x_10";
  endpoint_line "e11" "ws://127.0.0.1:+5";
  endpoint_line "e12" "ws://127.0.0.1:-5";
  endpoint_line "e13" "ws://127.0.0.1: 5";
  endpoint_line "e14" "ws://127.0.0.1:5 ";
  endpoint_line "e15" "ws://127.0.0.1:0b101";
  endpoint_line "e16" "ws://127.0.0.1:0o17";
  endpoint_line "e17" "ws://127.0.0.1:4611686018427387903";
  endpoint_line "e18" "ws://127.0.0.1:4611686018427387904";
  endpoint_line "e19" "ws://127.0.0.1:-4611686018427387904";
  endpoint_line "e20" "ws://127.0.0.1:99999999999999999999999";
  endpoint_line "e21" "ws://127.0.0.1:10_";
  endpoint_line "e22" "ws://127.0.0.1:_10";
  endpoint_line "e23" "ws://127.0.0.1:08";
  endpoint_line "e24" "ws://127.0.0.1:0x";
  endpoint_line "e25" "ws://127.0.0.1:/";
  let headers =
    [
      "GET / HTTP/1.1";
      "Host: x";
      "Sec-WebSocket-Key: abc123";
      "sec-websocket-key: second";
      "X-Empty:";
      "  Sec-WebSocket-Key  :  spaced  ";
    ]
  in
  header_line "h01" headers "sec-websocket-key";
  header_line "h02" headers "host";
  header_line "h03" headers "x-empty";
  header_line "h04" headers "nope";
  header_line "h05" [ "Key:value:with:colons" ] "key";
  header_line "h06" [ "\x0bKey: v" ] "key";
  header_line "h07" [ "Key :\x0cv\x0c" ] "key";
  header_line "h08" [ "NoColon"; "A: b" ] "a";
  serve_line "v01"
    [
      `Write (hs_headers "dGhlIHNhbXBsZSBub25jZQ==");
      `Write (client_frame 1 "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ui.capture\"}");
      `Write (client_frame 8 "");
    ];
  let headers_text = hs_headers "abc" in
  serve_line "v02"
    [
      `Write (String.sub headers_text 0 20);
      `Write
        (String.sub headers_text 20 (String.length headers_text - 20)
        ^ client_frame 1 "{\"id\":2,\"method\":\"ui.state\"}");
      `Shutdown;
    ];
  serve_line "v03" [ `Write "GET / HTTP/1.1\r\nHost: x\r\n\r\n"; `Shutdown ];
  serve_line "v04" [ `Write "GET / HTTP/1.1\r\nSec-WebSocket-Key: abc\r\n"; `Shutdown ];
  serve_line "v05"
    [ `Write (hs_headers "abc"); `Write (client_frame 9 "hi"); `Write (client_frame 8 "") ];
  serve_line "v06"
    [
      `Write (hs_headers "abc");
      `Write (client_frame ~fin:false 1 "{\"id\":6,");
      `Write (client_frame 0 "\"method\":\"ui.state\"}");
      `Shutdown;
    ];
  serve_line "v07"
    [ `Write (hs_headers "abc"); `Write (unmasked_frame "hello"); `Shutdown ];
  serve_line "v08"
    [
      `Write (hs_headers "abc");
      `Write (client_frame 2 "{\"id\":8,\"method\":\"ui.snapshot\"}");
      `Shutdown;
    ];
  serve_line "v09"
    [
      `Write (hs_headers "abc");
      `Write (client_frame 10 "pongdata");
      `Write (client_frame 1 "{\"id\":9,\"method\":\"ui.state\"}");
      `Shutdown;
    ];
  serve_line "v10"
    [
      `Write (hs_headers "abc");
      `Write
        (client_frame 1 "{\"id\":10,\"method\":\"ui.capture\"}"
        ^ client_frame 1 "{\"id\":11,\"method\":\"ui.state\"}");
      `Shutdown;
    ];
  let frame = client_frame 1 "{\"id\":12,\"method\":\"ui.capture\"}" in
  serve_line "v11"
    [
      `Write (hs_headers "abc");
      `Write (String.sub frame 0 5);
      `Write (String.sub frame 5 (String.length frame - 5));
      `Shutdown;
    ];
  serve_line "v12" [ `Write (String.make 70000 'a'); `Shutdown ];
  serve_line "v13"
    [ `Write "GET / HTTP/1.1\r\nSEC-WEBSOCKET-KEY: xyz\r\n\r\n"; `Write (client_frame 8 "") ];
  serve_line "v14"
    [ `Write (hs_headers "abc"); `Write (client_frame 1 "oops"); `Shutdown ];
  serve_line "v15" [ `Write (hs_headers "abc"); `Write (client_frame 0 "x"); `Shutdown ];
  serve_line "v16"
    [
      `Write (hs_headers "abc");
      `Write (client_frame 3 "zz");
      `Write (client_frame 1 "{\"id\":16,\"method\":\"ui.state\"}");
      `Shutdown;
    ];
  let payload =
    "{\"id\":17,\"method\":\"ui.enter\",\"params\":{\"pad\":\"" ^ String.make 180 'x'
    ^ "\"}}"
  in
  serve_line "v17" [ `Write (hs_headers "abc"); `Write (client_frame 1 payload); `Shutdown ];
  (match Drive_ui.start ~endpoint:"ws://127.0.0.1:0" ~version:"9.9" harness with
   | srv ->
       let prefix_ok =
         String.length srv.Drive_ui.url >= 15
         && String.sub srv.Drive_ui.url 0 15 = "ws://127.0.0.1:"
       in
       line "start1"
         (Printf.sprintf "ok|url_prefix=%b|stopped=%b" prefix_ok srv.Drive_ui.stopped);
       Drive_ui.stop srv
   | exception Failure message -> line "start1" ("err:" ^ message));
  (match Drive_ui.start ~endpoint:"http://x" ~version:"9.9" harness with
   | _ -> line "start2" "ok"
   | exception Failure message -> line "start2" ("err:" ^ message));
  (match Drive_ui.start ~endpoint:"ws://127.0.0.1:abc" ~version:"9.9" harness with
   | _ -> line "start3" "ok"
   | exception Failure message -> line "start3" ("err:" ^ message));
  (let server1 = Drive_ui.start ~endpoint:"ws://127.0.0.1:0" ~version:"9.9" harness in
   let port =
     int_of_string (String.sub server1.Drive_ui.url 15 (String.length server1.Drive_ui.url - 15))
   in
   (match
      Drive_ui.start ~endpoint:(Printf.sprintf "ws://127.0.0.1:%d" port) ~version:"9.9" harness
    with
    | server2 ->
        line "start4" "ok";
        Drive_ui.stop server2
    | exception _ -> line "start4" "error");
   Drive_ui.stop server1);
  (let srv = Drive_ui.start ~endpoint:"ws://127.0.0.1:0" ~version:"9.9" harness in
   let port =
     int_of_string (String.sub srv.Drive_ui.url 15 (String.length srv.Drive_ui.url - 15))
   in
   let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
   Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
   let request = hs_headers "abc" ^ client_frame 8 "" in
   ignore (Unix.write fd (Bytes.of_string request) 0 (String.length request));
   let buf = Bytes.create 1024 in
   let ready, _, _ = Unix.select [ fd ] [] [] 5.0 in
   let served =
     ready <> []
     &&
     let n = Unix.read fd buf 0 (Bytes.length buf) in
     n > 0
   in
   line "accept" (if served then "serve" else "delay");
   Unix.close fd;
   Drive_ui.stop srv;
   line "accept_delay" "delay";
   Thread.delay 0.2;
   let fd2 = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
   (match Unix.connect fd2 (Unix.ADDR_INET (Unix.inet_addr_loopback, port)) with
    | () ->
        let ready2, _, _ = Unix.select [ fd2 ] [] [] 1.0 in
        let open_ =
          ready2 <> []
          &&
          let n = Unix.read fd2 buf 0 (Bytes.length buf) in
          n > 0
        in
        line "after_stop" (if open_ then "open" else "closed");
        Unix.close fd2
    | exception _ -> line "after_stop" "closed"));
  Drive_ui.stop server
