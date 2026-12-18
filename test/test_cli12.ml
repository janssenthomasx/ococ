open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_contains name hay needle =
  let hn = String.length hay and nn = String.length needle in
  let rec go i = i + nn <= hn && (String.sub hay i nn = needle || go (i + 1)) in
  assert_true name (go 0)

(* masked client frame *)
let client_frame payload =
  let len = String.length payload in
  let mask = "\x01\x02\x03\x04" in
  let header =
    if len < 126 then
      String.init 2 (fun i ->
          if i = 0 then '\x81' else Char.chr (0x80 lor len))
    else
      String.init 4 (fun i ->
          match i with
          | 0 -> '\x81'
          | 1 -> Char.chr (0x80 lor 126)
          | 2 -> Char.chr (len lsr 8)
          | _ -> Char.chr (len land 0xff))
  in
  header ^ mask
  ^ String.init len (fun i ->
        Char.chr (Char.code payload.[i] lxor Char.code mask.[i mod 4]))

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go offset =
    if offset < Bytes.length bytes then
      go (offset + Unix.write fd bytes offset (Bytes.length bytes - offset))
  in
  go 0

type conn = { fd : Unix.file_descr; mutable pending : string }

let connect port =
  let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.connect fd (Unix.ADDR_INET (Unix.inet_addr_loopback, port));
  write_all fd
    "GET / HTTP/1.1\r\nhost: localhost\r\nHost: 127.0.0.1\r\nUpgrade: websocket\r\n\
     Connection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\
     Sec-WebSocket-Version: 13\r\n\r\n";
  let buf = Buffer.create 1024 in
  let chunk = Bytes.create 4096 in
  let rec read_headers () =
    let text = Buffer.contents buf in
    let rec find i =
      if i + 4 > String.length text then None
      else if String.sub text i 4 = "\r\n\r\n" then Some i
      else find (i + 1)
    in
    match find 0 with
    | Some i ->
        assert_contains "upgrade 101" (String.sub text 0 i) "101";
        {
          fd;
          pending =
            String.sub text (i + 4) (String.length text - i - 4);
        }
    | None ->
        let n = Unix.read fd chunk 0 (Bytes.length chunk) in
        assert_true "handshake read" (n > 0);
        Buffer.add_subbytes buf chunk 0 n;
        read_headers ()
  in
  read_headers ()

let recv_text conn =
  let chunk = Bytes.create 65536 in
  let rec frame () =
    let data = conn.pending in
    if String.length data < 2 then fill ()
    else
      let len0 = Char.code data.[1] land 0x7f in
      let header, len =
        if len0 < 126 then (2, len0)
        else if len0 = 126 then
          if String.length data < 4 then (-1, 0)
          else
            (4, (Char.code data.[2] lsl 8) lor Char.code data.[3])
        else (-1, 0)
      in
      if header < 0 || String.length data < header + len then fill ()
      else begin
        conn.pending <-
          String.sub data (header + len)
            (String.length data - header - len);
        String.sub data header len
      end
  and fill () =
    let n = Unix.read conn.fd chunk 0 (Bytes.length chunk) in
    assert_true "frame read" (n > 0);
    conn.pending <- conn.pending ^ Bytes.sub_string chunk 0 n;
    frame ()
  in
  frame ()

let rpc conn id method_ params =
  write_all conn.fd
    (client_frame
       (Json.to_string
          (Json.Object
             [
               ("jsonrpc", Json.String "2.0");
               ("id", Json.Number (string_of_int id));
               ("method", Json.String method_);
               ("params", params);
             ])));
  recv_text conn

let () =
  let provider =
    Simulated_provider.start ~endpoint:"ws://127.0.0.1:0" ~version:"2.5.1"
  in
  let port =
    let url = Simulated_provider.url provider in
    int_of_string
      (String.sub url 15 (String.length url - 15))
  in
  let conn = connect port in
  (* handshake role mismatch verbatim *)
  let bad =
    rpc conn 1 "simulation.handshake"
      (Json.Object
         [
           ( "client",
             Json.Object
               [ ("name", Json.String "driver"); ("version", Json.String "1") ] );
           ("expectedRole", Json.String "ui");
           ("offeredVersions", Json.Array [ Json.Number "1" ]);
           ("requiredCapabilities", Json.Array []);
           ("optionalCapabilities", Json.Array []);
         ])
  in
  assert_contains "role mismatch" bad
    "Expected simulation endpoint role ui, received backend";
  let hello =
    rpc conn 2 "simulation.handshake"
      (Json.Object
         [
           ( "client",
             Json.Object
               [ ("name", Json.String "driver"); ("version", Json.String "1") ] );
           ("expectedRole", Json.String "backend");
           ("offeredVersions", Json.Array [ Json.Number "1" ]);
           ( "requiredCapabilities",
             Json.Array [ Json.String "llm.attach"; Json.String "nope" ] );
           ("optionalCapabilities", Json.Array []);
         ])
  in
  assert_contains "missing capability" hello
    "Simulation endpoint is missing required capabilities: nope";
  let hello =
    rpc conn 3 "simulation.handshake"
      (Json.Object
         [
           ( "client",
             Json.Object
               [ ("name", Json.String "driver"); ("version", Json.String "1") ] );
           ("expectedRole", Json.String "backend");
           ("offeredVersions", Json.Array [ Json.Number "1" ]);
           ("requiredCapabilities", Json.Array [ Json.String "llm.attach" ]);
           ("optionalCapabilities", Json.Array []);
         ])
  in
  assert_contains "handshake ok" hello "\"protocolVersion\":1";
  assert_contains "handshake role" hello "\"role\":\"backend\"";
  let attached = rpc conn 4 "llm.attach" (Json.Object []) in
  assert_contains "attached" attached "\"attached\":true";
  (* provider stream driven by chunk/finish *)
  let result = ref "" in
  let stream_thread =
    Thread.create
      (fun () ->
        match
          Simulated_provider.stream_openai provider
            ~url:Simulated_provider.openai_url
            ~body_text:"{\"model\":\"sim\",\"messages\":[]}"
            ~on_chunk:(fun chunk -> result := !result ^ chunk)
        with
        | Ok () -> ()
        | Error message -> result := "ERROR:" ^ message)
      ()
  in
  let request = recv_text conn in
  assert_contains "llm.request" request "\"method\":\"llm.request\"";
  assert_contains "inv id" request "\"id\":\"inv_1\"";
  let pending = rpc conn 5 "llm.pending" (Json.Object []) in
  assert_contains "pending" pending "inv_1";
  let _ =
    rpc conn 6 "llm.chunk"
      (Json.Object
         [
           ("id", Json.String "inv_1");
           ( "items",
             Json.Array
               [
                 Json.Object
                   [ ("type", Json.String "reasoningDelta"); ("text", Json.String "think") ];
                 Json.Object
                   [ ("type", Json.String "textDelta"); ("text", Json.String "hello") ];
                 Json.Object
                   [
                     ("type", Json.String "toolCall");
                     ("index", Json.Number "0");
                     ("id", Json.String "call_1");
                     ("name", Json.String "read");
                     ("input", Json.Object [ ("path", Json.String "a.txt") ]);
                   ];
               ] );
         ])
  in
  let _ =
    rpc conn 7 "llm.finish"
      (Json.Object
         [ ("id", Json.String "inv_1"); ("reason", Json.String "tool-calls") ])
  in
  Thread.join stream_thread;
  assert_contains "reasoning sse" !result "reasoning_content";
  assert_contains "text sse" !result "hello";
  assert_contains "tool sse" !result "tool_calls";
  assert_contains "finish wire" !result "\"finish_reason\":\"tool_calls\"";
  assert_contains "done" !result "data: [DONE]";
  (* unknown invocation *)
  let missing =
    rpc conn 8 "llm.chunk"
      (Json.Object
         [ ("id", Json.String "inv_99"); ("items", Json.Array []) ])
  in
  assert_contains "not found" missing
    "Simulated provider invocation not found or already finished: inv_99";
  (* disconnect *)
  let result2 = ref "" in
  let t2 =
    Thread.create
      (fun () ->
        match
          Simulated_provider.stream provider ~url:"https://x" ~body:Json.Null
            ~on_chunk:(fun _ -> ())
        with
        | Ok () -> result2 := "ok"
        | Error message -> result2 := message)
      ()
  in
  let request2 = recv_text conn in
  assert_contains "inv2" request2 "inv_2";
  let _ =
    rpc conn 9 "llm.disconnect"
      (Json.Object [ ("id", Json.String "inv_2") ])
  in
  Thread.join t2;
  assert_true "disconnected"
    (!result2 = "Simulated model provider disconnected");
  (* invalid openai body *)
  (match
     Simulated_provider.stream_openai provider
       ~url:Simulated_provider.openai_url ~body_text:"not json"
       ~on_chunk:(fun _ -> ())
   with
  | Error message ->
      assert_true "invalid body"
        (message = "Simulation received an invalid OpenAI request body")
  | Ok () -> failwith "invalid body accepted");
  (* tool attach + invoke + update/finish *)
  let bad_tool =
    rpc conn 10 "tool.attach"
      (Json.Object
         [
           ( "tools",
             Json.Array
               [
                 Json.Object
                   [
                     ("name", Json.String "9bad");
                     ("description", Json.String "x");
                     ("inputSchema", Json.Object []);
                   ];
               ] );
         ])
  in
  assert_contains "tool name validation" bad_tool
    "simulated tool names must be provider-safe";
  let attached =
    rpc conn 11 "tool.attach"
      (Json.Object
         [
           ( "tools",
             Json.Array
               [
                 Json.Object
                   [
                     ("name", Json.String "echo");
                     ("description", Json.String "echo");
                     ("inputSchema", Json.Object []);
                     ( "options",
                       Json.Object [ ("namespace", Json.String "sim.tools") ] );
                   ];
               ] );
         ])
  in
  assert_contains "tool attached" attached "\"attached\":true";
  assert_true "registrations"
    (List.length (Simulated_provider.registrations provider) = 1);
  let progress = ref [] in
  let tool_result = ref None in
  let t3 =
    Thread.create
      (fun () ->
        tool_result :=
          Some
            (Simulated_provider.invoke_tool provider ~name:"sim_tools_echo"
               ~input:(Json.Object [ ("text", Json.String "hi") ])
               ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_1"
               ~call_id:"call_9"
               ~progress:(fun update -> progress := update :: !progress) ()))
      ()
  in
  let invocation = recv_text conn in
  assert_contains "tool.invocation" invocation "\"method\":\"tool.invocation\"";
  assert_contains "tool id" invocation "\"id\":\"tool_1\"";
  assert_contains "tool context" invocation "\"sessionID\":\"ses_1\"";
  let _ =
    rpc conn 12 "tool.update"
      (Json.Object
         [
           ("id", Json.String "tool_1");
           ("sequence", Json.Number "1");
           ("update", Json.Object []);
         ])
  in
  let seq_error =
    rpc conn 13 "tool.update"
      (Json.Object
         [
           ("id", Json.String "tool_1");
           ("sequence", Json.Number "5");
           ("update", Json.Object []);
         ])
  in
  (* sequence 1 was rejected (expected 0), so 5 reports expected 0 *)
  assert_contains "sequence expected" seq_error
    "Expected simulated tool update sequence 0, received 5";
  let _ =
    rpc conn 14 "tool.update"
      (Json.Object
         [
           ("id", Json.String "tool_1");
           ("sequence", Json.Number "0");
           ("update", Json.Object [ ("status", Json.String "working") ]);
         ])
  in
  let _ =
    rpc conn 15 "tool.finish"
      (Json.Object
         [
           ("id", Json.String "tool_1");
           ( "output",
             Json.Object
               [
                 ("structured", Json.Object [ ("echo", Json.String "hi") ]);
                 ( "content",
                   Json.Array
                     [
                       Json.Object
                         [ ("type", Json.String "text"); ("text", Json.String "hi") ];
                     ] );
               ] );
         ])
  in
  Thread.join t3;
  assert_true "progress delivered" (List.length !progress = 1);
  (match !tool_result with
  | Some (Ok (structured, content)) ->
      assert_contains "structured" (Json.to_string structured) "hi";
      assert_true "content" (List.length content = 1)
  | _ -> failwith "tool result");
  (* idempotent settle replay *)
  let replay =
    rpc conn 16 "tool.finish"
      (Json.Object
         [
           ("id", Json.String "tool_1");
           ( "output",
             Json.Object
               [
                 ("structured", Json.Object [ ("echo", Json.String "hi") ]);
                 ( "content",
                   Json.Array
                     [
                       Json.Object
                         [ ("type", Json.String "text"); ("text", Json.String "hi") ];
                     ] );
               ] );
         ])
  in
  assert_contains "settle replay ok" replay "\"ok\":true";
  Simulated_provider.stop provider;
  (* FFF native scoring approximation ordering *)
  let score q p =
    match Fs_search.fff_score q p with
    | Some value -> value
    | None -> failwith ("no score " ^ q ^ " " ^ p)
  in
  assert_true "exact stem highest"
    (score "main" "src/main.ml" > score "main" "src/main_test.ml");
  assert_true "prefix over substring"
    (score "main" "src/main_test.ml" > score "main" "src/domain.ml");
  assert_true "boundary over scattered"
    (score "fb" "src/foo_bar.ml" > score "fb" "src/fab.ml");
  assert_true "camel boundary"
    (score "fb" "src/FooBar.ml" > score "fb" "src/fab.ml");
  assert_true "consecutive over gap"
    (score "main" "src/main.ml" > score "main" "src/m_a_i_n.ml");
  assert_true "shallow over deep"
    (score "main" "main.ml" > score "main" "a/b/c/main.ml");
  assert_true "loose below full"
    (score "main" "src/main.ml" > score "main" ".gitignore");
  assert_true "loose still matches"
    (Fs_search.fff_score "main" ".gitignore" <> None);
  assert_true "unrelated none" (Fs_search.fff_score "zzzz" "src/main.ml" = None);
  (* optimal alignment: later consecutive run beats early scatter *)
  assert_true "optimal alignment"
    (score "abc" "axbxc/abc.ml" > score "abc" "axbxc.ml");
  print_endline "test_cli12 ok"
