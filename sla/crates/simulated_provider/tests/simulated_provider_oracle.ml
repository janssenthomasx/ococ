(* Differential oracle for the simulated_provider SLA draft.
   Links the real lib/json.ml, lib/project_id.ml,
   lib/websocket.ml, lib/drive_manifest.ml and
   lib/simulated_provider.ml. Stateful scenarios drive the real
   server state with socketpair clients (type client is fully
   exported; no .mli), real stream/invoke_tool threads, and a
   real serve_client thread over a socketpair. Canonical lines:
   label|esc(payload). The ephemeral port in urls is normalized
   to PORT. Oversize send_text (>64MiB) is not exercised. *)

module SP = Simulated_provider

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let line label payload = Printf.printf "%s|%s\n%!" label (esc payload)
let jline label json = line label (Json.to_string json)

let norm_url url =
  let prefix = "ws://127.0.0.1:" in
  if
    String.length url > String.length prefix
    && String.sub url 0 (String.length prefix) = prefix
  then prefix ^ "PORT"
  else url

let parse s =
  match Json.parse s with Ok v -> v | Error e -> failwith e.Json.message

let attempt f =
  try "ok:" ^ f () with Failure msg -> "err:" ^ msg

(* ---- socketpair frame IO (server frames are unmasked) ---- *)

let read_exact fd n timeout =
  let buf = Bytes.create n in
  let rec go off =
    if off = n then Some (Bytes.to_string buf)
    else
      match Unix.select [ fd ] [] [] timeout with
      | [], _, _ -> None
      | _ ->
          let got = Unix.read fd buf off (n - off) in
          if got = 0 then None else go (off + got)
  in
  go 0

(* One server frame: (opcode, payload, raw bytes). *)
let read_frame fd =
  match read_exact fd 2 2.0 with
  | None -> None
  | Some header ->
      let b0 = Char.code header.[0] and b1 = Char.code header.[1] in
      let short = b1 land 0x7f in
      let ext_len, len =
        if short < 126 then (0, short)
        else if short = 126 then (2, -1)
        else (8, -1)
      in
      let ext =
        if ext_len = 0 then Some "" else read_exact fd ext_len 2.0
      in
      (match ext with
       | None -> None
       | Some ext ->
           let len =
             if len >= 0 then len
             else
               let acc = ref 0 in
               String.iter
                 (fun c -> acc := (!acc lsl 8) lor Char.code c)
                 ext;
               !acc
           in
           (match read_exact fd len 2.0 with
            | None -> None
            | Some payload ->
                Some (b0 land 0x0f, payload, header ^ ext ^ payload)))

let frame_line label fd =
  match read_frame fd with
  | None -> line label "none"
  | Some (opcode, payload, _raw) ->
      line label (Printf.sprintf "op%d:%s" opcode payload)

let no_frame_line label fd =
  match Unix.select [ fd ] [] [] 0.05 with
  | [], _, _ -> line label "none"
  | _ -> frame_line label fd

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec go off =
    if off < Bytes.length bytes then
      go (off + Unix.write fd bytes off (Bytes.length bytes - off))
  in
  go 0

(* Masked client frame, as serve_client's parser requires. *)
let client_frame ?(fin = true) opcode payload =
  let mask = "\x11\x22\x33\x44" in
  let len = String.length payload in
  let buf = Buffer.create (len + 14) in
  Buffer.add_char buf (Char.chr ((if fin then 0x80 else 0) lor opcode));
  if len < 126 then Buffer.add_char buf (Char.chr (0x80 lor len))
  else if len <= 0xffff then begin
    Buffer.add_char buf (Char.chr (0x80 lor 126));
    Buffer.add_char buf (Char.chr (len lsr 8));
    Buffer.add_char buf (Char.chr (len land 0xff))
  end
  else begin
    Buffer.add_char buf (Char.chr (0x80 lor 127));
    for i = 7 downto 0 do
      Buffer.add_char buf (Char.chr ((len lsr (8 * i)) land 0xff))
    done
  end;
  Buffer.add_string buf mask;
  String.iteri
    (fun i c ->
      Buffer.add_char buf
        (Char.chr (Char.code c lxor Char.code mask.[i mod 4])))
    payload;
  Buffer.contents buf

let make_client () =
  let server_fd, peer_fd = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let client : SP.client =
    { fd = server_fd; send_mutex = Mutex.create (); closed = false }
  in
  (client, peer_fd)

let handle_line label t client method_ params_text =
  line label
    (attempt (fun () ->
         Json.to_string (SP.handle t client method_ (parse params_text))))

let () =
  (* ---- pure surface ---- *)
  line "capabilities" (String.concat "," SP.capabilities);
  line "openai_url" SP.openai_url;
  line "max_outbound" (string_of_int SP.max_outbound_bytes);
  List.iter
    (fun name ->
      line
        ("provider_safe:" ^ esc name)
        (string_of_bool (SP.provider_safe name)))
    [
      "a";
      "A-1_x";
      "";
      "1a";
      "-a";
      String.make 64 'a';
      String.make 65 'a';
      "a.b";
      "a b";
      "_a";
    ];
  List.iter
    (fun text ->
      line ("exposed:" ^ esc text) (SP.exposed_tool_name (parse text)))
    [
      {|{"name":"echo"}|};
      {|{"name":"echo","options":{"namespace":"a.b.c"}}|};
      {|{"options":{"namespace":"a"}}|};
      {|{"name":"echo","options":{}}|};
      {|{"name":"echo","options":"x"}|};
    ];
  List.iter
    (fun text ->
      line
        ("validate:" ^ esc text)
        (attempt (fun () ->
             SP.validate_tools
               (match parse text with Json.Array items -> items | _ -> []);
             "valid")))
    [
      {|[{"name":"echo"},{"name":"tool","options":{"namespace":"a.b"}}]|};
      {|[{"name":"1bad"}]|};
      {|[{"options":{}}]|};
      {|[{"name":"echo","options":{"namespace":"a.1b"}}]|};
      {|[{"name":"echo","options":{"namespace":"a..b"}}]|};
      {|[{"name":"execute","options":{"codemode":false}}]|};
      {|[{"name":"execute","options":{"codemode":true}}]|};
      {|[{"name":"execute"}]|};
      {|[{"name":"execute","options":{"namespace":"ns","codemode":false}}]|};
      {|[{"name":"echo"},{"name":"echo"}]|};
      {|[{"name":"b","options":{"namespace":"a"}},{"name":"a_b"}]|};
    ];
  List.iter
    (fun text -> line ("fingerprint:" ^ esc text) (SP.fingerprint (parse text)))
    [
      {|{"b":1,"a":{"d":[3,{"z":1,"y":2}],"c":null}}|};
      {|[{"b":1,"a":2},{"a":1}]|};
      {|"plain"|};
      {|{"a":1,"A":2,"a0":3}|};
    ];
  List.iter
    (fun text ->
      jline ("chunk:" ^ esc text) (SP.chunk_of (parse text)))
    [
      {|{"type":"textDelta","text":"hi"}|};
      {|{"type":"textDelta"}|};
      {|{"type":"reasoningDelta","text":"think"}|};
      {|{"type":"toolInputStart","index":2,"id":"call_1","name":"echo"}|};
      {|{"type":"toolInputStart"}|};
      {|{"type":"toolInputDelta","index":1,"text":"{\"x\""}|};
      {|{"type":"toolCall","index":0,"id":"call_2","name":"echo","input":{"x":1}}|};
      {|{"type":"toolCall","name":"echo"}|};
      {|{"type":"raw","chunk":{"custom":true}}|};
      {|{"type":"raw"}|};
      {|{"type":"mystery","v":1}|};
      {|{"v":2}|};
    ];
  List.iter
    (fun reason -> line ("finish_wire:" ^ reason) (SP.finish_wire reason))
    [ "tool-calls"; "content-filter"; "stop"; "length"; "other" ];
  line "frame" (SP.frame (parse {|{"a":1}|}));
  List.iter
    (fun endpoint ->
      line
        ("endpoint:" ^ esc endpoint)
        (attempt (fun () -> string_of_int (SP.parse_endpoint endpoint))))
    [
      "ws://127.0.0.1:40950";
      "ws://127.0.0.1:0/path";
      "ws://127.0.0.1:";
      "ws://127.0.0.1:abc";
      "ws://localhost:1234";
      "ws://127.0.0.1:12x";
      "";
    ];
  let headers =
    [
      "GET / HTTP/1.1";
      "Host: 127.0.0.1";
      "Sec-WebSocket-Key:  abc123  ";
      "x-custom:value:with:colons";
      "no-colon-line";
    ]
  in
  List.iter
    (fun name ->
      line
        ("header:" ^ name)
        (match SP.header_value headers name with
         | Some v -> "some:" ^ v
         | None -> "none"))
    [ "sec-websocket-key"; "SEC-WEBSOCKET-KEY"; "x-custom"; "missing" ];
  (* ensure_started manifest error (current still None) *)
  Unix.putenv "OPENCODE_DRIVE" "";
  line "ensure_error"
    (attempt (fun () -> norm_url (SP.url (SP.ensure_started ()))));
  line "current_none"
    (match SP.current_opt () with None -> "none" | Some _ -> "some");
  (* ---- stateful server ---- *)
  let t = SP.start ~endpoint:"ws://127.0.0.1:0" ~version:"9.9.9-test" in
  line "start_url" (norm_url (SP.url t));
  let client1, peer1 = make_client () in
  let client2, peer2 = make_client () in
  let client3, peer3 = make_client () in
  let closed_client, closed_peer = make_client () in
  closed_client.SP.closed <- true;
  (* handshake *)
  handle_line "handshake_ok" t client1 "simulation.handshake"
    {|{"expectedRole":"backend","offeredVersions":[1],"requiredCapabilities":["llm.attach","tool.finish"]}|};
  handle_line "handshake_role" t client1 "simulation.handshake"
    {|{"expectedRole":"frontend","offeredVersions":[1]}|};
  handle_line "handshake_no_role" t client1 "simulation.handshake"
    {|{"offeredVersions":[1]}|};
  handle_line "handshake_version" t client1 "simulation.handshake"
    {|{"expectedRole":"backend","offeredVersions":[2]}|};
  handle_line "handshake_caps" t client1 "simulation.handshake"
    {|{"expectedRole":"backend","offeredVersions":[1],"requiredCapabilities":["llm.attach","nope","also.nope",42]}|};
  (* dispatch framing *)
  SP.dispatch t client1
    {|{"jsonrpc":"2.0","id":1,"method":"llm.pending","params":{}}|};
  frame_line "dispatch_pending" peer1;
  SP.dispatch t client1
    {|{"jsonrpc":"2.0","id":"x","method":"bogus.method","params":{}}|};
  frame_line "dispatch_unknown" peer1;
  SP.dispatch t client1 {|{"jsonrpc":"2.0","method":"llm.pending"}|};
  no_frame_line "dispatch_no_id" peer1;
  SP.dispatch t client1 "{bad json";
  frame_line "dispatch_bad_json" peer1;
  line "dispatch_closed"
    (attempt (fun () ->
         SP.dispatch t closed_client
           {|{"jsonrpc":"2.0","id":7,"method":"llm.pending","params":{}}|};
         "sent"));
  (* llm attach + stream *)
  handle_line "llm_attach" t client1 "llm.attach" "{}";
  let chunks = ref [] in
  let stream_result = ref "" in
  let stream_thread =
    Thread.create
      (fun () ->
        stream_result :=
          match
            SP.stream t ~url:SP.openai_url
              ~body:(parse {|{"model":"sim","messages":[]}|})
              ~on_chunk:(fun text -> chunks := !chunks @ [ text ])
          with
          | Ok () -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "stream_notify" peer1;
  handle_line "llm_pending_one" t client2 "llm.pending" "{}";
  handle_line "llm_chunk" t client1 "llm.chunk"
    {|{"id":"inv_1","items":[{"type":"textDelta","text":"hi"},{"type":"toolCall","index":0,"id":"call_1","name":"echo","input":{"x":1}}]}|};
  handle_line "llm_finish_bad_reason" t client1 "llm.finish"
    {|{"id":"inv_1","reason":"bogus"}|};
  handle_line "llm_finish" t client1 "llm.finish"
    {|{"id":"inv_1","reason":"tool-calls"}|};
  Thread.join stream_thread;
  List.iteri
    (fun i text -> line (Printf.sprintf "stream_chunk_%d" i) text)
    !chunks;
  line "stream_result" !stream_result;
  handle_line "llm_pending_empty" t client2 "llm.pending" "{}";
  handle_line "llm_chunk_unknown" t client1 "llm.chunk"
    {|{"id":"inv_99","items":[]}|};
  (* stream disconnect *)
  chunks := [];
  let stream_thread2 =
    Thread.create
      (fun () ->
        stream_result :=
          match
            SP.stream t ~url:"https://example.invalid/v1"
              ~body:(parse {|{"model":"sim2"}|})
              ~on_chunk:(fun text -> chunks := !chunks @ [ text ])
          with
          | Ok () -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "stream2_notify" peer1;
  handle_line "llm_disconnect" t client1 "llm.disconnect" {|{"id":"inv_2"}|};
  Thread.join stream_thread2;
  line "stream2_chunks" (string_of_int (List.length !chunks));
  line "stream2_result" !stream_result;
  (* stream_openai invalid body, then valid *)
  line "stream_openai_bad"
    (match
       SP.stream_openai t ~url:SP.openai_url ~body_text:"{nope"
         ~on_chunk:(fun _ -> ())
     with
     | Ok () -> "ok"
     | Error msg -> "err:" ^ msg);
  chunks := [];
  let stream_thread3 =
    Thread.create
      (fun () ->
        stream_result :=
          match
            SP.stream_openai t ~url:SP.openai_url
              ~body_text:{|{"model":"sim3"}|}
              ~on_chunk:(fun text -> chunks := !chunks @ [ text ])
          with
          | Ok () -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "stream3_notify" peer1;
  handle_line "llm_finish_stop" t client1 "llm.finish"
    {|{"id":"inv_3","reason":"stop"}|};
  Thread.join stream_thread3;
  List.iteri
    (fun i text -> line (Printf.sprintf "stream3_chunk_%d" i) text)
    !chunks;
  line "stream3_result" !stream_result;
  (* closed attach *)
  handle_line "llm_attach_closed" t closed_client "llm.attach" "{}";
  (* ---- tools ---- *)
  let tools_text =
    {|{"tools":[{"name":"echo"},{"name":"tool","options":{"namespace":"a.b"}}]}|}
  in
  handle_line "tool_attach" t client2 "tool.attach" tools_text;
  let generation, registrations = SP.registrations_snapshot t in
  line "generation_1" (string_of_int generation);
  jline "registrations_1" (Json.Array registrations);
  handle_line "tool_attach_bad" t client2 "tool.attach"
    {|{"tools":[{"name":"1bad"}]}|};
  jline "registrations_kept" (Json.Array (SP.registrations t));
  let progress = ref [] in
  let invoke_result = ref "" in
  let invoke_thread =
    Thread.create
      (fun () ->
        invoke_result :=
          match
            SP.invoke_tool t ~name:"a_b_tool" ~input:(parse {|{"q":"hi"}|})
              ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_1"
              ~call_id:"call_9"
              ~progress:(fun update ->
                progress := !progress @ [ Json.to_string update ])
              ~generation:(Some generation) ()
          with
          | Ok (structured, content) ->
              "ok:" ^ Json.to_string structured ^ ":"
              ^ Json.to_string (Json.Array content)
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "tool_notify" peer2;
  handle_line "tool_update_0" t client2 "tool.update"
    {|{"id":"tool_1","sequence":0,"update":{"pct":10}}|};
  handle_line "tool_update_0_dup" t client2 "tool.update"
    {|{"id":"tool_1","sequence":0,"update":{"pct":10}}|};
  handle_line "tool_update_0_diff" t client2 "tool.update"
    {|{"id":"tool_1","sequence":0,"update":{"pct":11}}|};
  handle_line "tool_update_skip" t client2 "tool.update"
    {|{"id":"tool_1","sequence":2,"update":{"pct":20}}|};
  handle_line "tool_update_1" t client2 "tool.update"
    {|{"id":"tool_1","sequence":1,"update":{"pct":50}}|};
  List.iteri
    (fun i text -> line (Printf.sprintf "progress_%d" i) text)
    !progress;
  handle_line "tool_update_wrong_client" t client1 "tool.update"
    {|{"id":"tool_1","sequence":2,"update":{}}|};
  let finish_text =
    {|{"id":"tool_1","output":{"structured":{"answer":42},"content":[{"type":"text","text":"done"},{"type":"file","mime":"image/png","data":"aGk=","name":"pic.png"},{"type":"file","mime":"text/plain","data":"eA=="}]}}|}
  in
  handle_line "tool_finish" t client2 "tool.finish" finish_text;
  Thread.join invoke_thread;
  line "invoke_result" !invoke_result;
  handle_line "tool_finish_dup" t client2 "tool.finish" finish_text;
  handle_line "tool_finish_diff" t client2 "tool.finish"
    {|{"id":"tool_1","output":{"structured":{"answer":43}}}|};
  (* fail path *)
  let invoke_thread2 =
    Thread.create
      (fun () ->
        invoke_result :=
          match
            SP.invoke_tool t ~name:"echo" ~input:(parse {|{}|})
              ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_2"
              ~call_id:"call_10" ~progress:(fun _ -> ()) ()
          with
          | Ok _ -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "tool2_notify" peer2;
  handle_line "tool_fail" t client2 "tool.fail"
    {|{"id":"tool_2","message":"boom"}|};
  Thread.join invoke_thread2;
  line "invoke2_result" !invoke_result;
  (* cancel path *)
  let invoke_thread3 =
    Thread.create
      (fun () ->
        invoke_result :=
          match
            SP.invoke_tool t ~name:"echo" ~input:(parse {|{}|})
              ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_3"
              ~call_id:"call_11" ~progress:(fun _ -> ()) ()
          with
          | Ok _ -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "tool3_notify" peer2;
  SP.cancel_tool t "tool_3";
  frame_line "tool_cancel_notify" peer2;
  Thread.join invoke_thread3;
  line "invoke3_result" !invoke_result;
  SP.cancel_tool t "tool_99";
  no_frame_line "cancel_unknown" peer2;
  (* stale generation *)
  line "invoke_stale_generation"
    (attempt (fun () ->
         match
           SP.invoke_tool t ~name:"echo" ~input:(parse {|{}|})
             ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_4"
             ~call_id:"call_12" ~progress:(fun _ -> ())
             ~generation:(Some (generation + 5)) ()
         with
         | Ok _ -> "ok"
         | Error msg -> "err:" ^ msg));
  (* reconnect rules with a pending invocation *)
  let invoke_thread4 =
    Thread.create
      (fun () ->
        invoke_result :=
          match
            SP.invoke_tool t ~name:"echo" ~input:(parse {|{"n":4}|})
              ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_5"
              ~call_id:"call_13" ~progress:(fun _ -> ()) ()
          with
          | Ok (structured, _) -> "ok:" ^ Json.to_string structured
          | Error msg -> "err:" ^ msg)
      ()
  in
  frame_line "tool4_notify" peer2;
  handle_line "tool_attach_other" t client3 "tool.attach" tools_text;
  (* simulate client2 disconnect cleanup for tool controller:
     serve_client cleanup clears it; here detach by closing flag
     is not enough, so settle via client2 then re-attach. *)
  handle_line "tool4_finish" t client2 "tool.finish"
    {|{"id":"tool_4","output":{"structured":{"n":4}}}|};
  Thread.join invoke_thread4;
  line "invoke4_result" !invoke_result;
  handle_line "tool_attach_closed" t closed_client "tool.attach"
    {|{"tools":[{"name":"1bad"}]}|};
  handle_line "tool_attach_closed_valid" t closed_client "tool.attach"
    tools_text;
  (* reconnect: serve_client cleanup clears the controllers
     (exercised over the socket below); here the cleanup state
     transition is applied directly so the pending invocation
     survives into the reconnect. *)
  t.SP.tool_controller <- None;
  client2.SP.closed <- true;
  let invoke_thread5 =
    Thread.create
      (fun () ->
        invoke_result :=
          match
            SP.invoke_tool t ~name:"echo" ~input:(parse {|{"n":5}|})
              ~session_id:"ses_1" ~agent:"build" ~message_id:"msg_6"
              ~call_id:"call_14" ~progress:(fun _ -> ()) ()
          with
          | Ok (structured, _) -> "ok:" ^ Json.to_string structured
          | Error msg -> "err:" ^ msg)
      ()
  in
  Thread.delay 0.05;
  handle_line "tool_reconnect_replace" t client3 "tool.attach"
    {|{"tools":[{"name":"other"}]}|};
  handle_line "tool_reconnect_same" t client3 "tool.attach" tools_text;
  frame_line "tool_replay_notify" peer3;
  let generation2, _ = SP.registrations_snapshot t in
  line "generation_2" (string_of_int generation2);
  handle_line "tool5_finish" t client3 "tool.finish"
    {|{"id":"tool_5","output":{"structured":{"n":5}}}|};
  Thread.join invoke_thread5;
  line "invoke5_result" !invoke_result;
  t.SP.controller <- None;
  client1.SP.closed <- true;
  chunks := [];
  let stream_thread4 =
    Thread.create
      (fun () ->
        stream_result :=
          match
            SP.stream t ~url:SP.openai_url ~body:(parse {|{"model":"sim4"}|})
              ~on_chunk:(fun text -> chunks := !chunks @ [ text ])
          with
          | Ok () -> "ok"
          | Error msg -> "err:" ^ msg)
      ()
  in
  Thread.delay 0.05;
  handle_line "llm_reattach" t client3 "llm.attach" "{}";
  frame_line "llm_replay_notify" peer3;
  handle_line "llm_finish_replay" t client3 "llm.finish"
    {|{"id":"inv_4","reason":"length"}|};
  Thread.join stream_thread4;
  List.iteri
    (fun i text -> line (Printf.sprintf "stream4_chunk_%d" i) text)
    !chunks;
  line "stream4_result" !stream_result;
  (* ---- serve_client over socketpair ---- *)
  let serve_fd, serve_peer = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let serve_thread = Thread.create (SP.serve_client t) serve_fd in
  write_all serve_peer "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\n";
  no_frame_line "serve_partial_headers" serve_peer;
  write_all serve_peer "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n";
  let handshake_response =
    let buf = Buffer.create 256 in
    let rec go () =
      let text = Buffer.contents buf in
      let n = String.length text in
      if n >= 4 && String.sub text (n - 4) 4 = "\r\n\r\n" then text
      else
        match read_exact serve_peer 1 2.0 with
        | None -> text
        | Some byte ->
            Buffer.add_string buf byte;
            go ()
    in
    go ()
  in
  line "serve_handshake" handshake_response;
  write_all serve_peer (client_frame 9 "pingdata");
  (match read_frame serve_peer with
   | None -> line "serve_pong" "none"
   | Some (_, _, raw) -> line "serve_pong" raw);
  write_all serve_peer
    (client_frame 1
       {|{"jsonrpc":"2.0","id":3,"method":"llm.pending","params":{}}|});
  frame_line "serve_dispatch" serve_peer;
  write_all serve_peer
    (client_frame ~fin:false 1 {|{"jsonrpc":"2.0","id":4,"method":"llm.pen|});
  no_frame_line "serve_fragment_wait" serve_peer;
  write_all serve_peer (client_frame 0 {|ding","params":{}}|});
  frame_line "serve_fragment_done" serve_peer;
  write_all serve_peer (client_frame 10 "pongdata");
  write_all serve_peer (client_frame 9 "x");
  (match read_frame serve_peer with
   | None -> line "serve_after_pong" "none"
   | Some (_, _, raw) -> line "serve_after_pong" raw);
  write_all serve_peer (client_frame 8 "\x03\xe8");
  line "serve_close_eof"
    (match read_exact serve_peer 1 2.0 with None -> "eof" | Some _ -> "data");
  Thread.join serve_thread;
  (* protocol error: unmasked frame *)
  let serve_fd2, serve_peer2 =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let serve_thread2 = Thread.create (SP.serve_client t) serve_fd2 in
  write_all serve_peer2
    "GET / HTTP/1.1\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n";
  let _ =
    let buf = Buffer.create 256 in
    let rec go () =
      let text = Buffer.contents buf in
      let n = String.length text in
      if n >= 4 && String.sub text (n - 4) 4 = "\r\n\r\n" then text
      else
        match read_exact serve_peer2 1 2.0 with
        | None -> text
        | Some byte ->
            Buffer.add_string buf byte;
            go ()
    in
    go ()
  in
  write_all serve_peer2 "\x81\x02hi";
  (match read_frame serve_peer2 with
   | None -> line "serve_protocol_error" "none"
   | Some (_, _, raw) -> line "serve_protocol_error" raw);
  line "serve_protocol_eof"
    (match read_exact serve_peer2 1 2.0 with None -> "eof" | Some _ -> "data");
  Thread.join serve_thread2;
  (* missing key *)
  let serve_fd3, serve_peer3 =
    Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0
  in
  let serve_thread3 = Thread.create (SP.serve_client t) serve_fd3 in
  write_all serve_peer3 "GET / HTTP/1.1\r\nHost: x\r\n\r\n";
  line "serve_missing_key"
    (match read_exact serve_peer3 1 2.0 with None -> "eof" | Some _ -> "data");
  Thread.join serve_thread3;
  (* stop + ensure_started success via manifest *)
  SP.stop t;
  line "stopped_url" (norm_url (SP.url t));
  let dir =
    Printf.sprintf "/tmp/sp-oracle-manifest-%d" (Unix.getpid ())
  in
  (try Unix.mkdir dir 0o755 with Unix.Unix_error _ -> ());
  let oc = open_out (Filename.concat dir "oracle1.json") in
  output_string oc
    {|{"endpoints":{"ui":"ws://127.0.0.1:0","backend":"ws://127.0.0.1:0"}}|};
  close_out oc;
  Unix.putenv "OPENCODE_DRIVE" "oracle1";
  Unix.putenv "DRIVE_REGISTRY_DIR" dir;
  let ensured = SP.ensure_started ~version:"9.9.9-test" () in
  line "ensure_url" (norm_url (SP.url ensured));
  line "ensure_again_url"
    (norm_url (SP.url (SP.ensure_started ~version:"other" ())));
  line "current_some"
    (match SP.current_opt () with
     | None -> "none"
     | Some current -> norm_url (SP.url current));
  SP.stop ensured;
  ignore closed_peer
