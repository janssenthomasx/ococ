open Ocaml_opencode_lib

module T = Provider_transport

let check name condition =
  if not condition then failwith ("provider_transport: " ^ name)

(* Mock provider: one forked loopback server, path selects scenario.
   The last request head+body is written to a file for assertions. *)
let start_server capture_path =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen sock 8;
  let port =
    match Unix.getsockname sock with
    | Unix.ADDR_INET (_, port) -> port
    | _ -> failwith "getsockname"
  in
  match Unix.fork () with
  | 0 ->
      let respond fd text =
        let rec go pos =
          if pos < String.length text then
            go (pos + Unix.write_substring fd text pos (String.length text - pos))
        in
        go 0
      in
      let read_request fd =
        let buf = Buffer.create 1024 in
        let chunk = Bytes.create 4096 in
        let rec go () =
          let text = Buffer.contents buf in
          let header_end =
            let rec find i =
              if i + 4 <= String.length text && String.sub text i 4 = "\r\n\r\n"
              then Some (i + 4)
              else if i < String.length text then find (i + 1)
              else None
            in
            find 0
          in
          match header_end with
          | Some body_start ->
              let head = String.sub text 0 body_start in
              let length =
                String.split_on_char '\n' head
                |> List.find_map (fun line ->
                       let line = String.lowercase_ascii (String.trim line) in
                       if
                         String.length line > 15
                         && String.sub line 0 15 = "content-length:"
                       then
                         int_of_string_opt
                           (String.trim
                              (String.sub line 15 (String.length line - 15)))
                       else None)
                |> Option.value ~default:0
              in
              if String.length text - body_start >= length then text
              else begin
                let n = Unix.read fd chunk 0 (Bytes.length chunk) in
                if n = 0 then text
                else begin
                  Buffer.add_subbytes buf chunk 0 n;
                  go ()
                end
              end
          | None ->
              let n = Unix.read fd chunk 0 (Bytes.length chunk) in
              if n = 0 then Buffer.contents buf
              else begin
                Buffer.add_subbytes buf chunk 0 n;
                go ()
              end
        in
        go ()
      in
      (try
         while true do
           let fd, _ = Unix.accept sock in
           (try
              let request = read_request fd in
              let oc = open_out capture_path in
              output_string oc request;
              close_out oc;
              if Provider_openai.contains_ci request "POST /sse" then begin
                respond fd
                  "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n";
                respond fd "data: {\"choices\":[{\"delta\":{\"content\":\"Hel";
                Unix.sleepf 0.05;
                respond fd
                  "lo\"},\"finish_reason\":\"stop\"}]}\n\ndata: [DONE]\n\n"
              end
              else if Provider_openai.contains_ci request "POST /anthropic"
              then
                respond fd
                  ("HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n"
                   ^ "event: message_start\n"
                   ^ "data: {\"type\":\"message_start\",\"message\":{\"usage\":{\"input_tokens\":3,\"output_tokens\":0}}}\n\n"
                   ^ "event: content_block_start\n"
                   ^ "data: {\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}\n\n"
                   ^ "event: content_block_delta\n"
                   ^ "data: {\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"hi\"}}\n\n"
                   ^ "event: content_block_stop\n"
                   ^ "data: {\"type\":\"content_block_stop\",\"index\":0}\n\n"
                   ^ "event: message_delta\n"
                   ^ "data: {\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"end_turn\"},\"usage\":{\"output_tokens\":2}}\n\n"
                   ^ "event: message_stop\n"
                   ^ "data: {\"type\":\"message_stop\"}\n\n")
              else if Provider_openai.contains_ci request "POST /rate" then
                respond fd
                  ("HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n"
                   ^ "retry-after-ms: 1234\r\n\r\n"
                   ^ "{\"error\":{\"message\":\"slow down\",\"code\":\"rate_limit_exceeded\"}}")
              else if Provider_openai.contains_ci request "POST /proxy-free"
              then
                (* curl -i through a CONNECT proxy prints the proxy
                   answer first, then the origin response. *)
                respond fd
                  ("HTTP/1.1 200 Connection established\r\n\r\n"
                   ^ "HTTP/1.1 429 Too Many Requests\r\n"
                   ^ "content-type: application/json\r\n\r\n"
                   ^ "{\"type\":\"error\",\"error\":{\"type\":\"FreeUsageLimitError\",\"message\":\"Free usage limit reached.\"}}")
              else if Provider_openai.contains_ci request "POST /proxy-sse"
              then
                respond fd
                  ("HTTP/1.1 200 Connection established\r\n\r\n"
                   ^ "HTTP/1.1 200 OK\r\n"
                   ^ "content-type: text/event-stream\r\n\r\n"
                   ^ "data: {\"n\":7}\n\n")
              else if Provider_openai.contains_ci request "POST /json-error"
              then
                respond fd
                  ("HTTP/1.1 200 OK\r\n"
                   ^ "content-type: application/json\r\n\r\n"
                   ^ "{\"type\":\"error\",\"error\":{\"type\":\"FreeUsageLimitError\",\"message\":\"Free usage limit reached.\"}}")
              else if Provider_openai.contains_ci request "POST /redir-target"
              then
                respond fd
                  ("HTTP/1.1 200 OK\r\n"
                   ^ "content-type: text/event-stream\r\n\r\n"
                   ^ "data: {\"n\":9}\n\n")
              else if Provider_openai.contains_ci request "POST /redir" then
                (* This server closes every connection after responding,
                   so framed responses must say so: a 307 with
                   content-length and no connection: close invites the
                   client to reuse the socket for the redirect target,
                   and closing with that request unread in the receive
                   buffer resets the connection (ECONNRESET) instead of
                   following the redirect on a fresh one. *)
                respond fd
                  ("HTTP/1.1 307 Temporary Redirect\r\n"
                   ^ "location: /redir-target\r\n"
                   ^ "connection: close\r\n"
                   ^ "content-length: 0\r\n\r\n")
              else if Provider_openai.contains_ci request "POST /slow-headers"
              then begin
                Unix.sleepf 0.6;
                respond fd
                  "HTTP/1.1 200 OK\r\nconnection: close\r\ncontent-length: 0\r\n\r\n"
              end
              else if Provider_openai.contains_ci request "POST /slow-chunk"
              then begin
                respond fd
                  "HTTP/1.1 200 OK\r\ncontent-type: text/event-stream\r\n\r\n";
                respond fd "data: {\"n\":1}\n\n";
                Unix.sleepf 0.6;
                respond fd "data: {\"n\":2}\n\n"
              end
              else
                respond fd
                  "HTTP/1.1 404 Not Found\r\nconnection: close\r\ncontent-length: 0\r\n\r\n"
            with _ -> ());
           (try Unix.close fd with _ -> ())
         done
       with _ -> ());
      exit 0
  | pid ->
      Unix.close sock;
      (pid, port)

let read_file path =
  let ic = open_in path in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  text

let () =
  (* defaults and timeout validation *)
  check "headers default" (T.default_timeouts.headers_ms = Some 300_000);
  check "chunk default" (T.default_timeouts.chunk_ms = Some 900_000);
  check "total unbounded" (T.default_timeouts.total_ms = None);
  check "zero total unbounded" ((T.timeouts_of_total 0).total_ms = None);
  (match
     T.send_stream
       (T.make_request ~url:"http://127.0.0.1:1/" ~body:"{}"
          ~timeouts:{ T.default_timeouts with headers_ms = Some (-1) } ())
       ~on_chunk:(fun _ -> ())
   with
   | Error e ->
       check "invalid timeout message"
         (e.message = "http.timeout is not a valid timeout")
   | Ok _ -> failwith "invalid timeout accepted");
  (* missing / placeholder credential *)
  (match
     T.request_headers
       (T.make_request ~url:"https://example.invalid" ~body:"{}"
          ~auth:(T.openai_auth "") ())
   with
   | Error e ->
       check "missing credential"
         (e.message = "Missing auth credential: apiKey" && e.problem = "auth")
   | Ok _ -> failwith "empty key accepted");
  (* auth header shapes *)
  (match
     T.request_headers
       (T.make_request ~url:"https://example.invalid" ~body:"{}"
          ~headers:[ ("Content-Type", "text/plain") ]
          ~auth:(T.anthropic_auth "secret") ())
   with
   | Ok headers ->
       check "x-api-key"
         (T.header_value "x-api-key" headers = Some "secret");
       check "content-type wins"
         (T.header_value "content-type" headers = Some "application/json")
   | Error e -> failwith e.message);
  (* retry-after parsing *)
  check "retry-after-ms"
    (T.retry_after_ms [ ("retry-after-ms", "2500") ] = Some 2500);
  check "retry-after seconds"
    (T.retry_after_ms [ ("retry-after", "2") ] = Some 2000);
  check "retry-after date"
    (match
       T.retry_after_ms ~now:0.
         [ ("retry-after", "Wed, 01 Jan 2025 00:00:10 GMT") ]
     with
     | Some ms -> ms > 1_700_000_000_000
     | None -> false);
  (* retry delay schedule *)
  let rate =
    T.make_error ~message:"slow" ~problem:"rate-limit"
      ~retry_after_ms:20_000 ~retryable:true ()
  in
  check "retry-after raises gap" (T.retry_delay_ms ~attempt:1 rate = Some 20_000);
  let internal =
    T.make_error ~message:"boom" ~problem:"internal" ~retryable:true ()
  in
  check "backoff 2s" (T.retry_delay_ms ~attempt:1 internal = Some 2000);
  check "backoff 4s" (T.retry_delay_ms ~attempt:2 internal = Some 4000);
  check "backoff cap" (T.retry_delay_ms ~attempt:5 internal = Some 10_000);
  check "retry bound" (T.retry_delay_ms ~attempt:11 internal = None);
  let capture = Filename.temp_file "transport-capture-" ".txt" in
  let pid, port = start_server capture in
  let url path = Printf.sprintf "http://127.0.0.1:%d%s" port path in
  Fun.protect
    ~finally:(fun () ->
      (try Unix.kill pid Sys.sigkill with _ -> ());
      (try ignore (Unix.waitpid [] pid) with _ -> ());
      (try Unix.unlink capture with _ -> ()))
    (fun () ->
      (* OpenAI SSE end to end, split chunk reassembled by framing *)
      let events = ref [] in
      (match
         T.stream_openai
           (T.make_request ~url:(url "/sse") ~body:"{\"model\":\"m\"}"
              ~auth:(T.openai_auth "test-key") ())
           ~on_event:(fun e -> events := e :: !events)
       with
       | Ok info -> check "sse status" (info.status = 200)
       | Error e -> failwith ("sse: " ^ e.message));
      check "sse events"
        (List.map Turn.event_type (List.rev !events)
         = [ "text-start"; "text-delta"; "text-end"; "finish" ]);
      let captured = read_file capture in
      check "bearer sent"
        (Provider_openai.contains_ci captured
           "authorization: Bearer test-key");
      check "json content-type"
        (Provider_openai.contains_ci captured
           "content-type: application/json");
      check "body sent"
        (Provider_openai.contains_ci captured "{\"model\":\"m\"}");
      (* Anthropic SSE end to end *)
      let events = ref [] in
      (match
         T.stream_anthropic
           (T.make_request ~url:(url "/anthropic") ~body:"{}"
              ~headers:Provider_anthropic.headers
              ~auth:(T.anthropic_auth "ant-key") ())
           ~on_event:(fun e -> events := e :: !events)
       with
       | Ok _ -> ()
       | Error e -> failwith ("anthropic: " ^ e.message));
      check "anthropic events"
        (List.map Turn.event_type (List.rev !events)
         = [ "text-start"; "text-delta"; "text-end"; "finish" ]);
      check "x-api-key sent"
        (Provider_openai.contains_ci (read_file capture) "x-api-key: ant-key");
      (* 429 classification + retry-after *)
      (match
         T.collect_sse
           (T.make_request ~url:(url "/rate") ~body:"{}"
              ~auth:(T.openai_auth "k") ())
       with
       | Error e ->
           check "429 status" (e.status = Some 429);
           check "429 problem" (e.problem = "rate-limit");
           check "429 message" (e.message = "slow down");
           check "429 retry-after" (e.retry_after_ms = Some 1234);
           check "429 retryable" e.retryable
       | Ok _ -> failwith "429 accepted");
      (* proxy CONNECT block before a 429 error body: the real
         status and FreeUsageLimitError code must survive *)
      (match
         T.collect_sse
           (T.make_request ~url:(url "/proxy-free") ~body:"{}"
              ~auth:(T.openai_auth "k") ())
       with
       | Error e ->
           check "proxy 429 status" (e.status = Some 429);
           check "proxy 429 code" (e.code = Some "FreeUsageLimitError");
           check "proxy 429 message"
             (e.message = "Free usage limit reached.")
       | Ok _ -> failwith "proxy 429 accepted");
      (* proxy CONNECT block before a 200 SSE stream *)
      (match
         T.collect_sse
           (T.make_request ~url:(url "/proxy-sse") ~body:"{}" ())
       with
       | Ok (info, payloads) ->
           check "proxy sse status" (info.status = 200);
           check "proxy sse payload" (payloads = [ "{\"n\":7}" ])
       | Error e -> failwith ("proxy sse: " ^ e.message));
      (* JSON error envelope on 2xx classifies, not dropped *)
      (match
         T.collect_sse
           (T.make_request ~url:(url "/json-error") ~body:"{}" ())
       with
       | Error e ->
           check "json error code" (e.code = Some "FreeUsageLimitError");
           check "json error message"
             (e.message = "Free usage limit reached.")
       | Ok _ -> failwith "json error accepted");
      (* redirect followed, interim block skipped *)
      (match
         T.collect_sse (T.make_request ~url:(url "/redir") ~body:"{}" ())
       with
       | Ok (info, payloads) ->
           check "redirect status" (info.status = 200);
           check "redirect payload" (payloads = [ "{\"n\":9}" ])
       | Error e -> failwith ("redirect: " ^ e.message));
      (* headers timeout *)
      (match
         T.collect_sse
           (T.make_request ~url:(url "/slow-headers") ~body:"{}"
              ~timeouts:{ T.default_timeouts with headers_ms = Some 150 } ())
       with
       | Error e ->
           check "headers scope" (e.scope = Some "headers");
           check "headers message"
             (e.message = "Timed out waiting for response headers");
           check "headers timeout_ms" (e.timeout_ms = Some 150)
       | Ok _ -> failwith "slow headers accepted");
      (* chunk timeout after first payload *)
      let payloads = ref [] in
      (match
         T.send_sse
           (T.make_request ~url:(url "/slow-chunk") ~body:"{}"
              ~timeouts:{ T.default_timeouts with chunk_ms = Some 150 } ())
           ~on_payload:(fun p -> payloads := p :: !payloads)
       with
       | Error e ->
           check "chunk scope" (e.scope = Some "chunk");
           check "first payload delivered" (!payloads = [ "{\"n\":1}" ])
       | Ok _ -> failwith "slow chunk accepted"));
  print_endline "test_provider_transport ok"
