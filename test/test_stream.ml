open Ocaml_opencode_lib

let fixture =
  String.concat ""
    [
      ": keepalive\n\n";
      "data: null\n\n";
      "data: : keepalive\n\n";
      "event: message\n";
      "data: {\"type\":\"step-start\",\"index\":0}\n\n";
      "data: {\"type\":\"reasoning-start\",\"id\":\"r1\"}\n\n";
      "data: {\"type\":\"reasoning-delta\",\"id\":\"r1\",\"text\":\"think\"}\n\n";
      "data: {\"type\":\"reasoning-delta\",\"id\":\"r1\",\"text\":\"ing\"}\n\n";
      "data: {\"type\":\"reasoning-end\",\"id\":\"r1\"}\n\n";
      "data: {\"type\":\"text-start\",\"id\":\"t1\"}\n\n";
      "data: {\"type\":\"text-delta\",\"id\":\"t1\",\"text\":\"Hel\"}\n\n";
      "data: {\"type\":\"text-delta\",\"id\":\"t1\",\"text\":\"lo\"}\n\n";
      "data: {\"type\":\"text-end\",\"id\":\"t1\",\"text\":\"Hello!\"}\n\n";
      "data: {\"type\":\"tool-input-start\",\"id\":\"call1\",\"name\":\"read\"}\n\n";
      "data: {\"type\":\"tool-input-delta\",\"id\":\"call1\",\"name\":\"read\",\"text\":\"{\\\"path\\\":\"}\n\n";
      "data: {\"type\":\"tool-input-delta\",\"id\":\"call1\",\"name\":\"read\",\"text\":\"\\\"README.md\\\"}\"}\n\n";
      "data: {\"type\":\"tool-input-end\",\"id\":\"call1\",\"name\":\"read\"}\n\n";
      "data: {\"type\":\"tool-call\",\"id\":\"call1\",\"name\":\"read\",\"input\":{\"path\":\"README.md\"}}\n\n";
      "data: {\"type\":\"finish\",\"reason\":\"tool-calls\",\"raw\":\"tool_use\",\"usage\":{\"inputTokens\":120,\"outputTokens\":30,\"nonCachedInputTokens\":100,\"cacheReadInputTokens\":20,\"cacheWriteInputTokens\":0,\"reasoningTokens\":10,\"totalTokens\":150}}\n\n";
      "data: [DONE]\n\n";
    ]

let () =
  (* SSE framing: filters, [DONE] dropped by default *)
  let payloads = Stream.parse_all fixture in
  assert (List.length payloads = 15);
  assert (not (List.mem "[DONE]" payloads));
  let with_done = Stream.parse_all ~include_done:true fixture in
  assert (List.mem "[DONE]" with_done);
  (* Chunk splits anywhere give the same payloads *)
  let parser = Stream.create () in
  let pieces = ref [] in
  String.iter
    (fun c -> pieces := !pieces @ Stream.feed parser (String.make 1 c))
    fixture;
  pieces := !pieces @ Stream.finish parser;
  assert (!pieces = payloads);
  (* Multi-line data joins with newline, CRLF tolerated *)
  let multi = Stream.parse_all "data: {\"a\":\r\ndata: 1}\r\n\r\n" in
  assert (multi = [ "{\"a\":\n1}" ]);
  (* Named-event filter *)
  let named =
    Stream.parse_all ~events:[ "message_start" ]
      "event: ping\ndata: {}\n\nevent: message_start\ndata: {\"x\":1}\n\n"
  in
  assert (named = [ "{\"x\":1}" ]);
  (* Fold the fixture into assistant content *)
  (match Turn.of_sse fixture with
   | Stdlib.Error message -> failwith message
   | Ok result ->
       assert (result.finish.reason = Turn.Tool_calls);
       assert (result.finish.raw = Some "tool_use");
       assert (result.tokens.input = 100.);
       assert (result.tokens.output = 20.);
       assert (result.tokens.reasoning = 10.);
       assert (result.tokens.cache_read = 20.);
       (match result.content with
        | [
            Message.Reasoning reasoning;
            Message.Text text;
            Message.Tool tool;
          ] ->
            assert (reasoning.text = "thinking");
            (* text-end is authoritative and replaces deltas *)
            assert (text.text = "Hello!");
            assert (tool.id = "call1");
            assert (tool.name = "read");
            (match tool.state with
             | Message.Running running ->
                 assert (
                   List.assoc_opt "path" running.input
                   = Some (Message.String "README.md"))
             | _ -> assert false)
        | _ -> assert false));
  (* No finish event is an error with the original loop text *)
  (match Turn.of_sse "data: {\"type\":\"text-delta\",\"id\":\"t\",\"text\":\"hi\"}\n\n" with
   | Stdlib.Error message ->
       assert (message = "The stream ended without a finish event.")
   | Ok _ -> assert false);
  (* Unknown events are tolerated *)
  (match
     Turn.of_sse
       "data: {\"type\":\"future-event\",\"x\":1}\n\ndata: {\"type\":\"finish\",\"reason\":\"stop\"}\n\n"
   with
   | Ok result -> assert (result.finish.reason = Turn.Stop)
   | Stdlib.Error message -> failwith message);
  print_endline "test_stream ok"
