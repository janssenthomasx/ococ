open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let parse text =
  match Json.parse text with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let field name json = Json.find name json
let str_field name json = Option.bind (field name json) Json.as_string

let result_of responses =
  (* attach notifications (available_commands_update) may follow
     the response; the response itself is first. *)
  match responses with
  | response :: _ -> Option.get (field "result" response)
  | [] -> failwith "expected at least one response"

let error_of responses =
  match responses with
  | [ response ] -> Option.get (field "error" response)
  | _ -> failwith "expected exactly one response"

let () =
  (* Mock turn: emits thought + message chunks, ends the turn. *)
  let turn ~session_id:_ ~prompt ~emit =
    emit (Acp.agent_thought_chunk ~message_id:"msg_1" ~ordinal:0 "thinking");
    emit
      (Acp.agent_message_chunk ~message_id:"msg_1"
         ("echo: " ^ prompt.Acp.text));
    Ok
      (Acp.prompt_response ~terminal:Acp.Succeeded ~finish:"stop"
         ~usage:
           {
             Acp.input_tokens = 10;
             output_tokens = 5;
             reasoning_tokens = 2;
             cache_read_tokens = 0;
             cache_write_tokens = 0;
           }
         ())
  in
  let server = Acp.create_server ~turn () in
  let rpc line = Acp.handle_line server line in

  (* initialize: protocolVersion 1, capabilities, auth method *)
  let result =
    result_of
      (rpc
         {|{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":1,"clientCapabilities":{"auth":{"terminal":true},"_meta":{"terminal-auth":true,"opencode/child-session-updates":true}}}}|})
  in
  check "protocolVersion"
    (field "protocolVersion" result = Some (Json.Number "1"));
  let caps = Option.get (field "agentCapabilities" result) in
  check "loadSession" (field "loadSession" caps = Some (Json.Bool true));
  let mcp = Option.get (field "mcpCapabilities" caps) in
  check "mcp http" (field "http" mcp = Some (Json.Bool true));
  check "mcp sse" (field "sse" mcp = Some (Json.Bool false));
  let info = Option.get (field "agentInfo" result) in
  eq "agent name" "OpenCode" (Option.get (str_field "name" info));
  (match field "authMethods" result with
  | Some (Json.Array [ method_ ]) ->
      eq "auth id" "opencode-login" (Option.get (str_field "id" method_));
      eq "auth type" "terminal" (Option.get (str_field "type" method_))
  | _ -> failwith "authMethods shape");
  check "child updates capability parsed"
    server.Acp.capabilities.Acp.child_session_updates;

  (* authenticate *)
  ignore
    (result_of
       (rpc
          {|{"jsonrpc":"2.0","id":2,"method":"authenticate","params":{"methodId":"opencode-login"}}|}));
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":3,"method":"authenticate","params":{"methodId":"nope"}}|})
  in
  check "unknown auth code" (field "code" error = Some (Json.Number "-32602"));
  eq "unknown auth message" "Invalid params: unknown auth method: nope"
    (Option.get (str_field "message" error));

  (* session/new validation: relative cwd, sse mcp server *)
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":4,"method":"session/new","params":{"cwd":"workspace","mcpServers":[]}}|})
  in
  eq "cwd message"
    "Invalid params: cwd must be an absolute path: workspace"
    (Option.get (str_field "message" error));
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":5,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[{"type":"sse","name":"x","url":"http://x"}]}}|})
  in
  eq "mcp message"
    "Invalid params: Only stdio and HTTP MCP servers are supported"
    (Option.get (str_field "message" error));

  (* session/new + prompt: updates precede the response *)
  let result =
    result_of
      (rpc
         {|{"jsonrpc":"2.0","id":6,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  let session_id = Option.get (str_field "sessionId" result) in
  check "session id prefix"
    (String.length session_id > 4 && String.sub session_id 0 4 = "ses_");
  let responses =
    rpc
      (Printf.sprintf
         {|{"jsonrpc":"2.0","id":7,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"text","text":"hello"}]}}|}
         session_id)
  in
  check "prompt emits 2 updates + response" (List.length responses = 3);
  let update = List.nth responses 0 in
  eq "update method" "session/update"
    (Option.get (str_field "method" update));
  let params = Option.get (field "params" update) in
  eq "update sessionId" session_id
    (Option.get (str_field "sessionId" params));
  let inner = Option.get (field "update" params) in
  eq "thought chunk" "agent_thought_chunk"
    (Option.get (str_field "sessionUpdate" inner));
  eq "reasoning message id" "msg_1:reasoning:0"
    (Option.get (str_field "messageId" inner));
  let response = List.nth responses 2 in
  let result = Option.get (field "result" response) in
  eq "stopReason" "end_turn" (Option.get (str_field "stopReason" result));
  let usage = Option.get (field "usage" result) in
  check "usage total" (field "totalTokens" usage = Some (Json.Number "17"));
  check "usage thought"
    (field "thoughtTokens" usage = Some (Json.Number "2"));

  (* prompt to unknown session / image without data *)
  let error =
    error_of
      (rpc
         {|{"jsonrpc":"2.0","id":8,"method":"session/prompt","params":{"sessionId":"ses_missing","prompt":[{"type":"text","text":"hi"}]}}|})
  in
  eq "not found message" "Invalid params: session not found: ses_missing"
    (Option.get (str_field "message" error));
  let error =
    error_of
      (rpc
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":9,"method":"session/prompt","params":{"sessionId":%S,"prompt":[{"type":"image","mimeType":"image/png"}]}}|}
            session_id))
  in
  eq "image message" "Invalid params: image content has no data or uri"
    (Option.get (str_field "message" error));

  (* cancel is a notification: no response *)
  check "cancel silent"
    (rpc
       (Printf.sprintf
          {|{"jsonrpc":"2.0","method":"session/cancel","params":{"sessionId":%S}}|}
          session_id)
     = []);

  (* list / load mismatch / fork / delete *)
  let result =
    result_of
      (rpc {|{"jsonrpc":"2.0","id":10,"method":"session/list","params":{}}|})
  in
  (match field "sessions" result with
  | Some (Json.Array [ listed ]) ->
      eq "listed id" session_id (Option.get (str_field "sessionId" listed));
      eq "listed cwd" "/tmp" (Option.get (str_field "cwd" listed))
  | _ -> failwith "list shape");
  let error =
    error_of
      (rpc
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":11,"method":"session/load","params":{"sessionId":%S,"cwd":"/elsewhere","mcpServers":[]}}|}
            session_id))
  in
  check "mismatch code" (field "code" error = Some (Json.Number "-32602"));
  let result =
    result_of
      (rpc
         (Printf.sprintf
            {|{"jsonrpc":"2.0","id":12,"method":"session/fork","params":{"sessionId":%S,"cwd":"/tmp","mcpServers":[]}}|}
            session_id))
  in
  let fork_id = Option.get (str_field "sessionId" result) in
  check "fork new id" (fork_id <> session_id);
  ignore
    (result_of
       (rpc
          (Printf.sprintf
             {|{"jsonrpc":"2.0","id":13,"method":"session/delete","params":{"sessionId":%S}}|}
             fork_id)));

  (* close discards a never-prompted empty session *)
  let result =
    result_of
      (rpc
         {|{"jsonrpc":"2.0","id":14,"method":"session/new","params":{"cwd":"/tmp","mcpServers":[]}}|})
  in
  let empty_id = Option.get (str_field "sessionId" result) in
  ignore
    (result_of
       (rpc
          (Printf.sprintf
             {|{"jsonrpc":"2.0","id":15,"method":"session/close","params":{"sessionId":%S}}|}
             empty_id)));
  let result =
    result_of
      (rpc {|{"jsonrpc":"2.0","id":16,"method":"session/list","params":{}}|})
  in
  (match field "sessions" result with
  | Some (Json.Array sessions) ->
      check "empty session discarded" (List.length sessions = 1)
  | _ -> failwith "list shape after close");

  (* unknown method / parse error *)
  let error =
    error_of (rpc {|{"jsonrpc":"2.0","id":17,"method":"bogus","params":{}}|})
  in
  check "method not found"
    (field "code" error = Some (Json.Number "-32601"));
  let error = error_of (rpc "not json") in
  check "parse error" (field "code" error = Some (Json.Number "-32700"));

  (* stopReason mapping (translate.ts resolveStopReason) *)
  eq "cancelled" "cancelled"
    (Acp.stop_reason ~terminal:Acp.Interrupted ());
  eq "max_tokens" "max_tokens"
    (Acp.stop_reason ~terminal:Acp.Succeeded ~finish:"length" ());
  eq "refusal" "refusal"
    (Acp.stop_reason ~terminal:Acp.Failed
       ~error:"provider.content-filter" ());
  eq "end_turn" "end_turn" (Acp.stop_reason ~terminal:Acp.Succeeded ());

  (* slash detection (prompt.ts detectSlashCommand) *)
  (match Acp.prepare_prompt [ parse {|{"type":"text","text":"/compact now"}|} ] with
  | Ok prepared ->
      check "slash" (prepared.Acp.slash = Some ("compact", "now"))
  | Error _ -> failwith "prepare slash");

  print_endline "test_acp ok"
