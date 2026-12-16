open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected %S got %S" name expected actual)

let parse text =
  match Json.parse text with Ok value -> value | Error e -> failwith (Json.error_to_string e)

(* Mock stdio MCP server: legacy initialize, paginated tools/list
   (one malformed tool to be skipped), tools/call echo + error. *)
let mock_server =
  {|
import json, sys
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    msg = json.loads(line)
    method = msg.get("method")
    mid = msg.get("id")
    if method == "initialize":
        assert msg["params"]["clientInfo"]["name"] == "opencode"
        assert "roots" in msg["params"]["capabilities"]
        send({"jsonrpc":"2.0","id":mid,"result":{
            "protocolVersion": msg["params"]["protocolVersion"],
            "capabilities": {"tools": {}},
            "serverInfo": {"name":"mock","version":"1.0","title":"Mock Server"}}})
    elif method == "notifications/initialized":
        pass
    elif method == "tools/list":
        if "cursor" not in msg.get("params", {}):
            send({"jsonrpc":"2.0","id":mid,"result":{"nextCursor":"page2","tools":[
                {"name":"echo","description":"Echo text",
                 "inputSchema":{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}},
                {"name":"","inputSchema":{"type":"object"}},
                {"name":"bad.schema","inputSchema":{"type":"string"}}]}})
        else:
            send({"jsonrpc":"2.0","id":mid,"result":{"tools":[
                {"name":"fail now","inputSchema":{"properties":{}}}]}})
    elif method == "tools/call":
        name = msg["params"]["name"]
        args = msg["params"].get("arguments", {})
        if name == "echo":
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":False,
                "content":[{"type":"text","text":"echo:" + args.get("text","")}],
                "structuredContent":{"echoed":args.get("text","")}}})
        elif name == "fail now":
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":True,
                "content":[{"type":"text","text":"it broke"}]}})
        else:
            send({"jsonrpc":"2.0","id":mid,"error":{"code":-32602,"message":"unknown tool"}})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

let () =
  (* config: native servers + global timeout *)
  let config =
    Mcp.decode_config
      (parse
         {|{"timeout":{"startup":1000},"servers":{
             "fs":{"type":"local","command":["npx","-y","server-fs"],"environment":{"A":"1"},"disabled":true},
             "web":{"type":"remote","url":"https://example.com/mcp","headers":{"X":"y"},"oauth":false,"protocol":"legacy"}}}|})
  in
  check "global timeout" (config.timeout = Some { Mcp.startup = Some 1000; catalog = None; execution = None });
  (match List.assoc_opt "fs" config.servers with
  | Some (Mcp.Local local) ->
      check "local command" (local.command = [ "npx"; "-y"; "server-fs" ]);
      check "local disabled" (Mcp.server_disabled (Mcp.Local local));
      check "local codemode default" (Mcp.server_codemode (Mcp.Local local))
  | _ -> failwith "fs local missing");
  (match List.assoc_opt "web" config.servers with
  | Some (Mcp.Remote remote) ->
      check "remote oauth disabled" (remote.oauth = Mcp.Oauth_disabled);
      check "remote protocol" (remote.protocol = Some Mcp.Legacy)
  | _ -> failwith "web remote missing");
  let resolved = Mcp.resolve_timeout config.timeout None in
  check "resolved startup" (resolved.startup = Some 1000);
  check "resolved catalog default" (resolved.catalog = Some 30_000);
  check "resolved execution default" (resolved.execution = Some (12 * 60 * 60 * 1000));

  (* config: legacy direct entries migrate *)
  let legacy =
    Mcp.decode_config
      (parse
         {|{"old":{"type":"local","command":["srv"],"enabled":false,"timeout":5000},
            "off":{"enabled":false},
            "oauthy":{"type":"remote","url":"https://x.example","oauth":{"clientId":"abc","callbackPort":19876}}}|})
  in
  check "enabled-only omitted" (List.assoc_opt "off" legacy.servers = None);
  (match List.assoc_opt "old" legacy.servers with
  | Some (Mcp.Local local) ->
      check "enabled migrates to disabled" (local.disabled = Some true);
      check "bare timeout bounds all"
        (local.timeout
        = Some { Mcp.startup = Some 5000; catalog = Some 5000; execution = Some 5000 })
  | _ -> failwith "old local missing");
  (match List.assoc_opt "oauthy" legacy.servers with
  | Some (Mcp.Remote remote) -> (
      match remote.oauth with
      | Mcp.Oauth_config oauth ->
          check "camelCase clientId" (oauth.client_id = Some "abc");
          check "camelCase callbackPort" (oauth.callback_port = Some 19876)
      | _ -> failwith "oauth config missing")
  | _ -> failwith "oauthy remote missing");

  (* naming + permission *)
  eq "namespace" "my_server" (Mcp.namespace "my.server");
  eq "tool name" "my_server_echo_text" (Mcp.tool_name "my.server" "echo text");
  eq "tool name keeps dash" "fs_read-file" (Mcp.tool_name "fs" "read-file");
  let request =
    Mcp.permission_request ~server:"fs" ~tool:"read" ~input:(Json.Object [])
  in
  check "permission action" (request.action = "fs_read");
  check "permission resources" (request.resources = [ "*" ]);
  check "permission save" (request.save = [ "*" ]);

  (* mcp list rendering *)
  eq "list empty" "No MCP servers configured\n" (Mcp.render_list []);
  eq "list lines"
    "⚠ auth  needs authentication\n✓ fs    connected\n○ off   disabled\n✗ web   failed: boom\n"
    (Mcp.render_list
       [
         { Mcp.name = "web"; status = Mcp.Failed "boom"; title = None };
         { Mcp.name = "fs"; status = Mcp.Connected; title = None };
         { Mcp.name = "off"; status = Mcp.Disabled; title = None };
         { Mcp.name = "auth"; status = Mcp.Needs_auth "x"; title = None };
       ]);

  (* mcp add validation + text *)
  let add ?url ?headers ?environment command =
    Mcp.add_server
      { Mcp.name = "x"; command; url; headers; environment; global = false }
  in
  check "add both"
    (add ~url:"https://e.example" [ "srv" ]
    = Error "Provide either --url <url> or a command after --, not both");
  check "add neither"
    (add [] = Error "Provide either --url <url> or a command after --");
  check "add bad url"
    (add ~url:"not a url" [] = Error "Invalid URL: not a url");
  check "add env remote"
    (add ~url:"https://e.example" ~environment:[ ("A", "1") ] []
    = Error "--env is only valid for local MCP servers");
  check "add header local"
    (add ~headers:[ ("A", "1") ] [ "srv" ]
    = Error "--header is only valid for remote MCP servers");
  (match add ~environment:[ ("A", "1") ] [ "npx"; "-y"; "srv" ] with
  | Ok server ->
      let text = Mcp.add_to_config_text {|{"model":"p/m"}|} "fs" server in
      let round = Mcp.decode_config (Option.get (Json.find "mcp" (parse text))) in
      (match List.assoc_opt "fs" round.servers with
      | Some (Mcp.Local local) ->
          check "add roundtrip command" (local.command = [ "npx"; "-y"; "srv" ]);
          check "add roundtrip env" (local.environment = Some [ ("A", "1") ])
      | _ -> failwith "add roundtrip missing");
      check "add keeps other fields"
        (Json.find "model" (parse text) = Some (Json.String "p/m"))
  | Error message -> failwith message);
  eq "added message" "MCP server \"fs\" added to /tmp/opencode.json\n"
    (Mcp.added_message "fs" "/tmp/opencode.json");

  (* stdio client against the mock server *)
  let dir = Filename.temp_file "mcp-test" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock_mcp.py" in
  let oc = open_out script in
  output_string oc mock_server;
  close_out oc;
  let local : Mcp.local =
    {
      command = [ "python3"; script ];
      cwd = None;
      environment = Some [ ("MOCK", "1") ];
      disabled = None;
      codemode = None;
      timeout = None;
      protocol = Some Mcp.Legacy;
      pool = None;
    }
  in
  (match Mcp.connect_local ~directory:dir ~name:"mock" ~global_timeout:None local with
  | Error message -> failwith ("connect: " ^ message)
  | Ok client ->
      check "protocol negotiated" (client.protocol_version = Some "2025-11-25");
      check "server title" (Mcp.server_title client = Some "Mock Server");
      (match Mcp.tools_list ~timeout_ms:5000 client with
      | Error message -> failwith ("tools/list: " ^ message)
      | Ok tools ->
          check "tools paginated+validated"
            (List.map (fun (tool : Mcp.tool) -> tool.name) tools
            = [ "echo"; "fail now" ]);
          let echo = List.hd tools in
          check "echo effective name" (Mcp.tool_name echo.server echo.name = "mock_echo");
          check "echo description" (echo.description = Some "Echo text"));
      let authorized = ref [] in
      let authorize (request : Mcp.permission_request) =
        authorized := request.action :: !authorized;
        Ok ()
      in
      (match
         Mcp.execute_tool ~authorize ~timeout_ms:5000 client ~tool:"echo"
           ~input:(Some (Json.Object [ ("text", Json.String "hi") ]))
       with
      | Error message -> failwith ("tools/call: " ^ message)
      | Ok result ->
          check "call content" (result.content = [ Mcp.Text "echo:hi" ]);
          check "call structured"
            (result.structured
            = Some (Json.Object [ ("echoed", Json.String "hi") ])));
      check "authorize saw action" (!authorized = [ "mock_echo" ]);
      (match
         Mcp.execute_tool ~authorize ~timeout_ms:5000 client ~tool:"fail now"
           ~input:None
       with
      | Error "it broke" -> ()
      | Error message -> failwith ("isError mapping: " ^ message)
      | Ok _ -> failwith "isError should fail");
      (match
         Mcp.tools_call ~timeout_ms:5000 client ~name:"nope" ~arguments:None
       with
      | Error "unknown tool" -> ()
      | Error message -> failwith ("rpc error mapping: " ^ message)
      | Ok _ -> failwith "unknown tool should fail");
      Mcp.close client);

  (* disabled server does not connect *)
  check "disabled connect"
    (match
       Mcp.connect_local ~directory:dir ~name:"mock" ~global_timeout:None
         { local with disabled = Some true }
     with
    | Error "disabled" -> true
    | _ -> false);

  print_endline "test_mcp ok"
