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

let write_temp suffix text =
  let path = Filename.temp_file "mcp-wiring-" suffix in
  let oc = open_out path in
  output_string oc text;
  close_out oc;
  path

(* Mock stdio MCP server: echo + error tools. *)
let stdio_server =
  {|
import json, sys
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    msg = json.loads(line)
    method, mid = msg.get("method"), msg.get("id")
    if method == "initialize":
        send({"jsonrpc":"2.0","id":mid,"result":{
            "protocolVersion": msg["params"]["protocolVersion"],
            "capabilities": {"tools": {}},
            "serverInfo": {"name":"mock","version":"1.0","title":"Mock Local"}}})
    elif method == "notifications/initialized":
        pass
    elif method == "tools/list":
        send({"jsonrpc":"2.0","id":mid,"result":{"tools":[
            {"name":"echo","description":"Echo text",
             "inputSchema":{"type":"object","properties":{"text":{"type":"string"}},"required":["text"]}},
            {"name":"fail","inputSchema":{"type":"object","properties":{}}}]}})
    elif method == "tools/call":
        name = msg["params"]["name"]
        args = msg["params"].get("arguments", {})
        assert msg["params"]["_meta"]["ai.opencode/sessionID"] == "ses_test"
        if name == "echo":
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":False,
                "content":[{"type":"text","text":"echo:" + args.get("text","")}],
                "structuredContent":{"echoed":args.get("text","")}}})
        else:
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":True,
                "content":[{"type":"text","text":"it broke"}]}})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

(* Mock remote MCP server: requires Bearer <redacted> *)
let remote_server =
  {|
import json, sys
from http.server import BaseHTTPRequestHandler, HTTPServer
class H(BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def reply(self, code, body=b"", extra=None):
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        for k, v in (extra or {}).items(): self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def do_DELETE(self):
        self.reply(200)
    def do_POST(self):
        raw = self.rfile.read(int(self.headers.get("Content-Length", 0)))
        if self.headers.get("Authorization") != "Bearer good-token":
            self.reply(401, b'{"error":"unauthorized"}', extra={
                "WWW-Authenticate": 'Bearer <redacted>"https://example.com/.well-known/oauth-protected-resource/mcp", scope="mcp:read"'})
            return
        msg = json.loads(raw)
        method, mid = msg.get("method"), msg.get("id")
        if method == "initialize":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{
                "protocolVersion": msg["params"]["protocolVersion"],
                "capabilities": {"tools": {}},
                "serverInfo": {"name":"mock","version":"1.0","title":"Mock Remote"}}}).encode()
            self.reply(200, body, extra={"Mcp-Session-Id": "sess-1"})
        elif method == "notifications/initialized":
            self.reply(202)
        elif method == "tools/list":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"tools":[
                {"name":"ping","description":"Ping",
                 "inputSchema":{"type":"object","properties":{}}}]}}).encode()
            self.reply(200, body)
        elif method == "tools/call":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{
                "isError": False,
                "content":[{"type":"text","text":"pong"}]}}).encode()
            self.reply(200, body)
        else:
            body = json.dumps({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}}).encode()
            self.reply(200, body)
server = HTTPServer(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
|}

let start_remote () =
  let path = write_temp ".py" remote_server in
  let out_r, out_w = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; path |] Unix.stdin out_w
      Unix.stderr
  in
  Unix.close out_w;
  let ic = Unix.in_channel_of_descr out_r in
  let port = int_of_string (String.trim (input_line ic)) in
  (pid, Printf.sprintf "http://127.0.0.1:%d/mcp" port)

let oauth_value access =
  Credential.OAuth
    {
      method_id = "m";
      refresh = "";
      access;
      expires = 0;
      metadata = None;
    }

let () =
  (* integration id: sha1(name NUL url) hex prefix *)
  eq "integration id" "mcp_65a86c571bef54d4"
    (Mcp_wiring.integration_id ~name:"web" ~url:"https://example.com/mcp");
  check "oauth capable remote"
    (Mcp_wiring.oauth_capable
       (Mcp.Remote
          {
            url = "https://example.com/mcp";
            headers = None;
            oauth = Mcp.Oauth_default;
            identity = None;
            disabled = None;
            codemode = None;
            timeout = None;
            protocol = None;
            pool = None;
          }));
  check "oauth disabled not capable"
    (not
       (Mcp_wiring.oauth_capable
          (Mcp.Remote
             {
               url = "https://example.com/mcp";
               headers = None;
               oauth = Mcp.Oauth_disabled;
               identity = None;
               disabled = None;
               codemode = None;
               timeout = None;
               protocol = None;
               pool = None;
             })));

  let stdio_path = write_temp ".py" stdio_server in
  let remote_pid, remote_url = start_remote () in
  let credentials = Credential.create_store () in
  let config =
    Mcp.decode_config
      (parse
         (Printf.sprintf
            {|{"servers":{
              "local":{"type":"local","command":["python3",%S]},
              "web":{"type":"remote","url":%S},
              "off":{"type":"local","command":["python3",%S],"disabled":true},
              "broken":{"type":"local","command":["/nonexistent/mcp-server"]}}}|}
            stdio_path remote_url stdio_path))
  in
  let registry =
    Mcp_wiring.create ~directory:"/tmp" ~version:"2.5.1" ~credentials config
  in
  (* no credential yet: remote ends in needs_auth, others settle *)
  let statuses = Mcp_wiring.connect_all registry in
  let status_of name =
    ((List.find (fun (s : Mcp.server_status) -> s.name = name) statuses) : Mcp.server_status).status
  in
  check "local connected" (status_of "local" = Mcp.Connected);
  check "disabled stays" (status_of "off" = Mcp.Disabled);
  check "broken failed"
    (match status_of "broken" with Mcp.Failed _ -> true | _ -> false);
  check "remote needs auth"
    (match status_of "web" with Mcp.Needs_auth _ -> true | _ -> false);
  check "list renders" (String.length (Mcp_wiring.render_list registry) > 0);

  (* store a credential under the server-owned integration id *)
  let integration_id = Mcp_wiring.integration_id ~name:"web" ~url:remote_url in
  let entry =
    Credential.create credentials ~label:"web" ~integration_id
      (oauth_value "good-token")
  in
  (match Mcp_wiring.connect_one registry "web" with
   | Ok () -> ()
   | Error message -> failwith ("remote connect: " ^ message));
  check "remote connected"
    (((List.find (fun (s : Mcp.server_status) -> s.name = "web") (Mcp_wiring.statuses registry)) : Mcp.server_status).status
     = Mcp.Connected);
  check "credential selected"
    ((Option.get (Mcp_wiring.find registry "web")).credential_id
     = Some entry.id);

  (* tools registered for loop + provider *)
  let names =
    List.map (fun (d : Tool_loop.definition) -> d.name) (Mcp_wiring.definitions registry)
  in
  check "local echo tool" (List.mem "local_echo" names);
  check "remote ping tool" (List.mem "web_ping" names);
  let provider_tools = Mcp_wiring.provider_tools registry in
  check "provider tools"
    (List.exists
       (fun (t : Provider_openai.tool) -> t.name = "local_echo")
       provider_tools);

  (* execute through the loop with an allowing policy *)
  let allow_all =
    Permission.from_rules [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:allow_all ()
  in
  let call name input =
    Tool_loop.call ~id:("call_" ^ name) ~name input
  in
  (match
     Mcp_wiring.execute registry context
       (call "local_echo"
          (Message.Object [ ("text", Message.String "hi") ]))
   with
   | Some { Tool_loop.outcome = Tool_loop.Completed { content; output; _ }; _ } ->
       check "echo content"
         (content = [ Message.ToolText { text = "echo:hi" } ]);
       check "echo structured"
         (output
          = Some (Message.Object [ ("echoed", Message.String "hi") ]))
   | _ -> failwith "local_echo did not complete");
  (match
     Mcp_wiring.execute registry context
       (call "local_fail" (Message.Object []))
   with
   | Some { Tool_loop.outcome = Tool_loop.Failed error; _ } ->
       eq "isError message" "it broke" error.message
   | _ -> failwith "local_fail did not fail");
  (match
     Mcp_wiring.execute registry context (call "web_ping" (Message.Object []))
   with
   | Some { Tool_loop.outcome = Tool_loop.Completed { content; _ }; _ } ->
       check "ping content" (content = [ Message.ToolText { text = "pong" } ])
   | _ -> failwith "web_ping did not complete");
  check "unknown tool falls through"
    (Mcp_wiring.execute registry context (call "nope" (Message.Object []))
     = None);

  (* deny policy settles permission.rejected without calling *)
  let deny_all =
    Permission.from_rules [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Deny } ] ]
  in
  let deny_context =
    Tool_loop.make_context ~cwd:"/tmp" ~session_id:"ses_test"
      ~policy:deny_all ()
  in
  (match
     Mcp_wiring.execute registry deny_context
       (call "local_echo" (Message.Object [ ("text", Message.String "hi") ]))
   with
   | Some { Tool_loop.outcome = Tool_loop.Failed error; _ } ->
       eq "denied type" "permission.rejected" error.type_
   | _ -> failwith "denied call did not settle rejected");

  (* auth command logic *)
  (match Mcp_wiring.start_auth ~interactive:false registry None with
   | Error message -> eq "non-interactive auth" Mcp_remote.auth_pass_name message
   | Ok _ -> failwith "non-interactive auth should refuse");
  (match Mcp_wiring.plan_auth registry "missing" with
   | Error message -> eq "auth not found" "MCP server not found: missing" message
   | Ok _ -> failwith "auth missing should fail");
  (match Mcp_wiring.plan_auth registry "local" with
   | Error message ->
       eq "auth local not capable"
         "MCP server \"local\" is not an OAuth-capable remote server" message
   | Ok _ -> failwith "auth local should fail");
  let choices = Mcp_wiring.auth_choices registry in
  check "one auth choice" (List.length choices = 1);
  check "choice connected" (List.hd choices).connected;
  (* valid credentials confirm first; re-auth replaces rows *)
  (match Mcp_wiring.plan_auth registry "web" with
   | Ok plan ->
       check "confirm valid" (plan.confirm = Some (Mcp_remote.auth_already_valid "web"));
       check "previous rows" (List.length plan.previous = 1);
       (match
          Mcp_wiring.complete_auth registry plan
            ~authorize:(fun _ -> Ok (oauth_value "new-token"))
        with
        | Ok entry ->
            eq "label kept" "web" entry.label;
            let rows = Credential.list credentials integration_id in
            check "rows replaced" (List.length rows = 1);
            check "new row active" ((List.hd rows).id = entry.id)
        | Error message -> failwith ("complete_auth: " ^ message))
   | Error message -> failwith ("plan_auth web: " ^ message));
  (* failed authorize keeps previous rows *)
  (match Mcp_wiring.plan_auth registry "web" with
   | Ok plan -> (
       match
         Mcp_wiring.complete_auth registry plan
           ~authorize:(fun _ -> Error "cancelled")
       with
       | Error _ ->
           check "rows kept on failure"
             (List.length (Credential.list credentials integration_id) = 1)
       | Ok _ -> failwith "failed authorize should error")
   | Error message -> failwith ("plan_auth web 2: " ^ message));

  (* logout *)
  (match Mcp_wiring.logout registry "missing" with
   | Error message -> eq "logout not found" "MCP server not found: missing" message
   | Ok _ -> failwith "logout missing should fail");
  (match Mcp_wiring.logout registry "local" with
   | Ok message ->
       eq "logout local none" (Mcp_remote.logout_no_credentials "local") message
   | Error message -> failwith ("logout local: " ^ message));
  (match Mcp_wiring.logout registry "web" with
   | Ok message ->
       eq "logout removed" (Mcp_remote.logout_removed "web") message;
       check "rows gone" (Credential.list credentials integration_id = [])
   | Error message -> failwith ("logout web: " ^ message));
  (match Mcp_wiring.logout registry "web" with
   | Ok message ->
       eq "logout again none" (Mcp_remote.logout_no_credentials "web") message
   | Error message -> failwith ("logout web 2: " ^ message));

  Mcp_wiring.close_all registry;
  (try Unix.kill remote_pid Sys.sigterm with _ -> ());
  print_endline "test_mcp_wiring ok"
