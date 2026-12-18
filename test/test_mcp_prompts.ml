open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec loop i =
    i + m <= n && (String.sub text i m = needle || loop (i + 1))
  in
  m = 0 || loop 0

(* Mock stdio MCP server: prompts/resources catalogs with
   pagination, prompts/get, resources/read, elicitation form + url
   during tools/call, list-changed notification. *)
let mock_server =
  {|
import json, sys
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
state = {"prompts": 1}
for line in sys.stdin:
    line = line.strip()
    if not line:
        continue
    msg = json.loads(line)
    method = msg.get("method")
    mid = msg.get("id")
    if method == "initialize":
        caps = msg["params"]["capabilities"]
        assert caps.get("elicitation") == {"form": {}, "url": {}}, caps
        send({"jsonrpc":"2.0","id":mid,"result":{
            "protocolVersion": msg["params"]["protocolVersion"],
            "capabilities": {"tools": {}, "prompts": {"listChanged": True},
                             "resources": {"listChanged": True}},
            "serverInfo": {"name":"mock","version":"1.0","title":"Mock"}}})
    elif method == "notifications/initialized":
        pass
    elif method == "tools/list":
        send({"jsonrpc":"2.0","id":mid,"result":{"tools":[
            {"name":"ask","inputSchema":{"type":"object"}},
            {"name":"auth","inputSchema":{"type":"object"}},
            {"name":"notify","inputSchema":{"type":"object"}}]}})
    elif method == "prompts/list":
        if "cursor" not in msg.get("params", {}):
            send({"jsonrpc":"2.0","id":mid,"result":{"nextCursor":"p2","prompts":[
                {"name":"greet","description":"Greet someone","arguments":[
                    {"name":"who","required":True},
                    {"name":"tone","description":"Tone"}]}]}})
        else:
            extra = {"name":"extra","description":"Extra"} if state["prompts"] > 1 else {"name":"second"}
            send({"jsonrpc":"2.0","id":mid,"result":{"prompts":[extra]}})
    elif method == "prompts/get":
        args = msg["params"].get("arguments", {})
        assert msg["params"]["name"] == "greet"
        send({"jsonrpc":"2.0","id":mid,"result":{"description":"Greet","messages":[
            {"role":"user","content":{"type":"text","text":"Hello " + args.get("who","?")}},
            {"role":"user","content":{"type":"resource","resource":{"uri":"file:///x","text":"embedded"}}},
            {"role":"assistant","content":{"type":"image","data":"AA==","mimeType":"image/png"}}]}})
    elif method == "resources/list":
        send({"jsonrpc":"2.0","id":mid,"result":{"resources":[
            {"name":"readme","uri":"file:///readme","description":"Read me","mimeType":"text/plain"}]}})
    elif method == "resources/templates/list":
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
    elif method == "resources/read":
        send({"jsonrpc":"2.0","id":mid,"result":{"contents":[
            {"uri":msg["params"]["uri"],"text":"file body","mimeType":"text/plain","_meta":{"a":1}},
            {"uri":msg["params"]["uri"],"blob":"AA==","mimeType":"application/octet-stream"}]}})
    elif method == "tools/call":
        name = msg["params"]["name"]
        if name == "ask":
            send({"jsonrpc":"2.0","id":"elicit-1","method":"elicitation/create","params":{
                "mode":"form","message":"Need input","requestedSchema":{
                    "type":"object","required":["name","color"],
                    "properties":{
                        "name":{"type":"string","title":"string","description":"Your name","minLength":1},
                        "age":{"type":"integer","minimum":0,"default":3},
                        "color":{"type":"string","enum":["r","g"],"enumNames":["Red","Green"]},
                        "tags":{"type":"array","items":{"enum":["a","b"]},"minItems":1},
                        "ok":{"type":"boolean","default":True}}}}})
            reply = json.loads(sys.stdin.readline())
            result = reply["result"]
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":False,"content":[
                {"type":"text","text":json.dumps(result, sort_keys=True)}]}})
        elif name == "auth":
            send({"jsonrpc":"2.0","id":"elicit-2","method":"elicitation/create","params":{
                "mode":"url","message":"Authorize","url":"https://example.com/auth","elicitationId":"e-9"}})
            reply = json.loads(sys.stdin.readline())
            send({"jsonrpc":"2.0","method":"notifications/elicitation/complete","params":{"elicitationId":"e-9"}})
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":False,"content":[
                {"type":"text","text":json.dumps(reply["result"], sort_keys=True)}]}})
        elif name == "notify":
            state["prompts"] = 2
            send({"jsonrpc":"2.0","method":"notifications/prompts/list_changed"})
            send({"jsonrpc":"2.0","method":"notifications/resources/list_changed"})
            send({"jsonrpc":"2.0","id":mid,"result":{"isError":False,"content":[
                {"type":"text","text":"notified"}]}})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

let write_file path content =
  let oc = open_out path in
  output_string oc content;
  close_out oc

let mkdir_p path =
  let rec go dir =
    if dir <> "" && dir <> "." && not (Sys.file_exists dir) then begin
      go (Filename.dirname dir);
      Unix.mkdir dir 0o755
    end
  in
  go path

let () =
  (* elicitation field mapping, pure *)
  let field =
    Mcp.to_elicitation_field "color"
      (match
         Json.parse
           {|{"type":"string","title":"string with format email","description":"Pick","oneOf":[{"const":"r","title":"Red"}]}|}
       with
       | Ok value -> value
       | Error _ -> Json.Null)
      true
  in
  eq "machine title falls back" "Pick"
    (Option.value ~default:"" field.title);
  check "oneOf options" (field.options = [ ("r", "Red") ]);
  check "required kept" field.required;

  (* parseArguments *)
  check "parse arguments"
    (Mcp_wiring.parse_arguments {|one "two words" 'three' [Image 2]|}
     = [ "one"; "two words"; "three"; "[Image 2]" ]);

  (* stdio server through the wiring registry *)
  let dir = Filename.temp_file "mcp-prompts-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "mock.py" in
  write_file script mock_server;
  let asks = ref [] in
  let replies = ref [] in
  let ask (request : Mcp.form_request) =
    asks := request :: !asks;
    if
      List.exists
        (fun (field : Auth_login.form_field) -> field.field_type = "external")
        request.fields
    then Mcp.Answered [ ("elicitation", Json.Bool true) ]
    else
      Mcp.Answered
        [
          ("name", Json.String "Ada");
          ("color", Json.String "r");
          ("tags", Json.Array [ Json.String "a" ]);
        ]
  in
  let config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "mock srv",
            Mcp.Local
              {
                command = [ "python3"; script ];
                cwd = None;
                environment = None;
                disabled = None;
                codemode = None;
                timeout = None;
                protocol = None;
                pool = None;
              } );
          ( "off",
            Mcp.Local
              {
                command = [ "python3"; script ];
                cwd = None;
                environment = None;
                disabled = Some true;
                codemode = None;
                timeout = None;
                protocol = None;
                pool = None;
              } );
        ];
    }
  in
  let registry =
    Mcp_wiring.create ~directory:dir
      ~credentials:(Credential.create_store ())
      ~elicitation_ask:ask
      ~elicitation_reply:(fun id -> replies := id :: !replies)
      config
  in
  ignore (Mcp_wiring.connect_all registry);
  let prompts = Mcp_wiring.prompts registry in
  check "prompts listed paginated"
    (List.map (fun (p : Mcp.prompt) -> p.name) prompts = [ "greet"; "second" ]);
  let greet = List.hd prompts in
  eq "prompt command name" "mock_srv:greet"
    (Mcp_wiring.prompt_command_name greet);
  (match Mcp_wiring.execute_prompt_command registry greet "" with
   | Error message ->
       eq "missing argument usage"
         "/mock_srv:greet needs who. Usage: /mock_srv:greet <who> [tone]"
         message
   | Ok _ -> failwith "missing argument should fail");
  (match Mcp_wiring.execute_prompt_command registry greet "Ada" with
   | Ok text -> eq "prompt command text" "Hello Ada\nembedded" text
   | Error message -> failwith ("prompt command: " ^ message));
  (match Mcp_wiring.prompt registry ~server:"nope" ~name:"greet" ~args:[] with
   | Error message -> eq "prompt not found server" "MCP server not found: nope" message
   | Ok _ -> failwith "unknown server should fail");
  (match Mcp_wiring.prompt registry ~server:"off" ~name:"greet" ~args:[] with
   | Ok None -> ()
   | _ -> failwith "unconnected prompt should be None");

  (* resources catalog: templates error lists empty *)
  (match Mcp_wiring.resources registry ~server:"mock srv" with
   | Ok catalog ->
       check "resource listed"
         (List.map (fun (r : Mcp.resource) -> r.uri) catalog.resources
          = [ "file:///readme" ]);
       check "templates empty on error" (catalog.templates = []);
       check "catalog json"
         (contains
            (Json.to_string (Mcp_wiring.catalog_json catalog))
            "\"uri\":\"file:///readme\"")
   | Error message -> failwith ("resources: " ^ message));
  (match Mcp_wiring.read_resource registry ~server:"mock srv" ~uri:"file:///readme" with
   | Ok (Some content) ->
       check "resource contents"
         (match content.contents with
          | [ Mcp.Resource_text { text = "file body"; meta = Some _; _ };
              Mcp.Resource_blob { blob = "AA=="; _ } ] -> true
          | _ -> false);
       check "resource content json"
         (contains
            (Json.to_string (Mcp_wiring.resource_content_json content))
            "\"type\":\"blob\"")
   | _ -> failwith "read_resource shape");

  (* elicitation form + url through tools/call *)
  let allow_all =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_test" ~policy:allow_all ()
  in
  let call name =
    Mcp_wiring.execute_calls registry context
      [ Tool_loop.call ~id:"call_1" ~name (Message.Object []) ]
  in
  (match call "mock_srv_ask" with
   | [ settled ] -> (
       match settled.outcome with
       | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
           check "elicitation accept content"
             (contains text "\"action\": \"accept\""
              && contains text "\"name\": \"Ada\"")
       | _ -> failwith "ask outcome shape")
   | _ -> failwith "ask settled shape");
  let form_ask =
    List.find
      (fun (request : Mcp.form_request) ->
        List.exists
          (fun (field : Auth_login.form_field) -> field.key = "name")
          request.fields)
      !asks
  in
  eq "form session sentinel" "global" form_ask.session_id;
  eq "form title" "mock srv is requesting input" form_ask.title;
  let name_field =
    List.find (fun (f : Auth_login.form_field) -> f.key = "name") form_ask.fields
  in
  eq "machine title description" "Your name"
    (Option.value ~default:"" name_field.title);
  let tags_field =
    List.find (fun (f : Auth_login.form_field) -> f.key = "tags") form_ask.fields
  in
  eq "array is multiselect" "multiselect" tags_field.field_type;
  check "multiselect options" (tags_field.options = [ ("a", "a"); ("b", "b") ]);
  (match call "mock_srv_auth" with
   | [ settled ] -> (
       match settled.outcome with
       | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
           check "url elicitation accept" (contains text "\"accept\"")
       | _ -> failwith "auth outcome shape")
   | _ -> failwith "auth settled shape");
  let url_ask =
    List.find
      (fun (request : Mcp.form_request) ->
        List.exists
          (fun (field : Auth_login.form_field) -> field.field_type = "external")
          request.fields)
      !asks
  in
  check "url form id" (url_ask.id <> None);
  check "url metadata elicitationID"
    (Json.find "elicitationID" url_ask.metadata = Some (Json.String "e-9"));
  (* completion notification arrived after the ask settled, so the
     pending form was already removed: no reply is sent *)
  check "complete after settle no reply" (!replies = []);

  (* list-changed marks stale, next prompts read relists *)
  ignore (call "mock_srv_notify");
  (* notifications are async: wait for both, generously, so a
     loaded machine does not flake the 2s budget *)
  let rec wait_changed event n =
    List.mem (event, "mock srv") registry.changed_events
    || (n > 0 && (Unix.sleepf 0.05; wait_changed event (n - 1)))
  in
  check "prompts changed recorded"
    (wait_changed "mcp.prompts.changed" 400);
  check "resources changed recorded"
    (wait_changed "mcp.resources.changed" 400);
  let prompts = Mcp_wiring.prompts registry in
  check "prompts relisted"
    (List.map (fun (p : Mcp.prompt) -> p.name) prompts = [ "extra"; "greet" ]);
  Mcp_wiring.close_all registry;

  (* markdown command scan + command.list merge *)
  let config_dir = Filename.concat dir ".opencode" in
  mkdir_p (Filename.concat config_dir "command/nested");
  mkdir_p (Filename.concat config_dir "commands");
  write_file
    (Filename.concat config_dir "command/deploy.md")
    "---\ndescription: Deploy it\nagent: build\nmodel: provider/model\nvariant: fast\n---\nDeploy $ARGUMENTS now\n";
  write_file
    (Filename.concat config_dir "command/nested/review.md")
    "Review $1 and $2\n";
  write_file
    (Filename.concat config_dir "commands/init.md")
    "---\ndescription: Custom init\nsubtask: true\n---\nInit template\n";
  write_file
    (Filename.concat config_dir "command/broken.md")
    "---\ndescription: [not, a, string]\n---\nBroken\n";
  let scanned = Server_seed.scan_markdown_commands config_dir in
  check "markdown names"
    (List.map (fun (c : Server_seed.markdown_command) -> c.name) scanned
     = [ "deploy"; "nested/review"; "init" ]);
  let deploy = List.hd scanned in
  eq "legacy variant joined" "provider/model#fast"
    (Option.value ~default:"" deploy.model);
  eq "template trimmed" "Deploy $ARGUMENTS now" deploy.template;
  let init = List.nth scanned 2 in
  check "subtask alias" (init.subagent = Some true);
  let entries =
    [
      Config_load.Document
        {
          path = None;
          info =
            {
              Config.empty with
              commands =
                Some
                  [
                    ( "ship",
                      Json.Object
                        [ ("description", Json.String "Ship it");
                          ("template", Json.String "Ship") ] );
                  ];
            };
        };
      Config_load.Directory config_dir;
    ]
  in
  let commands =
    Server_seed.commands_with ~entries ~mcp_prompts:prompts Config.empty
  in
  let names =
    List.filter_map
      (fun item ->
        match Json.find "name" item with
        | Some (Json.String name) -> Some name
        | _ -> None)
      commands
  in
  check "command.list merge"
    (names
     = [
         "init"; "review"; "goal"; "automation"; "mock_srv:extra"; "mock_srv:greet"; "ship";
         "deploy"; "nested/review";
       ]);
  let init_info = List.hd commands in
  check "markdown replaces builtin description"
    (Json.find "description" init_info = Some (Json.String "Custom init"));

  (* template evaluation *)
  let run_shell source =
    if source = "git branch" then Ok "main\n" else Error "boom"
  in
  (match
     Server_seed.evaluate_template ~run_shell "Review $1 in $2" "a b c"
   with
   | Ok text -> eq "last placeholder takes rest" "Review a in b c" text
   | Error message -> failwith message);
  (match Server_seed.evaluate_template ~run_shell "Do it" "please" with
   | Ok text -> eq "bare input appended" "Do it\n\nplease" text
   | Error message -> failwith message);
  (match
     Server_seed.evaluate_template ~run_shell "On !`git branch` go" ""
   with
   | Ok text -> eq "shell interpolation" "On main\n go" text
   | Error message -> failwith message);
  (match Server_seed.evaluate_template ~run_shell "On !`nope` go" "" with
   | Error message ->
       eq "shell failure wording"
         "Shell interpolation failed for \"nope\": boom" message
   | Ok _ -> failwith "shell failure should error");


  (* remote transport: prompts/resources + elicitation over SSE *)
  let remote_mock =
    {|
import json
from http.server import BaseHTTPRequestHandler, HTTPServer
class H(BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def reply(self, code, body=b"", ctype="application/json", extra=None):
        self.send_response(code)
        self.send_header("Content-Type", ctype)
        for k, v in (extra or {}).items(): self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def do_POST(self):
        raw = self.rfile.read(int(self.headers.get("Content-Length", 0)))
        msg = json.loads(raw)
        method, mid = msg.get("method"), msg.get("id")
        if method == "initialize":
            assert "elicitation" in msg["params"]["capabilities"]
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{
                "protocolVersion": msg["params"]["protocolVersion"],
                "capabilities": {"tools": {}, "prompts": {}, "resources": {}},
                "serverInfo": {"name":"remote","version":"1.0"}}}).encode()
            self.reply(200, body, extra={"Mcp-Session-Id": "sess-r"})
        elif method == "notifications/initialized":
            self.reply(202)
        elif method == "tools/list":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"tools":[
                {"name":"ask","inputSchema":{"type":"object"}}]}}).encode()
            self.reply(200, body)
        elif method == "prompts/list":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"prompts":[
                {"name":"hello","description":"Hello"}]}}).encode()
            self.reply(200, body)
        elif method == "resources/list":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"resources":[
                {"name":"doc","uri":"https://example.com/doc"}]}}).encode()
            self.reply(200, body)
        elif method == "resources/templates/list":
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"resourceTemplates":[
                {"name":"item","uriTemplate":"https://example.com/{id}"}]}}).encode()
            self.reply(200, body)
        elif method == "tools/call":
            # elicitation request and the call result in one SSE stream;
            # the client's answer arrives as a separate POST.
            events = [
                {"jsonrpc":"2.0","id":"elicit-r","method":"elicitation/create","params":{
                    "mode":"form","message":"Pick","requestedSchema":{
                        "type":"object","properties":{"choice":{"type":"string"}}}}},
                {"jsonrpc":"2.0","id":mid,"result":{"isError":False,"content":[
                    {"type":"text","text":"done"}]}}]
            payload = "".join("event: message\ndata: " + json.dumps(e) + "\n\n" for e in events)
            self.reply(200, payload.encode(), ctype="text/event-stream")
        elif mid == "elicit-r":
            assert msg["result"] == {"action":"accept","content":{"choice":"yes"}}, msg
            self.reply(202)
        else:
            body = json.dumps({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}}).encode()
            self.reply(200, body)
server = HTTPServer(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
|}
  in
  let remote_script = Filename.concat dir "remote_mock.py" in
  write_file remote_script remote_mock;
  let out_r, out_w = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; remote_script |] Unix.stdin
      out_w Unix.stderr
  in
  Unix.close out_w;
  let ic = Unix.in_channel_of_descr out_r in
  let port = int_of_string (String.trim (input_line ic)) in
  let remote_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "remote",
            Mcp.Remote
              {
                url = Printf.sprintf "http://127.0.0.1:%d/mcp" port;
                headers = None;
                oauth = Mcp.Oauth_disabled;
                identity = None;
                disabled = None;
                codemode = None;
                timeout = None;
                protocol = None;
                pool = None;
              } );
        ];
    }
  in
  let remote_registry =
    Mcp_wiring.create ~directory:dir
      ~credentials:(Credential.create_store ())
      ~elicitation_ask:(fun _ ->
        Mcp.Answered [ ("choice", Json.String "yes") ])
      remote_config
  in
  ignore (Mcp_wiring.connect_all remote_registry);
  check "remote prompts"
    (List.map (fun (p : Mcp.prompt) -> p.name)
       (Mcp_wiring.prompts remote_registry)
     = [ "hello" ]);
  (match Mcp_wiring.resources remote_registry ~server:"remote" with
   | Ok catalog ->
       check "remote resources+templates"
         (List.length catalog.resources = 1
          && List.length catalog.templates = 1)
   | Error message -> failwith ("remote resources: " ^ message));
  (match
     Mcp_wiring.execute_calls remote_registry context
       [ Tool_loop.call ~id:"call_r" ~name:"remote_ask" (Message.Object []) ]
   with
   | [ settled ] -> (
       match settled.outcome with
       | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
           eq "remote elicitation call" "done" text
       | _ -> failwith "remote ask outcome shape")
   | _ -> failwith "remote ask settled shape");
  Mcp_wiring.close_all remote_registry;
  Unix.kill pid Sys.sigterm;
  ignore (Unix.waitpid [] pid);

  print_endline "test_mcp_prompts ok"
