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
  let path = Filename.temp_file "mcp-ext-" suffix in
  let oc = open_out path in
  output_string oc text;
  close_out oc;
  path

(* Modern stdio mock offering Events, Skills and Apps tools. *)
let ext_server =
  {|
import hashlib, json, sys, threading
lock = threading.Lock()
def send(obj):
    with lock:
        sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
def reply(mid, result):
    result.setdefault("resultType", "complete")
    send({"jsonrpc":"2.0","id":mid,"result":result})
SKILL = "---\nname: pdf\ndescription: PDF tools\n---\n# PDF\n"
DIGEST = "sha256:" + hashlib.sha256(SKILL.encode()).hexdigest()
SKILL_ENTRY = {"uri":"skill://acme/pdf/SKILL.md",
  "frontmatter":{"name":"pdf","description":"PDF tools"},
  "resources":[{"uri":"skill://acme/pdf/SKILL.md","digest":DIGEST,"size":len(SKILL.encode())}]}
BAD_ENTRY = {"uri":"skill://acme/bad/SKILL.md",
  "frontmatter":{"name":"bad","description":"Bad"},
  "resources":[{"uri":"skill://acme/bad/SKILL.md","digest":"sha256:"+"0"*64,"size":len(SKILL.encode())}]}
TOOLS = [
  {"name":"chart","description":"Chart","inputSchema":{"type":"object","properties":{}},
   "_meta":{"ui":{"resourceUri":"ui://chart","visibility":["model","app"]}}},
  {"name":"chart_data","inputSchema":{"type":"object","properties":{}},
   "_meta":{"ui":{"visibility":["app"]}}},
  {"name":"echo","inputSchema":{"type":"object","properties":{"text":{"type":"string"}}}}]
EVENTS = [
  {"name":"tick","description":"Ticks","delivery":["push"],
   "inputSchema":{"type":"object","properties":{"channel":{"type":"string","x-mcp-header":"Channel"}},"required":["channel"]},
   "payloadSchema":{"type":"object","properties":{"n":{"type":"integer"}},"required":["n"]}},
  {"name":"broken"},
  {"name":"badheader","delivery":["push"],
   "inputSchema":{"type":"object","properties":{"x":{"type":"object","x-mcp-header":"X"}}},
   "payloadSchema":{"type":"object"}}]
for line in sys.stdin:
    line = line.strip()
    if not line: continue
    msg = json.loads(line)
    method, mid = msg.get("method"), msg.get("id")
    params = msg.get("params") or {}
    if method == "server/discover":
        meta = params.get("_meta") or {}
        caps = meta.get("io.modelcontextprotocol/clientCapabilities") or {}
        ext = caps.get("extensions") or {}
        assert "io.modelcontextprotocol/events" in ext, ext
        assert "io.modelcontextprotocol/skills" in ext, ext
        assert ext["io.modelcontextprotocol/ui"]["mimeTypes"] == ["text/html;profile=mcp-app"], ext
        reply(mid, {"supportedVersions":["2026-07-28"],
          "capabilities":{"tools":{},"resources":{},"extensions":{
            "io.modelcontextprotocol/events":{"listChanged":True},
            "io.modelcontextprotocol/skills":{},
            "io.modelcontextprotocol/ui":{"mimeTypes":["text/html;profile=mcp-app"]}}},
          "_meta":{"io.modelcontextprotocol/serverInfo":{"name":"ext","version":"1.0"}}})
    elif method == "subscriptions/listen":
        pass
    elif method == "tools/list":
        reply(mid, {"tools":TOOLS})
    elif method == "tools/call":
        name = params["name"]
        reply(mid, {"isError":False,
          "content":[{"type":"text","text":"called:" + name},
                     {"type":"image","data":"AA==","mimeType":"image/png"}],
          "structuredContent":{"name":name}})
    elif method == "prompts/list":
        reply(mid, {"prompts":[]})
    elif method == "events/list":
        if params.get("cursor") == "p2":
            reply(mid, {"events":[{"name":"tock","delivery":["push"],
              "inputSchema":{"type":"object","properties":{}},
              "payloadSchema":{"type":"object","properties":{}}}]})
        else:
            reply(mid, {"events":EVENTS,"nextCursor":"p2"})
    elif method == "events/stream":
        sub = str(mid)
        def note(m, p):
            p = dict(p); p["_meta"] = {"io.modelcontextprotocol/subscriptionId": sub}
            send({"jsonrpc":"2.0","method":m,"params":p})
        note("notifications/events/active", {"heartbeatMs":30000,"cursor":None})
        note("notifications/events/event", {"eventId":"e1","name":"tick",
          "timestamp":"2026-12-17T00:00:00Z","data":{"n":1},"cursor":"c1"})
        note("notifications/events/event", {"eventId":"e2","name":"tick",
          "timestamp":"2026-12-17T00:00:01Z","data":{"n":"bad"},"cursor":None})
        note("notifications/events/heartbeat", {"cursor":"c1"})
        note("notifications/events/error", {"error":{"code":-32000,"message":"wobble"}})
        reply(mid, {})
    elif method == "skills/list":
        reply(mid, {"skills":[SKILL_ENTRY, BAD_ENTRY, {"uri":"skill://x/SKILL.md"}]})
    elif method == "skills/get":
        reply(mid, {"skill":SKILL_ENTRY})
    elif method == "resources/read":
        uri = params["uri"]
        reply(mid, {"contents":[{"uri":uri,"mimeType":"text/markdown","text":SKILL}]})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

(* Legacy HTTP mock: transient 503 on first tools/list, mirrored
   header check + HeaderMismatch once, then session expiry. *)
let remote_server =
  {|
import json, sys
from http.server import BaseHTTPRequestHandler, HTTPServer
state = {"lists": 0, "calls": 0}
class H(BaseHTTPRequestHandler):
    def log_message(self, *a): pass
    def reply(self, status, obj=None, headers=None):
        body = json.dumps(obj).encode() if obj is not None else b""
        self.send_response(status)
        self.send_header("content-type", "application/json")
        for k, v in (headers or {}).items(): self.send_header(k, v)
        self.send_header("content-length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)
    def do_POST(self):
        msg = json.loads(self.rfile.read(int(self.headers["content-length"])))
        method, mid = msg.get("method"), msg.get("id")
        if method == "server/discover":
            self.reply(200, {"jsonrpc":"2.0","id":mid,"result":{
              "supportedVersions":["2026-07-28"],"resultType":"complete",
              "capabilities":{"tools":{}},
              "_meta":{"io.modelcontextprotocol/serverInfo":{"name":"web","version":"1.0"}}}},
              {"mcp-session-id":"sess-1"})
        elif method == "initialize":
            self.reply(200, {"jsonrpc":"2.0","id":mid,"result":{
              "protocolVersion": msg["params"]["protocolVersion"],
              "capabilities":{"tools":{}},
              "serverInfo":{"name":"web","version":"1.0"}}},
              {"mcp-session-id":"sess-1"})
        elif method == "notifications/initialized":
            self.reply(202)
        elif method == "tools/list":
            state["lists"] += 1
            if state["lists"] == 1:
                self.reply(503, {"error":"busy"})
            else:
                self.reply(200, {"jsonrpc":"2.0","id":mid,"result":{"tools":[
                  {"name":"route","inputSchema":{"type":"object","properties":{
                    "region":{"type":"string","x-mcp-header":"Region"},
                    "note":{"type":"string","x-mcp-header":"Note"}}}}]}})
        elif method == "tools/call":
            state["calls"] += 1
            if state["calls"] == 1:
                assert self.headers.get("Mcp-Param-Region") == "eu", dict(self.headers)
                assert self.headers.get("Mcp-Param-Note", "").startswith("=?base64?"), dict(self.headers)
                self.reply(200, {"jsonrpc":"2.0","id":mid,"error":{
                  "code":-32020,"message":"Header mismatch"}})
            elif state["calls"] == 2:
                self.reply(200, {"jsonrpc":"2.0","id":mid,"result":{
                  "isError":False,"content":[{"type":"text","text":"routed"}]}})
            else:
                self.reply(404, {"error":"gone"})
        elif mid is not None:
            self.reply(200, {"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
    def do_DELETE(self):
        self.reply(200)
server = HTTPServer(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
|}

let () =
  (* ---- pure: x-mcp-header validation + mirroring ---- *)
  let schema =
    parse
      {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"},
        "b":{"type":"integer","x-mcp-header":"B"},
        "c":{"type":"boolean","x-mcp-header":"C"}}}|}
  in
  (match Mcp.header_params schema with
   | Ok params ->
       check "header params" (List.length params = 3);
       let headers =
         Mcp.param_headers params
           (parse {|{"a":"plain","b":7,"c":true}|})
       in
       check "plain header" (List.assoc_opt "Mcp-Param-A" headers = Some "plain");
       check "int header" (List.assoc_opt "Mcp-Param-B" headers = Some "7");
       check "bool header" (List.assoc_opt "Mcp-Param-C" headers = Some "true");
       let encoded =
         Mcp.param_headers params (parse {|{"a":"héllo"}|})
       in
       check "base64 header"
         (match List.assoc_opt "Mcp-Param-A" encoded with
          | Some value ->
              String.length value > 11
              && String.sub value 0 9 = "=?base64?"
          | None -> false)
   | Error message -> failwith message);
  let expect_header_error name schema_text needle =
    match Mcp.header_params (parse schema_text) with
    | Ok _ -> failwith ("expected header error: " ^ name)
    | Error message ->
        check name
          (let n = String.length message and m = String.length needle in
           let rec loop i =
             i + m <= n && (String.sub message i m = needle || loop (i + 1))
           in
           loop 0)
  in
  expect_header_error "unreachable"
    {|{"type":"object","properties":{"a":{"type":"array","items":{"type":"string","x-mcp-header":"A"}}}}|}
    "only allowed on a property reached through properties";
  expect_header_error "bad type"
    {|{"type":"object","properties":{"a":{"type":"object","x-mcp-header":"A"}}}|}
    "needs a string, integer or boolean type";
  expect_header_error "duplicate"
    {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"},"b":{"type":"string","x-mcp-header":"a"}}}|}
    "is declared twice";
  expect_header_error "bad name"
    {|{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"bad name"}}}|}
    "is not a valid header name";
  (* ---- pure: app view ---- *)
  let tool =
    match
      Mcp.decode_tool ~server:"s" ~codemode:true
        (parse
           {|{"name":"t","inputSchema":{"type":"object"},
              "_meta":{"ui/resourceUri":"ui://legacy"}}|})
    with
    | Some tool -> tool
    | None -> failwith "decode tool"
  in
  let view = Mcp.app_view tool in
  check "legacy resource uri" (view.Mcp.resource_uri = Some "ui://legacy");
  check "default visibility" (view.Mcp.visibility = [ "model"; "app" ]);

  (* ---- wiring over the modern mock ---- *)
  let path = write_temp ".py" ext_server in
  let credentials = Credential.create_store () in
  let config =
    Mcp.decode_config
      (parse
         (Printf.sprintf
            {|{"servers":{"ext":{"type":"local","command":["python3",%S]}}}|}
            path))
  in
  let registry =
    Mcp_wiring.create ~directory:"/tmp" ~version:"2.5.1" ~credentials config
  in
  let statuses = Mcp_wiring.connect_all registry in
  (match (List.hd statuses).Mcp.status with
   | Mcp.Connected -> ()
   | Mcp.Failed message -> failwith ("connect failed: " ^ message)
   | Mcp.Needs_auth message -> failwith ("needs auth: " ^ message)
   | _ -> failwith "not connected");
  let names =
    List.map
      (fun (d : Tool_loop.definition) -> d.name)
      (Mcp_wiring.definitions registry)
  in
  check "app tool visible" (List.mem "ext_chart" names);
  check "app-only hidden" (not (List.mem "ext_chart_data" names));
  check "echo visible" (List.mem "ext_echo" names);
  (* skills loaded on connect, invalid entry skipped *)
  let skills = Mcp_wiring.skills registry in
  check "skills listed" (List.length skills = 2);
  let pdf =
    List.find (fun (_, s) -> Mcp.skill_name s = Some "pdf") skills |> snd
  in
  (match Mcp_wiring.read_skill registry ~server:"ext" pdf () with
   | Ok file ->
       check "skill file verified"
         (match file.Mcp.text with Some text -> String.length text > 0 | None -> false)
   | Error _ -> failwith "skill read");
  let bad =
    List.find (fun (_, s) -> Mcp.skill_name s = Some "bad") skills |> snd
  in
  (match Mcp_wiring.read_skill registry ~server:"ext" bad () with
   | Error (`Mismatch mismatch) ->
       check "digest mismatch" (mismatch.Mcp.check = `Digest)
   | _ -> failwith "expected digest mismatch");
  (match Mcp_wiring.get_skill registry ~server:"ext" ~uri:pdf.Mcp.uri with
   | Ok skill -> check "skills/get" (Mcp.skill_name skill = Some "pdf")
   | Error message -> failwith message);
  (* events: malformed + invalid-header types skipped, paginated *)
  (match Mcp_wiring.events_list registry ~server:"ext" with
   | Ok events ->
       eq "event types" "tick,tock"
         (String.concat "," (List.map (fun (e : Mcp.event_type) -> e.name) events))
   | Error message -> failwith message);
  let messages = ref [] in
  (match
     Mcp_wiring.events_stream registry ~server:"ext" ~name:"tick"
       ~arguments:(parse {|{"channel":"news"}|})
       ~on_message:(fun m -> messages := m :: !messages)
       ()
   with
   | Ok () -> ()
   | Error error -> failwith (Mcp.event_stream_error_to_string error));
  let messages = List.rev !messages in
  check ("stream messages " ^ string_of_int (List.length messages)) (List.length messages = 4);
  check "active first"
    (match List.hd messages with Mcp.Event_active _ -> true | _ -> false);
  check "one good event"
    (List.length
       (List.filter
          (function Mcp.Event_event _ -> true | _ -> false)
          messages)
     = 1);
  (* rejected check: unknown type *)
  (match
     Mcp_wiring.events_stream registry ~server:"ext" ~name:"nope"
       ~on_message:(fun _ -> ()) ()
   with
   | Error (Mcp.Event_rejected { code = -32023; _ }) -> ()
   | _ -> failwith "expected -32023 rejection");
  (* app_call: allow, decline, missing *)
  let authorize_allow ~action:_ ~resources:_ ~save:_ ~metadata:_ = `Allow in
  (match
     Mcp_wiring.app_call registry ~authorize:authorize_allow ~server:"ext"
       ~name:"chart_data" ~input:(parse {|{}|})
   with
   | Ok (Json.Object fields) ->
       check "app call ok"
         (List.assoc_opt "isError" fields = Some (Json.Bool false))
   | _ -> failwith "app call");
  let authorize_decline ~action:_ ~resources:_ ~save:_ ~metadata:_ = `Declined in
  (match
     Mcp_wiring.app_call registry ~authorize:authorize_decline ~server:"ext"
       ~name:"chart_data" ~input:(parse {|{}|})
   with
   | Error "The user declined the request" -> ()
   | _ -> failwith "app decline");
  (match
     Mcp_wiring.app_call registry ~authorize:authorize_allow ~server:"ext"
       ~name:"missing" ~input:(parse {|{}|})
   with
   | Error message ->
       eq "app missing"
         "MCP server \"ext\" has no tool \"missing\" its app can call" message
   | Ok _ -> failwith "app missing should fail");
  (* app_resource: ui:// free, other asks *)
  (match
     Mcp_wiring.app_resource registry ~authorize:authorize_decline
       ~server:"ext" ~uri:"ui://chart"
   with
   | Ok _ -> ()
   | Error message -> failwith message);
  Mcp_wiring.close_all registry;
  print_endline "local ok"; flush stdout;

  (* ---- remote: transient retry, header mirroring, expiry ---- *)
  let remote_path = write_temp ".py" remote_server in
  let start_mock () =
    let read_fd, write_fd = Unix.pipe () in
    let pid =
      Unix.create_process "python3" [| "python3"; remote_path |] Unix.stdin
        write_fd Unix.stderr
    in
    Unix.close write_fd;
    let ic = Unix.in_channel_of_descr read_fd in
    let port = int_of_string (String.trim (input_line ic)) in
    (pid, port)
  in
  let mock_pid, port = start_mock () in
  let url = Printf.sprintf "http://127.0.0.1:%d/mcp" port in
  let remote_config =
    match
      Mcp.decode_config
        (parse
           (Printf.sprintf
              {|{"servers":{"web":{"type":"remote","url":%S,"protocol":"2026-07-28"}}}|}
              url))
    with
    | { Mcp.servers = [ (_, Mcp.Remote remote) ]; _ } -> remote
    | _ -> failwith "remote config"
  in
  let expired = ref 0 in
  (match
     Mcp_remote.connect_remote ~version:"2.5.1"
       ~on_session_expired:(fun () -> incr expired)
       ~directory:"/tmp" ~name:"web" ~global_timeout:None remote_config
   with
   | Error error -> failwith (Mcp_remote.error_to_string error)
   | Ok client ->
       (match Mcp_remote.tools_list ~timeout_ms:10_000 client with
        | Ok tools -> check "transient retry list" (List.length tools = 1)
        | Error error -> failwith (Mcp_remote.error_to_string error));
       (match
          Mcp_remote.tools_call ~timeout_ms:10_000 client ~name:"route"
            ~arguments:(Some (parse {|{"region":"eu","note":"héllo"}|}))
        with
        | Ok result -> check "header mismatch retried" (not result.Mcp.is_error)
        | Error error -> failwith (Mcp_remote.error_to_string error));
       Mcp_remote.close client);
  Unix.kill mock_pid Sys.sigkill;
  ignore (Unix.waitpid [] mock_pid);
  print_endline "modern remote ok"; flush stdout;
  (* legacy session expiry + interrupted, on a fresh mock *)
  let mock2_pid, port2 = start_mock () in
  let legacy_config =
    match
      Mcp.decode_config
        (parse
           (Printf.sprintf
              {|{"servers":{"web":{"type":"remote","url":"http://127.0.0.1:%d/mcp","protocol":"legacy"}}}|}
              port2))
    with
    | { Mcp.servers = [ (_, Mcp.Remote remote) ]; _ } -> remote
    | _ -> failwith "legacy config"
  in
  (match
     Mcp_remote.connect_remote ~version:"2.5.1"
       ~on_session_expired:(fun () -> incr expired)
       ~directory:"/tmp" ~name:"web" ~global_timeout:None legacy_config
   with
   | Error error -> failwith (Mcp_remote.error_to_string error)
   | Ok client ->
       ignore (Mcp_remote.tools_list ~timeout_ms:10_000 client);
       ignore
         (Mcp_remote.tools_call ~timeout_ms:10_000 client ~name:"route"
            ~arguments:(Some (parse {|{"region":"eu","note":"héllo"}|})));
       ignore
         (Mcp_remote.tools_call ~timeout_ms:10_000 client ~name:"route"
            ~arguments:(Some (parse {|{}|})));
       (match
          Mcp_remote.tools_call ~timeout_ms:10_000 client ~name:"route"
            ~arguments:(Some (parse {|{}|}))
        with
        | Error (Mcp_remote.Session_expired _) -> ()
        | _ -> failwith "expected session expired");
       check "expiry reported once" (!expired = 1);
       (match
          Mcp_remote.tools_call ~timeout_ms:10_000 client ~name:"route"
            ~arguments:(Some (parse {|{}|}))
        with
        | Error (Mcp_remote.Request_interrupted _) -> ()
        | _ -> failwith "expected request interrupted");
       Mcp_remote.close client);
  Unix.kill mock2_pid Sys.sigkill;
  ignore (Unix.waitpid [] mock2_pid);
  print_endline "test_mcp_ext ok"
