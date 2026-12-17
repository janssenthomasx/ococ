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

let wait_for name condition =
  let deadline = Unix.gettimeofday () +. 10.0 in
  let rec loop () =
    if condition () then ()
    else if Unix.gettimeofday () > deadline then
      failwith ("timed out waiting: " ^ name)
    else begin
      Thread.delay 0.01;
      loop ()
    end
  in
  loop ()

let write_file path content =
  let oc = open_out path in
  output_string oc content;
  close_out oc

let read_file path =
  let ic = open_in path in
  let text = really_input_string ic (in_channel_length ic) in
  close_in ic;
  text

let count_lines path =
  if Sys.file_exists path then
    read_file path |> String.split_on_char '\n'
    |> List.filter (fun line -> String.trim line <> "")
    |> List.length
  else 0

(* Modern (2026-07-28) stdio mock: server/discover with envelope
   check, subscriptions/listen (first listen closed by the
   server, second held; a change tool announces tools), tools
   that ask for input via input_required (form, url, roots).
   Each spawn appends to $MCP2_SPAWNS, each tools/list to
   $MCP2_LISTS. A server that declares no roots capability is
   refused at discover when MCP2_NEEDS_ROOT=1. *)
let modern_server =
  {|
import json, os, sys, threading, time
out_lock = threading.Lock()
def send(obj):
    with out_lock:
        sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
def mark(path):
    if path:
        with open(path, "a") as f: f.write("x\n")
mark(os.environ.get("MCP2_SPAWNS"))
state = {"added": [], "listens": 0}
def reply(mid, result):
    result.setdefault("resultType", "complete")
    send({"jsonrpc":"2.0","id":mid,"result":result})
for line in sys.stdin:
    line = line.strip()
    if not line: continue
    msg = json.loads(line)
    method = msg.get("method"); mid = msg.get("id")
    params = msg.get("params") or {}
    meta = params.get("_meta") or {}
    if method == "server/discover":
        if os.environ.get("MCP2_DELAY"): time.sleep(float(os.environ["MCP2_DELAY"]))
        caps = meta.get("io.modelcontextprotocol/clientCapabilities") or {}
        assert meta.get("io.modelcontextprotocol/protocolVersion") == "2026-07-28", meta
        if os.environ.get("MCP2_NEEDS_ROOT") and "roots" not in caps:
            send({"jsonrpc":"2.0","id":mid,"error":{"code":-32602,"message":"a root is required"}})
        else:
            reply(mid, {"supportedVersions":[os.environ.get("MCP2_VERSION","2026-07-28")],
                "capabilities":{"tools":{"listChanged":True},"prompts":{"listChanged":True},"resources":{}},
                "instructions":"Use the modern tools.",
                "_meta":{"io.modelcontextprotocol/serverInfo":{"name":"modern","version":"1.0","title":"Modern"}}})
    elif method == "subscriptions/listen":
        state["listens"] += 1
        send({"jsonrpc":"2.0","method":"notifications/subscriptions/acknowledged",
              "params":{"notifications":params.get("notifications"),
                        "_meta":{"io.modelcontextprotocol/subscriptionId":mid}}})
        state["listen_id"] = mid
        if state["listens"] == 1 and os.environ.get("MCP2_CLOSE_LISTEN"):
            reply(mid, {})
    elif method == "tools/list":
        mark(os.environ.get("MCP2_LISTS"))
        tools = [{"name":n,"inputSchema":{"type":"object"}}
                 for n in ["echo","ask","confirm","roots","change","raceask"] + state["added"]]
        reply(mid, {"tools":tools})
    elif method == "prompts/list":
        reply(mid, {"prompts":[{"name":"greet","arguments":[{"name":"who","required":True}]}]})
    elif method == "tools/call":
        name = params.get("name"); responses = params.get("inputResponses")
        if name == "echo":
            reply(mid, {"content":[{"type":"text","text":"hi"}],
                        "structuredContent":{"progress":"progressToken" in meta,
                                             "session":meta.get("ai.opencode/sessionID")}})
        elif name == "ask" and not responses:
            reply(mid, {"resultType":"input_required","requestState":"st-1",
                "inputRequests":{"form":{"method":"elicitation/create","params":{
                    "mode":"form","message":"Pick","requestedSchema":{
                        "type":"object","required":["name"],
                        "properties":{"name":{"type":"string","title":"Name"}}}}}}})
        elif name == "ask":
            assert params.get("requestState") == "st-1", params
            reply(mid, {"content":[],"structuredContent":responses["form"]})
        elif name == "confirm" and not responses:
            reply(mid, {"resultType":"input_required",
                "inputRequests":{"auth":{"method":"elicitation/create","params":{
                    "mode":"url","message":"Authorize","url":"https://example.com/auth"}}}})
        elif name == "confirm":
            reply(mid, {"content":[],"structuredContent":{"action":responses["auth"]["action"]}})
        elif name == "roots" and not responses:
            reply(mid, {"resultType":"input_required",
                "inputRequests":{"roots":{"method":"roots/list","params":{}}}})
        elif name == "roots":
            reply(mid, {"content":[],"structuredContent":responses["roots"]})
        elif name == "raceask":
            send({"jsonrpc":"2.0","id":"e-race","method":"elicitation/create","params":{
                "mode":"form","message":"Pick","requestedSchema":{
                    "type":"object","required":["name"],
                    "properties":{"name":{"type":"string","title":"Name"}}}}})
            resp = json.loads(sys.stdin.readline())
            reply(mid, {"content":[],"structuredContent":resp.get("result")})
        elif name == "change":
            state["added"].append("added_%d" % (len(state["added"]) + 1))
            send({"jsonrpc":"2.0","method":"notifications/tools/list_changed",
                  "params":{"_meta":{"io.modelcontextprotocol/subscriptionId":state.get("listen_id")}}})
            reply(mid, {"content":[{"type":"text","text":"changed"}]})
        else:
            reply(mid, {"content":[{"type":"text","text":name}]})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

(* Legacy stdio mock that exits on the discover probe (Python
   SDK 1.3 does), so auto must respawn for initialize. *)
let legacy_exit_server =
  {|
import json, sys
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
for line in sys.stdin:
    msg = json.loads(line)
    method = msg.get("method"); mid = msg.get("id")
    if method == "server/discover":
        sys.exit(1)
    elif method == "initialize":
        send({"jsonrpc":"2.0","id":mid,"result":{
            "protocolVersion":msg["params"]["protocolVersion"],
            "capabilities":{"tools":{}},
            "serverInfo":{"name":"legacy","version":"1.0"}}})
    elif method == "tools/list":
        send({"jsonrpc":"2.0","id":mid,"result":{"tools":[
            {"name":"echo","inputSchema":{"type":"object"}}]}})
    elif method == "tools/call":
        send({"jsonrpc":"2.0","id":mid,"result":{"content":[
            {"type":"text","text":"legacy"}]}})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

(* Legacy URL elicitation settled by the completion
   notification while the form is still open (async). *)
let legacy_url_server =
  {|
import json, sys, threading, time
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
for line in sys.stdin:
    msg = json.loads(line)
    method = msg.get("method"); mid = msg.get("id")
    if method == "initialize":
        send({"jsonrpc":"2.0","id":mid,"result":{
            "protocolVersion":msg["params"]["protocolVersion"],
            "capabilities":{"tools":{}},
            "serverInfo":{"name":"legacy","version":"1.0"}}})
    elif method == "tools/call":
        send({"jsonrpc":"2.0","id":"e1","method":"elicitation/create","params":{
            "mode":"url","message":"Authorize","url":"https://example.com/a",
            "elicitationId":"e-1"}})
        def complete():
            time.sleep(0.2)
            send({"jsonrpc":"2.0","method":"notifications/elicitation/complete",
                  "params":{"elicitationId":"e-1"}})
        threading.Thread(target=complete, daemon=True).start()
        reply = json.loads(sys.stdin.readline())
        send({"jsonrpc":"2.0","id":mid,"result":{"content":[
            {"type":"text","text":json.dumps(reply["result"], sort_keys=True)}]}})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

(* Modern remote mock over HTTP: discover, tools, input_required,
   subscriptions/listen held open as SSE; counts tools/list. *)
let remote_server =
  {|
import json, os, sys, threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
state = {"lists": 0, "added": []}
class Handler(BaseHTTPRequestHandler):
    def log_message(self, *args): pass
    def do_GET(self):
        self.send_response(405); self.end_headers()
    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        method = body.get("method"); mid = body.get("id")
        params = body.get("params") or {}
        def reply(result):
            result.setdefault("resultType", "complete")
            payload = json.dumps({"jsonrpc":"2.0","id":mid,
                "result":result}).encode()
            self.send_response(200)
            self.send_header("content-type", "application/json")
            self.send_header("content-length", str(len(payload)))
            self.end_headers(); self.wfile.write(payload)
        if method == "server/discover":
            reply({"supportedVersions":["2026-07-28"],
                   "capabilities":{"tools":{"listChanged":True}},
                   "_meta":{"io.modelcontextprotocol/serverInfo":
                            {"name":"remote","version":"1.0","title":"Remote"}}})
        elif method == "subscriptions/listen":
            self.send_response(200)
            self.send_header("content-type", "text/event-stream")
            self.end_headers()
            ack = {"jsonrpc":"2.0","method":"notifications/subscriptions/acknowledged",
                   "params":{"notifications":params.get("notifications"),
                             "_meta":{"io.modelcontextprotocol/subscriptionId":mid}}}
            self.wfile.write(("data: " + json.dumps(ack) + "\n\n").encode())
            self.wfile.flush()
            try:
                while True:
                    threading.Event().wait(30)
            except Exception:
                pass
        elif method == "tools/list":
            state["lists"] += 1
            with open(os.environ["MCP2_LISTS"], "w") as f: f.write(str(state["lists"]))
            reply({"tools":[{"name":"echo","inputSchema":{"type":"object"}},
                            {"name":"ask","inputSchema":{"type":"object"}}]})
        elif method == "tools/call":
            if params.get("name") == "ask" and not params.get("inputResponses"):
                reply({"resultType":"input_required",
                    "inputRequests":{"form":{"method":"elicitation/create","params":{
                        "mode":"form","message":"Pick","requestedSchema":{
                            "type":"object","required":["name"],
                            "properties":{"name":{"type":"string"}}}}}}})
            elif params.get("name") == "ask":
                reply({"content":[],"structuredContent":params["inputResponses"]["form"]})
            else:
                reply({"content":[{"type":"text","text":"remote"}]})
        else:
            reply({})
server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
print(server.server_address[1], flush=True)
server.serve_forever()
|}

let local_config ?(protocol = None) ?(pool = None) ?cwd
    ?environment command :
    Mcp.local =
  {
    command;
    cwd;
    environment = environment;
    disabled = None;
    codemode = None;
    timeout = None;
    protocol;
    pool;
  }

let () =
  Random.self_init ();
  let dir = Filename.temp_file "mcp2-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let modern_script = Filename.concat dir "modern.py" in
  write_file modern_script modern_server;
  let legacy_script = Filename.concat dir "legacy.py" in
  write_file legacy_script legacy_exit_server;
  let url_script = Filename.concat dir "url.py" in
  write_file url_script legacy_url_server;

  (* ---- modern stdio: discover, envelope, input_required ---- *)
  let asks = ref [] in
  let handler : Mcp.elicitation_handler =
    {
      ask =
        (fun request ->
          asks := request :: !asks;
          if
            List.exists
              (fun (field : Auth_login.form_field) ->
                field.field_type = "external")
              request.fields
          then Mcp.Answered [ ("elicitation", Json.Bool true) ]
          else Mcp.Answered [ ("name", Json.String "Ada") ]);
      complete = (fun ~server:_ ~elicitation_id:_ -> ());
      new_form_id = (fun () -> "frm_test");
    }
  in
  let spawns = Filename.concat dir "spawns" in
  let lists = Filename.concat dir "lists" in
  let modern_local =
    local_config ~protocol:(Some Mcp.V2026_07_28)
      ~environment:[ ("MCP2_SPAWNS", spawns); ("MCP2_LISTS", lists) ]
      [ "python3"; modern_script ]
  in
  (match
     Mcp.connect_local ~version:"2.5.1" ~elicitation:handler ~directory:dir
       ~name:"modern" ~global_timeout:None modern_local
   with
   | Error message -> failwith ("modern connect: " ^ message)
   | Ok client ->
       check "modern negotiated" client.modern;
       check "modern version" (client.protocol_version = Some "2026-07-28");
       eq "modern title" "Modern"
         (Option.value ~default:"" (Mcp.server_title client));
       eq "modern instructions" "Use the modern tools."
         (Option.value ~default:"" (Mcp.instructions client));
       (match
          Mcp.tools_call ~session_id:"ses_1" ~timeout_ms:5000 client
            ~name:"echo" ~arguments:None
        with
        | Ok result ->
            check "progress token sent"
              (contains
                 (Json.to_string (Option.get result.structured))
                 "\"progress\":true");
            check "session meta kept"
              (contains
                 (Json.to_string (Option.get result.structured))
                 "ses_1")
        | Error message -> failwith ("echo: " ^ message));
       (match
          Mcp.tools_call ~timeout_ms:5000 client ~name:"ask" ~arguments:None
        with
        | Ok result ->
            eq "form elicitation answered" {|{"action":"accept","content":{"name":"Ada"}}|}
              (Json.to_string (Option.get result.structured))
        | Error message -> failwith ("ask: " ^ message));
       (match
          Mcp.tools_call ~timeout_ms:5000 client ~name:"confirm"
            ~arguments:None
        with
        | Ok result ->
            eq "url elicitation answered" {|{"action":"accept"}|}
              (Json.to_string (Option.get result.structured))
        | Error message -> failwith ("confirm: " ^ message));
       (match
          Mcp.tools_call ~timeout_ms:5000 client ~name:"roots"
            ~arguments:None
        with
        | Ok result ->
            check "roots answered"
              (contains
                 (Json.to_string (Option.get result.structured))
                 ("file://" ^ dir))
        | Error message -> failwith ("roots: " ^ message));
       Mcp.close client);

  (* pinned modern against a legacy server names what it supports *)
  (match
     Mcp.connect_local ~directory:dir ~name:"legacy" ~global_timeout:None
       (local_config ~protocol:(Some Mcp.V2026_07_28)
          ~environment:[ ("MCP2_VERSION", "2025-11-25") ]
          [ "python3"; modern_script ])
   with
   | Ok _ -> failwith "pinned modern should fail"
   | Error message ->
       check "unsupported wording"
         (contains message "Set \"protocol\" for this server"));

  (* auto: process exits on the probe, respawned for initialize *)
  (match
     Mcp.connect_local ~directory:dir ~name:"legacy" ~global_timeout:None
       (local_config [ "python3"; legacy_script ])
   with
   | Error message -> failwith ("auto legacy connect: " ^ message)
   | Ok client ->
       check "auto fell back to legacy" (not client.modern);
       check "legacy version" (client.protocol_version = Some "2025-11-25");
       Mcp.close client);

  (* async elicitation: completion notification settles the form *)
  let completed = ref false in
  let async_handler : Mcp.elicitation_handler =
    {
      ask =
        (fun _ ->
          wait_for "elicitation complete" (fun () -> !completed);
          Mcp.Answered [ ("elicitation", Json.Bool true) ]);
      complete =
        (fun ~server:_ ~elicitation_id:_ -> completed := true);
      new_form_id = (fun () -> "frm_async");
    }
  in
  (match
     Mcp.connect_local ~elicitation:async_handler ~directory:dir
       ~name:"legacy" ~global_timeout:None
       (local_config ~protocol:(Some Mcp.Legacy) [ "python3"; url_script ])
   with
   | Error message -> failwith ("url connect: " ^ message)
   | Ok client -> (
       match
         Mcp.tools_call ~timeout_ms:5000 client ~name:"auth" ~arguments:None
       with
       | Ok result ->
           check "url form settled by complete"
             (result.content = [ Mcp.Text {|{"action": "accept"}|} ]);
           Mcp.close client
       | Error message -> failwith ("auth call: " ^ message)));

  (* ---- pool keys ---- *)
  let remote_a : Mcp.server_config =
    Mcp.Remote
      {
        url = "https://mcp.example.com/mcp";
        headers = Some [ ("a", "hunter2") ];
        oauth = Mcp.Oauth_default;
        identity = None;
        disabled = Some true;
        codemode = None;
        timeout = None;
        protocol = None;
        pool = Some false;
      }
  in
  let remote_b : Mcp.server_config =
    Mcp.Remote
      {
        url = "https://mcp.example.com/mcp";
        headers = Some [ ("a", "hunter2") ];
        oauth = Mcp.Oauth_config
          {
            client_id = None;
            client_secret = None;
            scope = None;
            callback_port = None;
            redirect_uri = None;
            auth_server_metadata_url = None;
          };
        identity = None;
        disabled = None;
        codemode = Some true;
        timeout = Some Mcp.no_timeout;
        protocol = Some Mcp.Auto;
        pool = Some true;
      }
  in
  let key_a = Mcp_wiring.pool_key_of ~version:"2.5.1" remote_a in
  eq "equivalent remote keys" key_a
    (Mcp_wiring.pool_key_of ~version:"2.5.1" remote_b);
  check "key hides secret" (not (contains key_a "hunter2"));
  check "credential changes key"
    (Mcp_wiring.pool_key_of ~version:"2.5.1" ~credential_id:"cred_a" remote_a
    <> key_a);
  let local_a =
    Mcp.Local (local_config ~pool:(Some true) [ "server" ])
  in
  eq "equivalent local keys"
    (Mcp_wiring.pool_key_of ~version:"2.5.1" ~cwd:"/a" local_a)
    (Mcp_wiring.pool_key_of ~version:"2.5.1" ~cwd:"/a"
       (Mcp.Local
          (local_config ~pool:(Some false) ~protocol:(Some Mcp.Auto)
             ~environment:[] [ "server" ])));
  check "cwd changes local key"
    (Mcp_wiring.pool_key_of ~version:"2.5.1" ~cwd:"/b" local_a
    <> Mcp_wiring.pool_key_of ~version:"2.5.1" ~cwd:"/a" local_a);

  (* ---- pooled local modern: one process, one list, broadcast ---- *)
  let pool_spawns = Filename.concat dir "pool-spawns" in
  let pool_lists = Filename.concat dir "pool-lists" in
  let pooled_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "modern",
            Mcp.Local
              (local_config ~pool:(Some true) ~cwd:dir
                 ~environment:[
                        ("MCP2_SPAWNS", pool_spawns);
                        ("MCP2_LISTS", pool_lists);
                        ("MCP2_CLOSE_LISTEN", "1");
                      ]
                 [ "python3"; modern_script ]) );
        ];
    }
  in
  let make_registry () =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ())
      ~elicitation_ask:handler.ask pooled_config
  in
  let a = make_registry () in
  let b = make_registry () in
  ignore (Mcp_wiring.connect_all a);
  ignore (Mcp_wiring.connect_all b);
  check "pooled one spawn" (count_lines pool_spawns = 1);
  check "pooled one tools list" (count_lines pool_lists = 1);
  check "both connected"
    (List.for_all
       (fun registry ->
         (List.hd (Mcp_wiring.statuses registry)).status = Mcp.Connected)
       [ a; b ]);
  (* list_changed on the shared connection relists for holders;
     the first listen was closed by the server and reopened. *)
  let server_a = List.hd a.servers in
  (match server_a.connection with
   | Some (Mcp_wiring.Local_client client) ->
       wait_for "listen reopened" (fun () -> client.listen_id <> None);
       (match
          Mcp.tools_call ~timeout_ms:5000 client ~name:"change"
            ~arguments:None
        with
        | Ok _ -> ()
        | Error message -> failwith ("change: " ^ message))
   | _ -> failwith "expected local client");
  wait_for "added tool broadcast" (fun () ->
      List.exists
        (fun (tool : Mcp.tool) -> tool.name = "added_1")
        (Mcp_wiring.all_tools b));
  check "tools changed event"
    (List.mem ("mcp.tools.changed", "modern") b.changed_events);
  (* roots on a shared connection are refused *)
  let allow_all =
    Permission.from_rules
      [ [ { Permission.action = "*"; resource = "*"; effect = Permission.Allow } ] ]
  in
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_pool"
      ~policy:allow_all ()
  in
  (match
     Mcp_wiring.execute a context
       (Tool_loop.call ~id:"call_roots" ~name:"modern_roots"
          (Message.Object []))
   with
   | Some settled ->
       check "shared roots refused"
         (match settled.outcome with
          | Tool_loop.Failed failure -> contains failure.message "roots/list"
          | _ -> false)
   | None -> failwith "roots tool not dispatched");
  (* last holder to let go closes the process *)
  Mcp_wiring.close_all a;
  check "still listed after one leaves" (count_lines pool_spawns = 1);
  Mcp_wiring.close_all b;
  Thread.delay 0.2;
  let c = make_registry () in
  ignore (Mcp_wiring.connect_all c);
  check "new spawn after last leaves" (count_lines pool_spawns = 2);
  Mcp_wiring.close_all c;

  (* pooled legacy: never shared, each registry its own process *)
  let legacy_spawns = Filename.concat dir "legacy-spawns" in
  let legacy_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "legacy",
            Mcp.Local
              (local_config ~pool:(Some true) ~cwd:dir
                 [ "python3"; legacy_script ]) );
        ];
    }
  in
  ignore legacy_spawns;
  let make_legacy () =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) legacy_config
  in
  let la = make_legacy () in
  let lb = make_legacy () in
  ignore (Mcp_wiring.connect_all la);
  ignore (Mcp_wiring.connect_all lb);
  check "legacy pooled both connected"
    (List.for_all
       (fun registry ->
         (List.hd (Mcp_wiring.statuses registry)).status = Mcp.Connected)
       [ la; lb ]);
  check "legacy not shared"
    (not (List.hd la.servers).shared && not (List.hd lb.servers).shared);
  Mcp_wiring.close_all la;
  Mcp_wiring.close_all lb;

  (* pooled refusal: needs roots, private connection succeeds *)
  let refused_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "needy",
            Mcp.Local
              (local_config ~pool:(Some true) ~cwd:dir
                 ~environment:[ ("MCP2_NEEDS_ROOT", "1") ]
                 [ "python3"; modern_script ]) );
        ];
    }
  in
  let make_refused () =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) refused_config
  in
  let ra = make_refused () in
  let rb = make_refused () in
  ignore (Mcp_wiring.connect_all ra);
  ignore (Mcp_wiring.connect_all rb);
  check "refused pooled connects privately"
    (List.for_all
       (fun registry ->
         (List.hd (Mcp_wiring.statuses registry)).status = Mcp.Connected
         && not (List.hd registry.servers).shared)
       [ ra; rb ]);
  Mcp_wiring.close_all ra;
  Mcp_wiring.close_all rb;

  (* ---- modern remote + pooled remote ---- *)
  let remote_script = Filename.concat dir "remote.py" in
  write_file remote_script remote_server;
  let remote_lists = Filename.concat dir "remote-lists" in
  let env =
    Array.append (Unix.environment ())
      [| "MCP2_LISTS=" ^ remote_lists |]
  in
  let port_r, port_w = Unix.pipe () in
  let pid =
    Unix.create_process_env "python3" [| "python3"; remote_script |] env
      Unix.stdin port_w Unix.stderr
  in
  Unix.close port_w;
  let port_line =
    let buf = Buffer.create 16 in
    let chunk = Bytes.create 1 in
    let rec loop () =
      match Unix.read port_r chunk 0 1 with
      | 0 -> ()
      | _ ->
          if Bytes.get chunk 0 = '\n' then ()
          else begin
            Buffer.add_char buf (Bytes.get chunk 0);
            loop ()
          end
    in
    loop ();
    Buffer.contents buf
  in
  Unix.close port_r;
  let url = "http://127.0.0.1:" ^ String.trim port_line ^ "/mcp" in
  let remote_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "remote",
            Mcp.Remote
              {
                url;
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
  let make_remote () =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ())
      ~elicitation_ask:handler.ask remote_config
  in
  let ma = make_remote () in
  let mb = make_remote () in
  ignore (Mcp_wiring.connect_all ma);
  ignore (Mcp_wiring.connect_all mb);
  check "remote pooled connected"
    (List.for_all
       (fun registry ->
         (List.hd (Mcp_wiring.statuses registry)).status = Mcp.Connected
         && (List.hd registry.servers).shared)
       [ ma; mb ]);
  eq "remote one tools list" "1" (String.trim (read_file remote_lists));
  let context =
    Tool_loop.make_context ~cwd:dir ~session_id:"ses_remote"
      ~policy:allow_all ()
  in
  (match
     Mcp_wiring.execute mb context
       (Tool_loop.call ~id:"call_ask" ~name:"remote_ask" (Message.Object []))
   with
   | Some settled ->
       check "remote input_required answered"
         (match settled.outcome with
          | Tool_loop.Completed _ -> true
          | _ -> false)
   | None -> failwith "remote ask not dispatched");
  Mcp_wiring.close_all ma;
  Mcp_wiring.close_all mb;
  (try Unix.kill pid Sys.sigterm with _ -> ());

  (* ---- resilience: retry backoff, saved key/codec, prune ---- *)
  let r1 = Mcp_resilience.next_retry None 1000 in
  check "retry 1s" (r1.failures = 1 && r1.retry_at = 2000);
  let r2 = Mcp_resilience.next_retry (Some r1) 2000 in
  check "retry 2s" (r2.failures = 2 && r2.retry_at = 4000);
  let r_big =
    Mcp_resilience.next_retry (Some { failures = 9; retry_at = 0 }) 0
  in
  check "retry capped 10s" (r_big.retry_at = 10_000);
  (match Mcp_resilience.next_cold_start_retry None 0 with
   | Some cold -> check "cold 2s" (cold.retry_at = 2000)
   | None -> failwith "cold retry missing");
  check "cold exhausted"
    (Mcp_resilience.next_cold_start_retry
       (Some { failures = 6; retry_at = 0 }) 0
     = None);
  let saved_config =
    Mcp.Local (local_config ~cwd:dir [ "python3"; modern_script ])
  in
  let saved_key = Mcp_resilience.saved_key ~cwd:dir saved_config in
  check "saved key prefix"
    (String.length saved_key > 10
    && String.sub saved_key 0 10 = "mcp/tools/");
  check "saved key stable"
    (saved_key = Mcp_resilience.saved_key ~cwd:dir saved_config);
  check "saved key cwd matters"
    (saved_key <> Mcp_resilience.saved_key ~cwd:"/elsewhere" saved_config);
  let retained : Mcp_resilience.retained =
    {
      tools =
        [
          {
            Mcp.server = "modern";
            name = "echo";
            title = Some "Echo";
            description = None;
            input_schema =
              Json.Object [ ("type", Json.String "object") ];
            output_schema = None;
            annotations = None;
            meta = None;
            codemode = true;
          };
        ];
      instructions = Some "Use the modern tools.";
      skills = [];
    }
  in
  (match
     Mcp_resilience.decode_saved ~server:"modern"
       (Some (Mcp_resilience.encode_saved ~updated:123 retained))
   with
   | Some decoded ->
       check "saved roundtrip"
         (List.length decoded.tools = 1
         && (List.hd decoded.tools).name = "echo"
         && decoded.instructions = Some "Use the modern tools.")
   | None -> failwith "saved decode failed");
  check "saved off-schema is miss"
    (Mcp_resilience.decode_saved ~server:"modern"
       (Some (Json.Object [ ("tools", Json.Array []) ]))
     = None);

  (* prune + saved seeding through a registry with a kv database *)
  let db_path = Filename.concat dir "kv.db" in
  let db =
    match Sqlite_store.open_store db_path with
    | Ok db -> db
    | Error message -> failwith ("open db: " ^ Sqlite_store.error_to_string message)
  in
  Kv.set db "mcp/tools/expired"
    (Mcp_resilience.encode_saved ~updated:1 retained);
  Kv.set db "mcp/tools/unstamped" (Json.Object []);
  Kv.set db saved_key
    (Mcp_resilience.encode_saved ~updated:999 retained);
  (* Age the expired/unstamped rows past the TTL; the seeded row
     stays fresh. *)
  let old_ms =
    Int64.sub (Sqlite_store.now_ms ())
      (Int64.of_int (Mcp_resilience.saved_ttl_ms + 1000))
  in
  ignore
    (Sqlite_store.exec db
       ("UPDATE kv SET time_updated = " ^ Int64.to_string old_ms
       ^ " WHERE key IN ('mcp/tools/expired', 'mcp/tools/unstamped');"));
  let saved_registry =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) ~kv_db:db
      {
        timeout = None;
        servers =
          [
            ( "modern",
              Mcp.Local
                (local_config ~cwd:dir [ "python3"; modern_script ]) );
          ];
      }
  in
  check "prune expired" (Kv.get db "mcp/tools/expired" = None);
  check "prune unstamped" (Kv.get db "mcp/tools/unstamped" = None);
  check "prune keeps fresh" (Kv.get db saved_key <> None);
  ignore (Mcp_wiring.connect_all saved_registry);
  check "saved registry connected"
    ((List.hd (Mcp_wiring.statuses saved_registry)).status = Mcp.Connected);
  Mcp_wiring.close_all saved_registry;
  check "retained after close"
    (List.exists
       (fun (tool : Mcp.tool) -> tool.name = "echo")
       (Mcp_wiring.all_tools saved_registry));

  (* ---- endpointLoads: same URL serializes, other URL parallel ---- *)
  let in_flight = ref 0 in
  let max_in_flight = ref 0 in
  let counter_mutex = Mutex.create () in
  let endpoint_work url =
    Mcp_wiring.with_endpoint_load url (fun () ->
        Mutex.lock counter_mutex;
        incr in_flight;
        max_in_flight := max !max_in_flight !in_flight;
        Mutex.unlock counter_mutex;
        Thread.delay 0.15;
        Mutex.lock counter_mutex;
        decr in_flight;
        Mutex.unlock counter_mutex)
  in
  let t1 = Thread.create endpoint_work "http://127.0.0.1:1/mcp" in
  let t2 = Thread.create endpoint_work "http://127.0.0.1:1/mcp" in
  Thread.join t1;
  Thread.join t2;
  check "endpoint loads serialize" (!max_in_flight = 1);
  max_in_flight := 0;
  let t3 = Thread.create endpoint_work "http://127.0.0.1:2/mcp" in
  let t4 = Thread.create endpoint_work "http://127.0.0.1:3/mcp" in
  Thread.join t3;
  Thread.join t4;
  check "endpoint loads parallel per url" (!max_in_flight = 2);

  (* ---- pool concurrent open: one spawn, both join ---- *)
  let race_spawns = Filename.concat dir "race-spawns" in
  let race_config : Mcp.config =
    {
      timeout = None;
      servers =
        [
          ( "modern",
            Mcp.Local
              (local_config ~pool:(Some true) ~cwd:dir
                 ~environment:
                   [
                     ("MCP2_SPAWNS", race_spawns);
                     ("MCP2_DELAY", "0.4");
                   ]
                 [ "python3"; modern_script ]) );
        ];
    }
  in
  let slow_ask _request =
    Thread.delay 2.0;
    Mcp.Answered [ ("name", Json.String "Slow") ]
  in
  let fast_ask _request = Mcp.Answered [ ("name", Json.String "Fast") ] in
  let race_a =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) ~elicitation_ask:slow_ask
      race_config
  in
  let race_b =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) ~elicitation_ask:fast_ask
      race_config
  in
  let connect_thread registry =
    Thread.create (fun () -> ignore (Mcp_wiring.connect_all registry)) ()
  in
  let ca = connect_thread race_a in
  Thread.delay 0.05;
  let cb = connect_thread race_b in
  Thread.join ca;
  Thread.join cb;
  check "concurrent pooled one spawn" (count_lines race_spawns = 1);
  check "concurrent pooled both connected"
    (List.for_all
       (fun registry ->
         (List.hd (Mcp_wiring.statuses registry)).status = Mcp.Connected
         && (List.hd registry.servers).shared)
       [ race_a; race_b ]);
  (* Untied elicitation races every holder: fast holder wins. *)
  (match
     Mcp_wiring.execute race_a context
       (Tool_loop.call ~id:"call_race" ~name:"modern_raceask"
          (Message.Object []))
   with
   | Some settled ->
       check "elicitation race fast wins"
         (match settled.outcome with
          | Tool_loop.Completed completed -> (
              match completed.output with
              | Some output ->
                  contains
                    (Json.to_string
                       (Mcp_wiring.json_of_message_json output))
                    "Fast"
              | None -> false)
          | _ -> false)
   | None -> failwith "raceask not dispatched");
  Mcp_wiring.close_all race_a;
  Mcp_wiring.close_all race_b;

  (* ---- elicitation form through the Form state (TUI surface) ---- *)
  let form_state = Session_deep.make_state () in
  let form_registry =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:(Credential.create_store ()) ~form_state
      {
        timeout = None;
        servers =
          [
            ( "modern",
              Mcp.Local
                (local_config ~cwd:dir [ "python3"; modern_script ]) );
          ];
      }
  in
  ignore (Mcp_wiring.connect_all form_registry);
  let form_result = ref None in
  let form_thread =
    Thread.create
      (fun () ->
        form_result :=
          Mcp_wiring.execute form_registry context
            (Tool_loop.call ~id:"call_form" ~name:"modern_ask"
               (Message.Object [])))
      ()
  in
  wait_for "elicitation form pending" (fun () ->
      Session_deep.form_list form_state ~session_id:"global" () <> []);
  let pending = List.hd (Session_deep.form_list form_state ()) in
  check "form title" (pending.title = "modern is requesting input");
  (match
     Session_deep.form_reply form_state ~id:pending.form_id
       ~answer:[ ("name", Json.String "Ada") ]
   with
   | Ok () -> ()
   | Error _ -> failwith "form reply failed");
  Thread.join form_thread;
  check "form elicitation completed"
    (match !form_result with
     | Some settled -> (
         match settled.outcome with Tool_loop.Completed _ -> true | _ -> false)
     | None -> false);
  Mcp_wiring.close_all form_registry;

  (* ---- credential watcher: a switched account reconnects ---- *)
  let watcher_credentials = Credential.create_store () in
  let switched_events = ref [] in
  Credential.subscribe_switched watcher_credentials
    (fun ~integration_id credential_id ->
      switched_events := (integration_id, credential_id) :: !switched_events);
  let watcher_registry =
    Mcp_wiring.create ~directory:dir ~version:"2.5.1"
      ~credentials:watcher_credentials
      {
        timeout = None;
        servers =
          [
            ( "remote",
              Mcp.Remote
                {
                  url = "http://127.0.0.1:1/mcp";
                  headers = None;
                  oauth = Mcp.Oauth_default;
                  identity = None;
                  disabled = None;
                  codemode = None;
                  timeout = None;
                  protocol = None;
                  pool = Some false;
                } );
          ];
      }
  in
  ignore (Mcp_wiring.connect_all watcher_registry);
  let watcher_server = List.hd watcher_registry.servers in
  check "watcher no credential yet" (watcher_server.credential_id = None);
  let integration_id = Option.get watcher_server.integration_id in
  let entry =
    Credential.create watcher_credentials ~integration_id
      (Credential.Key { key = "k"; metadata = None })
  in
  check "switched event published"
    (!switched_events = [ (integration_id, Some entry.id) ]);
  wait_for "watcher reconnected with new credential" (fun () ->
      watcher_server.credential_id = Some entry.id);
  Mcp_wiring.close_all watcher_registry;

  print_endline "test_mcp2 ok"
