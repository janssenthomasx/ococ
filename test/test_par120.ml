(* par120: mcp/skill dual-serve vs original v2.5.1 (fresh HOME,
   stdio probe server + project skill):
   - list/resource/add/remove/connect/disconnect/app/client-mcp
     and skill list/file mostly matched already.
   - Diffs fixed: serve mcp add/remove/connect/disconnect only
     mutated a seeded collection (added server stayed "pending"
     forever, never connected; resource catalog always empty;
     app resource/call answered empty stubs instead of the apps
     gate / live registry) — now wired to the live registry;
     skill.file also matched by display name (original: id only,
     "OpenCode" 404s while "opencode" serves); a missing local
     MCP program reported a 127 exit (original: "NotFound:
     ChildProcess.spawn (cmd args)"). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par120: " ^ name)

let contains haystack needle =
  let hl = String.length haystack and nl = String.length needle in
  let rec go i =
    i + nl <= hl && (String.sub haystack i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let mock_server =
  {|
import sys, json
for line in sys.stdin:
    try: m = json.loads(line)
    except: continue
    mid = m.get('id'); method = m.get('method', '')
    if mid is None: continue
    if method == 'initialize':
        res = {'protocolVersion': m.get('params', {}).get('protocolVersion', '2024-11-05'),
               'capabilities': {'tools': {}, 'resources': {}},
               'serverInfo': {'name': 'probe', 'version': '1.0'}}
    elif method == 'tools/list':
        res = {'tools': [{'name': 'echo', 'description': 'echo',
                          'inputSchema': {'type': 'object', 'properties': {}}}]}
    elif method == 'resources/list':
        res = {'resources': [{'uri': 'probe://hello', 'name': 'hello',
                              'mimeType': 'text/plain'}]}
    elif method == 'resources/templates/list':
        res = {'resourceTemplates': []}
    elif method == 'prompts/list':
        res = {'prompts': []}
    elif method == 'ping':
        res = {}
    else:
        sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'id': mid,
          'error': {'code': -32601, 'message': 'no method'}}) + '\n')
        sys.stdout.flush(); continue
    sys.stdout.write(json.dumps({'jsonrpc': '2.0', 'id': mid, 'result': res}) + '\n')
    sys.stdout.flush()
|}

let () =
  (* spawn ENOENT wording *)
  let local command : Mcp.local =
    {
      command;
      cwd = None;
      environment = None;
      disabled = None;
      codemode = None;
      timeout = None;
      protocol = None;
      pool = None;
    }
  in
  (match
     Mcp.spawn ~directory:"/tmp" ~name:"bad"
       (local [ "/nonexistent/binary-xyz" ])
   with
   | Error message ->
       check "spawn notfound"
         (message = "NotFound: ChildProcess.spawn (/nonexistent/binary-xyz )")
   | Ok _ -> check "spawn notfound" false);
  (match
     Mcp.spawn ~directory:"/tmp" ~name:"bad"
       (local [ "/nonexistent/binary-xyz"; "--flag"; "x" ])
   with
   | Error message ->
       check "spawn notfound args"
         (message
          = "NotFound: ChildProcess.spawn (/nonexistent/binary-xyz --flag x)")
   | Ok _ -> check "spawn notfound args" false);
  (match Mcp.spawn ~directory:"/tmp" ~name:"bad" (local [ "nosuchcmd-xyz" ]) with
   | Error message ->
       check "spawn notfound rel"
         (message = "NotFound: ChildProcess.spawn (nosuchcmd-xyz )")
   | Ok _ -> check "spawn notfound rel" false);
  (* live registry add/connect/catalog/disconnect/remove *)
  let dir = Filename.temp_file "par120" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let script = Filename.concat dir "probe.py" in
  let oc = open_out script in
  output_string oc mock_server;
  close_out oc;
  let credentials = Credential.create_store () in
  let registry =
    Mcp_wiring.create ~directory:dir ~credentials ~apps:false Mcp.empty_config
  in
  let config =
    Json.Object
      [
        ("type", Json.String "local");
        ( "command",
          Json.Array [ Json.String "python3"; Json.String script ] );
      ]
  in
  Mcp_wiring.add_server registry "added1" config;
  (match Mcp_wiring.find registry "added1" with
   | Some server ->
       check "add connected" (server.Mcp_wiring.status = Mcp.Connected)
   | None -> check "add connected" false);
  let catalog = Mcp_wiring.resource_catalog registry in
  check "catalog resources"
    (List.exists
       (fun (resource : Mcp.resource) ->
         resource.server = "added1" && resource.uri = "probe://hello")
       catalog.Mcp_wiring.resources);
  (* apps gate *)
  (match
     Mcp_wiring.app_resource registry
       ~authorize:(fun ~action:_ ~resources:_ ~save:_ ~metadata:_ -> `Allow)
       ~server:"added1" ~uri:"probe://hello"
   with
   | Error message -> check "app gate" (message = "MCP Apps are not enabled")
   | Ok _ -> check "app gate" false);
  check "disconnect" (Mcp_wiring.disconnect_one registry "added1");
  (match Mcp_wiring.find registry "added1" with
   | Some server ->
       check "disconnect disabled" (server.Mcp_wiring.status = Mcp.Disabled)
   | None -> check "disconnect disabled" false);
  check "catalog after disconnect"
    ((Mcp_wiring.resource_catalog registry).Mcp_wiring.resources = []);
  check "reconnect"
    (match Mcp_wiring.connect_one registry "added1" with
     | Ok () -> true
     | Error _ -> false);
  check "remove" (Mcp_wiring.remove_server registry "added1");
  check "remove missing" (not (Mcp_wiring.remove_server registry "added1"));
  check "disconnect missing"
    (not (Mcp_wiring.disconnect_one registry "added1"));
  (* skill.file: id only, display name 404s *)
  let state = Server_gap.make_state ~directory:dir () in
  Server_gap.seed state "skill"
    [
      Json.Object
        [
          ("id", Json.String "opencode");
          ("name", Json.String "OpenCode");
          ("description", Json.String "builtin");
          ("path", Json.String "skill://opencode/SKILL.md");
          ("content", Json.String "# OpenCode body");
        ];
    ];
  let call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf "GET %s HTTP/1.1\r\nhost: localhost\r\n\r\n" path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_gap.handler state) request
  in
  let by_id = call "/api/experimental/skill/opencode/file/SKILL.md" in
  check "skill file by id" (by_id.status = 200);
  check "skill file body" (contains by_id.body "# OpenCode body");
  let by_name = call "/api/experimental/skill/OpenCode/file/SKILL.md" in
  check "skill file by name 404" (by_name.status = 404);
  check "skill file by name tag"
    (contains by_name.body "SkillNotFoundError");
  print_endline "par120 ok"
