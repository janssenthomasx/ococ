open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S got %S" name expected actual)

(* Mock streamable-HTTP MCP server. Requires Bearer good-token;
   initialize mints a session id, tools/call answers over SSE,
   tool "expire" answers 404, DELETE terminates. *)
let mock_server =
  {|
import json, sys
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
    def do_DELETE(self):
        assert self.headers.get("Mcp-Session-Id") == "sess-1", self.headers
        self.reply(200)
    def do_POST(self):
        length = int(self.headers.get("Content-Length", 0))
        raw = self.rfile.read(length)
        if self.headers.get("Authorization") != "Bearer good-token":
            self.reply(401, b'{"error":"unauthorized"}', extra={
                "WWW-Authenticate": 'Bearer resource_metadata="https://example.com/.well-known/oauth-protected-resource/mcp", scope="mcp:read"'})
            return
        msg = json.loads(raw)
        method, mid = msg.get("method"), msg.get("id")
        if method == "initialize":
            assert msg["params"]["clientInfo"]["name"] == "opencode"
            assert "application/json" in self.headers.get("Accept", "")
            assert "text/event-stream" in self.headers.get("Accept", "")
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{
                "protocolVersion": msg["params"]["protocolVersion"],
                "capabilities": {"tools": {}},
                "serverInfo": {"name":"mock","version":"1.0","title":"Mock Remote"}}}).encode()
            self.reply(200, body, extra={"Mcp-Session-Id": "sess-1"})
        elif method == "notifications/initialized":
            assert self.headers.get("Mcp-Session-Id") == "sess-1"
            self.reply(202)
        elif method == "tools/list":
            assert self.headers.get("Mcp-Session-Id") == "sess-1"
            assert self.headers.get("Mcp-Protocol-Version")
            body = json.dumps({"jsonrpc":"2.0","id":mid,"result":{"tools":[
                {"name":"echo","description":"Echo",
                 "inputSchema":{"type":"object","properties":{"text":{"type":"string"}}}}]}}).encode()
            self.reply(200, body)
        elif method == "tools/call":
            name = msg["params"]["name"]
            if name == "expire":
                self.reply(404, b"session gone")
                return
            payload = json.dumps({"jsonrpc":"2.0","id":mid,"result":{
                "isError": False,
                "content":[{"type":"text","text":"echo:" + msg["params"]["arguments"].get("text","")}]}})
            self.reply(200, ("event: message\ndata: " + payload + "\n\n").encode(),
                       ctype="text/event-stream")
        else:
            body = json.dumps({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}}).encode()
            self.reply(200, body)
server = HTTPServer(("127.0.0.1", 0), H)
print(server.server_address[1], flush=True)
server.serve_forever()
|}

let start_mock () =
  let path = Filename.temp_file "mcp-remote-mock-" ".py" in
  let oc = open_out path in
  output_string oc mock_server;
  close_out oc;
  let out_r, out_w = Unix.pipe () in
  let pid =
    Unix.create_process "python3" [| "python3"; path |] Unix.stdin out_w
      Unix.stderr
  in
  Unix.close out_w;
  let ic = Unix.in_channel_of_descr out_r in
  let port = int_of_string (String.trim (input_line ic)) in
  (pid, Printf.sprintf "http://127.0.0.1:%d/mcp" port)

let remote_config url : Mcp.remote =
  {
    url;
    headers = None;
    oauth = Mcp.Oauth_default;
    identity = None;
    disabled = None;
    codemode = None;
    timeout = None;
    protocol = None;
    pool = None;
  }

let () =
  (* WWW-Authenticate parsing *)
  let challenge =
    Mcp_remote.parse_www_authenticate
      "Bearer resource_metadata=\"https://example.com/.well-known/oauth-protected-resource/mcp\", scope=\"mcp:read mcp:write\""
  in
  eq "resource_metadata"
    "https://example.com/.well-known/oauth-protected-resource/mcp"
    (Option.value ~default:"" challenge.resource_metadata_url);
  eq "scope" "mcp:read mcp:write" (Option.value ~default:"" challenge.scope);

  (* discovery URLs *)
  eq "prm url" "https://example.com/.well-known/oauth-protected-resource/mcp"
    (Option.value ~default:""
       (Mcp_remote.protected_resource_metadata_url "https://example.com/mcp"));
  check "as metadata urls"
    (Mcp_remote.authorization_server_metadata_urls "https://auth.example.com/tenant"
     = [
         "https://auth.example.com/.well-known/oauth-authorization-server/tenant";
         "https://auth.example.com/.well-known/openid-configuration/tenant";
         "https://auth.example.com/tenant/.well-known/openid-configuration";
       ]);
  (match
     Mcp_remote.select_resource ~configured:"https://example.com/mcp#frag"
       ~published:None
   with
   | Ok resource -> eq "resource fallback" "https://example.com/mcp" resource
   | Error _ -> failwith "resource fallback");
  (match
     Mcp_remote.select_resource ~configured:"https://example.com/mcp"
       ~published:(Some "https://other.example.com/mcp")
   with
   | Error message ->
       eq "resource cover error"
         "Protected resource https://other.example.com/mcp does not cover https://example.com/mcp"
         message
   | Ok _ -> failwith "resource cover");

  (* PKCE RFC 7636 vector *)
  eq "pkce challenge" "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
    (Mcp_remote.code_challenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk");
  check "state length" (String.length (Mcp_remote.new_state ()) = 43);

  (* client metadata / registration kind *)
  let metadata =
    Mcp_remote.client_metadata
      ~redirect_uris:(Mcp_remote.loopback_redirects ~port:1234 ~path:"/callback")
      ~scope:(Some "mcp:read") ~has_secret:false
  in
  (match metadata with
   | Json.Object fields ->
       eq "client_name" "opencode"
         (Option.value ~default:"" (Mcp_remote.string_field fields "client_name"));
       eq "auth method" "none"
         (Option.value ~default:""
            (Mcp_remote.string_field fields "token_endpoint_auth_method"))
   | _ -> failwith "client metadata");
  let cimd_metadata : Mcp_remote.server_metadata =
    {
      issuer = Some "https://auth.example.com";
      authorization_endpoint = Some "https://auth.example.com/authorize";
      token_endpoint = Some "https://auth.example.com/token";
      registration_endpoint = None;
      scopes_supported = [];
      client_id_metadata_document_supported = true;
      token_endpoint_auth_methods_supported = [ "none" ];
    }
  in
  check "cimd kind"
    (Mcp_remote.registration_kind ~oauth:Mcp.Oauth_default
       ~metadata:(Some cimd_metadata)
     = `Cimd);
  check "dynamic kind"
    (Mcp_remote.registration_kind ~oauth:Mcp.Oauth_default ~metadata:None
     = `Dynamic);

  (* authorization URL + google access_type + scheme guard *)
  let url =
    Mcp_remote.authorization_url ~endpoint:"https://auth.example.com/authorize"
      ~client_id:"cid" ~redirect_uri:"http://127.0.0.1:1234/callback"
      ~scope:(Some "mcp:read") ~state:"st" ~verifier:"verifier"
      ~resource:(Some "https://example.com/mcp")
  in
  check "auth url challenge"
    (Mcp_remote.contains url "code_challenge_method=S256");
  check "auth url resource"
    (Mcp_remote.contains url "resource=https%3A%2F%2Fexample.com%2Fmcp");
  (match
     Mcp_remote.prepare_authorization_url ~server_url:"https://example.com/mcp"
       "https://accounts.google.com/o/oauth2/v2/auth?client_id=x"
   with
   | Ok prepared ->
       check "google offline" (Mcp_remote.contains prepared "access_type=offline")
   | Error _ -> failwith "google url");
  (match
     Mcp_remote.prepare_authorization_url ~server_url:"https://example.com/mcp"
       "file:///etc/passwd"
   with
   | Error message ->
       eq "scheme guard"
         "MCP server \"https://example.com/mcp\" returned a file: authorization URL; only http and https are supported"
         message
   | Ok _ -> failwith "scheme guard");

  (* callback parsing *)
  (match
     Mcp_remote.parse_callback ~state:"st" ~host:None
       "http://127.0.0.1:1234/callback"
   with
   | Mcp_remote.Callback_wait -> ()
   | _ -> failwith "callback wait");
  (match
     Mcp_remote.parse_callback ~state:"st" ~host:None
       "http://127.0.0.1:1234/callback?code=abc&state=wrong"
   with
   | Mcp_remote.Callback_error "OAuth state mismatch" -> ()
   | _ -> failwith "callback state");
  (match
     Mcp_remote.parse_callback ~state:"st" ~host:None
       "http://127.0.0.1:1234/callback?error=access_denied&state=st"
   with
   | Mcp_remote.Callback_cancelled -> ()
   | _ -> failwith "callback cancelled");
  (match
     Mcp_remote.parse_callback ~state:"st" ~host:(Some "localhost:1234")
       "http://localhost:1234/callback?code=abc&state=st&iss=https%3A%2F%2Fauth.example.com"
   with
   | Mcp_remote.Callback_code { code = "abc"; iss = Some _; _ } -> ()
   | _ -> failwith "callback code");

  (* token body / credential metadata / refresh decisions *)
  let client : Mcp_remote.client_information =
    {
      client_id = "cid";
      client_secret = None;
      redirect_uris = Some [ "http://127.0.0.1:1234/callback" ];
      raw = Json.Object [ ("client_id", Json.String "cid") ];
    }
  in
  let body =
    Mcp_remote.token_request_body ~grant:"refresh_token" ~client
      ~redirect_uri:None ~code:None ~verifier:None
      ~refresh_token:(Some "rt") ~scope:(Some "mcp:read")
      ~resource:(Some "https://example.com/mcp")
  in
  check "refresh body" (Mcp_remote.contains body "grant_type=refresh_token");
  check "refresh body scope" (Mcp_remote.contains body "scope=mcp%3Aread");
  let tokens : Mcp_remote.tokens =
    {
      access_token = "at";
      refresh_token = Some "rt2";
      expires_in = Some 3600;
      scope = None;
      token_type = Some "Bearer";
      issuer = Some "https://auth.example.com";
    }
  in
  let discovery : Mcp_remote.discovery =
    {
      authorization_server = "https://auth.example.com";
      metadata = Some cimd_metadata;
      resource = Some "https://example.com/mcp";
    }
  in
  let credential =
    Mcp_remote.credential_of_tokens ~method_id:"mcp-oauth"
      ~server_url:"https://example.com/mcp" ~tokens ~client:(Some client)
      ~discovery:(Some discovery) ~requested_scope:(Some "mcp:read")
      ~now_ms:1_000_000
  in
  (match credential with
   | Credential.OAuth { expires; refresh; _ } ->
       check "expires" (expires = 1_000_000 + 3_600_000);
       eq "refresh kept" "rt2" refresh
   | _ -> failwith "credential shape");
  check "client from credential"
    (match Mcp_remote.client_from_credential credential with
     | Some found -> found.client_id = "cid"
     | None -> false);
  check "discovery from credential"
    (Mcp_remote.discovery_from_credential credential <> None);
  check "refresh ahead"
    (Mcp_remote.token_decision ~now_ms:(1_000_000 + 3_600_000 - 10_000)
       ~spent:None (Some credential)
     = Mcp_remote.Refresh_ahead);
  check "present when fresh"
    (Mcp_remote.token_decision ~now_ms:1_000_000 ~spent:None (Some credential)
     = Mcp_remote.Present (Some "at"));
  check "spent not refreshed ahead"
    (match
       Mcp_remote.token_decision ~now_ms:(1_000_000 + 3_600_000 - 10_000)
         ~spent:(Some "rt2") (Some credential)
     with
     | Mcp_remote.Present _ -> true
     | _ -> false);
  check "unauthorized sign out"
    (Mcp_remote.unauthorized_outcome ~has_refresh:true
       ~refresh_result:(Error "invalid_grant")
     = Mcp_remote.Sign_out_and_needs_auth);
  check "unauthorized transient keeps"
    (match
       Mcp_remote.unauthorized_outcome ~has_refresh:true
         ~refresh_result:(Error "temporarily_unavailable")
     with
     | Mcp_remote.Keep_and_fail message ->
         message = "Could not refresh the OAuth token: temporarily_unavailable"
     | _ -> false);

  (* authorize state machine with mock steps *)
  let steps : Mcp_remote.authorize_steps =
    {
      discover = (fun () -> Ok discovery);
      register = (fun _ -> Ok client);
      open_url = (fun _ -> Ok ());
      wait_callback =
        (fun () ->
          Ok
            (Mcp_remote.Callback_code
               { code = "abc"; iss = None; host = None }));
      exchange =
        (fun _ _ ~code ~redirect_uri:_ ~verifier:_ ->
          if code = "abc" then Ok tokens else Error "bad code");
    }
  in
  (match
     Mcp_remote.run_authorize ~name:"example"
       ~server_url:"https://example.com/mcp" ~method_id:"mcp-oauth"
       ~scope:(Some "mcp:read")
       ~redirect_uri:"http://127.0.0.1:1234/callback" ~state:"st"
       ~verifier:"verifier" ~now_ms:1_000_000 steps
   with
   | Ok result ->
       eq "instructions"
         "Authorize example in your browser. This window will close automatically."
         result.instructions;
       check "authorize url" (Mcp_remote.contains result.url "client_id=cid")
   | Error message -> failwith ("authorize: " ^ message));

  (* auth/logout CLI text *)
  eq "logout removed" "Removed OAuth credentials for example"
    (Mcp_remote.logout_removed "example");
  eq "logout none" "No stored credentials for example"
    (Mcp_remote.logout_no_credentials "example");
  eq "auth not found" "MCP server not found: example"
    (Mcp_remote.auth_not_found "example");
  let choices =
    Mcp_remote.auth_choices
      [
        ("zeta", "int-z", true, (Mcp.Connected, true));
        ("alpha", "int-a", true, (Mcp.Needs_auth "x", false));
        ("local", "int-l", false, (Mcp.Connected, false));
      ]
  in
  check "choices filtered/sorted"
    (List.map (fun (c : Mcp_remote.auth_choice) -> c.label) choices
     = [ "alpha"; "zeta" ]);
  eq "choice hint" "needs authentication"
    (Option.value ~default:"" (List.hd choices).hint);

  (* streamable HTTP against the mock server: first token is stale,
     401 triggers on_unauthorized refresh and one retry. *)
  let pid, url = start_mock () in
  let token = ref "stale-token" in
  let refreshes = ref 0 in
  let provider : Mcp_remote.auth_provider =
    {
      token = (fun () -> Some !token);
      on_unauthorized =
        (fun challenge ->
          incr refreshes;
          eq "challenge scope" "mcp:read"
            (Option.value ~default:"" challenge.scope);
          token := "good-token";
          Ok ());
    }
  in
  (match
     Mcp_remote.connect_remote ~provider ~directory:"/tmp" ~name:"mock"
       ~global_timeout:None (remote_config url)
   with
   | Error error ->
       failwith ("connect: " ^ Mcp_remote.error_to_string error)
   | Ok client ->
       check "refreshed once" (!refreshes = 1);
       eq "session id" "sess-1" (Option.value ~default:"" client.session_id);
       eq "title" "Mock Remote"
         (Option.value ~default:"" (Mcp_remote.server_title client));
       (match Mcp_remote.tools_list ~timeout_ms:5_000 client with
        | Ok [ tool ] -> eq "tool name" "echo" tool.Mcp.name
        | Ok _ -> failwith "tools_list shape"
        | Error error ->
            failwith ("tools_list: " ^ Mcp_remote.error_to_string error));
       (match
          Mcp_remote.tools_call ~timeout_ms:5_000 client ~name:"echo"
            ~arguments:(Some (Json.Object [ ("text", Json.String "hi") ]))
        with
        | Ok result ->
            check "call content"
              (result.Mcp.content = [ Mcp.Text "echo:hi" ])
        | Error error ->
            failwith ("tools_call: " ^ Mcp_remote.error_to_string error));
       (match
          Mcp_remote.tools_call ~timeout_ms:5_000 client ~name:"expire"
            ~arguments:None
        with
        | Error (Mcp_remote.Session_expired _) -> ()
        | _ -> failwith "session expiry");
       Mcp_remote.close client);
  (* anonymous connect ends in needs_auth *)
  (match
     Mcp_remote.connect_remote ~directory:"/tmp" ~name:"mock"
       ~global_timeout:None (remote_config url)
   with
   | Error (Mcp_remote.Needs_auth { message; _ }) ->
       check "needs_auth message"
         (Mcp_remote.contains message "requires user authorization");
       check "needs_auth status"
         (match
            Mcp_remote.status_of_error
              (Mcp_remote.Needs_auth
                 {
                   server = "mock";
                   message;
                   challenge =
                     { resource_metadata_url = None; scope = None };
                 })
          with
          | Mcp.Needs_auth _ -> true
          | _ -> false)
   | _ -> failwith "anonymous needs_auth");
  (try Unix.kill pid Sys.sigterm with _ -> ());
  ignore (Unix.waitpid [] pid);
  print_endline "test_mcp_remote ok"
