open Ocaml_opencode_lib

(* Ported unit tests, next core batch: plugin/vcs-init.test.ts,
   plugin/worktree.test.ts, plugin/session-compact.test.ts,
   session-activation.test.ts, mcp/list-changed.test.ts,
   plugin/provider-zenmux.test.ts (read-only plain text). *)

let check name condition =
  if not condition then failwith ("test_ut_core26: " ^ name)

let temp_dir () =
  let dir = Filename.temp_file "ut-core26" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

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

(* ---------- plugin/vcs-init.test.ts + plugin/worktree.test.ts +
   session-activation.test.ts (prompt hook) ---------- *)

let plugin_source =
  {|open Plugin_sdk

let aborted = ref false

let set_field name value = function
  | Json.Object fields ->
      Json.Object ((name, value) :: List.remove_assoc name fields)
  | other -> other

let () =
  serve_server
    { (default_server ~id:"init-vcs") with
      hooks =
        [ { domain = "session"; name = "prompt"; provider_id = None;
            run =
              (fun event ->
                let prompt =
                  match Json.find "prompt" event with
                  | Some value -> value
                  | None -> Json.Object []
                in
                Ok
                  (set_field "prompt"
                     (set_field "text" (Json.String "Prepared by plugin")
                        prompt)
                     event)) } ];
      commands =
        [ { name = "ready";
            description = Some "Registered by plugin";
            run = (fun _ -> Ok ()) } ];
      vcs_providers =
        [ { id = "custom"; name = Some "Custom VCS"; has_init = true;
            has_base = false;
            run =
              (fun ~op ~input ~abort_after_ms:_ ->
                match op with
                | "init" -> (
                    match Json.find "worktree" input with
                    | Some (Json.String _) -> Ok Json.Null
                    | _ -> Error "signal aborted at init")
                | "info" ->
                    Ok (Json.Object [ ("branch", Json.Object []) ])
                | "branches" | "status" | "diff" -> Ok (Json.Array [])
                | _ -> Error ("unknown vcs op: " ^ op)) } ];
      worktree_providers =
        [ { id = "cancel"; name = None; has_init = false; has_base = false;
            run =
              (fun ~op ~input:_ ~abort_after_ms ->
                match op with
                | "create" ->
                    (* observe the abort deadline like an AbortSignal *)
                    let wait_s =
                      match abort_after_ms with
                      | Some ms -> float_of_int ms /. 1000.
                      | None -> 5.
                    in
                    Unix.sleepf wait_s;
                    aborted := true;
                    Error "cancelled"
                | "remove" -> Ok Json.Null
                | "list" ->
                    Ok
                      (Json.Array
                         [ Json.Object
                             [ ( "directory",
                                 Json.String (string_of_bool !aborted) );
                               ("type", Json.String "worktree") ] ])
                | _ -> Error ("unknown worktree op: " ^ op)) } ];
      worktree_default = Some "cancel" }
|}

let () =
  let dir = temp_dir () in
  let path = compile_plugin ~dir ~name:"init_vcs_plugin" plugin_source in
  match Plugin_js.spawn_ocaml ~program:path () with
  | Error message -> failwith ("spawn plugin: " ^ message)
  | Ok host -> (
      match Plugin_js.load host ~path with
      | Error message -> failwith ("load plugin: " ^ message)
      | Ok loaded ->
          check "vcs provider registered"
            (List.exists
               (fun (p : Plugin_js.callback_provider_info) ->
                 p.provider_id = "custom"
                 && p.provider_name = Some "Custom VCS" && p.has_init)
               loaded.vcs_providers);
          check "worktree strategy registered and default"
            (List.exists
               (fun (p : Plugin_js.callback_provider_info) ->
                 p.provider_id = "cancel")
               loaded.worktree_providers
            && loaded.worktree_default = Some "cancel");
          check "plugin command registered"
            (List.exists
               (fun (c : Plugin_js.command_info) -> c.name = "ready")
               loaded.commands);
          (* vcs init reaches the provider with its location scope *)
          (match
             Plugin_js.vcs_call host ~plugin_id:loaded.id
               ~provider_id:"custom" ~op:"init"
               ~input:
                 (Json.Object
                    [
                      ("directory", Json.String "/workspace");
                      ("worktree", Json.String "/workspace");
                      ("canonical", Json.String "/workspace");
                    ])
           with
           | Ok _ -> ()
           | Error message -> failwith ("vcs init: " ^ message));
          (* worktree create interruption reaches the abort deadline *)
          (match
             Plugin_js.worktree_call ~timeout_ms:400 host
               ~plugin_id:loaded.id ~provider_id:"cancel" ~op:"create"
               ~input:
                 (Json.Object
                    [
                      ("sourceDirectory", Json.String "/source");
                      ("directory", Json.String "/target");
                    ])
           with
           | Error message -> check "worktree cancelled" (message = "cancelled")
           | Ok _ -> failwith "worktree create should be cancelled");
          (match
             Plugin_js.worktree_call host ~plugin_id:loaded.id
               ~provider_id:"cancel" ~op:"list"
               ~input:(Json.String "/source")
           with
           | Ok (Json.Array [ entry ]) ->
               check "signal aborted observed"
                 (Json.find "directory" entry = Some (Json.String "true"))
           | Ok _ -> failwith "worktree list shape"
           | Error message -> failwith ("worktree list: " ^ message));
          (* session-activation: prompt hook rewrites admitted text *)
          let store = Session_store.create_store () in
          let session =
            match Session_store.create store ~title:"demo" () with
            | Ok session -> session
            | Error _ -> failwith "create session"
          in
          let session_id = Session.id session in
          let ctx =
            Server_handlers.make_context ~directory:dir
              ~prompt_hook:(fun ~session_id:_ ~message_id:_ ~event ->
                match
                  Plugin_js.trigger_hook host ~plugin_id:loaded.id
                    ~domain:"session" ~name:"prompt" event
                with
                | Ok edited -> edited
                | Error _ -> event)
              store
          in
          let request_of method_ path body =
            match
              Http_server.parse_request
                (Printf.sprintf
                   "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s" method_
                   path (String.length body) body)
            with
            | Ok request -> request
            | Error message -> failwith message
          in
          let response =
            Http_server.handle ~handler:(Server_handlers.handler ctx)
              (request_of "POST"
                 ("/api/session/" ^ session_id ^ "/prompt")
                 {|{"text":"Original","resume":false}|})
          in
          check "prompt admitted" (response.status = 200);
          let data =
            match Json.parse response.body with
            | Ok json -> (
                match Json.find "data" json with
                | Some data -> data
                | None -> failwith "missing data")
            | Error _ -> failwith "bad json"
          in
          check "prompt hook text admitted"
            (match Json.find "payload" data with
             | Some payload ->
                 Json.find "text" payload
                 = Some (Json.String "Prepared by plugin")
             | None -> false);
          ignore (Plugin_js.dispose host ~plugin_id:loaded.id);
          Plugin_js.shutdown host)

(* ---------- plugin/session-compact.test.ts ---------- *)

let () =
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let session =
    match Session_store.create store ~title:"Plugin compaction" () with
    | Ok session -> session
    | Error _ -> failwith "create session"
  in
  let session_id = Session.id session in
  let id = Message.create_id () in
  (match
     Session_deep.admit_compaction deep store ~session_id ~id
       ~delivery:"queue" ()
   with
   | Session_deep.Compaction_admitted item ->
       check "compaction admitted"
         (item.id = id && item.session_id = session_id
         && item.kind = "compaction" && item.delivery = "queue");
       check "compaction in inbox"
         (List.exists
            (fun (other : Session_deep.inbox_item) -> other.id = id)
            (Session_deep.inbox_list deep session_id))
   | _ -> failwith "compaction admission");
  (match
     Session_deep.admit_compaction deep store
       ~session_id:(Message.create_id ()) ()
   with
   | Session_deep.Compaction_session_not_found -> ()
   | _ -> failwith "compaction unknown session");
  (* promise form default delivery is steer *)
  let store2 = Session_store.create_store () in
  let deep2 = Session_deep.make_state () in
  let session2 =
    match Session_store.create store2 ~title:"Promise plugin compaction" () with
    | Ok session -> session
    | Error _ -> failwith "create session2"
  in
  let id2 = Message.create_id () in
  match
    Session_deep.admit_compaction deep2 store2
      ~session_id:(Session.id session2) ~id:id2 ()
  with
  | Session_deep.Compaction_admitted item ->
      check "compaction default steer"
        (item.id = id2 && item.kind = "compaction"
        && item.delivery = "steer")
  | _ -> failwith "compaction steer admission"

(* ---------- plugin/provider-zenmux.test.ts ---------- *)

let provider id package base_url headers : Models_catalog.provider_info =
  {
    Models_catalog.id;
    canonical = None;
    integration_id = None;
    name = id;
    activation = Models_catalog.Enabled;
    package;
    settings = Some (Json.Object [ ("baseURL", Json.String base_url) ]);
    headers;
    body = None;
    identity = None;
  }

let () =
  check "zenmux registered"
    (List.exists
       (fun (rule : Provider_plugins.Attribution.rule) ->
         rule.id = "opencode.provider.zenmux")
       Provider_plugins.Attribution.rules);
  let zenmux =
    provider "zenmux" "@opencode/ai/providers/openai-compatible"
      "https://zenmux.ai/api/v1" None
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.zenmux [ zenmux ]
  in
  check "zenmux exact headers"
    ((List.hd applied).Models_catalog.headers
    = Some
        [
          ("HTTP-Referer", "https://opencode.ai/");
          ("X-Title", "opencode");
        ]);
  let existing =
    provider "zenmux" "@opencode/ai/providers/openai-compatible"
      "https://zenmux.ai/api/v1" (Some [ ("Existing", "value") ])
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.zenmux [ existing ]
  in
  check "zenmux merges headers"
    ((List.hd applied).Models_catalog.headers
    = Some
        [
          ("Existing", "value");
          ("HTTP-Referer", "https://opencode.ai/");
          ("X-Title", "opencode");
        ]);
  let configured =
    provider "zenmux" "@opencode/ai/providers/openai-compatible"
      "https://zenmux.ai/api/v1"
      (Some
         [
           ("HTTP-Referer", "https://example.com/");
           ("X-Title", "custom-title");
         ])
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.zenmux [ configured ]
  in
  check "zenmux configured wins"
    ((List.hd applied).Models_catalog.headers
    = Some
        [
          ("HTTP-Referer", "https://example.com/");
          ("X-Title", "custom-title");
        ]);
  let openrouter =
    provider "openrouter" "@opencode/ai/providers/openai-compatible"
      "https://openrouter.ai/api/v1"
      (Some
         [
           ("HTTP-Referer", "https://example.com/");
           ("X-Title", "custom-title");
         ])
  in
  let applied =
    Provider_plugins.Attribution.apply
      Provider_plugins.Attribution.zenmux [ openrouter ]
  in
  check "zenmux guard other provider"
    ((List.hd applied).Models_catalog.headers
    = Some
        [
          ("HTTP-Referer", "https://example.com/");
          ("X-Title", "custom-title");
        ])

(* ---------- mcp/list-changed.test.ts ----------
   Modern stdio mock: first subscriptions/listen is ended by the
   server, the client reopens after backoff and relists (tools
   changed callback), then a list_changed on the new listen
   delivers again. *)

let mcp_server =
  {|
import json, sys
state = {"listens": 0, "listen_id": None}
def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n"); sys.stdout.flush()
def reply(mid, result):
    result.setdefault("resultType", "complete")
    send({"jsonrpc":"2.0","id":mid,"result":result})
for line in sys.stdin:
    line = line.strip()
    if not line: continue
    msg = json.loads(line)
    method = msg.get("method"); mid = msg.get("id")
    params = msg.get("params") or {}
    if method == "server/discover":
        reply(mid, {"supportedVersions":["2026-07-28"],
            "capabilities":{"tools":{"listChanged":True}},
            "_meta":{"io.modelcontextprotocol/serverInfo":{"name":"tools","version":"1.0.0"}}})
    elif method == "subscriptions/listen":
        state["listens"] += 1
        state["listen_id"] = mid
        send({"jsonrpc":"2.0","method":"notifications/subscriptions/acknowledged",
              "params":{"notifications":params.get("notifications"),
                        "_meta":{"io.modelcontextprotocol/subscriptionId":mid}}})
        if state["listens"] == 1:
            reply(mid, {})
    elif method == "tools/list":
        reply(mid, {"tools":[{"name":"echo","inputSchema":{"type":"object"}}]})
    elif method == "tools/call":
        send({"jsonrpc":"2.0","method":"notifications/tools/list_changed",
              "params":{"_meta":{"io.modelcontextprotocol/subscriptionId":state["listen_id"]}}})
        reply(mid, {"content":[{"type":"text","text":"changed"}]})
    elif mid is not None:
        send({"jsonrpc":"2.0","id":mid,"error":{"code":-32601,"message":"Method not found"}})
|}

let () =
  let dir = temp_dir () in
  let script = Filename.concat dir "server.py" in
  write_file script mcp_server;
  let changes = ref 0 in
  let local : Mcp.local =
    {
      command = [ "python3"; script ];
      cwd = Some dir;
      environment = None;
      disabled = None;
      codemode = None;
      timeout = None;
      protocol = Some Mcp.V2026_07_28;
      pool = None;
    }
  in
  match
    Mcp.connect_local ~version:"2.5.1"
      ~on_tools_changed:(fun () -> incr changes)
      ~directory:dir ~name:"tools" ~global_timeout:None local
  with
  | Error message -> failwith ("mcp connect: " ^ message)
  | Ok client ->
      (* reopen after backoff + relist notification *)
      wait_for "listen reopened and relisted" (fun () ->
          client.Mcp.listen_id <> None && !changes >= 1);
      let before = !changes in
      (match
         Mcp.tools_call ~timeout_ms:5000 client ~name:"change"
           ~arguments:None
       with
       | Ok _ -> ()
       | Error message -> failwith ("change call: " ^ message));
      wait_for "list_changed delivered" (fun () -> !changes > before);
      Mcp.close client

let () = print_endline "test_ut_core26 ok"
