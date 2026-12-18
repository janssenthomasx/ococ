open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains text needle =
  let n = String.length text and m = String.length needle in
  let rec go i = i + m <= n && (String.sub text i m = needle || go (i + 1)) in
  m = 0 || go 0

let patch text json =
  match Json.parse json with
  | Ok payload -> (
      match Config_update.apply_patch text payload with
      | Ok updated -> updated
      | Error message -> failwith ("apply_patch: " ^ message))
  | Error e -> failwith (Json.error_to_string e)

let parsed text =
  match Json.parse text with
  | Ok value -> value
  | Error e -> failwith ("parse updated: " ^ Json.error_to_string e)

let field name json = Json.find name json

let () =
  (* shell set/clear preserves comments and unrelated fields *)
  let text = "{\n  // keep this comment\n  \"model\": \"provider/model\",\n  \"shell\": \"bash\"\n}\n" in
  let updated = patch text {|{"shell":"/bin/zsh"}|} in
  check "shell comment" (contains updated "// keep this comment");
  check "shell set" (field "shell" (parsed updated) = Some (Json.String "/bin/zsh"));
  let cleared = patch updated {|{"shell":null}|} in
  check "shell cleared" (field "shell" (parsed cleared) = None);
  check "shell clear keeps model"
    (field "model" (parsed cleared) = Some (Json.String "provider/model"));
  check "shell clear no blank line" (not (contains cleared "\n\n"));

  (* experimental flags set/clear, siblings survive *)
  let text = "{\n  // keep\n  \"experimental\": { \"subagent_depth\": 2 }\n}\n" in
  let updated = patch text {|{"experimental":{"mcp_apps":true,"env_secrets":true}}|} in
  let experimental = Option.get (field "experimental" (parsed updated)) in
  check "mcp_apps set" (field "mcp_apps" experimental = Some (Json.Bool true));
  check "env_secrets set" (field "env_secrets" experimental = Some (Json.Bool true));
  check "experimental sibling" (field "subagent_depth" experimental <> None);
  let cleared = patch updated {|{"experimental":{"mcp_apps":null,"env_secrets":false}}|} in
  let experimental = Option.get (field "experimental" (parsed cleared)) in
  check "mcp_apps cleared" (field "mcp_apps" experimental = None);
  check "env_secrets false kept"
    (field "env_secrets" experimental = Some (Json.Bool false));
  check "experimental comment" (contains cleared "// keep");

  (* native agent model set then clear prunes the agents block *)
  let text = "{\n  // keep comment\n  \"model\": \"provider/model\"\n}\n" in
  let updated = patch text {|{"agents":{"title":{"model":"anthropic/claude-haiku-5-5"}}}|} in
  check "title model set" (contains updated "anthropic/claude-haiku-5-5");
  let cleared = patch updated {|{"agents":{"title":{"model":null}}}|} in
  check "agents pruned" (not (contains cleared "\"agents\""));
  check "prune keeps comment" (contains cleared "// keep comment");
  check "prune keeps model" (contains cleared "\"model\": \"provider/model\"");

  (* clearing preserves sibling fields and other agents *)
  let text =
    "{\n  \"agents\": {\n    \"build\": { \"model\": \"openai/gpt-5\" },\n    \"title\": { \"model\": \"anthropic/claude-haiku-5-5\", \"system\": \"Keep it short\" }\n  }\n}\n"
  in
  let cleared = patch text {|{"agents":{"title":{"model":null}}}|} in
  let agents = Option.get (field "agents" (parsed cleared)) in
  let title = Option.get (field "title" agents) in
  check "title model cleared" (field "model" title = None);
  check "title system kept"
    (field "system" title = Some (Json.String "Keep it short"));
  check "build kept" (field "build" agents <> None);

  (* legacy small_model: clear writes an empty native title entry *)
  let text = "{\n  \"small_model\": \"legacy/small\"\n}\n" in
  let cleared = patch text {|{"agents":{"title":{"model":null}}}|} in
  check "small_model kept" (contains cleared "\"small_model\": \"legacy/small\"");
  let agents = Option.get (field "agents" (parsed cleared)) in
  check "empty native title" (field "title" agents = Some (Json.Object []));

  (* legacy agent/mode entries edit in place with variant split *)
  let text =
    "{\n  \"agent\": {\n    \"reviewer\": { \"mode\": \"subagent\", \"prompt\": \"Check\", \"model\": \"legacy/old\" },\n    \"explore\": { \"prompt\": \"Stay concise\", \"model\": \"legacy/fast\" }\n  },\n  \"mode\": {\n    \"audit\": { \"prompt\": \"Audit\", \"model\": \"legacy/audit\" }\n  }\n}\n"
  in
  let updated =
    patch text
      {|{"agents":{"reviewer":{"model":"anthropic/claude-sonnet-4-6#high"},"explore":{"model":null},"audit":{"model":"openai/gpt-5"}}}|}
  in
  check "no native agents block" (not (contains updated "\"agents\""));
  check "variant split" (contains updated "\"variant\": \"high\"");
  check "legacy model base" (contains updated "\"anthropic/claude-sonnet-4-6\"");
  check "explore model cleared" (not (contains updated "legacy/fast"));
  check "explore prompt kept" (contains updated "Stay concise");
  let cleared = patch updated {|{"agents":{"reviewer":{"model":null}}}|} in
  check "legacy variant cleared" (not (contains cleared "\"variant\""));
  check "legacy reviewer kept" (contains cleared "\"reviewer\"");
  check "still no native agents" (not (contains cleared "\"agents\""));

  (* variant without hash clears a stale legacy variant *)
  let updated = patch text {|{"agents":{"reviewer":{"model":"openai/gpt-5#low"}}}|} in
  let updated = patch updated {|{"agents":{"reviewer":{"model":"openai/gpt-5"}}}|} in
  check "stale variant removed" (not (contains updated "\"variant\""));

  (* update: last existing candidate wins, else opencode.jsonc *)
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "par79a-%d" (Unix.getpid ()))
  in
  Global_paths.mkdir_p dir;
  let write name content =
    let oc = open_out_bin (Filename.concat dir name) in
    output_string oc content;
    close_out oc
  in
  let read name =
    let ic = open_in_bin (Filename.concat dir name) in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  in
  let payload =
    match Json.parse {|{"shell":"/bin/zsh"}|} with Ok v -> v | _ -> assert false
  in
  (match Config_update.update ~directory:dir payload with
   | Ok path ->
       check "creates jsonc" (Filename.basename path = "opencode.jsonc");
       check "created content" (contains (read "opencode.jsonc") "/bin/zsh")
   | Error message -> failwith message);
  write "opencode.json" "{\"shell\":\"bash\"}\n";
  (match Config_update.update ~directory:dir payload with
   | Ok path ->
       check "jsonc outranks json" (Filename.basename path = "opencode.jsonc")
   | Error message -> failwith message);
  Sys.remove (Filename.concat dir "opencode.jsonc");
  (match Config_update.update ~directory:dir payload with
   | Ok path ->
       check "falls back to json" (Filename.basename path = "opencode.json");
       check "json updated" (contains (read "opencode.json") "/bin/zsh")
   | Error message -> failwith message);

  (* serve handler persists and queues config.updated without wiring *)
  Unix.putenv "OPENCODE_CONFIG_DIR" dir;
  let state = Server_gap.make_state ~directory:dir () in
  let body = "{\"experimental\":{\"mcp_apps\":true}}" in
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf
           "PATCH /api/experimental/config HTTP/1.1\r\nhost: localhost\r\n\
            content-type: application/json\r\ncontent-length: %d\r\n\r\n%s"
           (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  (match
     Protocol.match_route ~method_:"PATCH" ~path:"/api/experimental/config"
   with
   | Some (route, params) -> (
       match Server_gap.handler state request route params with
       | Some response ->
           check "handler 204" (response.Http_server.status = 204);
           check "handler persisted"
             (contains (read "opencode.json") "\"mcp_apps\": true");
           check "config.updated queued"
             (List.exists
                (fun (type_, _) -> type_ = "config.updated")
                (Server_gap.drain_events state))
       | None -> failwith "handler returned None")
   | None -> failwith "route not found");

  (* --- cross-document merge --- *)
  let config_of json =
    match Config.parse_text json with
    | Ok (config, _) -> config
    | Error e -> failwith (Json.error_to_string e)
  in
  (* MCP: servers replace whole per name, others survive, timeout assigns *)
  let low =
    config_of
      {|{"mcp":{"timeout":{"startup":100,"catalog":200},"servers":{"docs":{"type":"remote","url":"https://a","headers":{"x":"1"}},"keep":{"type":"local","command":["k"]}}}}|}
  in
  let high =
    config_of
      {|{"mcp":{"timeout":{"catalog":300},"servers":{"docs":{"type":"remote","url":"https://b"}}}}|}
  in
  let merged = Config.merge [ low; high ] in
  let mcp = Option.get (List.assoc_opt "mcp" merged.Config.extra) in
  let servers = Option.get (field "servers" mcp) in
  let docs = Option.get (field "docs" servers) in
  check "mcp server replaced whole"
    (field "url" docs = Some (Json.String "https://b")
    && field "headers" docs = None);
  check "mcp other server survives" (field "keep" servers <> None);
  let timeout = Option.get (field "timeout" mcp) in
  check "mcp timeout startup survives"
    (field "startup" timeout = Some (Json.Number "100"));
  check "mcp timeout catalog replaced"
    (field "catalog" timeout = Some (Json.Number "300"));
  (* an empty later mcp block changes nothing *)
  let merged = Config.merge [ low; config_of {|{"mcp":{}}|} ] in
  check "empty mcp keeps servers"
    (List.assoc_opt "mcp" merged.Config.extra
    = List.assoc_opt "mcp" low.Config.extra);

  (* compaction: field by field, keep.tokens included *)
  let low =
    config_of {|{"compaction":{"auto":true,"buffer":100,"keep":{"tokens":50}}}|}
  in
  let high = config_of {|{"compaction":{"background":true,"keep":{}}}|} in
  let merged = Config.merge [ low; high ] in
  let compaction =
    Option.get (List.assoc_opt "compaction" merged.Config.extra)
  in
  check "compaction auto survives"
    (field "auto" compaction = Some (Json.Bool true));
  check "compaction background set"
    (field "background" compaction = Some (Json.Bool true));
  check "compaction buffer survives"
    (field "buffer" compaction = Some (Json.Number "100"));
  let keep = Option.get (field "keep" compaction) in
  check "compaction keep tokens survive"
    (field "tokens" keep = Some (Json.Number "50"));

  (* provider: env replaces, settings/body deep-merge, headers
     case-insensitive, compatibility spreads, models overlay *)
  let low =
    config_of
      {|{"providers":{"p":{"name":"Low","env":["A_KEY"],"package":"pkg-a","settings":{"baseURL":"https://a","nested":{"x":1,"y":2}},"headers":{"X-One":"1","x-two":"2"},"body":{"a":{"x":1}},"compatibility":{"supportsEffortUpdates":true,"other":1},"models":{"m":{"name":"M","settings":{"temperature":0.5,"nested":{"x":1}},"limit":{"context":100,"output":10},"cost":{"input":1,"output":2},"variants":[{"id":"high","settings":{"effort":"high"}}]}}}}}|}
  in
  let high =
    config_of
      {|{"providers":{"p":{"name":"","env":["B_KEY"],"settings":{"nested":{"y":3,"z":4}},"headers":{"X-ONE":"9"},"body":{"a":{"y":2}},"compatibility":{"other":2},"models":{"m":{"settings":{"nested":{"y":2}},"limit":{"output":20},"cost":{"input":3,"output":4},"variants":[{"id":"high","headers":{"h":"v"}},{"id":"low","settings":{"effort":"low"}}]},"n":{"name":"N"}}}}}|}
  in
  let merged = Config.merge [ low; high ] in
  let provider =
    Option.get
      (List.assoc_opt "p" (Option.value merged.Config.providers ~default:[]))
  in
  check "provider env replaced" (provider.Config.env = Some [ "B_KEY" ]);
  check "provider empty name ignored" (provider.Config.name = Some "Low");
  check "provider package survives" (provider.Config.package = Some "pkg-a");
  let settings = Option.get provider.Config.settings in
  check "provider settings baseURL survives"
    (field "baseURL" settings = Some (Json.String "https://a"));
  let nested = Option.get (field "nested" settings) in
  check "provider settings deep merge"
    (field "x" nested = Some (Json.Number "1")
    && field "y" nested = Some (Json.Number "3")
    && field "z" nested = Some (Json.Number "4"));
  check "provider headers case-insensitive"
    (provider.Config.headers = Some [ ("X-ONE", "9"); ("x-two", "2") ]);
  let body = Option.get provider.Config.body in
  let body_a = Option.get (field "a" body) in
  check "provider body deep merge"
    (field "x" body_a = Some (Json.Number "1")
    && field "y" body_a = Some (Json.Number "2"));
  let compatibility = Option.get provider.Config.compatibility in
  check "provider compatibility spreads"
    (field "supportsEffortUpdates" compatibility = Some (Json.Bool true)
    && field "other" compatibility = Some (Json.Number "2"));
  let models = Option.value provider.Config.models ~default:[] in
  let model = Option.get (List.assoc_opt "m" models) in
  let model_settings = Option.get (field "settings" model) in
  check "model settings survive"
    (field "temperature" model_settings = Some (Json.Number "0.5"));
  let model_nested = Option.get (field "nested" model_settings) in
  check "model settings deep merge"
    (field "x" model_nested = Some (Json.Number "1")
    && field "y" model_nested = Some (Json.Number "2"));
  let limit = Option.get (field "limit" model) in
  check "model limit spreads"
    (field "context" limit = Some (Json.Number "100")
    && field "output" limit = Some (Json.Number "20"));
  let cost = Option.get (field "cost" model) in
  check "model cost replaced whole"
    (field "input" cost = Some (Json.Number "3"));
  (match field "variants" model with
   | Some (Json.Array [ high_variant; low_variant ]) ->
       check "variant settings survive overlay"
         (field "settings" high_variant <> None
         && field "headers" high_variant <> None);
       check "variant appended"
         (field "id" low_variant = Some (Json.String "low"))
   | _ -> failwith "variants shape");
  check "later model added" (List.mem_assoc "n" models);

  (* canonical change resets provider overlay fields and models *)
  let low =
    config_of
      {|{"providers":{"p":{"canonical":"a","name":"Low","env":["A_KEY"],"settings":{"baseURL":"https://a"},"models":{"m":{"name":"M"}}}}}|}
  in
  let high =
    config_of {|{"providers":{"p":{"canonical":"b","package":"pkg-b"}}}|}
  in
  let merged = Config.merge [ low; high ] in
  let provider =
    Option.get
      (List.assoc_opt "p" (Option.value merged.Config.providers ~default:[]))
  in
  check "canonical reset settings" (provider.Config.settings = None);
  check "canonical reset models" (provider.Config.models = None);
  check "canonical reset package" (provider.Config.package = Some "pkg-b");
  check "canonical reset keeps name/env"
    (provider.Config.name = Some "Low" && provider.Config.env = Some [ "A_KEY" ]);

  print_endline "test_par79a ok"
