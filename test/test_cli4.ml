open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let has_path diagnostics path =
  List.exists (fun (d : Config.diagnostic) -> d.path = path) diagnostics

let () =
  (* provider settings/compatibility invalid leaves drop the
     whole provider (decodeMap); valid rest keys are kept *)
  let normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"providers":{"p":{"settings":{"timeout":"x","transport":"udp","encoding":"zstd","compaction":{"type":"bogus"},"cache":{"ttl":"5x"},"tls":{"cert":"c"},"custom_opt":1},"compatibility":{"maxTokensField":"bogus","streamUsage":"yes","cacheFormat":"alibaba","mediaInput":"assets"}},"ok":{"settings":{"encoding":"zstd","custom_opt":1},"compatibility":{"cacheFormat":"alibaba"}}}}|})
  in
  check "provider p diag" (has_path diagnostics [ "providers"; "p" ]);
  (match Json.find "providers" normalized with
   | Some providers -> (
       check "provider p dropped" (Json.find "p" providers = None);
       match Json.find "ok" providers with
       | Some ok -> (
           (match Json.find "settings" ok with
            | Some settings ->
                check "settings encoding kept"
                  (Json.find "encoding" settings
                   = Some (Json.String "zstd"));
                check "settings rest kept"
                  (Json.find "custom_opt" settings <> None)
            | None -> failwith "settings");
           match Json.find "compatibility" ok with
           | Some compat ->
               check "compat sibling kept"
                 (Json.find "cacheFormat" compat
                  = Some (Json.String "alibaba"))
           | None -> failwith "compatibility")
       | None -> failwith "ok")
   | None -> failwith "providers");
  (* model invalid leaves drop the whole provider *)
  let normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"providers":{"p":{"models":{"m":{"type":"chat","realtime":{"protocol":"x","auth":"bogus"},"settings":{"encoding":"bogus","timeout":"rest-ok"},"capabilities":{"tools":"yes","freeform":["text","bogus"],"input":["text"],"reasoning":{"supported":true,"effort":"high"}},"variants":[{"id":"high","settings":{"encoding":"gzip"},"headers":{"a":1}},{"settings":{}},5]}}}}}|})
  in
  check "model invalid provider diag"
    (has_path diagnostics [ "providers"; "p" ]);
  (match Json.find "providers" normalized with
   | Some providers ->
       check "model invalid provider dropped"
         (Json.find "p" providers = None)
   | None -> failwith "providers");
  (* agent request headers/body *)
  let _normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"agents":{"build":{"request":{"headers":{"a":1},"body":"x"}},"plan":{"request":{"headers":{"a":"b"},"body":{}}}}}|})
  in
  check "agent request invalid drops agent"
    (has_path diagnostics [ "agents"; "build" ]);
  check "agent request valid no diag"
    (not (has_path diagnostics [ "agents"; "plan" ]));
  (* experimental policies: legacy integration.use prefix converts,
     malformed entries diagnosed *)
  let normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"experimental":{"policies":[{"action":"integration.use","resource":"mcp:foo","effect":"deny"},{"action":"bogus","resource":"*","effect":"deny"}]}}|})
  in
  check "exp policy malformed diag"
    (has_path diagnostics [ "experimental"; "policies"; "1" ]);
  (match Json.find "policies" normalized with
   | Some (Json.Array [ policy ]) ->
       check "exp policy converted"
         (Json.find "action" policy = Some (Json.String "mcp.use")
          && Json.find "resource" policy = Some (Json.String "foo"))
   | _ -> failwith "policies shape");
  (* valid deep config: no diagnostics *)
  let _normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"providers":{"p":{"settings":{"timeout":5000,"headerTimeout":false,"transport":"websocket","cache":{"ttl":"5m","warming":{"interval":"auto"}},"tls":{"cert":"c","key":"k"}},"compatibility":{"reasoningField":"reasoning","requireReasoning":true},"models":{"m":{"capabilities":{"tools":true,"input":["text"],"output":["text"],"temperature":false,"reasoning":{"supported":true,"toggle":true,"effort":["low","high"],"budget":{"min":0,"max":100}}},"variants":[{"id":"high"}]}}}}}|})
  in
  check "valid deep no diag" (diagnostics = []);
  print_endline "test_cli4 ok"
