open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("failed: " ^ name)

let parse text =
  match Json.parse text with Ok value -> value | Error _ -> failwith text

let has_path diagnostics path =
  List.exists (fun (d : Config.diagnostic) -> d.path = path) diagnostics

let () =
  (* provider settings/compatibility named leaves, rest kept *)
  let normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"providers":{"p":{"settings":{"timeout":"x","transport":"udp","encoding":"zstd","compaction":{"type":"bogus"},"cache":{"ttl":"5x"},"tls":{"cert":"c"},"custom_opt":1},"compatibility":{"maxTokensField":"bogus","streamUsage":"yes","cacheFormat":"alibaba","mediaInput":"assets"}}}}|})
  in
  let base = [ "providers"; "p" ] in
  check "settings timeout diag"
    (has_path diagnostics (base @ [ "settings"; "timeout" ]));
  check "settings transport diag"
    (has_path diagnostics (base @ [ "settings"; "transport" ]));
  check "settings compaction diag"
    (has_path diagnostics (base @ [ "settings"; "compaction" ]));
  check "settings cache diag"
    (has_path diagnostics (base @ [ "settings"; "cache" ]));
  check "settings tls diag"
    (has_path diagnostics (base @ [ "settings"; "tls" ]));
  check "compat maxTokens diag"
    (has_path diagnostics (base @ [ "compatibility"; "maxTokensField" ]));
  check "compat streamUsage diag"
    (has_path diagnostics (base @ [ "compatibility"; "streamUsage" ]));
  (match Json.find "providers" normalized with
   | Some providers -> (
       match Json.find "p" providers with
       | Some p -> (
           (match Json.find "settings" p with
            | Some settings ->
                check "settings encoding kept"
                  (Json.find "encoding" settings
                   = Some (Json.String "zstd"));
                check "settings rest kept"
                  (Json.find "custom_opt" settings <> None)
            | None -> failwith "settings");
           match Json.find "compatibility" p with
           | Some compat ->
               check "compat sibling kept"
                 (Json.find "cacheFormat" compat
                  = Some (Json.String "alibaba"))
           | None -> failwith "compatibility")
       | None -> failwith "p")
   | None -> failwith "providers");
  (* model capabilities/variants/realtime/settings *)
  let normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"providers":{"p":{"models":{"m":{"type":"chat","realtime":{"protocol":"x","auth":"bogus"},"settings":{"encoding":"bogus","timeout":"rest-ok"},"capabilities":{"tools":"yes","freeform":["text","bogus"],"input":["text"],"reasoning":{"supported":true,"effort":"high"}},"variants":[{"id":"high","settings":{"encoding":"gzip"},"headers":{"a":1}},{"settings":{}},5]}}}}}|})
  in
  let m = [ "providers"; "p"; "models"; "m" ] in
  check "realtime diag" (has_path diagnostics (m @ [ "realtime" ]));
  check "model settings encoding diag"
    (has_path diagnostics (m @ [ "settings"; "encoding" ]));
  check "cap tools diag"
    (has_path diagnostics (m @ [ "capabilities"; "tools" ]));
  check "cap freeform diag"
    (has_path diagnostics (m @ [ "capabilities"; "freeform" ]));
  check "cap reasoning diag"
    (has_path diagnostics (m @ [ "capabilities"; "reasoning" ]));
  check "variant no-id diag"
    (has_path diagnostics (m @ [ "variants"; "1" ]));
  check "variant non-object diag"
    (has_path diagnostics (m @ [ "variants"; "2" ]));
  check "variant headers diag"
    (has_path diagnostics (m @ [ "variants"; "0"; "headers" ]));
  (match Json.find "providers" normalized with
   | Some providers -> (
       match Json.find "p" providers with
       | Some p -> (
           match Json.find "models" p with
           | Some models -> (
               match Json.find "m" models with
               | Some model ->
                   (match Json.find "settings" model with
                    | Some settings ->
                        check "model settings rest kept"
                          (Json.find "timeout" settings
                           = Some (Json.String "rest-ok"))
                    | None -> failwith "model settings");
                   (match Json.find "variants" model with
                    | Some (Json.Array [ variant ]) ->
                        check "variant kept"
                          (Json.find "id" variant
                           = Some (Json.String "high"))
                    | _ -> failwith "variants shape")
               | None -> failwith "m")
           | None -> failwith "models")
       | None -> failwith "p")
   | None -> failwith "providers");
  (* agent request headers/body *)
  let _normalized, diagnostics =
    Config_load.normalize_legacy
      (parse
         {|{"agents":{"build":{"request":{"headers":{"a":1},"body":"x"}},"plan":{"request":{"headers":{"a":"b"},"body":{}}}}}|})
  in
  check "agent request headers diag"
    (has_path diagnostics [ "agents"; "build"; "request"; "headers" ]);
  check "agent request body diag"
    (has_path diagnostics [ "agents"; "build"; "request"; "body" ]);
  check "agent request valid no diag"
    (not (has_path diagnostics [ "agents"; "plan"; "request"; "headers" ]));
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
