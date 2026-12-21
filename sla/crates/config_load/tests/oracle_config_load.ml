(* Differential oracle for config_load: runs the real
   lib/config_load.ml (oracle_src/, verbatim) against a real
   /tmp/ae7-cl fixture tree. *)
let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let kind_name = function
  | Config.Conflict -> "conflict"
  | Config.Invalid -> "invalid"
  | Config.Removed -> "removed"
  | Config.Unsupported -> "unsupported"

let show_diag (d : Config.diagnostic) =
  Printf.printf "d %s:%s:%s\n" (kind_name d.kind)
    (String.concat "." d.path) d.message

let show_sourced (sd : Config_load.sourced_diagnostic) =
  Printf.printf "sd %s %s:%s:%s\n" sd.source
    (kind_name sd.diagnostic.kind)
    (String.concat "." sd.diagnostic.path) sd.diagnostic.message

let show_entry = function
  | Config_load.Document { path; info } ->
      Printf.printf "entry doc path=%s info=%s\n"
        (Option.value path ~default:"-")
        (Json.to_string (Config.info_to_json info))
  | Config_load.Directory path ->
      Printf.printf "entry dir path=%s\n" path
  | Config_load.Integration { integration_id; organization; info } ->
      Printf.printf "entry integration id=%s org=%s info=%s\n"
        integration_id
        (Option.value organization ~default:"-")
        (Json.to_string (Config.info_to_json info))
  | Config_load.Wellknown { integration_id; info } ->
      Printf.printf "entry wellknown id=%s info=%s\n" integration_id
        (Json.to_string (Config.info_to_json info))

let env_table =
  [ ("A", "alpha"); ("B", ""); ("C", "a\"b"); ("D", "x\\y");
    ("E", "line1\nline2") ]

let getenv_of table name = List.assoc_opt name table
let getenv = getenv_of env_table

let write_file path content =
  let dir = Filename.dirname path in
  ignore (Sys.command ("mkdir -p " ^ Filename.quote dir));
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let setup_fixture () =
  ignore (Sys.command "rm -rf /tmp/ae7-cl");
  ignore (Sys.command "mkdir -p /tmp/ae7-cl/start");
  write_file "/tmp/ae7-cl/home/secret.txt" "  s3cr3t\n";
  write_file "/tmp/ae7-cl/home/sub/inner.txt" "inner-content";
  write_file "/tmp/ae7-cl/system/opencode.json" "{\"policies\":[{\"action\":\"provider.use\",\"resource\":\"*\",\"effect\":\"deny\"}],\"shell\":\"sys-shell\"}";
  write_file "/tmp/ae7-cl/system/opencode.jsonc" "{\n// managed\n\"policies\":[{\"action\":\"tool.use\",\"resource\":\"bash\",\"effect\":\"allow\"}],\n\"username\":\"sysuser\",\n}";
  write_file "/tmp/ae7-cl/global/opencode.json" "{\"shell\":\"global-shell\",\"experimental\":{\"project_overlay\":true}}";
  write_file "/tmp/ae7-cl/global/opencode.jsonc" "{\"default_agent\":\"global-agent\"}";
  write_file "/tmp/ae7-cl/explicit.json" "{\"username\":\"explicit-user\",\"instructions\":[\"{file:home/secret.txt}\"]}";
  write_file "/tmp/ae7-cl/direct1.json" "{\"timezone\":\"Europe/Berlin\"}";
  write_file "/tmp/ae7-cl/proj/.opencode/opencode.json" "{\"shell\":\"project-shell\",\"model\":\"openai/gpt\"}";
  write_file "/tmp/ae7-cl/overlay.json" "{\"default_agent\":\"overlay-agent\"}";
  let overlay_dir =
    "/tmp/ae7-cl/config/project/"
    ^ Project_id.resolve "/tmp/ae7-cl/start"
  in
  write_file (overlay_dir ^ "/opencode.json")
    "{\"default_agent\":\"overlay-agent\"}"

let paths : Global_paths.t =
  { home = "/tmp/ae7-cl/home"; data = "/tmp/ae7-cl/data";
    cache = "/tmp/ae7-cl/cache"; config = "/tmp/ae7-cl/config";
    state = "/tmp/ae7-cl/state"; tmp = "/tmp/ae7-cl/tmp";
    bin = "/tmp/ae7-cl/bin"; log = "/tmp/ae7-cl/log";
    repos = "/tmp/ae7-cl/repos"; db = "/tmp/ae7-cl/db" }

let show_loaded (loaded : Config_load.loaded) =
  List.iter show_entry loaded.entries;
  Printf.printf "config %s\n"
    (Json.to_string (Config.info_to_json loaded.config));
  List.iter show_sourced loaded.diagnostics;
  Printf.printf "refs [%s]\n" (String.concat "," loaded.references)

let () =
  setup_fixture ();
  print_endline "== names";
  List.iter
    (fun action ->
      Printf.printf "action %s -> %s / %s\n" action
        (Config_load.normalize_action action)
        (Config_load.renamed_tool action))
    [ "write"; "patch"; "apply_patch"; "task"; "bash";
      "experimental_image_generate";
      "experimental_video_generate"; "read" ];
  List.iter
    (fun id ->
      Printf.printf "provider %s -> %s\n" id
        (Config_load.provider_id id))
    [ "azure-cognitive-services"; "google-vertex-anthropic";
      "openai" ];
  print_endline "== substitute";
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{\"shell\":\"{env:A}\",\"x\":\"{env:MISSING}\",\"y\":\"{env:B}\"}"
   in
   Printf.printf "subst env-only %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{\"shell\":\"{env:C}\",\"file\":\"{file:secret.txt}\"}"
   in
   Printf.printf "subst env-escaped-needed %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{\"shell\":\"{env:A}\",\"file\":\"{file:secret.txt}\"}"
   in
   Printf.printf "subst env-raw-ok %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "prefix {file:sub/inner.txt} suffix"
   in
   Printf.printf "subst file-relative %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{file:~/secret.txt}"
   in
   Printf.printf "subst file-home %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{file:/tmp/ae7-cl/home/secret.txt}"
   in
   Printf.printf "subst file-absolute %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{file:nope.txt} and {env:A}"
   in
   Printf.printf "subst file-missing %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "// {file:secret.txt}\n{\"a\":1}"
   in
   Printf.printf "subst file-comment %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "   // see {file:secret.txt} here\n{\"a\":2}"
   in
   Printf.printf "subst file-comment-indent %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{env:} {file:} {env} {file}"
   in
   Printf.printf "subst empty-tokens %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{env:A and {file:secret.txt"
   in
   Printf.printf "subst unterminated %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{\"x\":\"{env:D}\",\"f\":\"{file:secret.txt}\"}"
   in
   Printf.printf "subst env-backslash %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{\"x\":\"{env:E}\",\"f\":\"{file:secret.txt}\"}"
   in
   Printf.printf "subst env-newline %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "{file:sub/../secret.txt}"
   in
   Printf.printf "subst file-dotdot %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  (let text, refs =
     Config_load.substitute ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" "no tokens here"
   in
   Printf.printf "subst plain %s refs=[%s]\n" (esc text)
     (String.concat "," refs));
  print_endline "== normalize";
  (match Json.parse "{}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm empty %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm empty PARSE-ERROR\n");
  (match Json.parse "[1,2]" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm nonobject-array %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm nonobject-array PARSE-ERROR\n");
  (match Json.parse "\"hello\"" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm nonobject-string %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm nonobject-string PARSE-ERROR\n");
  (match Json.parse "{\"logLevel\":\"debug\",\"server\":{\"port\":1},\"subagent_depth\":2,\"layout\":\"x\",\"shell\":\"zsh\",\"unknown_key\":true}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm unsupported-keys %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm unsupported-keys PARSE-ERROR\n");
  (match Json.parse "{\"agent\":{\"a\":{\"name\":\"A\",\"model\":\"badmodel\",\"variant\":\"v#1\"},\"b\":{\"model\":\"p/m\",\"variant\":\"\"}},\"mode\":{\"c\":{\"model\":123}},\"command\":{\"d\":{\"name\":\"D\",\"model\":\"x\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm selection-diag %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm selection-diag PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"p1\":{\"id\":\"x\",\"whitelist\":[],\"blacklist\":[],\"models\":{\"m1\":{\"release_date\":\"2020\",\"attachment\":true,\"reasoning\":true,\"temperature\":0.5,\"experimental\":true,\"status\":\"active\",\"interleaved\":true},\"m2\":{\"status\":\"deprecated\",\"interleaved\":{\"field\":\"x\"}}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-diag %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-diag PARSE-ERROR\n");
  (match Json.parse "{\"snapshots\":\"yes\",\"update\":\"later\",\"share\":\"sometimes\",\"media\":{\"image\":{\"max_width\":0}},\"snapshot\":true,\"autoupdate\":false,\"autoshare\":true}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm native-atomic-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm native-atomic-invalid PARSE-ERROR\n");
  (match Json.parse "{\"snapshot\":false,\"autoupdate\":\"notify\",\"autoshare\":false,\"attachment\":{\"image\":{\"auto_resize\":true}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm legacy-atomics %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm legacy-atomics PARSE-ERROR\n");
  (match Json.parse "{\"snapshots\":true,\"snapshot\":false,\"update\":\"auto\",\"autoupdate\":false,\"share\":\"manual\",\"autoshare\":true,\"media\":{\"image\":{}},\"attachment\":{\"image\":{\"max_width\":10}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm prefer-conflict %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm prefer-conflict PARSE-ERROR\n");
  (match Json.parse "{\"reference\":{\"a\":\"x\"},\"references\":{\"a\":\"y\",\"b\":\"z\"},\"command\":{\"c1\":{\"template\":\"t1\"},\"c2\":{\"template\":\"t2\"}},\"commands\":{\"c1\":{\"template\":\"native\"},\"bad\":{\"nope\":1}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm merge-reference-command %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm merge-reference-command PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"openai\":{\"api\":\"https://api.example.com\",\"npm\":\"@ai-sdk/openai\",\"env\":[\"OPENAI_KEY\"],\"options\":{\"apiKey\":\"k\",\"headers\":{\"X\":\"1\"},\"body\":{\"a\":1},\"setCacheKey\":true,\"enterpriseUrl\":\"https://e\",\"temperature\":0.5},\"models\":{\"gpt\":{\"id\":\"gpt-x\",\"tool_call\":true,\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"cost\":{\"input\":1,\"output\":2,\"cache_read\":0.1,\"cache_write\":0.2,\"context_over_200k\":{\"input\":3,\"output\":4}},\"status\":\"deprecated\",\"limit\":{\"context\":1000.7,\"input\":500,\"output\":100},\"variants\":{\"fast\":{\"disabled\":true,\"reasoningEffort\":\"low\",\"custom\":1}},\"options\":{\"apiKey\":\"mk\",\"extra\":2},\"provider\":{\"npm\":\"@ai-sdk/openai-compatible\",\"api\":\"https://m.example.com\"}}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-migrate %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-migrate PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"azure-cognitive-services\":{\"npm\":\"@ai-sdk/openai-compatible\",\"env\":[\"AZURE_COGNITIVE_SERVICES_RESOURCE_NAME\",\"OTHER\"],\"options\":{\"apiKey\":\"k\"}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-azure %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-azure PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"azure-cognitive-services\":{\"npm\":\"@ai-sdk/openai-compatible\",\"api\":\"https://custom.example.com\",\"env\":[\"AZURE_COGNITIVE_SERVICES_RESOURCE_NAME\"]}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-azure-api %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-azure-api PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"google-vertex-anthropic\":{\"npm\":\"@ai-sdk/google-vertex/anthropic\",\"models\":{\"claude\":{\"name\":\"Claude\"},\"other\":{\"package\":\"custom\"}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-vertex %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-vertex PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"azure-cognitive-services\":{\"name\":\"legacy\"},\"azure\":{\"name\":\"native\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-alias-blocked %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-alias-blocked PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"bad1\":{\"options\":{\"headers\":{\"X\":1}}},\"bad2\":{\"options\":{\"body\":\"no\"}},\"bad3\":{\"env\":[1]},\"good\":{\"env\":[\"A\"]}},\"providers\":{\"native-bad\":{\"env\":\"no\"},\"native-good\":{\"name\":\"N\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-invalid PARSE-ERROR\n");
  (match Json.parse "{\"provider\":{\"p\":{\"npm\":\"@opencode/ai/custom\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm provider-package-prefix %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm provider-package-prefix PARSE-ERROR\n");
  (match Json.parse "{\"agent\":{\"build\":{\"prompt\":\"be helpful\",\"model\":\"openai/gpt#fast\"},\"title\":{\"description\":\"t\"}},\"mode\":{\"plan\":{\"description\":\"p\",\"mode\":\"subagent\"},\"build\":{\"prompt\":\"mode prompt\"}},\"small_model\":\"openai/gpt-mini\",\"agents\":{\"build\":{\"system\":\"be helpful\",\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\",\"variant\":\"fast\"}},\"extra\":{\"description\":\"e\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agents-merge %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agents-merge PARSE-ERROR\n");
  (match Json.parse "{\"small_model\":\"noslash\",\"agent\":{\"a\":{\"description\":\"a\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agents-small-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agents-small-bad PARSE-ERROR\n");
  (match Json.parse "{\"small_model\":42}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agents-small-nonstring %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agents-small-nonstring PARSE-ERROR\n");
  (match Json.parse "{\"tools\":{\"write\":true,\"bash\":false,\"2\":true,\"10\":false,\"1\":true,\"bad\":\"yes\"},\"permission\":{\"edit\":\"allow\",\"task\":{\"*\":\"deny\",\"secret\":\"bogus\",\"a\":\"ask\"},\"experimental_image_generate\":\"allow\",\"weird\":\"maybe\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm tools-permission %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm tools-permission PARSE-ERROR\n");
  (match Json.parse "{\"permission\":\"ask\",\"permissions\":[{\"action\":\"experimental_video_generate\",\"resource\":\"*\",\"effect\":\"deny\"},{\"action\":\"read\",\"resource\":\"*\",\"effect\":\"allow\"}]}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm permission-string %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm permission-string PARSE-ERROR\n");
  (match Json.parse "{\"permission\":42,\"tools\":\"no\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm permission-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm permission-invalid PARSE-ERROR\n");
  (match Json.parse "{\"plugin\":[\"pkg-a\",[\"pkg-b\",{\"opt\":1}],[\"pkg-c\"],42,[\"pkg-d\",\"notobject\"]],\"plugins\":[\"native\"],\"skills\":{\"paths\":[\"/a\",1,\"/b\"],\"urls\":[\"https://x\",null]}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm plugins-skills %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm plugins-skills PARSE-ERROR\n");
  (match Json.parse "{\"plugin\":[],\"plugins\":\"bad\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm plugins-present-empty %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm plugins-present-empty PARSE-ERROR\n");
  (match Json.parse "{\"model\":\"azure-cognitive-services/gpt#v1\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm model-selection %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm model-selection PARSE-ERROR\n");
  (match Json.parse "{\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\",\"variant\":\"fast\",\"extra\":1}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm model-selection-object %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm model-selection-object PARSE-ERROR\n");
  (match Json.parse "{\"model\":{\"providerID\":\"a/b\",\"model\":\"gpt\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm model-selection-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm model-selection-bad PARSE-ERROR\n");
  (match Json.parse "{\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\",\"variant\":\"a#b\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm model-selection-variant-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm model-selection-variant-bad PARSE-ERROR\n");
  (match Json.parse "{\"agent\":{\"coder\":{\"prompt\":\"sys\",\"model\":\"openai/gpt\",\"variant\":\"fast\",\"temperature\":0.7,\"top_p\":0.9,\"options\":{\"custom_opt\":1},\"my_custom\":\"yes\",\"disable\":true,\"maxSteps\":10,\"color\":\"red\",\"tools\":{\"write\":true,\"bash\":false},\"permission\":{\"edit\":\"deny\",\"read\":{\"*\":\"allow\"}},\"permissions\":[{\"action\":\"x\",\"resource\":\"*\",\"effect\":\"allow\"}],\"request\":{\"headers\":{\"A\":\"b\"},\"body\":{\"existing\":1}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agent-entry-legacy %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agent-entry-legacy PARSE-ERROR\n");
  (match Json.parse "{\"agents\":{\"coder\":{\"system\":\"sys\",\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\"},\"variant\":\"ignored\",\"temperature\":0.7,\"permissions\":[{\"action\":\"experimental_image_generate\",\"resource\":\"*\",\"effect\":\"ask\"}],\"unknown\":\"strip\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agent-entry-native %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agent-entry-native PARSE-ERROR\n");
  (match Json.parse "{\"agent\":{\"a\":{\"color\":\"#a1B2c3\",\"disabled\":false,\"steps\":3}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm agent-entry-legacy-color-ok %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm agent-entry-legacy-color-ok PARSE-ERROR\n");
  (match Json.parse "{\"command\":{\"go\":{\"template\":\"run\",\"model\":\"openai/gpt\",\"variant\":\"fast\"},\"bad\":{\"template\":\"x\",\"model\":\"noslash\"}},\"commands\":{\"native\":{\"template\":\"n\",\"model\":\"openai/gpt\",\"variant\":\"v\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm commands-variant %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm commands-variant PARSE-ERROR\n");
  (match Json.parse "{\"enabled_providers\":[\"openai\",\"azure-cognitive-services\",42],\"disabled_providers\":[\"google\"],\"experimental\":{\"policies\":[{\"action\":\"integration.use\",\"resource\":\"mcp:server1\",\"effect\":\"allow\"},{\"action\":\"integration.use\",\"resource\":\"skill:s1\",\"effect\":\"deny\"},{\"action\":\"integration.use\",\"resource\":\"plugin:p1\",\"effect\":\"allow\"},{\"action\":\"integration.use\",\"resource\":\"other:x\",\"effect\":\"allow\"},{\"action\":\"bogus\",\"resource\":\"*\",\"effect\":\"allow\"}]},\"policies\":[{\"action\":\"tool.use\",\"resource\":\"bash\",\"effect\":\"deny\"}]}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm policies-generated %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm policies-generated PARSE-ERROR\n");
  (match Json.parse "{\"enabled_providers\":[]}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm policies-empty-enabled %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm policies-empty-enabled PARSE-ERROR\n");
  (match Json.parse "{\"enabled_providers\":\"openai\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm policies-enabled-nonarray %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm policies-enabled-nonarray PARSE-ERROR\n");
  (match Json.parse "{\"instructions\":[\"a\",1,\"b\"],\"skills\":[\"s1\",null],\"permissions\":[{\"action\":\"read\",\"resource\":\"*\",\"effect\":\"allow\"},{\"action\":\"x\"},{\"bad\":1},\"nope\"]}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm instructions-recovery %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm instructions-recovery PARSE-ERROR\n");
  (match Json.parse "{\"references\":\"no\",\"commands\":[],\"agents\":42,\"providers\":true}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm collection-roots %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm collection-roots PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":{\"tail_turns\":3,\"prune\":true,\"preserve_recent_tokens\":1000,\"reserved\":200,\"buffer\":\"50%\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm compaction-legacy %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm compaction-legacy PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":{\"preserve_recent_tokens\":1000,\"keep\":{\"tokens\":2000},\"reserved\":200,\"buffer\":300}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm compaction-conflict %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm compaction-conflict PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":{\"buffer\":\"150%\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm compaction-buffer-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm compaction-buffer-bad PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":{\"auto\":true,\"background\":\"yes\",\"keep\":{\"tokens\":500,\"extra\":1},\"buffer\":\"25.5%\",\"unknown\":1}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm compaction-second %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm compaction-second PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":{}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm compaction-empty %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm compaction-empty PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"server1\":{\"type\":\"local\",\"command\":[\"run\"],\"enabled\":false,\"timeout\":5000,\"oauth\":{\"clientId\":\"cid\",\"clientSecret\":\"sec\",\"scope\":\"s\",\"callbackPort\":8080,\"redirectUri\":\"https://r\",\"extra\":\"drop\"}},\"server2\":{\"enabled\":true},\"timeout\":{\"startup\":1000,\"catalog\":\"bad\",\"execution\":2000,\"extra\":1}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-legacy %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-legacy PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"remote1\":{\"type\":\"remote\",\"url\":\"https://x\",\"timeout\":{\"startup\":100}}},\"timeout\":3000},\"experimental\":{\"mcp_timeout\":7000,\"todo\":true}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-native %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-native PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"type\":\"local\",\"command\":[\"x\"]},\"timeout\":{\"type\":\"remote\",\"url\":\"https://y\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-reserved %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-reserved PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"s1\":{\"type\":\"local\",\"command\":[\"a\"]},\"servers\":{\"s1\":{\"type\":\"local\",\"command\":[\"b\"]}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-conflict %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-conflict PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{\"mcp_timeout\":4000}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-timeout-only %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-timeout-only PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{\"mcp_timeout\":-5,\"todo\":false}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-timeout-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-timeout-invalid PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"bad\":\"nope\",\"badtimeout\":{\"type\":\"local\",\"timeout\":\"soon\"}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-server-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-server-invalid PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"s\":{\"type\":\"remote\",\"url\":\"https://x\",\"oauth\":{\"client_id\":\"snake\",\"clientId\":\"camel\"}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm mcp-oauth-snake %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm mcp-oauth-snake PARSE-ERROR\n");
  (match Json.parse "{\"formatter\":{\"prettier\":{\"disabled\":false,\"command\":[\"prettier\"],\"extensions\":[\".js\"],\"environment\":{\"A\":\"b\"}},\"bad\":{\"command\":\"no\"},\"bad2\":\"no\"},\"lsp\":{\"ts\":{\"command\":[\"tsserver\"],\"extensions\":[\".ts\"],\"env\":{\"A\":\"b\"},\"initialization\":{}},\"off\":{\"disabled\":true},\"bad\":{\"extensions\":[]}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm formatter-lsp %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm formatter-lsp PARSE-ERROR\n");
  (match Json.parse "{\"formatter\":true,\"lsp\":false}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm formatter-bool %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm formatter-bool PARSE-ERROR\n");
  (match Json.parse "{\"formatter\":{\"bad\":1},\"lsp\":{\"bad\":2}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm formatter-all-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm formatter-all-bad PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{\"disable_paste_summary\":true,\"batch_tool\":true,\"automations\":true,\"schedules\":[],\"todo\":true,\"unknown\":1},\"watcher\":{\"ignore\":[\"node_modules\",42,\"dist\"],\"other\":1},\"identities\":\"bad\",\"skills\":42,\"mcp\":\"bad\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm experimental-watcher %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm experimental-watcher PARSE-ERROR\n");
  (match Json.parse "{\"watcher\":{\"ignore\":\"no\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm watcher-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm watcher-bad PARSE-ERROR\n");
  (match Json.parse "{\"media\":{\"image\":{\"auto_resize\":true,\"max_width\":100,\"unknown\":1},\"other\":2},\"tool_output\":{\"max_lines\":10,\"max_bytes\":\"bad\"},\"websearch\":{\"provider\":\"exa\",\"extra\":1},\"worktree\":{\"directory\":\"  /tmp/wt  \"},\"warming\":{\"prompt\":\"hi\",\"interval\":\"5 minutes\",\"duration\":\"1.5 hours\",\"extra\":1},\"enterprise\":{\"url\":\"https://e.example.com\",\"extra\":1}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm atomic-fields %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm atomic-fields PARSE-ERROR\n");
  (match Json.parse "{\"media\":{\"image\":{\"max_height\":0}},\"tool_output\":\"no\",\"websearch\":true,\"worktree\":{\"directory\":\"   \"},\"warming\":{\"interval\":\"soon\"},\"enterprise\":{\"url\":42}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm atomic-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm atomic-invalid PARSE-ERROR\n");
  (match Json.parse "{\"warming\":{\"interval\":\"auto\",\"duration\":\"30 seconds\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm warming-auto %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm warming-auto PARSE-ERROR\n");
  (match Json.parse "{\"websearch\":false,\"enterprise\":{},\"media\":{}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm websearch-false %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm websearch-false PARSE-ERROR\n");
  (match Json.parse "{\"commands\":{\"go\":{\"template\":\"run\",\"description\":\"d\",\"agent\":\"build\",\"subagent\":true,\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\"},\"unknown\":1},\"bad\":{\"description\":\"no template\"}},\"plugins\":[\"pkg\",{\"package\":\"p2\",\"options\":{\"a\":1},\"extra\":1},{\"options\":{}},42],\"identities\":{\"corp\":{\"type\":\"oidc\",\"name\":\"Corp\",\"issuer\":\"https://i\",\"client_id\":\"cid\",\"token\":\"access\",\"callback_port\":8080,\"extra\":1},\"cmd\":{\"type\":\"command\",\"name\":\"Cmd\",\"command\":[\"get-token\"]},\"bad\":{\"type\":\"oidc\",\"name\":\"Bad\"}},\"references\":{\"repo\":{\"repository\":\"https://github.com/x/y\",\"branch\":\"main\",\"path\":\"/local\",\"hidden\":true},\"local\":{\"path\":\"/tmp/ref\",\"description\":\"d\"},\"plain\":\"https://example.com\",\"bad\":{\"branch\":\"main\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm entry-schemas %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm entry-schemas PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{\"todo\":true,\"all_flags\":\"yes\",\"video_generate\":{\"model\":\"openai/sora\",\"duration\":10},\"image_generate\":true,\"subagent_depth\":2,\"location_idle_timeout\":\"10 minutes\",\"machine_relays\":[\"https://relay.example.com\",\"ftp://bad\"],\"unknown_flag\":true}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-experimental %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-experimental PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-experimental-empty %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-experimental-empty PARSE-ERROR\n");
  (match Json.parse "{\"experimental\":{\"unknown_flag\":true}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-experimental-unknown-only %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-experimental-unknown-only PARSE-ERROR\n");
  (match Json.parse "{\"agents\":{\"good\":{\"model\":\"openai/gpt\",\"system\":\"s\",\"mode\":\"primary\",\"color\":\"#abcdef\",\"steps\":5,\"permissions\":[{\"action\":\"read\",\"resource\":\"*\",\"effect\":\"allow\",\"extra\":1}],\"request\":{\"headers\":{\"A\":\"b\"},\"body\":{},\"extra\":1},\"unknown\":\"strip\"},\"badcolor\":{\"color\":\"red\",\"system\":\"s\"},\"badmode\":{\"mode\":\"weird\"},\"badsteps\":{\"steps\":0},\"notobject\":\"no\"}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-agents %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-agents PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"openai\":{\"name\":\"OpenAI\",\"env\":[\"OPENAI_KEY\"],\"package\":\"aisdk:@ai-sdk/openai\",\"settings\":{\"timeout\":1000,\"headerTimeout\":false,\"transport\":\"websocket\",\"tls\":{\"cert\":\"c\",\"key\":\"k\"},\"compaction\":{\"type\":\"summary\"},\"cache\":{\"ttl\":\"5m\",\"warming\":true},\"encoding\":\"gzip\",\"custom\":1},\"compatibility\":{\"requireReasoning\":true,\"maxTokensField\":\"max_tokens\",\"cacheFormat\":\"anthropic\",\"mediaInput\":\"assets\"},\"headers\":{\"X\":\"1\"},\"discovery\":{\"format\":\"openai\",\"path\":\"/v1/models\"},\"models\":{\"gpt\":{\"modelID\":\"gpt-x\",\"releaseDate\":\"2024-01-15\",\"capabilities\":{\"tools\":true,\"freeform\":[\"text\",\"regex\"],\"input\":[\"text\"],\"reasoning\":{\"supported\":true,\"toggle\":true,\"effort\":[\"low\",\"high\"],\"budget\":{\"min\":100,\"max\":1000}}},\"variants\":[{\"id\":\"fast\",\"settings\":{\"temperature\":0.5},\"headers\":{\"A\":\"b\"}}],\"cost\":[{\"input\":1,\"output\":2}],\"limit\":{\"context\":1000,\"input\":500},\"realtime\":{\"protocol\":\"webrtc\",\"transports\":[\"webrtc\"],\"auth\":\"ephemeral\"}}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-providers %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-providers PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"bad\":{\"settings\":{\"transport\":\"carrier-pigeon\"}},\"badmodel\":{\"models\":{\"m\":{\"releaseDate\":\"Jan 2024\"}}},\"good\":{\"name\":\"Good\"}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-providers-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-providers-invalid PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"p\":{\"models\":{\"m\":{\"variants\":{\"fast\":{\"temperature\":0.5},\"slow\":{\"settings\":{\"temperature\":0.1},\"headers\":{\"A\":\"b\"}}}}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-model-variants-legacy %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-model-variants-legacy PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"p\":{\"models\":{\"m\":{\"cost\":{\"input\":1},\"limit\":{\"context\":-1},\"variants\":\"no\"}}}}}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm deep-model-cost-bad %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm deep-model-cost-bad PARSE-ERROR\n");
  (match Json.parse "{\"$schema\":\"https://example.com/schema.json\",\"shell\":\"zsh\",\"default_agent\":\"build\",\"username\":\"user\",\"timezone\":\"UTC\",\"automations\":true}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm scalars %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm scalars PARSE-ERROR\n");
  (match Json.parse "{\"$schema\":1,\"shell\":2,\"default_agent\":3,\"username\":4,\"timezone\":5,\"automations\":\"yes\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm scalars-invalid %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm scalars-invalid PARSE-ERROR\n");
  (match Json.parse "{\"shell\":\"first\",\"shell\":\"second\"}" with
   | Ok value ->
       let normalized, diags = Config_load.normalize_legacy value in
       Printf.printf "norm dup-keys %s\n" (Json.to_string normalized);
       List.iter show_diag diags
   | Error _ -> Printf.printf "norm dup-keys PARSE-ERROR\n");
  print_endline "== parse";
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-valid" "{\"shell\":\"zsh\",\"model\":\"openai/gpt\"}"
   in
   Printf.printf "parse valid info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-jsonc" "{\n// comment\n\"shell\":\"bash\",\n}"
   in
   Printf.printf "parse jsonc info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-malformed" "{\"shell\":}"
   in
   Printf.printf "parse malformed info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-nonobject" "[1,2,3]"
   in
   Printf.printf "parse nonobject info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-legacy" "{\"snapshot\":true,\"tools\":{\"bash\":false}}"
   in
   Printf.printf "parse legacy info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-env-file" "{\"shell\":\"{env:A}\",\"username\":\"{file:secret.txt}\"}"
   in
   Printf.printf "parse env-file info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-decode-diag" "{\"shell\":42,\"update\":\"later\"}"
   in
   Printf.printf "parse decode-diag info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  (let info, diags, refs =
     Config_load.parse_document ~getenv ~home:"/tmp/ae7-cl/home"
       ~dir:"/tmp/ae7-cl/home" ~source:"src-empty" ""
   in
   Printf.printf "parse empty info=%s refs=[%s]\n"
     (match info with
      | Some info -> Json.to_string (Config.info_to_json info)
      | None -> "-")
     (String.concat "," refs);
   List.iter show_sourced diags);
  print_endline "== load_file";
  let show_load_file label path =
    try
      let entry, diags, refs =
        Config_load.load_file ~getenv ~home:"/tmp/ae7-cl/home" path
      in
      Printf.printf "load_file %s refs=[%s]\n" label
        (String.concat "," refs);
      (match entry with Some e -> show_entry e | None -> ());
      List.iter show_sourced diags
    with Sys_error msg -> Printf.printf "load_file %s raised %s\n" label msg
  in
  show_load_file "explicit" "/tmp/ae7-cl/explicit.json";
  show_load_file "missing" "/tmp/ae7-cl/missing.json";
  show_load_file "directory" "/tmp/ae7-cl/global";
  show_load_file "under-file" "/tmp/ae7-cl/explicit.json/sub.json";
  print_endline "== load_directory";
  let show_load_dir label directory =
    try
      let entries, diags, refs =
        Config_load.load_directory ~getenv ~home:"/tmp/ae7-cl/home"
          directory
      in
      Printf.printf "load_dir %s refs=[%s]\n" label
        (String.concat "," refs);
      List.iter show_entry entries;
      List.iter show_sourced diags
    with Sys_error msg -> Printf.printf "load_dir %s raised %s\n" label msg
  in
  show_load_dir "global" "/tmp/ae7-cl/global";
  show_load_dir "absent" "/tmp/ae7-cl/absent";
  print_endline "== overlay";
  let info_of text =
    match Json.parse text with
    | Ok value -> (
        match Config.decode value with
        | Ok (info, _) -> info
        | Error _ -> Config.empty)
    | Error _ -> Config.empty
  in
  let doc text =
    Config_load.Document { path = None; info = info_of text }
  in
  let overlay_cases =
    [ ("none", [], []);
      ("env-on", [ ("OPENCODE_FLAGS", "project_overlay") ], []);
      ("env-off",
       [ ("OPENCODE_FLAGS", "-project_overlay") ],
       [ doc "{\"experimental\":{\"project_overlay\":true}}" ]);
      ("env-all", [ ("OPENCODE_FLAGS", "all") ], []);
      ("env-all-off-project-on",
       [ ("OPENCODE_FLAGS", "-all,project_overlay") ], []);
      ("env-last-wins",
       [ ("OPENCODE_FLAGS", "project_overlay,-project_overlay") ],
       []);
      ("env-spaces",
       [ ("OPENCODE_FLAGS", " foo , project_overlay ,") ], []);
      ("experimental",
       [],
       [ doc "{\"experimental\":{\"project_overlay\":true}}" ]);
      ("experimental-last",
       [],
       [ doc "{\"experimental\":{\"project_overlay\":true}}";
         doc "{\"experimental\":{\"project_overlay\":false}}" ]);
      ("all-flags",
       [],
       [ doc "{\"experimental\":{\"all_flags\":true}}" ]);
      ("all-flags-then-off",
       [],
       [ doc "{\"experimental\":{\"all_flags\":true}}";
         doc "{\"experimental\":{\"all_flags\":false}}" ]);
      ("experimental-beats-all-flags",
       [],
       [ doc
           "{\"experimental\":{\"all_flags\":true,\"project_overlay\":false}}" ]);
      ("directory-only", [], [ Config_load.Directory "/x" ]) ]
  in
  List.iter
    (fun (label, table, entries) ->
      Printf.printf "overlay %s %b\n" label
        (Config_load.project_overlay_enabled
           ~getenv:(getenv_of table) entries))
    overlay_cases;
  print_endline "== load";
  let sources : Config_discovery.sources =
    { system = Some ("/tmp/ae7-cl/system", true);
      global = Some "/tmp/ae7-cl/global";
      explicit = Some "/tmp/ae7-cl/explicit.json";
      direct = [ "/tmp/ae7-cl/direct1.json"; "/tmp/ae7-cl/missing.json" ];
      project =
        [ ("/tmp/ae7-cl/proj/.opencode", true);
          ("/tmp/ae7-cl/proj2/.opencode", false) ];
      claude = []; agents = [] }
  in
  Printf.printf "load full\n";
  show_loaded
    (Config_load.load ~getenv
       ~content:"{\"username\":\"content-user\"}"
       ~paths ~sources ~start:"/tmp/ae7-cl/start" ());
  Printf.printf "load overlay-off\n";
  show_loaded
    (Config_load.load
       ~getenv:
         (getenv_of
            (("OPENCODE_FLAGS", "-project_overlay") :: env_table))
       ~paths ~sources ~start:"/tmp/ae7-cl/start" ());
  Printf.printf "load minimal\n";
  show_loaded
    (Config_load.load ~getenv ~paths
       ~sources:
         { system = None; global = None; explicit = None;
           direct = []; project = []; claude = []; agents = [] }
       ~start:"/tmp/ae7-cl/start" ());
  Printf.printf "load system-not-dir\n";
  show_loaded
    (Config_load.load ~getenv ~paths
       ~sources:
         { sources with system = Some ("/tmp/ae7-cl/system", false) }
       ~start:"/tmp/ae7-cl/start" ());
  (try
     let loaded =
       Config_load.load ~getenv ~paths
         ~sources:
           { system = None; global = None;
             explicit = Some "/tmp/ae7-cl/global"; direct = [];
             project = []; claude = []; agents = [] }
         ~start:"/tmp/ae7-cl/start" ()
     in
     Printf.printf "load raised-case entries=%d\n"
       (List.length loaded.entries)
   with Sys_error msg -> Printf.printf "load raised %s\n" msg);
  print_endline "== sanitize";
  (match Json.parse "{\"providers\":{\"openai\":{\"env\":[\"OPENAI_KEY\"],\"settings\":{\"apiKey\":\"secret\",\"temperature\":0.5},\"models\":{\"gpt\":{\"settings\":{\"authToken\":\"x\",\"temperature\":0.7},\"variants\":[{\"id\":\"fast\",\"settings\":{\"accessToken\":\"y\",\"effort\":\"low\"}}]}}}},\"model\":\"openai/gpt\",\"default_agent\":\"build\",\"compaction\":{\"auto\":true},\"tool_output\":{\"max_lines\":10},\"media\":{\"image\":{}},\"warming\":true,\"agents\":{\"coder\":{\"model\":\"openai/gpt\",\"system\":\"s\",\"mode\":\"primary\",\"hidden\":false,\"color\":\"#abcdef\",\"steps\":5,\"disabled\":false,\"request\":{\"headers\":{\"A\":\"b\"}},\"permissions\":[{\"action\":\"read\",\"resource\":\"*\",\"effect\":\"allow\"},{\"action\":\"edit\",\"resource\":\"*\",\"effect\":\"deny\"},{\"action\":\"bash\",\"resource\":\"*\",\"effect\":\"ask\"}]},\"bad\":\"nope\"},\"mcp\":{\"servers\":{\"remote1\":{\"type\":\"remote\",\"url\":\"https://x\"},\"local1\":{\"type\":\"local\",\"command\":[\"run\"]}},\"timeout\":1000},\"policies\":[{\"action\":\"tool.use\",\"resource\":\"bash\",\"effect\":\"deny\"},{\"action\":\"future.action\",\"resource\":\"*\",\"effect\":\"allow\"},{\"action\":\"tool.use\",\"resource\":\"*\",\"effect\":\"future\"}],\"websearch\":{\"provider\":\"exa\"},\"shell\":\"zsh\",\"plugins\":[\"evil\"],\"permissions\":[{\"action\":\"*\",\"resource\":\"*\",\"effect\":\"allow\"}]}" with
   | Ok value ->
       Printf.printf "san full %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote full %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san full PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"bad\":\"nope\"}}" with
   | Ok value ->
       Printf.printf "san strict-providers %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-providers %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-providers PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"p\":{\"models\":{\"m\":\"nope\"}}}}" with
   | Ok value ->
       Printf.printf "san strict-model %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-model %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-model PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"s\":{\"type\":\"weird\",\"url\":\"https://x\"}}}}" with
   | Ok value ->
       Printf.printf "san strict-mcp-type %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-mcp-type %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-mcp-type PARSE-ERROR\n");
  (match Json.parse "{\"mcp\":{\"servers\":{\"s\":{\"type\":\"remote\"}}}}" with
   | Ok value ->
       Printf.printf "san strict-mcp-nourl %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-mcp-nourl %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-mcp-nourl PARSE-ERROR\n");
  (match Json.parse "{\"websearch\":true}" with
   | Ok value ->
       Printf.printf "san strict-websearch %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-websearch %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-websearch PARSE-ERROR\n");
  (match Json.parse "{\"policies\":[{\"action\":\"tool.use\",\"effect\":\"deny\"}]}" with
   | Ok value ->
       Printf.printf "san strict-policies %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote strict-policies %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san strict-policies PARSE-ERROR\n");
  (match Json.parse "[1]" with
   | Ok value ->
       Printf.printf "san nonobject %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote nonobject %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san nonobject PARSE-ERROR\n");
  (match Json.parse "{\"providers\":{\"openai\":{}},\"model\":\"anthropic/claude\",\"agents\":{\"a\":{\"model\":{\"providerID\":\"openai\",\"model\":\"gpt\",\"variant\":\"fast\"}}}}" with
   | Ok value ->
       Printf.printf "san own-model-only %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote own-model-only %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san own-model-only PARSE-ERROR\n");
  (match Json.parse "{\"compaction\":\"no\",\"warming\":{\"prompt\":\"hi\"},\"agents\":\"no\",\"model\":42,\"default_agent\":42}" with
   | Ok value ->
       Printf.printf "san lenient %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote lenient %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san lenient PARSE-ERROR\n");
  (match Json.parse "{}" with
   | Ok value ->
       Printf.printf "san empty %s\n"
         (match Config_load.sanitize_remote value with
          | Some sanitized -> Json.to_string sanitized
          | None -> "none");
       Printf.printf "remote empty %s\n"
         (match Config_load.remote_document value with
          | Some info -> Json.to_string (Config.info_to_json info)
          | None -> "none")
   | Error _ -> Printf.printf "san empty PARSE-ERROR\n");
  print_endline "== entries";
  let providers_info =
    info_of
      "{\"providers\":{\"openai\":{},\"anthropic\":{}},\"policies\":[{\"action\":\"tool.use\",\"resource\":\"bash\",\"effect\":\"deny\"}]}"
  in
  let providers_info2 =
    info_of "{\"providers\":{\"openai\":{},\"google\":{}}}"
  in
  let entries =
    [ Config_load.Wellknown
        { integration_id = "https://a.example.com";
          info = providers_info };
      Config_load.Document { path = Some "/x.json"; info = providers_info2 };
      Config_load.Directory "/x";
      Config_load.Wellknown
        { integration_id = "https://b.example.com";
          info = providers_info2 };
      Config_load.Integration
        { integration_id = "console"; organization = Some "org";
          info = providers_info } ]
  in
  Printf.printf "suppliers [%s]\n"
    (String.concat ","
       (List.map
          (fun (provider, origin) -> provider ^ "=" ^ origin)
          (Config_load.suppliers entries)));
  List.iter
    (fun entry ->
      Printf.printf "entry_info %s\n"
        (match Config_load.entry_info entry with
         | Some info -> Json.to_string (Config.info_to_json info)
         | None -> "-"))
    entries;
  List.iter
    (fun entry -> show_entry (Config_load.withhold entry))
    entries;
  print_endline "== done"
