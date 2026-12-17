open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core15: " ^ name)

(* ---------- app.test.ts ---------- *)
let () =
  check "app useragent"
    (App.useragent
       (App.make ~name:"sdk" ~version:"1.2.3" ~channel:"beta" ())
     = "opencode/beta/1.2.3/sdk")

(* ---------- config/watch.test.ts ---------- *)
let () =
  let project =
    Config_discovery.normalize
      (Filename.concat (Sys.getcwd ()) "watch-plan-project")
  in
  let join = Config_discovery.join in
  let root = join project ".opencode" in
  let sources : Config_discovery.sources =
    {
      system = None;
      global = None;
      explicit = None;
      direct =
        List.map (join project) [ "opencode.json"; "opencode.jsonc" ];
      project = [ (root, false) ];
      claude = [ join project ".claude" ];
      agents = [ join project ".agents" ];
    }
  in
  check "watch plan missing grouped"
    (Config_watch.plan sources
     = [
         Config_watch.Entries
           {
             path = project;
             names =
               [
                 ".agents";
                 ".claude";
                 ".opencode";
                 "opencode.json";
                 "opencode.jsonc";
               ];
           };
       ]);
  let system = join project "system-opencode" in
  let present =
    {
      sources with
      system = Some (system, true);
      project = [ (root, true) ];
    }
  in
  check "watch plan present keeps parent"
    (Config_watch.plan present
     = [
         Config_watch.Directory
           { path = system; ignore = Config_watch.ignore_globs };
         Config_watch.Directory
           { path = root; ignore = Config_watch.ignore_globs };
         Config_watch.Entries
           {
             path = project;
             names =
               [
                 ".agents";
                 ".claude";
                 ".opencode";
                 "opencode.json";
                 "opencode.jsonc";
                 "system-opencode";
               ];
           };
       ]);
  check "watch explicit already covered"
    (Config_watch.plan
       { sources with explicit = Some (List.hd sources.direct) }
     = Config_watch.plan sources);
  let present_root = { sources with project = [ (root, true) ] } in
  check "watch explicit inside present root covered"
    (Config_watch.plan
       { present_root with explicit = Some (join root "custom.json") }
     = Config_watch.plan present_root);
  let directory =
    Config_discovery.normalize
      (Filename.concat (Sys.getcwd ()) "watch-plan-external")
  in
  check "watch explicit external exact"
    (List.mem
       (Config_watch.Entries { path = directory; names = [ "custom.json" ] })
       (Config_watch.plan
          { sources with explicit = Some (join directory "custom.json") }));
  (* inputs predicate: roots, root config names, direct/claude/agents,
     explicit and references feed the loaded config, case-insensitively *)
  let is_input =
    Config_watch.inputs
      { sources with explicit = Some "/elsewhere/custom.json" }
      [ "/refs/shared.json" ]
  in
  check "watch inputs root name" (is_input (join root "opencode.jsonc"));
  check "watch inputs direct" (is_input (join project "opencode.json"));
  check "watch inputs explicit" (is_input "/elsewhere/custom.json");
  check "watch inputs reference" (is_input "/refs/shared.json");
  check "watch inputs case insensitive"
    (is_input (String.uppercase_ascii (join project "opencode.json")));
  check "watch inputs unrelated" (not (is_input (join project "README.md")))

(* ---------- plugin/provider-databricks.test.ts ---------- *)
let () =
  let template = "https://${DATABRICKS_HOST}/ai-gateway/mlflow/v1" in
  check "databricks bare host"
    (Provider_plugins.Databricks.substitute_host ~base_url:template
       ~host:"adb-123.azuredatabricks.net"
     = "https://adb-123.azuredatabricks.net/ai-gateway/mlflow/v1");
  check "databricks host with scheme"
    (Provider_plugins.Databricks.substitute_host ~base_url:template
       ~host:"https://adb-123.azuredatabricks.net/"
     = "https://adb-123.azuredatabricks.net/ai-gateway/mlflow/v1")

(* ---------- plugin/provider-cerebras.test.ts ----------
   ---------- plugin/provider-kilo.test.ts ---------- *)
let provider ?package ?base_url ?headers ?activation id =
  {
    (Models_catalog.empty_provider id) with
    package = Option.value package ~default:"";
    settings =
      Option.map
        (fun url -> Json.Object [ ("baseURL", Json.String url) ])
        base_url;
    headers;
    activation = Option.value activation ~default:Models_catalog.Auto;
  }

let headers_of providers id =
  (List.find (fun p -> p.Models_catalog.id = id) providers).headers

let () =
  let open Provider_plugins.Attribution in
  let catalog =
    [
      provider "cerebras" ~package:"@opencode/ai/providers/cerebras"
        ~headers:[ ("Existing", "1") ];
      provider "groq";
      provider "custom-cerebras"
        ~package:"@opencode/ai/providers/cerebras"
        ~headers:[ ("Existing", "1") ];
    ]
  in
  let stamped = apply cerebras catalog in
  check "cerebras legacy header"
    (headers_of stamped "cerebras"
     = Some
         [
           ("Existing", "1");
           ("X-Cerebras-3rd-Party-Integration", "opencode");
         ]);
  check "cerebras ignores non-cerebras" (headers_of stamped "groq" = None);
  check "cerebras custom native"
    (headers_of stamped "custom-cerebras"
     = Some
         [
           ("Existing", "1");
           ("X-Cerebras-3rd-Party-Integration", "opencode");
         ]);
  check "kilo registered"
    (List.mem "opencode.provider.kilo" (List.map (fun r -> r.id) rules));
  let catalog =
    [
      provider "kilo" ~package:"@opencode/ai/providers/openai-compatible"
        ~base_url:"https://api.kilo.ai/api/gateway"
        ~headers:[ ("Existing", "value") ];
      provider "openrouter";
    ]
  in
  let stamped = apply kilo catalog in
  check "kilo referer headers"
    (headers_of stamped "kilo"
     = Some
         [
           ("Existing", "value");
           ("HTTP-Referer", "https://opencode.ai/");
           ("X-Title", "opencode");
         ]);
  check "kilo ignores openrouter" (headers_of stamped "openrouter" = None);
  let catalog =
    [
      provider "kilo" ~package:"aisdk:kilo";
      provider "custom-kilo"
        ~package:"@opencode/ai/providers/openai-compatible"
        ~base_url:"https://api.kilo.ai/api/gateway";
    ]
  in
  let stamped = apply kilo catalog in
  check "kilo endpoint package matching, not id"
    (headers_of stamped "kilo" = None
     && headers_of stamped "custom-kilo"
        = Some
            [
              ("HTTP-Referer", "https://opencode.ai/");
              ("X-Title", "opencode");
            ]);
  (* userWins: zenmux keeps every configured header, nvidia only the
     billing origin; llmgateway needs a configured, active provider *)
  let catalog =
    [
      provider "zenmux" ~package:"@opencode/ai/providers/openai-compatible"
        ~base_url:"https://zenmux.ai/api/v1"
        ~headers:[ ("HTTP-Referer", "https://example.com/") ];
      provider "nvidia" ~package:"@opencode/ai/providers/openai-compatible"
        ~base_url:"https://integrate.api.nvidia.com/v1"
        ~headers:
          [
            ("HTTP-Referer", "https://example.com/");
            ("X-BILLING-INVOKE-ORIGIN", "Mine");
          ];
    ]
  in
  check "zenmux user wins"
    (headers_of (apply zenmux catalog) "zenmux"
     = Some
         [
           ("HTTP-Referer", "https://example.com/");
           ("X-Title", "opencode");
         ]);
  check "nvidia billing user wins"
    (headers_of (apply nvidia catalog) "nvidia"
     = Some
         [
           ("HTTP-Referer", "https://opencode.ai/");
           ("X-BILLING-INVOKE-ORIGIN", "Mine");
           ("X-Title", "opencode");
         ]);
  let gateway =
    provider "llmgateway"
      ~package:"@opencode/ai/providers/openai-compatible"
      ~base_url:"https://api.llmgateway.io/v1"
  in
  check "llmgateway unconfigured skipped"
    (headers_of (apply ~configured:[] llmgateway [ gateway ]) "llmgateway"
     = None);
  check "llmgateway configured stamped"
    (headers_of
       (apply ~configured:[ "llmgateway" ] llmgateway [ gateway ])
       "llmgateway"
     = Some
         [
           ("HTTP-Referer", "https://opencode.ai/");
           ("X-Title", "opencode");
           ("X-Source", "opencode");
         ]);
  check "llmgateway disabled skipped"
    (headers_of
       (apply ~configured:[ "llmgateway" ] llmgateway
          [ { gateway with activation = Models_catalog.Disabled } ])
       "llmgateway"
     = None)

(* ---------- plugin/host-model.test.ts ---------- *)
let () =
  let chat = Models_catalog.empty_model "test" "chat-model" in
  let image =
    {
      (Models_catalog.empty_model "test" "meta/muse-spark-1.1") with
      type_ = "image";
    }
  in
  let catalog : Models_catalog.catalog =
    [
      {
        provider = Models_catalog.empty_provider "test";
        models = [ chat; image ];
        environment = [];
      };
    ]
  in
  let model_ids (models : Models_catalog.model_info list) =
    List.map (fun (m : Models_catalog.model_info) -> m.id) models
  in
  let chat_ids = model_ids (Models_catalog.available_of_types catalog []) in
  check "host model default chat only"
    (chat_ids = [ "chat-model" ]
     && not (List.mem "meta/muse-spark-1.1" chat_ids));
  check "host model empty types is chat"
    (model_ids (Models_catalog.available_of_types catalog []) = chat_ids);
  check "host model image on request"
    (model_ids (Models_catalog.available_of_types catalog [ "image" ])
     = [ "meta/muse-spark-1.1" ]);
  check "host model chat and image"
    (model_ids (Models_catalog.available_of_types catalog [ "chat"; "image" ])
     = chat_ids @ [ "meta/muse-spark-1.1" ])

(* ---------- plugin/session-update.test.ts ----------
   ---------- plugin/session-remove.test.ts ---------- *)
let () =
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "create"
  in
  let id = Session.id session in
  (match Session_store.update store id ~archived:true () with
   | Ok _ -> ()
   | Error _ -> check "session update archive" false);
  let archived = session.Session.time_archived in
  check "session archived stamped" (archived <> None);
  (match
     Session_store.update store id ~title:"still archived" ()
   with
   | Ok _ -> ()
   | Error _ -> check "session update title" false);
  check "session archived kept on title update"
    (session.Session.time_archived = archived
     && session.Session.title = Some "still archived");
  (match Session_store.unarchive store id with
   | Ok _ -> ()
   | Error _ -> check "session unarchive" false);
  check "session unarchived" (session.Session.time_archived = None);
  check "session update missing"
    (Session_store.update store "ses_missing" ~archived:true ()
     = Error (Session_store.Not_found "ses_missing"));
  (* remove deletes children, keeps unrelated, missing fails *)
  let parent =
    match Session_store.create store ~title:"Temporary worker" () with
    | Ok session -> session
    | Error _ -> failwith "create parent"
  in
  let child =
    match
      Session_store.create store ~parentID:(Session.id parent) ()
    with
    | Ok session -> session
    | Error _ -> failwith "create child"
  in
  let unrelated =
    match Session_store.create store ~title:"Unrelated session" () with
    | Ok session -> session
    | Error _ -> failwith "create unrelated"
  in
  check "session remove ok"
    (Session_store.remove store (Session.id parent) = Ok ());
  check "session remove parent gone"
    (Session_store.get store (Session.id parent) = None);
  check "session remove child gone"
    (Session_store.get store (Session.id child) = None);
  check "session remove unrelated kept"
    (Session_store.get store (Session.id unrelated) = Some unrelated);
  check "session remove missing fails"
    (Session_store.remove store (Session.id parent)
     = Error (Session_store.Not_found (Session.id parent)))

let () = print_endline "test_ut_core15 ok"
