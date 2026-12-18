(* Ported unit tests: packages/core/test/{model,provider,credential,
   credential-refresh,model-free,catalog,models}.test.ts (opencode
   v2.5.1 source, read as plain text). Each group names the original
   file and case. Effect-service cases are reduced to the pure
   decision they assert against the OCaml modules; cases needing the
   Effect runtime, bus, SQLite, HTTP mocks, or recorded fixtures are
   listed as unported in the section report. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("ut_provider: " ^ name)

let model provider_id id =
  Models_catalog.empty_model provider_id id

let snapshot provider_id models =
  {
    Models_catalog.provider =
      {
        (Models_catalog.empty_provider provider_id) with
        activation = Models_catalog.Enabled;
      };
    models;
    environment = [];
  }

let ids models =
  List.map (fun (m : Models_catalog.model_info) -> m.id) models

let cost input =
  [
    {
      Models_catalog.input;
      output = 0.;
      cache_read = 0.;
      cache_write = 0.;
      tier_size = None;
    };
  ]

(* model.test.ts: Model.parse "parses %j at the first slash" *)
let () =
  check "model.parse vendor/model"
    (Model_ref.parse_model "vendor/model" = ("vendor", "model"));
  check "model.parse vendor/team/model"
    (Model_ref.parse_model "vendor/team/model" = ("vendor", "team/model"));
  check "model.parse vendor" (Model_ref.parse_model "vendor" = ("vendor", ""))

(* provider.test.ts: "passes flat settings to native packages without
   Core settings" / "inherits shared and loose settings without
   provider-only policies" *)
let () =
  let settings =
    Some
      (Json.Object
         [
           ("apiKey", Json.String "secret");
           ("reasoningEffort", Json.String "high");
           ("chunkTimeout", Json.Number "1000");
           ("compaction", Json.Object [ ("type", Json.String "native") ]);
           ("cache", Json.Object [ ("ttl", Json.String "1h") ]);
           ("encoding", Json.String "gzip");
           ("transport", Json.String "websocket");
         ])
  in
  check "provider.nativeSettings"
    (Models_catalog.native_settings settings
    = Some
        (Json.Object
           [
             ("apiKey", Json.String "secret");
             ("reasoningEffort", Json.String "high");
           ]));
  let settings =
    Some
      (Json.Object
         [
           ("timeout", Json.Number "60000");
           ("chunkTimeout", Json.Number "30000");
           ("transport", Json.String "websocket");
           ("compaction", Json.Object [ ("type", Json.String "native") ]);
           ("reasoningEffort", Json.String "high");
         ])
  in
  check "provider.modelSettings"
    (Models_catalog.model_settings settings
    = Some
        (Json.Object
           [
             ("compaction", Json.Object [ ("type", Json.String "native") ]);
             ("reasoningEffort", Json.String "high");
           ]));
  check "provider.modelSettings undefined"
    (Models_catalog.model_settings None = None)

(* model-resolver.test.ts: "waits 10 minutes for headers from Gemini
   and DeepSeek models unless settings say otherwise" and "applies
   provider timeouts to resolved image, video, and decision models"
   (timeout resolution part) *)
let () =
  check "timeouts gemini family"
    (Models_catalog.provider_timeouts None (Some "gemini-pro")
    = (None, Some 600_000, Some 900_000));
  check "timeouts deepseek family"
    (Models_catalog.provider_timeouts None (Some "deepseek-flash")
    = (None, Some 600_000, Some 900_000));
  check "timeouts other family"
    (Models_catalog.provider_timeouts None (Some "gpt")
    = (None, Some 300_000, Some 900_000));
  let settings =
    Some
      (Json.Object
         [
           ("timeout", Json.Number "60000");
           ("headerTimeout", Json.Number "1000");
           ("chunkTimeout", Json.Bool false);
         ])
  in
  check "timeouts settings win, false disables"
    (Models_catalog.provider_timeouts settings (Some "gemini-pro")
    = (Some 60_000, Some 1000, None));
  let settings =
    Some (Json.Object [ ("headerTimeout", Json.String "soon") ])
  in
  check "timeouts invalid dropped"
    (Models_catalog.provider_timeouts settings None
    = (None, Some 300_000, Some 900_000))

(* credential.test.ts: "stores, updates, lists, and removes
   credentials" *)
let () =
  let store = Credential.create_store () in
  let created =
    Credential.create store ~integration_id:"openai" ~label:"Work"
      (Credential.Key { key = "secret"; metadata = None })
  in
  check "credential list after create"
    (Credential.list store "openai" = [ created ]);
  check "credential update label"
    (Credential.update store created.id ~label:"Personal" ());
  check "credential label updated"
    ((List.hd (Credential.list store "openai")).label = "Personal");
  let additional =
    Credential.create store ~integration_id:"openai" ~label:"Additional"
      (Credential.Key { key = "additional"; metadata = None })
  in
  check "credential list order"
    (List.map
       (fun (e : Credential.entry) -> e.id)
       (Credential.list store "openai")
    = [ created.id; additional.id ]);
  check "credential remove" (Credential.remove store additional.id);
  check "credential list after remove"
    (List.map
       (fun (e : Credential.entry) -> e.id)
       (Credential.list store "openai")
    = [ created.id ])

(* credential.test.ts: "reads key form answers stored in
   configuration before v2.1 as metadata" *)
let () =
  let legacy =
    {|{"type":"key","key":"secret","metadata":{"imported":true,"resourceName":"older"},"configuration":{"resourceName":"answered"}}|}
  in
  match Credential.value_of_string legacy with
  | Ok (Credential.Key { key; metadata = Some metadata }) ->
      check "legacy key" (key = "secret");
      check "legacy configuration wins over metadata"
        (List.assoc_opt "resourceName" metadata
        = Some (Json.String "answered"));
      check "legacy metadata kept"
        (List.assoc_opt "imported" metadata = Some (Json.Bool true))
  | _ -> failwith "ut_provider: legacy credential decode"

(* credential.test.ts: "activates older credentials without affecting
   other integrations" *)
let () =
  let store = Credential.create_store () in
  let key value = Credential.Key { key = value; metadata = None } in
  let older = Credential.create store ~integration_id:"openai" (key "older") in
  let newer = Credential.create store ~integration_id:"openai" (key "newer") in
  let other_older =
    Credential.create store ~integration_id:"anthropic" (key "other-older")
  in
  let other_newer =
    Credential.create store ~integration_id:"anthropic" (key "other-newer")
  in
  let list_ids integration =
    List.map
      (fun (e : Credential.entry) -> e.id)
      (Credential.list store integration)
  in
  check "activate older" (Credential.activate store older.id);
  check "active sorts last" (list_ids "openai" = [ newer.id; older.id ]);
  check "other integration untouched"
    (list_ids "anthropic" = [ other_older.id; other_newer.id ]);
  check "activate missing is no-op"
    (not (Credential.activate store "cred_missing"));
  check "selection unchanged after missing activate"
    (list_ids "openai" = [ newer.id; older.id ]);
  check "activate other older" (Credential.activate store other_older.id);
  check "other active sorts last"
    (list_ids "anthropic" = [ other_newer.id; other_older.id ]);
  check "remove active promotes newest remaining"
    (Credential.remove store older.id
    && list_ids "openai" = [ newer.id ]
    && (Credential.active_entry store "openai"
       |> Option.map (fun (e : Credential.entry) -> e.id)
       = Some newer.id))

(* credential.test.ts: "creates credentials with a requested ID
   without taking over the current selection" (selection part; bus
   events unported) *)
let () =
  let store = Credential.create_store () in
  let key value = Credential.Key { key = value; metadata = None } in
  let first =
    Credential.create store ~id:"cred_0000imported" ~integration_id:"openai"
      ~activate:false (key "first")
  in
  check "requested id kept" (first.id = "cred_0000imported");
  check "first credential is the selection"
    ((Credential.active_entry store "openai"
     |> Option.map (fun (e : Credential.entry) -> e.id))
    = Some first.id);
  let legacy = Credential.create store ~integration_id:"openai" (key "legacy") in
  let imported =
    Credential.create store ~integration_id:"openai" ~activate:false
      (key "imported")
  in
  check "activate:false does not take over"
    ((Credential.active_entry store "openai"
     |> Option.map (fun (e : Credential.entry) -> e.id))
    = Some legacy.id);
  check "list order with imported"
    (List.map
       (fun (e : Credential.entry) -> e.id)
       (Credential.list store "openai")
    = [ first.id; imported.id; legacy.id ])

(* credential-refresh.test.ts: Credential.expiring "is due within
   five minutes of expiry" / "never expires a token without a
   lifetime" *)
let () =
  let now = 1_000_000_000 in
  let oauth expires =
    Credential.OAuth
      {
        method_id = "oauth";
        access = "a";
        refresh = "r";
        expires;
        metadata = None;
      }
  in
  check "expiring within five minutes"
    (Credential.expiring ~now_ms:now (oauth (now + (4 * 60_000))));
  check "not expiring at six minutes"
    (not (Credential.expiring ~now_ms:now (oauth (now + (6 * 60_000)))));
  check "no lifetime never expires"
    (not (Credential.expiring ~now_ms:now (oauth 0)))

(* credential-refresh.test.ts: "saves the refreshed value", "returns
   the stored row when another caller already refreshed it", "keeps a
   row that changed while the refresh ran", "resolves undefined for a
   missing credential" *)
let () =
  let oauth access refresh expires =
    Credential.OAuth
      { method_id = "oauth"; access; refresh; expires; metadata = None }
  in
  let access_of = function
    | Credential.OAuth { access; _ } -> access
    | _ -> ""
  in
  let store = Credential.create_store () in
  let created =
    Credential.create store ~integration_id:"test"
      (oauth "old-access" "old-refresh" 1)
  in
  let value = oauth "new-access" "new-refresh" 9_007_199_254_740_991 in
  (match
     Oauth_refresh.refresh store ~id:created.id
       ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok value)
       ()
   with
   | Ok outcome ->
       check "refresh saves value"
         (Oauth_refresh.outcome_value outcome = Some value)
   | Error _ -> failwith "ut_provider: refresh saves");
  check "refresh persisted"
    ((Credential.get store created.id
     |> Option.map (fun (e : Credential.entry) -> e.value))
    = Some value);
  let calls = ref 0 in
  (match
     Oauth_refresh.refresh store ~id:created.id
       ~stale:(fun _ _ -> false)
       ~refresh:(fun _ ->
         incr calls;
         Ok (oauth "other" "other" 2))
       ()
   with
   | Ok outcome ->
       check "already refreshed returns stored row"
         (Option.map access_of (Oauth_refresh.outcome_value outcome)
         = Some "new-access")
   | Error _ -> failwith "ut_provider: already refreshed");
  check "already refreshed does not call refresh" (!calls = 0);
  let replaced = oauth "other-access" "other-refresh" 3 in
  (match
     Oauth_refresh.refresh store ~id:created.id
       ~stale:(fun _ _ -> true)
       ~refresh:(fun _ ->
         ignore (Credential.update store created.id ~value:replaced ());
         Ok (oauth "newer-access" "newer-refresh" 2))
       ()
   with
   | Ok outcome ->
       check "changed row kept"
         (Oauth_refresh.outcome_value outcome = Some replaced)
   | Error _ -> failwith "ut_provider: changed row");
  check "changed row persisted"
    ((Credential.get store created.id
     |> Option.map (fun (e : Credential.entry) -> e.value))
    = Some replaced);
  match
    Oauth_refresh.refresh store ~id:"cred_missing"
      ~stale:(fun _ _ -> true)
      ~refresh:(fun _ -> failwith "unreachable")
      ()
  with
  | Ok outcome ->
      check "missing credential resolves undefined"
        (Oauth_refresh.outcome_value outcome = None)
  | Error _ -> failwith "ut_provider: missing credential"

(* credential.test.ts: "publishes a refresh only when it leaves the
   credential without a token" (notification decision part) *)
let () =
  let oauth access refresh =
    Credential.OAuth
      { method_id = "oauth"; access; refresh; expires = 1; metadata = None }
  in
  let store = Credential.create_store () in
  let created =
    Credential.create store ~integration_id:"acme" (oauth "access-1" "refresh-1")
  in
  let notified = ref 0 in
  let refresh value =
    Oauth_refresh.refresh store ~id:created.id
      ~stale:(fun _ _ -> true)
      ~refresh:(fun _ -> Ok value)
      ~on_updated:(fun ~integration_id:_ ~credential_id:_ -> incr notified)
      ()
  in
  ignore (refresh (oauth "access-2" "refresh-2"));
  check "refresh with token stays quiet" (!notified = 0);
  ignore (refresh (oauth "" ""));
  check "refresh leaving no token notifies" (!notified = 1);
  ignore (refresh (oauth "" ""));
  check "second empty refresh stays quiet" (!notified = 1)

(* model-free.test.ts: "<provider> catalog with
   OPENCODE_DISABLE_FREE_MODELS=<flag>" for opencode and opencode-go,
   flag unset and "1" (available/default/get/small decisions) *)
let () =
  List.iter
    (fun provider_id ->
      List.iter
        (fun flag ->
          let getenv name =
            if name = "OPENCODE_DISABLE_FREE_MODELS" then flag else None
          in
          let free =
            {
              (model provider_id "big-pickle") with
              released = 3000.;
              family = Some "gpt-luna";
              capabilities =
                {
                  tools = true;
                  input = [ "text" ];
                  output = [ "text" ];
                  temperature = None;
          reasoning_updates = None;
          tools_async = None;
                reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
                };
            }
          in
          let paid =
            {
              (model provider_id "paid") with
              released = 2000.;
              cost = cost 1.;
            }
          in
          let local = model "other" "local" in
          let catalog =
            [
              snapshot provider_id [ free; paid ];
              snapshot "other" [ local ];
            ]
          in
          let disabled = flag = Some "1" in
          (* Signed out: paid opencode models are disabled, so the
             available set differs from the service-level case where
             every provider is connected. Connect the provider to
             mirror the original setup. *)
          let available =
            Free_models.available_catalog ~getenv ~connected:true
              ~connected_ids:[ provider_id; "other" ] catalog
          in
          let available_ids =
            ids (Models_catalog.available_models available)
          in
          check
            (Printf.sprintf "free disable %s flag=%s available" provider_id
               (Option.value flag ~default:"unset"))
            (List.sort String.compare available_ids
            = List.sort String.compare
                (if disabled then [ "paid"; "local" ]
                 else [ "big-pickle"; "paid"; "local" ]));
          let default =
            Models_catalog.default_model available
              ~configured:
                (Some
                   (Model_ref.make ~provider_id ~model_id:"big-pickle" ()))
              ~recent:None
          in
          check "free disable default"
            (Option.map
               (fun (m : Models_catalog.model_info) -> m.id)
               default
            = Some (if disabled then "paid" else "big-pickle"));
          check "free disable get"
            ((Models_catalog.find_model available provider_id "big-pickle"
             |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
            = if disabled then None else Some "big-pickle");
          check "free disable small"
            ((Models_catalog.small_model available provider_id
             |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
            = if disabled then None else Some "big-pickle"))
        [ None; Some "1" ])
    [ "opencode"; "opencode-go" ]

(* model-free.test.ts: "a model's speeds are offered only while the
   model is" *)
let () =
  let base = model "other" "base" in
  let fast =
    { (model "other" "base-fast") with speed = Some ("base", "fast", true) }
  in
  let orphan =
    { (model "other" "gone-fast") with speed = Some ("gone", "fast", true) }
  in
  let catalog = [ snapshot "other" [ base; fast; orphan ] ] in
  check "speed offered with base, orphan hidden"
    (List.sort String.compare
       (ids (Models_catalog.available_models catalog))
    = [ "base"; "base-fast" ]);
  let catalog =
    [ snapshot "other" [ { base with enabled = false }; fast; orphan ] ]
  in
  check "disabling base takes its speeds"
    (Models_catalog.available_models catalog = [])

(* catalog.test.ts: "falls back to newest available model when no
   default is configured" *)
let () =
  let text_model id released =
    {
      (model "test" id) with
      released;
      capabilities =
        {
          tools = true;
          input = [ "text" ];
          output = [ "text" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
        };
    }
  in
  let video =
    {
      (text_model "newest-video" 3000.) with
      capabilities =
        {
          tools = true;
          input = [ "text"; "image" ];
          output = [ "video" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
        };
    }
  in
  let stt =
    {
      (text_model "newest-stt" 4000.) with
      capabilities =
        {
          tools = true;
          input = [ "audio" ];
          output = [ "text" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
        };
    }
  in
  let catalog =
    [
      snapshot "test"
        [ text_model "old" 1000.; text_model "new" 2000.; video; stt ];
    ]
  in
  check "default newest text model"
    ((Models_catalog.default_model catalog ~configured:None ~recent:None
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "new")

(* catalog.test.ts: "defaults to big-pickle when only free OpenCode
   models are available" / "keeps the newest default when a paid
   model is available" *)
let () =
  let free id released = { (model "opencode" id) with released } in
  let catalog =
    [
      snapshot "opencode"
        [
          free "muse-spark-1.3-contributor-free" 4000.;
          free "new-free" 3000.;
          free "deepseek-v4.1-flash-free" 2000.;
          free "big-pickle" 1000.;
        ];
    ]
  in
  check "only free available order"
    (ids (Models_catalog.available_models catalog)
    = [
        "big-pickle";
        "deepseek-v4.1-flash-free";
        "muse-spark-1.3-contributor-free";
        "new-free";
      ]);
  check "only free default big-pickle"
    ((Models_catalog.default_model catalog ~configured:None ~recent:None
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "big-pickle");
  let catalog =
    [
      snapshot "opencode"
        [
          free "big-pickle" 1000.;
          { (model "opencode" "paid") with released = 2000.; cost = cost 1. };
        ];
    ]
  in
  check "paid available keeps newest default"
    ((Models_catalog.default_model catalog ~configured:None ~recent:None
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "paid")

(* catalog.test.ts: "ignores a configured default on a disabled
   provider" (over the available catalog) and "defaults to the
   latest top-level session's model unless configured or
   unavailable" (recent-model decision part) *)
let () =
  let catalog =
    [
      {
        (snapshot "disabled" [ model "disabled" "configured" ]) with
        provider =
          {
            (Models_catalog.empty_provider "disabled") with
            activation = Models_catalog.Disabled;
          };
      };
      snapshot "enabled" [ model "enabled" "fallback" ];
    ]
  in
  let available =
    Models_catalog.available_catalog ~getenv:(fun _ -> None)
      ~connected_ids:[] catalog
  in
  let default =
    Models_catalog.default_model available
      ~configured:
        (Some (Model_ref.make ~provider_id:"disabled" ~model_id:"configured" ()))
      ~recent:None
  in
  check "configured on disabled provider ignored"
    (Option.map
       (fun (m : Models_catalog.model_info) -> (m.provider_id, m.id))
       default
    = Some ("enabled", "fallback"));
  let catalog =
    [
      snapshot "test"
        [
          { (model "test" "old") with released = 1000. };
          { (model "test" "middle") with released = 2000. };
          { (model "test" "new") with released = 3000. };
        ];
    ]
  in
  check "recent session model is default"
    ((Models_catalog.default_model catalog ~configured:None
        ~recent:(Some ("test", "middle"))
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "middle");
  check "unavailable recent falls back to newest"
    ((Models_catalog.default_model catalog ~configured:None
        ~recent:(Some ("removed", "model"))
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "new");
  check "configured wins over recent"
    ((Models_catalog.default_model catalog
        ~configured:
          (Some (Model_ref.make ~provider_id:"test" ~model_id:"old" ()))
        ~recent:(Some ("test", "middle"))
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "old")

(* catalog.test.ts: "small model uses the newest release in the
   first matching family" / "small model returns undefined without a
   matching family" *)
let () =
  let small id family released =
    {
      (model "test" id) with
      family = Some family;
      released;
      capabilities =
        {
          tools = true;
          input = [ "text" ];
          output = [ "text" ];
          temperature = None;
          reasoning_updates = None;
          tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
        };
    }
  in
  let catalog =
    [
      snapshot "test"
        [
          small "newer-flash" "gemini-flash" 3000.;
          small "older-luna" "gpt-luna" 1000.;
          small "newer-luna" "gpt-luna" 2000.;
        ];
    ]
  in
  check "small first family newest"
    ((Models_catalog.small_model catalog "test"
     |> Option.map (fun (m : Models_catalog.model_info) -> m.id))
    = Some "newer-luna");
  let catalog = [ snapshot "test" [ small "large" "gpt" 1000. ] ] in
  check "small undefined without family"
    (Models_catalog.small_model catalog "test" = None)

(* models.test.ts: "normalizes permissive interleaved values to
   compatibility" is covered through catalog decode of
   compatibility.reasoning_field; here the v2 fixture shape:
   "takes each model's package from its first API and skips URLs
   packages build themselves" (package/settings part) *)
let () =
  let fixture =
    {|{"acme":{"id":"acme","name":"Acme","env":["ACME_API_KEY"],"models":{"acme-1":{"id":"acme-1","type":"chat","name":"Acme One","release_date":"2026-01-01","modalities":{"input":["text"],"output":["text"]},"capabilities":{"tools":{"supported":true},"reasoning":{"supported":false},"temperature":true},"limit":{"context":128000,"output":8192},"api":{"chat-completions":{"base_url":"https://api.acme.test/v1","sdk":{"aisdk":"@ai-sdk/openai-compatible","opencodeai":"@opencode/ai/providers/openai-compatible"}}}}}}}|}
  in
  match Models_catalog.decode_catalog_text fixture with
  | Error _ -> failwith "ut_provider: fixture decode"
  | Ok [ snapshot ] ->
      check "fixture provider package"
        (snapshot.provider.package
        = "@opencode/ai/providers/openai-compatible");
      check "fixture environment" (snapshot.environment = [ "ACME_API_KEY" ]);
      (match snapshot.models with
       | [ m ] ->
           check "fixture model name" (m.name = "Acme One");
           check "fixture limits"
             (m.limit_context = 128_000 && m.limit_output = 8192);
           check "fixture capabilities"
             (m.capabilities.tools && m.capabilities.temperature = Some true);
           check "fixture status enabled" (m.status = "active" && m.enabled)
       | _ -> failwith "ut_provider: fixture models")
  | Ok _ -> failwith "ut_provider: fixture snapshots"

let () = print_endline "test_ut_provider ok"
