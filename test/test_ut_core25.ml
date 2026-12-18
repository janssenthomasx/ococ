open Ocaml_opencode_lib

(* Ported unit tests, next core batch: model-free.test.ts,
   provider.test.ts, credential-refresh.test.ts,
   network-guard.test.ts, preload.test.ts,
   location-missing-project.test.ts (read-only plain text). *)

let check name condition =
  if not condition then failwith ("test_ut_core25: " ^ name)

let json text =
  match Json.parse text with Ok value -> value | Error _ -> Json.Object []

(* ---------- model-free.test.ts ---------- *)

let model provider_id id released cost =
  {
    (Models_catalog.empty_model provider_id id) with
    Models_catalog.released = released;
    cost;
  }

let snapshot provider_id models =
  {
    Models_catalog.provider = Models_catalog.empty_provider provider_id;
    models;
    environment = [];
  }

let cost input : Models_catalog.cost =
  { input; output = 0.; cache_read = 0.; cache_write = 0.; tier_size = None }

let () =
  List.iter
    (fun provider_id ->
      let catalog =
        [
          snapshot provider_id
            [
              model provider_id "big-pickle" 3000. [ cost 0. ];
              model provider_id "paid" 2000. [ cost 1. ];
            ];
          snapshot "other" [ model "other" "local" 1000. [] ];
        ]
      in
      let ids catalog =
        Models_catalog.available_models catalog
        |> List.map (fun (m : Models_catalog.model_info) -> m.id)
      in
      let getenv_of value name =
        if name = "OPENCODE_DISABLE_FREE_MODELS" then value else None
      in
      check "free listed"
        (ids (Free_models.apply_disable_free ~getenv:(getenv_of None) catalog)
         = [ "big-pickle"; "paid"; "local" ]);
      let disabled =
        Free_models.apply_disable_free ~getenv:(getenv_of (Some "1")) catalog
      in
      check "free removed when disabled" (ids disabled = [ "paid"; "local" ]);
      check "free get undefined"
        (Models_catalog.find_model disabled provider_id "big-pickle" = None);
      check "default falls to paid"
        (match
           Models_catalog.default_model disabled
             ~configured:
               (Some
                  {
                    Model_ref.provider_id;
                    model_id = "big-pickle";
                    variant = None;
                  })
             ~recent:None
         with
        | Some m -> m.id = "paid"
        | None -> false);
      (* Later transforms cannot restore a free model. *)
      let restored =
        Free_models.apply_disable_free ~getenv:(getenv_of (Some "true"))
          (List.map
             (fun (s : Models_catalog.snapshot) ->
               if s.provider.id = provider_id then
                 {
                   s with
                   models =
                     List.filter
                       (fun (m : Models_catalog.model_info) -> m.id <> "paid")
                       s.models;
                 }
               else s)
             catalog)
      in
      check "free stays removed"
        (Models_catalog.find_model restored provider_id "big-pickle" = None))
    [ "opencode"; "opencode-go" ];
  (* Speeds offered only while the base model is. *)
  let speed_model id base =
    {
      (model "other" id 1000. []) with
      Models_catalog.speed = Some (base, "fast", true);
    }
  in
  let catalog =
    [
      snapshot "other"
        [
          model "other" "base" 1000. [];
          speed_model "base-fast" "base";
          speed_model "gone-fast" "gone";
        ];
    ]
  in
  let ids catalog =
    Models_catalog.available_models catalog
    |> List.map (fun (m : Models_catalog.model_info) -> m.id)
    |> List.sort compare
  in
  check "speed with base" (ids catalog = [ "base"; "base-fast" ]);
  let disabled_base =
    [
      snapshot "other"
        [
          {
            (model "other" "base" 1000. []) with
            Models_catalog.enabled = false;
          };
          speed_model "base-fast" "base";
        ];
    ]
  in
  check "speed gone with base" (ids disabled_base = [])

(* ---------- provider.test.ts ---------- *)

let () =
  check "vertex transcriptions access-token"
    (match
       Provider_packages.get
         "@opencode/ai/providers/google-vertex/transcriptions"
     with
    | Some spec -> spec.auth = Provider_packages.Access_token
    | None -> false);
  check "anthropic uses api key auth"
    (Provider_packages.uses_api_key_auth
       (Some "@opencode/ai/providers/anthropic"));
  check "bedrock not api key auth"
    (not
       (Provider_packages.uses_api_key_auth
          (Some "@opencode/ai/providers/amazon-bedrock")));
  check "vertex gemini not api key auth"
    (not
       (Provider_packages.uses_api_key_auth
          (Some "@opencode/ai/providers/google-vertex/gemini")));
  check "google images not keyless"
    (not
       (Provider_packages.uses_api_key_auth
          (Some "@opencode/ai/providers/google/images")));
  check "compatible responses api"
    (match
       Provider_packages.get
         "@opencode/ai/providers/openai-compatible-responses"
     with
    | Some spec -> spec.api = "responses"
    | None -> false);
  check "legacy scope loadable"
    (Provider_packages.loadable "@opencode-ai/ai/providers/openai");
  check "legacy hyphenated loadable"
    (Provider_packages.loadable
       "@opencode/ai/providers/google-vertex-messages");
  check "oauth token keys"
    (Provider_packages.oauth_token_key "@opencode/ai/providers/anthropic"
     = "authToken"
    && Provider_packages.oauth_token_key
         "@opencode/ai/providers/google-vertex"
       = "accessToken"
    && Provider_packages.oauth_token_key
         "@opencode/ai/providers/google-vertex-messages"
       = "apiKey");
  let fields = function
    | Some (Json.Object fields) -> List.map fst fields
    | _ -> []
  in
  check "native settings drops core keys"
    (fields
       (Models_catalog.native_settings
          (Some
             (json
                {|{"apiKey":"k","reasoningEffort":"high","chunkTimeout":1000,"compaction":{"type":"native"},"cache":{"ttl":"1h"},"encoding":"gzip","transport":"websocket"}|})))
     = [ "apiKey"; "reasoningEffort" ]);
  check "model settings inherits shared"
    (fields
       (Models_catalog.model_settings
          (Some
             (json
                {|{"timeout":60000,"chunkTimeout":30000,"transport":"websocket","compaction":{"type":"native"},"reasoningEffort":"high"}|})))
     = [ "compaction"; "reasoningEffort" ])

(* ---------- credential-refresh.test.ts ---------- *)

let oauth access refresh expires : Credential.value =
  Credential.OAuth
    { method_id = "oauth"; access; refresh; expires; metadata = None }

let access_of = function
  | Some (Credential.OAuth { access; _ }) -> Some access
  | _ -> None

let () =
  let store = Credential.create_store () in
  let entry =
    Credential.create store ~integration_id:"test"
      (oauth "old-access" "old-refresh" 1)
  in
  let refreshed_value = oauth "new-access" "new-refresh" max_int in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok refreshed_value) ()
   with
  | Ok outcome ->
      check "refresh saves"
        (access_of (Oauth_refresh.outcome_value outcome)
         = Some "new-access")
  | Error _ -> check "refresh saves" false);
  check "refresh stored"
    (match Credential.get store entry.id with
    | Some e -> access_of (Some e.value) = Some "new-access"
    | None -> false);
  let calls = ref 0 in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> false)
       ~refresh:(fun _ ->
         incr calls;
         Ok (oauth "x" "y" 2))
       ()
   with
  | Ok outcome ->
      check "already refreshed returns stored"
        (access_of (Oauth_refresh.outcome_value outcome)
         = Some "new-access"
        && !calls = 0)
  | Error _ -> check "already refreshed" false);
  (* Row changed while refresh ran: keep the changed row. *)
  let replaced = oauth "other-access" "other-refresh" 3 in
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ ->
         ignore (Credential.update store entry.id ~value:replaced ());
         Ok (oauth "new-access" "new-refresh" 2))
       ()
   with
  | Ok outcome ->
      check "changed row kept"
        (access_of (Oauth_refresh.outcome_value outcome)
         = Some "other-access")
  | Error _ -> check "changed row kept" false);
  (match
     Oauth_refresh.refresh store ~id:"cred_missing"
       ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Error "unreachable") ()
   with
  | Ok outcome ->
      check "missing resolves gone"
        (Oauth_refresh.outcome_value outcome = None)
  | Error _ -> check "missing resolves gone" false);
  (* Failure does not poison a later refresh. *)
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Error "token endpoint unavailable") ()
   with
  | Error _ -> ()
  | Ok _ -> check "refresh failure" false);
  (match
     Oauth_refresh.refresh store ~id:entry.id ~stale:(fun _ _ -> true)
       ~refresh:(fun _ -> Ok (oauth "later" "later-refresh" 2)) ()
   with
  | Ok outcome ->
      check "later refresh works"
        (access_of (Oauth_refresh.outcome_value outcome) = Some "later")
  | Error _ -> check "later refresh works" false);
  let now = 1_000_000_000 in
  check "expiring within five minutes"
    (Credential.expiring ~now_ms:now (oauth "a" "r" (now + (4 * 60_000))));
  check "not expiring at six minutes"
    (not
       (Credential.expiring ~now_ms:now (oauth "a" "r" (now + (6 * 60_000)))));
  check "no lifetime never expires"
    (not (Credential.expiring ~now_ms:now (oauth "a" "r" 0)))

(* ---------- network-guard.test.ts ---------- *)

let () =
  let violations = ref [] in
  let fetch ~method_:_ url = Ok ("real:" ^ url) in
  (match
     Network_guard.refuse_network ~violations ~fetch ~method_:"GET"
       "https://models.opencode.ai/api.json"
   with
  | Error message ->
      check "refuses non-loopback"
        (message
         = "test attempted network request: GET \
            https://models.opencode.ai/api.json \xe2\x80\x94 provide an \
            explicit HttpClient or disable the fetch")
  | Ok _ -> check "refuses non-loopback" false);
  (match
     Network_guard.refuse_network ~violations ~fetch ~method_:"POST"
       "https://example.invalid/"
   with
  | Error _ -> ()
  | Ok _ -> check "refuses post" false);
  check "violations recorded" (List.length !violations = 2);
  check "loopback passes"
    (Network_guard.refuse_network ~violations ~fetch ~method_:"GET"
       "http://127.0.0.1:1234/"
     = Ok "real:http://127.0.0.1:1234/");
  check "localhost passes"
    (Network_guard.is_loopback_url "http://localhost:4096/x");
  check "ipv6 loopback passes"
    (Network_guard.is_loopback_url "http://[::1]:4096/x")

(* ---------- preload.test.ts ---------- *)

let () =
  let home = "/tmp/oc-test-home" in
  let env = function
    | "HOME" -> Some "/real/home"
    | "OPENCODE_TEST_HOME" -> Some home
    | _ -> None
  in
  let paths = Global_paths.of_env env in
  check "test home isolated" (paths.home = home);
  (* OPENCODE_TEST_HOME only overrides the reported home; XDG
     roots still resolve from os.homedir() (preload.ts sets the
     XDG variables explicitly for isolation). *)
  check "config under real home"
    (paths.config = "/real/home/.config/opencode");
  check "data under real home"
    (paths.data = "/real/home/.local/share/opencode");
  check "cache under real home" (paths.cache = "/real/home/.cache/opencode");
  check "state under real home"
    (paths.state = "/real/home/.local/state/opencode");
  let env_xdg = function
    | "HOME" -> Some "/real/home"
    | "OPENCODE_TEST_HOME" -> Some home
    | "XDG_CONFIG_HOME" -> Some (home ^ "/.config")
    | "OPENCODE_CONFIG_DIR" -> Some (home ^ "/.config/opencode")
    | _ -> None
  in
  check "explicit config dir wins"
    ((Global_paths.of_env env_xdg).config = home ^ "/.config/opencode")

(* ---------- location-missing-project.test.ts ---------- *)

let () =
  let persisted = ref [] in
  let resolve directory ~persist ~local:_ =
    if persist then persisted := directory :: !persisted;
    {
      Location.project =
        { Location.id = "proj"; directory; canonical = directory };
      vcs = None;
    }
  in
  let missing = "/tmp/oc-missing-project-xyz/deleted-worktree" in
  let bound =
    Location.bind ~host_available:true ~resolve
      { Location.directory = missing; workspace_id = None }
  in
  check "missing dir not persisted" (!persisted = []);
  check "missing canonical" (bound.project.canonical = missing);
  let existing = Filename.get_temp_dir_name () in
  ignore
    (Location.bind ~host_available:true ~resolve
       { Location.directory = existing; workspace_id = None });
  check "existing dir persisted" (!persisted = [ existing ])

let () = print_endline "test_ut_core25 ok"
