let esc s = String.concat "" (List.init (String.length s) (fun i -> match s.[i] with '\\' -> "\\\\" | '\n' -> "\\n" | '\r' -> "\\r" | c when Char.code c < 32 || Char.code c >= 127 -> Printf.sprintf "\\x%02x" (Char.code c) | c -> String.make 1 c))
let opt = function None -> "none" | Some s -> "some:" ^ esc s
let opti = function None -> "none" | Some i -> "some:" ^ string_of_int i
let optb = function None -> "none" | Some b -> "some:" ^ string_of_bool b
let headers_str hs = String.concat "," (List.map (fun (k,v) -> k ^ "=" ^ esc v) hs)
let base id = { Message.id; metadata=None; time_created=0L }
let mref pid id variant = { Message.id; providerID=pid; variant }
let caps = { Models_catalog.tools=true; input=["text";"image"]; output=["text"]; temperature=None; reasoning_updates=None; reasoning_block_binding=None; tools_async=None; tools_freeform=None; tools_updates=[]; system_updates=None }
let model ?(package=None) ?(settings=None) ?(headers=None) ?(body=None) ?(variants=[]) ?(cost=[]) ?(family=None) ?(capabilities=caps) pid id =
  { Models_catalog.id; model_id=id; provider_id=pid; canonical=None; type_="chat"; family; name=id; package; settings; headers; body; capabilities; variants; released=0.; cost; status="active"; enabled=true; speed=None; promotion=None; limit_context=200000; limit_input=None; limit_output=8000 }
let provider ?(package="") ?(settings=None) ?(headers=None) ?(body=None) ?(activation=Models_catalog.Enabled) ?(identity=None) ?(integration_id=None) id =
  { Models_catalog.id; canonical=None; integration_id; name=id; activation; package; settings; headers; body; identity }
let snapshot ?(environment=[]) prov models = { Models_catalog.provider=prov; models; environment }
let agent ?(model=None) ?(system=None) ?(settings=Json.Object []) ?(headers=[]) ?(body=Json.Object []) () =
  { (Agent.default_info "build") with Agent.model; system; request={ Agent.settings; headers; body } }
let request ?(agent=agent ()) ?(model=mref "" "" None) ?(system=[]) ?(history=[]) session_id =
  { Session_runner.session_id; agent; model; step=1; attempt=1; last_step=false; system; history }
let getenv_of pairs name = List.assoc_opt name pairs
let config ?(catalog=[]) ?(credentials={ Credential.rows=[] }) ?(getenv=getenv_of []) ?configured_model ?recent_model ?tools ?request_kind ?output_cap ?parent_session_id ?fork_session_id ?project_id ?identity_service ?oauth_env ?persist_credential () =
  Runner_provider.create ~catalog ~credentials ~getenv ?configured_model ?recent_model ?tools ?request_kind ?output_cap ?parent_session_id ?fork_session_id ?project_id ?identity_service ?oauth_env ?persist_credential ~app_name:"opencode" ~app_version:"1.0" ~app_channel:"stable" ()
let err_str (e:Session_runner.provider_error) = e.error.type_ ^ "|" ^ esc e.error.message ^ "|" ^ opti e.error.status ^ "|" ^ opti e.error.retryAfterMs ^ "|" ^ string_of_bool e.retryable ^ "|" ^ opt e.code ^ "|" ^ opt e.delivery
let auth_str = function Provider_transport.No_auth -> "none" | Provider_transport.Bearer k -> "bearer:" ^ k | Provider_transport.Header (n,k) -> "header:" ^ n ^ ":" ^ k | Provider_transport.Api_key {header;prefix;key} -> "api:" ^ header ^ ":" ^ prefix ^ key
let source_str = function Runner_provider.Stored_credential id -> "stored:"^id | Runner_provider.Environment n -> "env:"^n | Runner_provider.Configured_settings -> "configured" | Runner_provider.Keyless -> "keyless" | Runner_provider.Identity_token id -> "identity:"^id
let resolved_str = function Error e -> "error:" ^ err_str e | Ok (r:Runner_provider.resolved) ->
  String.concat "|" [ Runner_provider.route_to_string r.route; r.package; r.base_url; r.url; auth_str r.auth; source_str r.auth_source; opt r.credential_id; headers_str r.headers; (match r.settings with None->"none"|Some j->Json.to_string j); (match r.body_overlay with None->"none"|Some j->Json.to_string j); opti r.timeouts.total_ms; opti r.timeouts.headers_ms; opti r.timeouts.chunk_ms; r.model.id ]
let tool name = { Provider_openai.name; description="desc:"^name; input_schema=Message.Object []; async_=None; native=None; freeform=None }
let user text = Message.User { base=base "m1"; text; files=None; agents=None; skills=None }
let assistant ?(model=mref "openai" "gpt" None) content = Message.Assistant { base=base "m2"; agent="build"; model; credentialID=None; content; snapshot=None; finish=None; rawFinish=None; native=None; cost=None; tokens=None; error=None; retry=None; time_first_token=None; time_streamed=None; time_completed=None }
let () =
  let routes = [Runner_provider.Openai_chat; Anthropic_messages; Mistral_chat; Cohere_chat; Alibaba_chat; Alibaba_messages] in
  Printf.printf "routes %s\n" (String.concat "," (List.map (fun r -> Runner_provider.route_to_string r ^ "/" ^ Runner_provider.route_api_name r) routes));
  Printf.printf "schemas %d %s\n" (List.length Runner_provider.tool_schemas) (String.concat "," (List.map fst Runner_provider.tool_schemas));
  Printf.printf "output-schemas %d %s\n" (List.length Runner_provider.tool_output_schemas) (String.concat "," (List.map fst Runner_provider.tool_output_schemas));
  let shell_def = List.find (fun (d:Tool_loop.definition) -> d.name="shell") Tool_loop.registry in
  let read_def = List.find (fun (d:Tool_loop.definition) -> d.name="read") Tool_loop.registry in
  let dt = Runner_provider.direct_tool shell_def in
  Printf.printf "direct-shell %s|%s|%s\n" dt.name (esc dt.description) (Provider_openai.json_to_string dt.input_schema);
  let dt2 = Runner_provider.direct_tool read_def in
  Printf.printf "direct-read %s|%s|%s\n" dt2.name (esc dt2.description) (Provider_openai.json_to_string dt2.input_schema);
  let ex = Runner_provider.execute_tool () in
  Printf.printf "execute %s|%s|%s\n" ex.name (esc ex.description) (Provider_openai.json_to_string ex.input_schema);
  let ex2 = Runner_provider.execute_tool ~mode:{ Codemode.full=true; agents=false; repl=false; subagent=false } ~wait:true () in
  Printf.printf "execute-full %s|%s|%s\n" ex2.name (esc ex2.description) (Provider_openai.json_to_string ex2.input_schema);
  let so = Runner_provider.structured_output_tool (Message.Object [("type",Message.String "object")]) in
  Printf.printf "structured %s|%s\n" so.name (esc so.description);
  let mt = Runner_provider.model_tools () in
  Printf.printf "model-tools %s\n" (String.concat "," (List.map (fun (t:Provider_openai.tool)->t.name) mt));
  let mt2 = Runner_provider.model_tools ~mode:{ Codemode.full=true; agents=false; repl=false; subagent=false } ~websearch:true ~todo_enabled:true ~wait:true ~env_secrets:true ~image:true ~decision:true ~machines:true ~model:("openai","gpt-5") () in
  Printf.printf "model-tools-full %s\n" (String.concat "," (List.map (fun (t:Provider_openai.tool)->t.name) mt2));
  Printf.printf "session-error-type %s\n" (String.concat "," (List.map Runner_provider.session_error_type ["rate-limit";"quota";"context-overflow";"auth";"content-policy";"internal";"unknown";"invalid-output";"timeout";"unsupported";"provider-configuration";"other";"provider.free-limit"]));
  Printf.printf "body-field %s %s %s\n" (opt (Runner_provider.body_string_field (Some "{\"limitName\":\"weekly\"}") "limitName")) (opt (Runner_provider.body_string_field (Some "{\"limitName\":\"\"}") "limitName")) (opt (Runner_provider.body_string_field None "x"));
  Printf.printf "host %s %s %s %s\n" (opt (Runner_provider.host_of_url "https://user:pass@host.test:8443/v1?x=1")) (opt (Runner_provider.host_of_url "https://[::1]:8080/v1")) (opt (Runner_provider.host_of_url "not-a-url")) (opt (Runner_provider.host_of_url "https:///path"));
  let terr problem message body status code = { Provider_transport.message; problem; status; code; retry_after_ms=Some 5000; retryable=true; scope=None; timeout_ms=None; headers=[]; body; http=Some { Provider_error.url="https://api.test/v1"; status=Option.value status ~default:0; headers=[] }; cause=None; delivery=Some "accepted"; operation=Some "request" } in
  Printf.printf "err-free %s\n" (err_str (Runner_provider.error_of_transport (terr "quota" "no" (Some "FreeUsageLimitError") (Some 429) None)));
  Printf.printf "err-go %s\n" (err_str (Runner_provider.error_of_transport (terr "quota" "no" (Some "{\"x\":\"GoUsageLimitError\",\"limitName\":\"weekly\"}") (Some 429) None)));
  Printf.printf "err-token %s\n" (err_str (Runner_provider.error_of_transport (terr "auth" "no" (Some "subscription_sharing_usage_limit_exceeded") (Some 403) None)));
  Printf.printf "err-network %s\n" (err_str (Runner_provider.error_of_transport (terr "network" "boom" None None (Some "ECONNREFUSED"))));
  Printf.printf "err-cert %s\n" (err_str (Runner_provider.error_of_transport (terr "network" "CERT_HAS_EXPIRED" None None None)));
  Printf.printf "err-google %s\n" (err_str (Runner_provider.error_of_transport_for "google-ai-plan" { (terr "quota" "no" (Some "{}") (Some 429) None) with headers=[("retry-after","2.5")] }));
  let mj = Runner_provider.message_json_of_json (Json.Object [("a",Json.Number "3");("b",Json.Number "1.5");("c",Json.String "x")]) in
  Printf.printf "json-convert %s %s\n" (Provider_openai.json_to_string mj) (Json.to_string (Runner_provider.json_of_message_json mj));
  Printf.printf "cache %s %s\n"
    (match Runner_provider.cache_policy_of_settings (Some (Json.Object [("cache",Json.Object [("ttl",Json.String "1h")])])) with Some (Ai_core.Cache_policy.Object o) -> opt o.ttl | _ -> "none")
    (match Runner_provider.cache_explicit_of_settings (Some (Json.Object [("cacheFormat",Json.String "anthropic")])) with Some (Ai_core.Cache_policy.Explicit_targets t) -> String.concat "," t.targets | _ -> "none");
  Printf.printf "prompt-key %s %s\n" (Runner_provider.prompt_cache_key ("ses_" ^ String.make 64 'a')) (Runner_provider.prompt_cache_key (String.make 70 'b'));
  Printf.printf "metadata %s %s\n"
    (match Runner_provider.metadata_pairs (Some (Json.Object [("metadata",Json.Object [("a",Json.String "1")])])) (Some (Json.Object [("metadata",Json.Object [("b",Json.String "2")])])) with Some pairs -> headers_str pairs | None -> "none")
    (match Runner_provider.string_list_field "stop" (Some (Json.Object [("stop",Json.Array [Json.String "x"])])) None with Some xs -> String.concat "," xs | None -> "none");
  Printf.printf "merge %s %s\n"
    (match Runner_provider.merge_json_options [Some (Json.Object [("a",Json.Object [("x",Json.Number "1")])]); Some (Json.Object [("a",Json.Object [("y",Json.Number "2")])])] with Some j->Json.to_string j|None->"none")
    (headers_str (Runner_provider.merge_header_options [Some [("X-A","1")]; Some [("x-a","2");("B","3")]]));
  (* catalog / resolve *)
  let cat = [ snapshot (provider ~package:"@opencode/ai/providers/openai/chat" "openai") [ model "openai" "gpt" ];
              snapshot (provider ~package:"@opencode/ai/providers/anthropic" "anthropic") [ model "anthropic" "claude" ] ] in
  let cfg = config ~catalog:cat ~getenv:(getenv_of [("OPENAI_API_KEY","sk-test");("ANTHROPIC_API_KEY","sk-ant")]) () in
  Printf.printf "resolve-openai %s\n" (resolved_str (Runner_provider.resolve cfg (request ~model:(mref "openai" "gpt" None) "ses_1")));
  Printf.printf "resolve-anthropic %s\n" (resolved_str (Runner_provider.resolve cfg (request ~model:(mref "anthropic" "claude" None) "ses_1")));
  Printf.printf "resolve-missing %s\n" (resolved_str (Runner_provider.resolve cfg (request ~model:(mref "openai" "nope" None) "ses_1")));
  Printf.printf "resolve-default %s\n" (resolved_str (Runner_provider.resolve cfg (request "ses_1")));
  let cat2 = [ snapshot (provider ~package:"@opencode/ai/providers/unknown" "acme") [ model "acme" "m1" ] ] in
  Printf.printf "resolve-unsupported %s\n" (resolved_str (Runner_provider.resolve (config ~catalog:cat2 ()) (request ~model:(mref "acme" "m1" None) "ses_1")));
  Printf.printf "package-route %s\n" (String.concat "," (List.map (fun p -> p ^ "=" ^ (match Runner_provider.route_of_package p with Some r -> Runner_provider.route_to_string r | None -> "none")) ["@opencode-ai/ai/providers/anthropic";"@opencode/ai/providers/openai-compatible-responses";"@ai-sdk/mistral";"@opencode/ai/providers/cohere";"@opencode/ai/providers/alibaba/messages";"@opencode/ai/providers/foo/messages";"@opencode/ai/providers/google-vertex/messages";"@opencode/ai/providers/groq"]));
  let cfg_env = config ~getenv:(getenv_of [("REGION","eu")]) () in
  Printf.printf "substitute %s %s\n"
    (match Runner_provider.substitute_variables cfg_env ~provider_id:"p" ~model_id:"m" None "https://${REGION}.test/${MISSING}" with Ok s->s|Error e->err_str e)
    (match Runner_provider.substitute_variables cfg_env ~provider_id:"p" ~model_id:"m" (Some (Json.Object [("region",Json.String "us")])) "https://${AWS_REGION}.test" with Ok s->s|Error e->err_str e);
  Printf.printf "join-url %s %s %s %s\n"
    (Runner_provider.join_url Runner_provider.Openai_chat "https://api.test/v1/")
    (Runner_provider.join_url ~provider_id:"anthropic" Runner_provider.Anthropic_messages "https://api.anthropic.com")
    (Runner_provider.join_url Runner_provider.Anthropic_messages "https://proxy.test/v1/messages")
    (Runner_provider.join_url Runner_provider.Cohere_chat "https://api.cohere.com/v2/chat");
  Printf.printf "default-base %s %s %s %s\n"
    (opt (Runner_provider.default_base_url Runner_provider.Openai_chat "@opencode/ai/providers/meta/chat" "meta"))
    (opt (Runner_provider.default_base_url Runner_provider.Openai_chat "@opencode/ai/providers/groq" "groq"))
    (opt (Runner_provider.default_base_url Runner_provider.Openai_chat "@opencode/ai/providers/foo" "opencode"))
    (opt (Runner_provider.default_base_url Runner_provider.Alibaba_chat "@opencode/ai/providers/alibaba" "alibaba"));
  let cfg_t = config () in
  let t = Runner_provider.timeouts_of cfg_t (Some (Json.Object [("timeout",Json.Number "1500.9");("headerTimeout",Json.Bool false)])) (model ~family:(Some "gemini-2") "google" "g") in
  Printf.printf "timeouts %s %s %s\n" (opti t.total_ms) (opti t.headers_ms) (opti t.chunk_ms);
  Printf.printf "encoding %s %s\n"
    (match Runner_provider.encoding_of (config ~getenv:(getenv_of []) ()) (Some (Json.Object [("encoding",Json.String "gzip")])) ~provider_id:"opencode" ~base_url:"https://opencode.ai/zen/v1" with Some e->Ai_core.Request_encoding.to_string e|None->"none")
    (match Runner_provider.encoding_of (config ~getenv:(getenv_of [("OPENCODE_DISABLE_GZIP","true")]) ()) None ~provider_id:"opencode" ~base_url:"https://opencode.ai/zen/v1" with Some e->Ai_core.Request_encoding.to_string e|None->"none");
  Printf.printf "auth-secret %s %s %s\n" (auth_str (Runner_provider.auth_for_secret ~provider_id:"azure" Runner_provider.Openai_chat "k")) (auth_str (Runner_provider.auth_for_secret Runner_provider.Anthropic_messages "k")) (auth_str (Runner_provider.auth_for_secret ~provider_id:"github-copilot" Runner_provider.Anthropic_messages "k"));
  (* gateway *)
  let gw_cat = [ snapshot (provider ~package:"@opencode/ai/providers/openai-compatible" "kong") [ model "kong" "m" ] ] in
  let gw_cfg = config ~catalog:gw_cat ~getenv:(getenv_of [("KONG_API_KEY","gwkey")]) () in
  let gw_snap = List.hd gw_cat in
  let hs, au = Runner_provider.gateway_header_move gw_cfg gw_snap ~package:"@opencode/ai/providers/openai-compatible" ~settings:None ~headers:[("Authorization","Bearer gwkey");("X","1")] ~auth:Provider_transport.No_auth in
  Printf.printf "gateway-kong %s %s\n" (headers_str hs) (auth_str au);
  let pk_cat = [ snapshot (provider ~package:"@opencode/ai/providers/openai-compatible" "portkey") [ model "portkey" "m" ] ] in
  let hs2, au2 = Runner_provider.gateway_header_move (config ~catalog:pk_cat ()) (List.hd pk_cat) ~package:"x" ~settings:None ~headers:[] ~auth:(Provider_transport.api_key "pk") in
  Printf.printf "gateway-portkey %s %s\n" (headers_str hs2) (auth_str au2);
  (* history lowering *)
  let hist = [ user "hi"; Message.System { base=base "m3"; text="sys-up"; description=None };
    assistant [ Message.Text { text="hello"; native=None }; Message.Reasoning { text="think"; native=Some [("signature",Message.String "sig")]; time_created=None; time_completed=None };
      Message.Tool { id="t1"; name="read"; executed=None; native=None; state=Message.Completed { input=[("path",Message.String "a")]; content=[Message.ToolText { text="file" }]; metadata=None }; time_created=0L; time_ran=None; time_completed=None } ] ] in
  let req = request ~model:(mref "openai" "gpt" None) ~system:["sys1";"";"sys2"] ~history:hist "ses_1" in
  Printf.printf "openai-messages %d %s\n" (List.length (Runner_provider.openai_messages req)) (String.concat "," (List.map Provider_openai.msg_kind (Runner_provider.openai_messages req)));
  Printf.printf "anthropic-messages %d %s\n" (List.length (Runner_provider.anthropic_messages req)) (String.concat "," (List.map Provider_anthropic.msg_kind (Runner_provider.anthropic_messages req)));
  Printf.printf "mistral-messages %d %s\n" (List.length (Runner_provider.mistral_messages req)) (String.concat "," (List.map Provider_mistral.msg_kind (Runner_provider.mistral_messages req)));
  Printf.printf "cohere-messages %d %s\n" (List.length (Runner_provider.cohere_messages req)) (String.concat "," (List.map Provider_cohere.msg_kind (Runner_provider.cohere_messages req)));
  Printf.printf "alibaba-chat-messages %d %s\n" (List.length (Runner_provider.alibaba_chat_messages req)) (String.concat "," (List.map Provider_alibaba.chat_kind (Runner_provider.alibaba_chat_messages req)));
  Printf.printf "alibaba-messages %d %s\n" (List.length (Runner_provider.alibaba_messages_messages req)) (String.concat "," (List.map Provider_alibaba.msg_kind (Runner_provider.alibaba_messages_messages req)));
  Printf.printf "generation %s %s %s %s\n"
    (opti (Runner_provider.generation_int ["maxTokens"] (Some (Json.Object [("maxTokens",Json.Number "10")])) (Some (Json.Object [("maxTokens",Json.Number "20")]))))
    (match Runner_provider.generation_float ["temperature"] None (Some (Json.Object [("temperature",Json.Number "0.5")])) with Some f->string_of_float f|None->"none")
    (opt (Runner_provider.generation_string ["effort"] (Some (Json.Object [("effort",Json.String "high")])) None))
    (match Runner_provider.generation_stop None (Some (Json.Object [("stop",Json.String "END")])) with Some xs->String.concat "," xs|None->"none");
  Printf.printf "overlay %s\n" (Provider_openai.json_to_string (Runner_provider.apply_body_overlay (Message.Object [("a",Message.Int 1)]) (Some (Json.Object [("apiKey",Json.String "x");("b",Json.Number "2")]))));
  Printf.printf "force %s\n" (Provider_openai.json_to_string (Runner_provider.force_stream_and_model (Message.Object [("model",Message.String "old");("x",Message.Int 1)]) "new"));
  let cfg_h = config ~parent_session_id:"ses_parent" ~project_id:"proj" () in
  Printf.printf "session-headers %s\n" (headers_str (Runner_provider.session_headers cfg_h req));
  Printf.printf "cache-key %s %s\n"
    (opt (Runner_provider.chat_prompt_cache_key cfg_h req ~provider_id:"openai" ~package:"@opencode/ai/providers/openai/chat" ~settings:None))
    (opt (Runner_provider.responses_prompt_cache_key cfg_h req ~provider_id:"acme" ~package:"x" ~settings:(Some (Json.Object [("cache",Json.Bool false)]))));
  Printf.printf "native-keys %s %s\n" (String.concat "," (Runner_provider.native_keys_of_route Runner_provider.Mistral_chat)) (String.concat "," (Runner_provider.native_keys_of_route Runner_provider.Openai_chat));
  (* prepare + stream *)
  let cfg_p = config ~catalog:cat ~getenv:(getenv_of [("OPENAI_API_KEY","sk-test")]) ~tools:[tool "read"; tool "execute"] () in
  (match Runner_provider.prepare cfg_p req with
   | Error e -> Printf.printf "prepare-openai error:%s\n" (err_str e)
   | Ok (resolved, treq) -> Printf.printf "prepare-openai %s|%s|%s|%s\n" resolved.url (esc treq.body) (headers_str treq.headers) (auth_str treq.auth));
  let req_a = request ~model:(mref "anthropic" "claude" None) ~system:["sys"] ~history:hist "ses_1" in
  let cfg_pa = config ~catalog:cat ~getenv:(getenv_of [("ANTHROPIC_API_KEY","sk-ant")]) ~tools:[tool "read"] () in
  (match Runner_provider.prepare cfg_pa req_a with
   | Error e -> Printf.printf "prepare-anthropic error:%s\n" (err_str e)
   | Ok (resolved, treq) -> Printf.printf "prepare-anthropic %s|%s|%s|%s\n" resolved.url (esc treq.body) (headers_str treq.headers) (auth_str treq.auth));
  Provider_transport.script_events := [ Turn.Text "hello"; Turn.Text "world" ];
  Provider_transport.script_error := None;
  (match Runner_provider.stream cfg_p req with
   | Ok events -> Printf.printf "stream-ok %d %s\n" (List.length events) (String.concat "," (List.map (function Turn.Text t->t|Turn.Raw t->"raw:"^t) events))
   | Error e -> Printf.printf "stream-ok error:%s\n" (err_str e));
  Provider_transport.script_error := Some (terr "rate-limit" "slow" None (Some 429) None);
  (match Runner_provider.stream cfg_p req with
   | Ok events -> Printf.printf "stream-err ok:%d\n" (List.length events)
   | Error e -> Printf.printf "stream-err %s\n" (err_str e));
  Provider_transport.script_error := None;
  Printf.printf "optimize %s\n" (String.concat "|" (List.map esc (Runner_provider.optimize_system cfg_p req (model "openai" "gpt")).system));
  ()
