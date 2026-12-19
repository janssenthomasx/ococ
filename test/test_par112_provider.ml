(* par112 provider backlog vs original: Copilot Auto route/token,
   GitLab workflow discovery decode/gating, Google quota rewrite. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("par112: " ^ name)

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  go 0

let remote id fallback discount =
  Option.get
    (Subscription_models.Copilot.decode_remote
       (match
          Json.parse
            (Printf.sprintf
               {|{"id":"%s","name":"%s","version":"1","model_picker_enabled":true,"is_chat_fallback":%b,"billing":{"auto_discount":%s},"supported_endpoints":["/chat/completions"],"capabilities":{"family":"gpt","limits":{"max_output_tokens":100,"max_prompt_tokens":1000},"supports":{"tool_calls":true}}}|}
               id id fallback
               (match discount with
                | Some value -> string_of_float value
                | None -> "null"))
        with
        | Ok json -> json
        | Error _ -> Json.Null))

let () =
  let module Auto = Subscription_models.Copilot_auto in
  let body =
    Auto.request_body ~prompt:"hi" ~has_image:true ~tier:(Some "balance")
    |> Json.to_string
  in
  check "auto body" (contains body {|"has_image":true|} && contains body {|"tier":"balance"|});
  check "auto body bare"
    (Auto.request_body ~prompt:"" ~has_image:false ~tier:None |> Json.to_string
     = {|{"prompt":""}|});
  let picked =
    match
      Json.parse
        {|{"session_token":"tok","expires_at":2000,"selected_model":{"id":"gpt-x"}}|}
    with
    | Ok json -> Auto.decode_picked json
    | Error _ -> None
  in
  check "picked decode" (picked <> None);
  let remotes = [ remote "gpt-x" false None; remote "gpt-fb" true None ] in
  (match
     Auto.decide ~now_ms:0. ~account:"acct" ~tier:None ~previous:None ~picked
       ~available:[ "gpt-x"; "gpt-fb" ] ~remotes
   with
   | Ok route ->
       check "picked model" (route.model = "gpt-x");
       check "picked token" (route.token = Some "tok");
       check "until expiry-5m" (route.until_ms = 1_700_000.)
   | Error _ -> check "decide picked" false);
  (match
     Auto.decide ~now_ms:1000. ~account:"acct" ~tier:None ~previous:None
       ~picked ~available:[ "gpt-fb" ] ~remotes
   with
   | Ok route ->
       check "fallback" (route.model = "gpt-fb" && route.token = None);
       check "fallback until" (route.until_ms = 301_000.)
   | Error _ -> check "decide fallback" false);
  (match
     Auto.decide ~now_ms:0. ~account:"acct" ~tier:(Some "balance")
       ~previous:None ~picked ~available:[ "gpt-fb" ] ~remotes
   with
   | Error message ->
       check "tier unavailable wording"
         (message = "Copilot Auto tier 'balance' selected an unavailable model")
   | Ok _ -> check "tier unavailable dies" false);
  (match
     Auto.decide ~now_ms:0. ~account:"acct" ~tier:(Some "balance")
       ~previous:None ~picked:None ~available:[ "gpt-fb" ] ~remotes
   with
   | Error message ->
       check "tier could-not wording"
         (message = "Copilot Auto could not select tier 'balance'")
   | Ok _ -> check "tier could-not dies" false);
  let previous : Auto.session_route =
    {
      model = "gpt-x";
      account = "acct";
      tier = None;
      token = Some "old";
      until_ms = 999_999.;
      reroute = true;
    }
  in
  (match
     Auto.decide ~now_ms:0. ~account:"acct" ~tier:None
       ~previous:(Some previous) ~picked:None ~available:[ "gpt-x" ] ~remotes
   with
   | Ok route -> check "previous kept" (route.token = Some "old")
   | Error _ -> check "previous kept" false);
  (match
     Auto.decide ~now_ms:0. ~account:"acct" ~tier:None ~previous:None
       ~picked:None ~available:[] ~remotes:[ remote "gpt-x" false None ]
   with
   | Error message ->
       check "no model wording" (message = "Copilot Auto could not select a model")
   | Ok _ -> check "no model dies" false);
  check "tier unknown passes"
    (Auto.tier_error ~tier:(Some "balance") ~known_tiers:None = None);
  (match
     Auto.tier_error ~tier:(Some "balance") ~known_tiers:(Some [ "efficiency" ])
   with
   | Some message ->
       check "tier not enabled wording"
         (message = "Copilot Auto tier 'balance' is not enabled for this account")
   | None -> check "tier not enabled" false);
  Auto.put ~now_ms:0. "ses_par112" previous;
  check "usable" (Auto.usable ~now_ms:1. ~account:"acct" ~tier:None previous <> None);
  check "usable account mismatch"
    (Auto.usable ~now_ms:1. ~account:"other" ~tier:None previous = None);
  check "usable expired"
    (Auto.usable ~now_ms:1_000_000. ~account:"acct" ~tier:None previous = None);
  check "token header"
    (Auto.session_token_header "ses_par112" "gpt-x"
     = Some ("Copilot-Session-Token", "old"));
  check "token header other" (Auto.session_token_header "ses_par112" "gpt-fb" = None);
  Auto.mark_reroute "ses_par112";
  (match Auto.get "ses_par112" with
   | Some route -> check "reroute" route.reroute
   | None -> check "reroute" false);

  let module G = Subscription_models.Google_quota in
  check "quota url"
    (G.rewrite_url "https://generativelanguage.googleapis.com/v1beta/interactions"
     = "https://generativelanguage.googleapis.com/v1beta/interactions:createPerUserQuota");
  check "ua" (G.user_agent "2.5.1" = "opencode/2.5.1" && G.user_agent "dev" = "opencode/0.0.0");
  check "retry_in" (G.retry_in "19104s" = 19104. && G.retry_in "Please retry in 5h18m24s." = 19104.);
  check "duration" (G.duration 19104. = "5h 18m");
  (match
     G.rewrite_error ~status:429
       ~body:{|{"error":{"message":"Rate limit exceeded, please retry in 30s"}}|}
       ~retry_after_header:None
   with
   | Some (429, message, Some retry) ->
       check "burst" (message = G.burst && retry = 30.)
   | _ -> check "burst rewrite" false);
  (match
     G.rewrite_error ~status:429
       ~body:{|{"error":{"message":"You have reached your monthly allowance. Please retry in 5h18m24s"}}|}
       ~retry_after_header:None
   with
   | Some (402, message, None) ->
       check "allowance"
         (contains message "monthly Google AI Ultra allowance"
          && contains message "resets in 5h 18m")
   | _ -> check "allowance rewrite" false);
  (match
     G.rewrite_error ~status:429
       ~body:{|{"error":{"message":"quota","details":[{"@type":"type.googleapis.com/google.rpc.QuotaFailure","violations":[{"quotaId":"GenerateRequestsPerDay","quotaValue":"0"}]}]}}|}
       ~retry_after_header:None
   with
   | Some (402, message, None) -> check "zero quota" (message = G.unavailable)
   | _ -> check "zero quota rewrite" false);
  (match
     G.rewrite_error ~status:403 ~body:{|{"error":{"message":"permission denied"}}|}
       ~retry_after_header:None
   with
   | Some (402, message, None) ->
       check "eligibility" (contains message "doesn't have an eligible")
   | _ -> check "eligibility rewrite" false);
  check "scope untouched"
    (G.rewrite_error ~status:403 ~body:{|{"error":{"message":"insufficient scope"}}|}
       ~retry_after_header:None
     = None);
  check "200 untouched"
    (G.rewrite_error ~status:200 ~body:{|{"error":{"message":"x"}}|}
       ~retry_after_header:None
     = None);

  let module GL = Subscription_models.Gitlab_discovery in
  check "gitlab instance pin"
    (GL.instance_url ~credential_instance:(Some "https://self.example")
       ~provider_instance:(Some "https://cfg.example")
       ~env_instance:(Some "https://env.example")
     = "https://self.example");
  check "gitlab instance default"
    (GL.instance_url ~credential_instance:None ~provider_instance:None
       ~env_instance:None
     = "https://gitlab.com");
  check "gitlab headers"
    (GL.headers (`Oauth "tok") = [ ("Authorization", "Bearer tok") ]
     && GL.headers (`Key "pat") = [ ("PRIVATE-TOKEN", "pat") ]);
  let discovered =
    match
      Json.parse
        {|{"data":{"aiChatAvailableModels":{"defaultModel":{"name":"Sonnet","ref":"claude_sonnet_4_6"},"selectableModels":[{"name":"Sonnet","ref":"claude_sonnet_4_6"},{"name":"GPT","ref":"openai/gpt-5"}],"pinnedModel":{"name":"GPT","ref":"openai/gpt-5"}}}}|}
    with
    | Ok json -> GL.decode json
    | Error _ -> []
  in
  check "gitlab decode count" (List.length discovered = 3);
  check "gitlab slug"
    (List.exists
       (fun (m : Subscription_models.gitlab_model) ->
         m.id = "duo-workflow-claude-sonnet-4-6")
       discovered);
  check "gitlab default pinned"
    (List.exists
       (fun (m : Subscription_models.gitlab_model) ->
         m.id = "duo-workflow-default" && m.ref = "openai/gpt-5")
       discovered);
  print_endline "test_par112_provider ok"
