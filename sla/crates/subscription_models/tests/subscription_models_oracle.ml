(* subscription_models differential oracle: drives the real
   lib/subscription_models.ml (with the verbatim
   models_catalog stub) and prints canonical dumps that the
   SLA harness reproduces byte for byte. *)

module S = Subscription_models
module C = S.Copilot
module L = S.Litellm
module A = S.Copilot_auto
module Q = S.Google_quota
module G = S.Gitlab_discovery
module M = Models_catalog
module F = Subscription_models_fixtures

let esc s =
  let b = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | '\\' -> Buffer.add_string b "\\\\"
      | c
        when Char.code c >= 32 && Char.code c < 127
             && not (List.mem c [ '|'; ';'; '='; '['; ']'; ',' ]) ->
          Buffer.add_char b c
      | c -> Buffer.add_string b (Printf.sprintf "\\x%02x" (Char.code c)))
    s;
  Buffer.contents b

let fbits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let bstr b = if b then "true" else "false"

let rec canon = function
  | Json.Null -> "null"
  | Json.Bool b -> bstr b
  | Json.Number r -> "N" ^ esc r
  | Json.String s -> "S" ^ esc s
  | Json.Array xs -> "[" ^ String.concat "," (List.map canon xs) ^ "]"
  | Json.Object fs ->
      "{"
      ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ canon v) fs)
      ^ "}"

let o_str = function None -> "-" | Some s -> esc s
let o_int = function None -> "-" | Some i -> string_of_int i
let o_bool = function None -> "-" | Some b -> bstr b
let o_float = function None -> "-" | Some f -> fbits f
let o_json = function None -> "-" | Some j -> canon j

let strs xs = "[" ^ String.concat ";" (List.map esc xs) ^ "]"

let o_strs = function None -> "-" | Some xs -> strs xs

let headers hs =
  "["
  ^ String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) hs)
  ^ "]"

let o_headers = function None -> "-" | Some hs -> headers hs

let cost (c : M.cost) =
  String.concat ","
    [ o_int c.tier_size; fbits c.input; fbits c.output; fbits c.cache_read;
      fbits c.cache_write ]

let variant (v : M.variant) =
  String.concat "|" [ esc v.id; o_json v.settings; o_headers v.headers; o_json v.body ]

let caps (c : M.capabilities) =
  String.concat "|"
    [ "tools=" ^ bstr c.tools; "in=" ^ strs c.input; "out=" ^ strs c.output;
      "temp=" ^ o_bool c.temperature; "ru=" ^ o_bool c.reasoning_updates;
      "rbb=" ^ o_bool c.reasoning_block_binding; "ta=" ^ o_bool c.tools_async;
      "tf=" ^ o_strs c.tools_freeform; "tu=" ^ strs c.tools_updates;
      "su=" ^ o_bool c.system_updates ]

let speed = function
  | None -> "-"
  | Some (base, name, faster) ->
      String.concat "," [ esc base; esc name; bstr faster ]

let promo = function
  | None -> "-"
  | Some (factor, until) -> fbits factor ^ "," ^ esc until

let model tag (m : M.model_info) =
  Printf.printf
    "model|%s|id=%s|mid=%s|pid=%s|canon=%s|type=%s|fam=%s|name=%s|pkg=%s|set=%s|hdr=%s|body=%s|%s|vars=[%s]|rel=%s|cost=[%s]|status=%s|en=%s|speed=%s|promo=%s|lc=%d|li=%s|lo=%d\n"
    tag (esc m.id) (esc m.model_id) (esc m.provider_id) (o_str m.canonical)
    (esc m.type_) (o_str m.family) (esc m.name) (o_str m.package)
    (o_json m.settings) (o_headers m.headers) (o_json m.body) (caps m.capabilities)
    (String.concat ";" (List.map variant m.variants))
    (fbits m.released)
    (String.concat ";" (List.map cost m.cost))
    (esc m.status) (bstr m.enabled) (speed m.speed) (promo m.promotion)
    m.limit_context (o_int m.limit_input) m.limit_output

let show_models tag ms =
  Printf.printf "%s|count=%d\n" tag (List.length ms);
  List.iteri (fun i m -> model (tag ^ "." ^ string_of_int i) m) ms

let show_model_opt tag = function
  | None -> Printf.printf "%s|none\n" tag
  | Some m -> model tag m

let activation = function M.Auto -> "Auto" | M.Enabled -> "Enabled" | M.Disabled -> "Disabled"

let provider tag (p : M.provider_info) =
  Printf.printf "provider|%s|id=%s|canon=%s|int=%s|name=%s|act=%s|pkg=%s|set=%s|hdr=%s|body=%s|ident=%s\n"
    tag (esc p.id) (o_str p.canonical) (o_str p.integration_id) (esc p.name)
    (activation p.activation) (esc p.package) (o_json p.settings)
    (o_headers p.headers) (o_json p.body) (o_str p.identity)

let snapshot tag (s : M.snapshot) =
  provider tag s.provider;
  show_models (tag ^ ".models") s.models;
  Printf.printf "%s|env=%s\n" tag (strs s.environment)

let remote tag (r : C.remote) =
  Printf.printf
    "remote|%s|id=%s|name=%s|ver=%s|picker=%s|fb=%s|auto=%s|disc=%s|eps=%s|fam=%s|ctx=%s|prompt=%d|output=%d|tools=%s|vision=%s|media=%s|efforts=%s|adapt=%s|maxb=%s|pi=%s|po=%s|pc=%s\n"
    tag (esc r.id) (esc r.name) (esc r.version) (bstr r.picker) (bstr r.fallback)
    (bstr r.auto) (o_float r.auto_discount) (strs r.endpoints) (esc r.family)
    (o_int r.context) r.prompt r.output (bstr r.tools) (bstr r.vision)
    (strs r.media) (strs r.efforts) (bstr r.adaptive) (o_int r.max_budget)
    (fbits r.price_input) (fbits r.price_output) (fbits r.price_cache)

let show_remote_opt tag = function
  | None -> Printf.printf "%s|none\n" tag
  | Some r -> remote tag r

let show_remotes tag rs =
  Printf.printf "%s|count=%d\n" tag (List.length rs);
  List.iteri (fun i r -> remote (tag ^ "." ^ string_of_int i) r) rs

let discovered tag (d : L.discovered) =
  Printf.printf "disc|%s|id=%s|listed=%s|claude=%s|ctx=%s|out=%s|tools=%s|vision=%s|pdf=%s|reason=%s|cost=%s\n"
    tag (esc d.id) (bstr d.listed) (bstr d.claude) (o_int d.context)
    (o_int d.output) (bstr d.tools) (bstr d.vision) (bstr d.pdf)
    (bstr d.reasoning)
    (match d.cost with None -> "-" | Some c -> cost c)

let show_discovered tag ds =
  Printf.printf "%s|count=%d\n" tag (List.length ds);
  List.iteri (fun i d -> discovered (tag ^ "." ^ string_of_int i) d) ds

let route_str (r : A.session_route) =
  String.concat "|"
    [ esc r.model; esc r.account; o_str r.tier; o_str r.token;
      fbits r.until_ms; bstr r.reroute ]

let show_route_opt tag = function
  | None -> Printf.printf "%s|none\n" tag
  | Some r -> Printf.printf "%s|%s\n" tag (route_str r)

let show_decide tag = function
  | Ok r -> Printf.printf "%s|ok|%s\n" tag (route_str r)
  | Error e -> Printf.printf "%s|err|%s\n" tag (esc e)

let show_rewrite tag = function
  | None -> Printf.printf "%s|none\n" tag
  | Some (status, msg, retry) ->
      Printf.printf "%s|%d|%s|%s\n" tag status (esc msg) (o_float retry)

let gitlab_model tag (m : S.gitlab_model) =
  Printf.printf "gl|%s|id=%s|name=%s|ref=%s|ctx=%d|out=%d\n" tag (esc m.id)
    (esc m.name) (esc m.ref) m.context m.output

let show_gitlab tag ms =
  Printf.printf "%s|count=%d\n" tag (List.length ms);
  List.iteri (fun i m -> gitlab_model (tag ^ "." ^ string_of_int i) m) ms

let pj text =
  match Json.parse text with
  | Ok v -> v
  | Error e -> failwith ("fixture parse failed: " ^ Json.error_to_string e)

let dec text = C.decode_remote (pj text)
let dec_exn text = match dec text with Some r -> r | None -> failwith "decode_exn"

let ep_name = function C.Messages -> "Messages" | C.Responses -> "Responses" | C.Chat -> "Chat"

let () =
  (* constants *)
  Printf.printf "const|api_version|%s\n" (esc C.api_version);
  Printf.printf "const|user_api_version|%s\n" (esc C.user_api_version);
  Printf.printf "const|standard_tiers|%s\n" (strs C.standard_tiers);
  Printf.printf "const|auto_id|%s\n" (esc C.auto_id);
  Printf.printf "const|plan|%s\n" (esc Q.plan);
  Printf.printf "const|qname|%s\n" (esc Q.name);
  Printf.printf "const|guide|%s\n" (esc Q.guide_url);
  Printf.printf "const|plans|%s\n" (esc Q.plans_url);
  Printf.printf "const|burst|%s\n" (esc Q.burst);
  Printf.printf "const|unavailable|%s\n" (esc Q.unavailable);
  Printf.printf "const|query|%s\n" (esc G.query);
  Printf.printf "const|google_plan_models|%s\n"
    (strs (List.map (fun (a, b) -> a ^ "=" ^ b) S.google_plan_models));
  model "empty_model" (M.empty_model "prov" "mid");
  provider "empty_provider" (M.empty_provider "p1");

  (* json helpers direct *)
  let jobj = pj {|{"s":"txt","b":true,"n":0.1,"big":1e999,"arr":[1,"x"],"o":{"k":1}}|} in
  Printf.printf "helper|fstring|%s\n" (o_str (S.fstring "s" jobj));
  Printf.printf "helper|fstring_wrong|%s\n" (o_str (S.fstring "b" jobj));
  Printf.printf "helper|fstring_missing|%s\n" (o_str (S.fstring "zz" jobj));
  Printf.printf "helper|fbool|%s\n" (o_bool (S.fbool "b" jobj));
  Printf.printf "helper|fbool_wrong|%s\n" (o_bool (S.fbool "s" jobj));
  Printf.printf "helper|ffloat|%s\n" (o_float (S.ffloat "n" jobj));
  Printf.printf "helper|ffloat_big|%s\n" (o_float (S.ffloat "big" jobj));
  Printf.printf "helper|ffloat_wrong|%s\n" (o_float (S.ffloat "s" jobj));
  Printf.printf "helper|farray|%s\n" (canon (Json.Array (S.farray "arr" jobj)));
  Printf.printf "helper|farray_wrong|%s\n" (canon (Json.Array (S.farray "o" jobj)));
  Printf.printf "helper|farray_missing|%s\n" (canon (Json.Array (S.farray "zz" jobj)));
  Printf.printf "helper|field_nonobj|%s\n" (o_json (S.field "s" (pj {|"str"|})));
  Printf.printf "helper|fstring_nonobj|%s\n" (o_str (S.fstring "s" (pj {|[1]|})));

  (* merge_settings *)
  let ms tag existing fields =
    Printf.printf "merge|%s|%s\n" tag (canon (S.merge_settings existing fields))
  in
  ms "none" None [ ("a", Json.Number "1") ];
  ms "dup_base" (Some (pj {|{"a":1,"b":2,"a":3}|})) [ ("a", Json.Number "9") ];
  ms "empty_fields" (Some (pj {|{"a":1}|})) [];
  ms "nonobj" (Some (pj {|[1,2]|})) [ ("x", Json.Bool true) ];
  ms "dup_fields" (Some (pj {|{"a":0,"b":1}|}))
    [ ("a", Json.Number "1"); ("a", Json.Number "2") ];
  ms "order" (Some (pj {|{"z":1,"baseURL":"old","m":2}|}))
    [ ("baseURL", Json.String "new") ];
  ms "null_base" (Some Json.Null) [ ("a", Json.Number "1") ];

  (* Copilot decode_remote *)
  show_remote_opt "dec.r1" (dec F.fx_r1);
  show_remote_opt "dec.r2" (dec F.fx_r2);
  show_remote_opt "dec.r3" (dec F.fx_r3);
  show_remote_opt "dec.r4" (dec F.fx_r4);
  show_remote_opt "dec.r5" (dec F.fx_r5);
  show_remote_opt "dec.r6" (dec F.fx_r6);
  show_remote_opt "dec.r7" (dec F.fx_r7);
  show_remote_opt "dec.r8" (dec F.fx_r8);
  show_remote_opt "dec.r9" (dec F.fx_r9);
  show_remote_opt "dec.r10" (dec F.fx_r10);
  show_remote_opt "dec.r11" (dec F.fx_r11);
  show_remote_opt "dec.r12" (dec F.fx_r12);
  show_remote_opt "dec.r13" (dec F.fx_r13);
  show_remote_opt "dec.r14" (dec F.fx_r14);
  show_remote_opt "dec.r15" (dec F.fx_r15);
  show_remote_opt "dec.r16" (dec F.fx_r16);
  show_remote_opt "dec.r17" (dec F.fx_r17);
  show_remote_opt "dec.r18" (dec F.fx_r18);
  show_remote_opt "dec.r19" (dec F.fx_r19);
  show_remote_opt "dec.arr" (C.decode_remote (pj {|[1,2]|}));
  show_remote_opt "dec.str" (C.decode_remote (pj {|"str"|}));
  show_remote_opt "dec.null" (C.decode_remote (pj {|null|}));
  show_remote_opt "dec.num" (C.decode_remote (pj {|42|}));
  show_remotes "models" (C.decode_models (pj F.fx_models_data));
  show_remotes "models.obj" (C.decode_models (pj {|{"data":{}}|}));
  show_remotes "models.empty" (C.decode_models (pj {|{}|}));

  Printf.printf "tiers|t1|%s\n" (strs (C.decode_tiers (pj F.fx_tiers1)));
  Printf.printf "tiers|t2|%s\n" (strs (C.decode_tiers (pj F.fx_tiers2)));
  Printf.printf "tiers|t3|%s\n" (strs (C.decode_tiers (pj F.fx_tiers3)));
  Printf.printf "tiers|t4|%s\n" (strs (C.decode_tiers (pj F.fx_tiers4)));

  (* fallback_endpoint / endpoint_of / route *)
  let fb id =
    Printf.printf "fb|%s|%s\n" (esc id) (ep_name (C.fallback_endpoint id))
  in
  List.iter fb
    [ "gpt-5"; "gpt-5-mini"; "gpt-5-mini-2026"; "gpt-4o"; "gpt-10"; "gpt-";
      "gpt-x"; "gpt-05"; "gpt-5x"; "gpt-99999999999999999999999"; "grok-1";
      "grok"; "mai-code-1"; "mai-code"; "GPT-5"; ""; "gpt-6-mini"; "gpt-55";
      "grok-"; "mai-code-"; "gpt-5-min"; "gpt-5-mini-x"; "gpt-4"; "claude-3";
      "gpt-05-mini"; "gpt-5-mini-"; "gpt-500" ];
  let r1 = dec_exn F.fx_r1 in
  let r2 = dec_exn F.fx_r2 in
  let r3 = dec_exn F.fx_r3 in
  let r7 = dec_exn F.fx_r7 in
  let r8 = dec_exn F.fx_r8 in
  let r10 = dec_exn F.fx_r10 in
  let r13 = dec_exn F.fx_r13 in
  Printf.printf "epof|r1|%s\n" (ep_name (C.endpoint_of r1));
  Printf.printf "epof|r8|%s\n" (ep_name (C.endpoint_of r8));
  Printf.printf "epof|r3|%s\n" (ep_name (C.endpoint_of r3));
  Printf.printf "epof|r10|%s\n" (ep_name (C.endpoint_of r10));
  let rt tag ep root =
    let pkg, url = C.route ep root in
    Printf.printf "route|%s|%s|%s\n" tag (esc pkg) (esc url)
  in
  rt "msg" C.Messages "https://api.example.com";
  rt "resp" C.Responses "https://api.example.com";
  rt "chat" C.Chat "https://api.example.com";
  rt "msg_slash" C.Messages "https://x/";

  (* variants *)
  let vars tag r ep =
    let vs = C.variants r ep in
    Printf.printf "vars|%s|count=%d|[%s]\n" tag (List.length vs)
      (String.concat ";" (List.map variant vs))
  in
  vars "r1_resp" r1 C.Responses;
  vars "r1_msg" r1 C.Messages;
  vars "r2_msg" r2 C.Messages;
  vars "r2_chat" r2 C.Chat;
  vars "r3_resp" r3 C.Responses;
  vars "r3_msg" r3 C.Messages;
  vars "r3b0_msg" (dec_exn F.fx_r3b0) C.Messages;
  vars "r3b0_chat" (dec_exn F.fx_r3b0) C.Chat;
  vars "r10_chat" r10 C.Chat;
  vars "r13_msg" r13 C.Messages;
  vars "r13_chat" r13 C.Chat;
  vars "r7_msg" r7 C.Messages;
  vars "r14_msg" (dec_exn F.fx_r14) C.Messages;
  vars "r14_chat" (dec_exn F.fx_r14) C.Chat;

  (* build *)
  let root = "https://api.githubcopilot.com" in
  model "build.r1" (C.build ~root ~id:"gpt-5" r1 None);
  model "build.r2" (C.build ~root ~id:"claude-x" r2 None);
  model "build.r3" (C.build ~root ~id:"grok-2" r3 None);
  model "build.r10" (C.build ~root ~id:"media-m" r10 None);
  model "build.r15" (C.build ~root ~id:"chatpdf" (dec_exn F.fx_r15) None);
  let prev_full : M.model_info =
    { (M.empty_model "github-copilot" "alias-1") with
      model_id = "gpt-5";
      canonical = Some "canon";
      type_ = "decision";
      family = Some "prevfam";
      name = "Prev Name";
      package = Some "old-pkg";
      settings = Some (pj F.fx_prev_settings);
      headers = Some [ ("X-A", "1") ];
      body = Some (pj F.fx_prev_body);
      capabilities =
        { (M.empty_model "x" "y").capabilities with
          temperature = Some true;
          reasoning_updates = Some false;
          tools_freeform = Some [ "json" ];
          tools_updates = [ "add" ];
          system_updates = Some true };
      released = 123.5;
      status = "beta";
      speed = Some ("base", "fast", true);
      promotion = Some (0.5, "2027-01-01");
      limit_context = 999;
      limit_input = Some 888;
      limit_output = 777 }
  in
  model "build.prev_full" (C.build ~root ~id:"alias-1" r1 (Some prev_full));
  let prev_rel0 = { prev_full with released = 0. } in
  model "build.prev_rel0" (C.build ~root ~id:"alias-1" r1 (Some prev_rel0));
  let prev_relneg0 = { prev_full with released = -0. } in
  model "build.prev_relneg0" (C.build ~root ~id:"alias-1" r1 (Some prev_relneg0));
  let prev_setstr = { prev_full with settings = Some (Json.String "x") } in
  model "build.prev_setstr" (C.build ~root ~id:"alias-1" r1 (Some prev_setstr));
  let prev_setnone = { prev_full with settings = None; headers = None; body = None } in
  model "build.prev_setnone" (C.build ~root ~id:"alias-1" r1 (Some prev_setnone));

  (* auto_model *)
  show_model_opt "auto.pool_r1"
    (C.auto_model ~root [ r1; r2; r3 ] [ "efficiency"; "balance" ]);
  show_model_opt "auto.none" (C.auto_model ~root [ r2; r3 ] [ "efficiency" ]);
  show_model_opt "auto.discount" (C.auto_model ~root [ r7; r2 ] []);
  show_model_opt "auto.mins" (C.auto_model ~root [ r1; r7 ] [ "x" ]);
  show_model_opt "auto.empty" (C.auto_model ~root [] []);

  (* derive *)
  let existing =
    [ prev_full;
      { (M.empty_model "github-copilot" "dead") with model_id = "nope" };
      { (M.empty_model "github-copilot" "grok-2") with model_id = "grok-2" } ]
  in
  show_models "derive.main" (C.derive ~root [ r1; r3; r2 ] existing [ "efficiency" ]);
  show_models "derive.dup" (C.derive ~root [ r3; r3 ] [] []);
  show_models "derive.empty" (C.derive ~root [] [] []);
  let existing2 =
    [ { (M.empty_model "github-copilot" "claude-x") with model_id = "gpt-5" } ]
  in
  show_models "derive.alias" (C.derive ~root [ r1; r2 ] existing2 []);

  (* route_catalog *)
  let rc tag m = model tag (C.route_catalog ~root m) in
  let base_m = M.empty_model "github-copilot" "m1" in
  rc "rc.anthropic"
    { base_m with
      package = Some "@opencode/ai/providers/anthropic";
      settings = Some (pj F.fx_prev_settings) };
  rc "rc.openai" { base_m with package = Some "@opencode/ai/providers/openai" };
  rc "rc.compat_gpt5"
    { base_m with
      package = Some "@opencode/ai/providers/openai-compatible";
      model_id = "gpt-5" };
  rc "rc.chat_pdf"
    { base_m with
      model_id = "gpt-4";
      capabilities =
        { base_m.capabilities with input = [ "text"; "image"; "pdf"; "pdfx" ] } };
  rc "rc.latest"
    { (M.empty_model "github-copilot" "gpt-5-chat-latest") with
      package = Some "@opencode/ai/providers/openai" };
  rc "rc.latest_disabled"
    { (M.empty_model "github-copilot" "gpt-5-chat-latest") with enabled = false };
  rc "rc.responses_pkg"
    { base_m with
      package = Some "@opencode/ai/providers/openai-compatible-responses";
      model_id = "gpt-4";
      capabilities = { base_m.capabilities with input = [ "text"; "pdf" ] } };
  rc "rc.msg_pdf_kept"
    { base_m with
      package = Some "@opencode/ai/providers/anthropic";
      capabilities = { base_m.capabilities with input = [ "text"; "pdf" ] } };

  (* digitalocean *)
  show_models "do.main" (S.digitalocean_models (pj F.fx_do1));
  show_models "do.str" (S.digitalocean_models (pj F.fx_do2));
  show_models "do.junk" (S.digitalocean_models (pj F.fx_do3));
  show_models "do.empty" (S.digitalocean_models (pj {|{}|}));
  show_models "do.unicode" (S.digitalocean_models (pj F.fx_do4));

  (* litellm *)
  show_discovered "lite.group" (L.group ~listed:false
    (match pj F.fx_litellm_d1 with Json.Array xs -> xs | _ -> []));
  show_discovered "lite.info" (L.decode_info (pj F.fx_litellm_info));
  show_discovered "lite.listed" (L.decode_listed (pj F.fx_listed1));
  show_discovered "lite.empty" (L.decode_info (pj {|{}|}));
  show_discovered "lite.d2" (L.group ~listed:false
    (match pj F.fx_litellm_d2 with Json.Array xs -> xs | _ -> []));
  let disc = L.decode_info (pj F.fx_litellm_info) in
  let existing_lite =
    [ { (M.empty_model "litellm" "gpt-4o") with
        name = "Old";
        capabilities =
          { (M.empty_model "x" "y").capabilities with
            tools = false; input = [ "text"; "audio" ]; temperature = Some false };
        cost =
          [ { M.tier_size = Some 5; input = 1.; output = 2.; cache_read = 3.;
              cache_write = 4. } ];
        limit_context = 111; limit_output = 222 };
      { (M.empty_model "litellm" "nomode") with
        limit_context = 333; limit_output = 444;
        cost =
          [ { M.tier_size = None; input = 9.; output = 9.; cache_read = 9.;
              cache_write = 9. } ] } ]
  in
  show_models "lite.apply" (L.apply ~configured:[ "gpt-4o" ] existing_lite disc);
  let disc_listed = L.decode_listed (pj F.fx_listed1) in
  let existing_m1 =
    [ { (M.empty_model "litellm" "m1") with
        capabilities =
          { (M.empty_model "x" "y").capabilities with
            tools = false; input = [ "text"; "audio" ] };
        cost =
          [ { M.tier_size = None; input = 7.; output = 7.; cache_read = 7.;
              cache_write = 7. } ];
        limit_context = 111; limit_input = Some 555; limit_output = 222 } ]
  in
  show_models "lite.apply_listed_cfg"
    (L.apply ~configured:[ "m1" ] existing_m1 disc_listed);
  show_models "lite.apply_listed_nocfg"
    (L.apply ~configured:[] existing_m1 disc_listed);

  (* google plan snapshot *)
  let neon : M.model_info =
    { (M.empty_model "google" "gemini-4-neon") with
      name = "Neon Old";
      settings = Some (pj F.fx_google_settings);
      cost =
        [ { M.tier_size = None; input = 1.; output = 1.; cache_read = 1.;
            cache_write = 1. } ] }
  in
  let google_snap : M.snapshot =
    { M.provider =
        { (M.empty_provider "google") with name = "Google"; package = "gpkg" };
      models =
        [ neon;
          M.empty_model "google" "gemini-4-hydrogen";
          M.empty_model "google" "other";
          { neon with name = "Dup" };
          M.empty_model "google" "gemini-flash-lite-latest" ];
      environment = [ "KEY" ] }
  in
  snapshot "google.plan" (S.google_plan_snapshot google_snap);
  snapshot "google.empty"
    (S.google_plan_snapshot
       { M.provider = M.empty_provider "google"; models = []; environment = [] });

  (* gitlab apply *)
  let gl_existing =
    [ M.empty_model "gitlab" "duo-workflow-a"; M.empty_model "gitlab" "keep" ]
  in
  let gl_discovered : S.gitlab_model list =
    [ { id = "duo-workflow-a"; name = "A"; ref = "ref/a"; context = 1; output = 2 };
      { id = "duo-workflow-b"; name = "B Model"; ref = "ref/b"; context = 1000; output = 200 };
      { id = "duo-workflow-b"; name = "B2"; ref = "ref/b2"; context = 3000; output = 400 } ]
  in
  show_models "gitlab.apply" (S.gitlab_apply gl_existing gl_discovered);
  show_models "gitlab.apply_empty" (S.gitlab_apply [] []);

  (* Copilot_auto *)
  let rb tag prompt has_image tier =
    Printf.printf "reqbody|%s|%s\n" tag
      (canon (A.request_body ~prompt ~has_image ~tier))
  in
  rb "img_tier" "hi" true (Some "balance");
  rb "plain" "hi" false None;
  rb "img" "hi" true None;
  rb "tier" "hi" false (Some "efficiency");
  let prompt_special =
    match pj {|"say \"hi\" \u00e9"|} with Json.String s -> s | _ -> ""
  in
  rb "special" prompt_special true (Some "x");
  let picked tag j =
    match A.decode_picked (pj j) with
    | None -> Printf.printf "picked|%s|none\n" tag
    | Some p ->
        Printf.printf "picked|%s|%s|%s|%s\n" tag (esc p.session_token)
          (fbits p.expires_at_s) (esc p.model)
  in
  picked "p1" F.fx_picked1;
  picked "p2" F.fx_picked2;
  picked "p3" F.fx_picked3;
  picked "p4" F.fx_picked4;
  picked "p5" F.fx_picked5;
  picked "p6" F.fx_picked6;
  let prev_route : A.session_route =
    { model = "prev-model"; account = "acct"; tier = Some "balance";
      token = Some "ptok"; until_ms = 5000000.; reroute = true }
  in
  let pick_gpt : A.picked =
    { session_token = "tok"; expires_at_s = 2000.; model = "gpt-5" }
  in
  let pick_unknown : A.picked =
    { session_token = "tok2"; expires_at_s = 2000.; model = "unknown-model" }
  in
  let decide tag ~tier ~previous ~picked ~remotes =
    show_decide tag
      (A.decide ~now_ms:1000000. ~account:"acct" ~tier ~previous ~picked
         ~available:[ "gpt-5"; "claude-x" ] ~remotes)
  in
  decide "d1" ~tier:None ~previous:None ~picked:(Some pick_gpt) ~remotes:[ r1 ];
  decide "d2" ~tier:(Some "balance") ~previous:None ~picked:(Some pick_gpt)
    ~remotes:[ r1 ];
  decide "d3" ~tier:None ~previous:(Some prev_route) ~picked:(Some pick_unknown)
    ~remotes:[ r1 ];
  decide "d4" ~tier:(Some "balance") ~previous:None ~picked:(Some pick_unknown)
    ~remotes:[ r1 ];
  decide "d5" ~tier:(Some "balance") ~previous:None ~picked:None ~remotes:[ r1 ];
  decide "d6" ~tier:None ~previous:None ~picked:None ~remotes:[ r1; r3 ];
  decide "d7" ~tier:None ~previous:None ~picked:None ~remotes:[ r3; r7 ];
  decide "d8" ~tier:None ~previous:None ~picked:None ~remotes:[ r3 ];
  decide "d9" ~tier:(Some "balance") ~previous:(Some prev_route)
    ~picked:(Some pick_unknown) ~remotes:[ r1 ];
  decide "d10" ~tier:None ~previous:None
    ~picked:(Some { pick_gpt with expires_at_s = 100. }) ~remotes:[ r1 ];
  decide "d11" ~tier:None ~previous:(Some prev_route) ~picked:(Some pick_gpt)
    ~remotes:[ r1 ];
  show_decide "d12"
    (A.decide ~now_ms:1000000. ~account:"acct" ~tier:None ~previous:None
       ~picked:(Some pick_gpt) ~available:[] ~remotes:[ r1 ]);
  let te tag tier known =
    Printf.printf "tiererr|%s|%s\n" tag (o_str (A.tier_error ~tier ~known_tiers:known))
  in
  te "known_ok" (Some "balance") (Some [ "efficiency"; "balance" ]);
  te "known_bad" (Some "x") (Some [ "efficiency"; "balance" ]);
  te "unknown_list" (Some "x") None;
  te "no_tier" None (Some []);
  te "empty_list" (Some "x") (Some []);
  let usable tag ~now_ms ~account ~tier route =
    show_route_opt tag (A.usable ~now_ms ~account ~tier route)
  in
  let u_route : A.session_route =
    { model = "m"; account = "acct"; tier = Some "b"; token = None;
      until_ms = 5000.; reroute = false }
  in
  usable "u.before" ~now_ms:4999. ~account:"acct" ~tier:(Some "b") u_route;
  usable "u.at" ~now_ms:5000. ~account:"acct" ~tier:(Some "b") u_route;
  usable "u.acct" ~now_ms:4999. ~account:"other" ~tier:(Some "b") u_route;
  usable "u.tier_none" ~now_ms:4999. ~account:"acct" ~tier:None u_route;
  usable "u.tier_other" ~now_ms:4999. ~account:"acct" ~tier:(Some "c") u_route;
  usable "u.both_none" ~now_ms:4999. ~account:"acct" ~tier:None
    { u_route with tier = None };
  usable "u.nan" ~now_ms:4999. ~account:"acct" ~tier:(Some "b")
    { u_route with until_ms = nan };
  (* route cache sequence *)
  let route_a : A.session_route =
    { model = "gpt-5"; account = "acct"; tier = None; token = Some "t1";
      until_ms = 10000.; reroute = false }
  in
  let route_b : A.session_route =
    { model = "claude-x"; account = "acct"; tier = None; token = None;
      until_ms = 500.; reroute = false }
  in
  let route_c : A.session_route =
    { model = "m3"; account = "acct"; tier = None; token = Some "t3";
      until_ms = 20000.; reroute = false }
  in
  let route_d : A.session_route =
    { model = "claude-x"; account = "acct"; tier = Some "b"; token = Some "t2";
      until_ms = 30000.; reroute = false }
  in
  let route_e : A.session_route =
    { model = "m5"; account = "acct"; tier = None; token = None;
      until_ms = 700.; reroute = false }
  in
  let route_f : A.session_route =
    { model = "m6"; account = "acct"; tier = None; token = None;
      until_ms = 40000.; reroute = false }
  in
  let hdr tag sid mid =
    match A.session_token_header sid mid with
    | None -> Printf.printf "hdr|%s|none\n" tag
    | Some (k, v) -> Printf.printf "hdr|%s|%s|%s\n" tag (esc k) (esc v)
  in
  A.put ~now_ms:0. "s1" route_a;
  A.put ~now_ms:0. "s2" route_b;
  show_route_opt "cache.get_s1" (A.get "s1");
  show_route_opt "cache.get_s3" (A.get "s3");
  hdr "s1_gpt" "s1" "gpt-5";
  hdr "s1_claude" "s1" "claude-x";
  hdr "s2_claude" "s2" "claude-x";
  hdr "s3_gpt" "s3" "gpt-5";
  A.mark_reroute "s1";
  show_route_opt "cache.reroute_s1" (A.get "s1");
  A.mark_reroute "sX";
  show_route_opt "cache.get_sX" (A.get "sX");
  A.put ~now_ms:600. "s3" route_c;
  show_route_opt "cache.swept_s2" (A.get "s2");
  show_route_opt "cache.kept_s1" (A.get "s1");
  A.put ~now_ms:700. "s1" route_d;
  show_route_opt "cache.replaced_s1" (A.get "s1");
  hdr "s1_claude2" "s1" "claude-x";
  hdr "s1_gpt2" "s1" "gpt-5";
  A.put ~now_ms:700. "s4" route_e;
  show_route_opt "cache.get_s4" (A.get "s4");
  A.put ~now_ms:700. "s5" route_f;
  show_route_opt "cache.swept_s4" (A.get "s4");
  show_route_opt "cache.get_s5" (A.get "s5");

  (* Google_quota *)
  let rw tag url = Printf.printf "rwurl|%s|%s\n" tag (esc (Q.rewrite_url url)) in
  rw "full" "https://x/v1beta/interactions";
  rw "slash" "https://x/interactions/";
  rw "bare" "/interactions";
  rw "word" "interactions";
  rw "already" "https://x/interactions:createPerUserQuota";
  rw "query" "https://x/foo/interactions?y=1";
  rw "empty" "";
  let ua v = Printf.printf "ua|%s|%s\n" (esc v) (esc (Q.user_agent v)) in
  List.iter ua
    [ "1.2.3"; "1.2.3.4"; "1.2"; "a.b.c"; "1.2.3rc1"; "01.02.003"; "1..3";
      ".2.3"; "1.2."; ""; "1.2.3-"; "v1.2.3"; "1.2.34abc"; "1.2.3.4.5";
      "10.20.30"; "1.2.3 "; "1.2.3.4 " ];
  let ci tag h n = Printf.printf "ci|%s|%s\n" tag (bstr (Q.contains_ci h n)) in
  ci "world" "Hello World" "world";
  ci "empty_needle" "Hello" "";
  ci "empty_hay" "" "x";
  ci "longer" "abc" "ABCD";
  ci "case" "aBc" "AbC";
  ci "both_empty" "" "";
  let ri tag t = Printf.printf "retry|%s|%s\n" tag (fbits (Q.retry_in t)) in
  ri "secs" "19104s";
  ri "phrase" "Please retry in 5h18m24s";
  ri "spaced" "retry in 5h 18m";
  ri "mins" "5m";
  ri "frac_h" "1.5h";
  ri "junk" "abc";
  ri "empty" "";
  ri "marker_only" "retry in ";
  ri "bad_unit" "5x";
  ri "bare_num" "5";
  ri "dot5" ".5s";
  ri "5dot" "5.s";
  ri "dots" "1.2.3s";
  ri "upper" "RETRY IN 2M";
  ri "trailing_dot" "Please retry in 5h18m24s.";
  ri "trailing_text" "retry in 90s and more";
  ri "two_segs" "10s20s";
  ri "first_marker" "retry in 5h18m24s retry in 1s";
  ri "mid_marker" "xxretry in 3s";
  ri "trim" "  45s  ";
  ri "zero" "0s";
  ri "h_only" "2h";
  ri "dot_only" ".s";
  ri "big" "1000000s";
  ri "exp_notation" "1e2s";
  ri "h_bare_tail" "5h30";
  ri "neg" "-5s";
  let dur tag s = Printf.printf "dur|%s|%s\n" tag (esc (Q.duration s)) in
  dur "zero" 0.;
  dur "s29" 29.;
  dur "s30" 30.;
  dur "s89" 89.;
  dur "s90" 90.;
  dur "s150" 150.;
  dur "s3599" 3599.;
  dur "s3600" 3600.;
  dur "s86399" 86399.;
  dur "s86400" 86400.;
  dur "s90000" 90000.;
  dur "neg" (-100.);
  dur "huge" 1e20;
  dur "s45" 45.;
  dur "s300" 300.;
  dur "s19104" 19104.;
  dur "s59.9" 59.9;
  dur "s31" 31.;
  dur "s29.9" 29.9;
  dur "nan" nan;
  dur "inf" infinity;
  let al tag id = Printf.printf "allow|%s|%s\n" tag (bstr (Q.allowance_id id)) in
  al "none" None;
  al "month" (Some "QuotaPerMonth");
  al "per30" (Some "per30days");
  al "week" (Some "WeeklyLimit");
  al "perday" (Some "PerDayLimit");
  al "permin" (Some "PerMinute");
  al "empty" (Some "");
  al "monthly" (Some "monthly");
  let viol quota_id quota_value : Q.violation = { quota_id; quota_value } in
  let dl tag message violations wait =
    Printf.printf "dlimit|%s|%s\n" tag
      (esc (Q.describe_limit ~message ~violations ~wait))
  in
  dl "allow_reset" "You have reached your monthly limit" [] 90000.;
  dl "allow_noreset" "reached your monthly" [] 100.;
  dl "sanitized_zero" "Rate limit exceeded (limit: 0 requests)" [] 10.;
  dl "zero_viol" "something" [ viol (Some "PerMinute") (Some "0") ] 10.;
  dl "upgrade" "please upgrade your tier to continue" [] 0.;
  dl "upgrade_retry" "please upgrade your tier, please retry in 5s" [] 5.;
  dl "burst" "slow down" [] 10.;
  dl "burst299" "slow down" [] 299.;
  dl "at300" "slow down" [] 300.;
  dl "sanitized_day" "Rate limit exceeded (limit: 5 per day)" [] 10.;
  dl "sanitized_month" "Rate limit exceeded (limit: 5 per month)" [] 3600.;
  dl "allow_viol" "slow" [ viol (Some "QuotaPerMonth") (Some "100") ] 10.;
  dl "pick_allow_zero" "slow"
    [ viol (Some "PerMinute") (Some "5"); viol (Some "Weekly") (Some "0") ] 10.;
  dl "today_zero" "reached today's limit" [ viol None (Some "0") ] 10.;
  dl "upgrade_wait" "please upgrade your tier" [] 100.;
  dl "zero_day" "Rate limit exceeded (limit: 0 per day)" [] 10.;
  dl "perday_wait" "slow" [ viol (Some "PerDay") None ] 400.;
  dl "neg_wait" "slow" [] (-5.);
  dl "first_viol" "slow" [ viol (Some "PerMinute") (Some "5") ] 10.;
  dl "nan_wait" "slow" [] nan;
  dl "nan_wait_allow" "reached your monthly" [] nan;
  let desc tag status message body =
    Printf.printf "desc|%s|%s\n" tag (o_str (Q.describe ~status ~message ~body))
  in
  desc "quota400" 400 "model not supported for per-user quota" "";
  desc "isnt400" 400 "feature isn't supported for this request" "";
  desc "arent400" 400 "tools aren't supported for this request" "";
  desc "loc400" 400 "location is not supported for the API" "";
  desc "loc2_400" 400 "not available in your current location" "";
  desc "bad400" 400 "bad request" "";
  desc "scope403" 403 "forbidden" "{\"error\":\"scope missing\"}";
  desc "disabled403" 403 "forbidden" "SERVICE_DISABLED";
  desc "usage403" 403 "forbidden" "serviceusage.googleapis.com";
  desc "oauth403" 403 "forbidden" "oauth client is not authorized";
  desc "plain403" 403 "forbidden" "plain";
  desc "plain402" 402 "pay" "plain";
  desc "plain500" 500 "oops" "plain";
  desc "loc_scope" 400 "location is not supported" "scope";
  let rwe tag status body header =
    show_rewrite tag (Q.rewrite_error ~status ~body ~retry_after_header:header)
  in
  rwe "status200" 200 {|{"error":"x"}|} None;
  rwe "burst" 429 {|{"error":"slow down"}|} None;
  rwe "burst_h100" 429 {|{"error":"slow down"}|} (Some 100.);
  rwe "burst_h3" 429 {|{"error":"slow down"}|} (Some 3.);
  rwe "retry90" 429 {|{"error":"Please retry in 90s"}|} None;
  rwe "retry90_h5" 429 {|{"error":"Please retry in 90s"}|} (Some 5.);
  rwe "monthly" 429 {|{"error":"reached your monthly limit"}|} None;
  rwe "quota400" 400 {|{"error":"not supported for per-user quota"}|} None;
  rwe "bad400" 400 {|{"error":"whatever"}|} None;
  rwe "notjson" 429 "not json" None;
  rwe "noerror" 429 {|{"foo":1}|} None;
  rwe "quota_num" 429 F.fx_rw_quota_num None;
  rwe "quota_str" 429 F.fx_rw_quota_str None;
  rwe "quota_bool" 429 F.fx_rw_quota_bool None;
  rwe "month" 429 F.fx_rw_month None;
  rwe "retryinfo" 429 F.fx_rw_retry None;
  rwe "retryinfo_h42" 429 F.fx_rw_retry (Some 42.);
  rwe "retryinfo_h0" 429 F.fx_rw_retry (Some 0.);
  rwe "retryinfo_hneg" 429 F.fx_rw_retry (Some (-5.));
  rwe "retryinfo2" 429 F.fx_rw_retry2 None;
  rwe "msg_retry" 429 F.fx_rw_msg_retry None;
  rwe "forbidden" 403 F.fx_rw_forbidden None;
  rwe "scope_str" 403 {|{"error":"forbidden scope"}|} None;
  rwe "suffix" 429 F.fx_rw_suffix None;
  rwe "ri_ci" 429 F.fx_rw_ri_ci None;
  rwe "null_err" 429 {|{"error":null}|} None;
  rwe "num_err" 429 {|{"error":42}|} None;
  rwe "pay402" 402 F.fx_rw_pay None;
  rwe "upgrade_hneg" 429 {|{"error":"please upgrade your tier"}|} (Some (-5.));
  rwe "slow_hneg" 429 {|{"error":"slow"}|} (Some (-5.));
  rwe "trailing_comma" 429 {|{"error":"slow",}|} None;
  rwe "comment" 429 {|/*c*/{"error":"slow"}|} None;
  rwe "perday" 429 F.fx_rw_perday None;
  rwe "empty_body" 429 "" None;
  rwe "arr_body" 429 {|[]|} None;
  rwe "hdr_nan_str" 429 {|{"error":"slow"}|} (Some nan);
  rwe "hdr_nan_obj" 429 F.fx_rw_retry (Some nan);
  rwe "hdr_inf" 429 {|{"error":"slow"}|} (Some infinity);

  (* Gitlab_discovery *)
  let iu tag c p e =
    Printf.printf "inst|%s|%s\n" tag
      (esc (G.instance_url ~credential_instance:c ~provider_instance:p ~env_instance:e))
  in
  iu "cred" (Some "https://gl.example") (Some "p") (Some "e");
  iu "cred_empty" (Some "") (Some "p") (Some "e");
  iu "prov_empty" None (Some "") (Some "e");
  iu "none" None None None;
  iu "prov" None (Some "p2") None;
  iu "env_empty" None None (Some "");
  iu "space_cred" (Some " ") None None;
  Printf.printf "ghdr|oauth|%s\n" (headers (G.headers (`Oauth "tok")));
  Printf.printf "ghdr|key|%s\n" (headers (G.headers (`Key "k")));
  let slug tag r = Printf.printf "slug|%s|%s\n" tag (esc (G.slug_of_ref r)) in
  slug "mixed" "GPT_5/Pro.v2";
  slug "upper" "ABC";
  slug "empty" "";
  slug "seps" "a__b//c..d";
  slug "utf8" "caf\xc3\xa9";
  slug "all" "A_B.C/D";
  show_gitlab "gl1" (G.decode (pj F.fx_gl1));
  show_gitlab "gl2" (G.decode (pj F.fx_gl2));
  show_gitlab "gl3" (G.decode (pj F.fx_gl3));
  show_gitlab "gl4" (G.decode (pj F.fx_gl4));
  show_gitlab "gl5" (G.decode (pj F.fx_gl5));
  show_gitlab "gl6" (G.decode (pj F.fx_gl6));
  show_gitlab "gl7" (G.decode (pj F.fx_gl7));
  show_gitlab "gl8" (G.decode (pj F.fx_gl8));
  show_gitlab "gl9" (G.decode (pj F.fx_gl9));
  show_gitlab "gl0" (G.decode (pj {|{}|}));
  show_gitlab "gl10" (G.decode (pj F.fx_gl10))
