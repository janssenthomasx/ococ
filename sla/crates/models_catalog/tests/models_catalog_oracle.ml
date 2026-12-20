(* models_catalog differential oracle: drives the real
   lib/models_catalog.ml. Floats print as exact bits. The host
   UTC day is pinned by passing ~today explicitly everywhere;
   getenv is a scripted assoc list. *)

module MC = Models_catalog

let today = "2026-06-15"

let case id = Printf.printf "== %s\n" id

let pf f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let pj j = Json.to_string j
let pjo = function None -> "none" | Some j -> pj j
let pso = function None -> "none" | Some s -> s
let pbo = function None -> "none" | Some b -> string_of_bool b
let pio = function None -> "none" | Some i -> string_of_int i
let pcat c = pj (MC.catalog_to_json c)
let pmodels ms =
  String.concat ","
    (List.map
       (fun (m : MC.model_info) ->
         m.provider_id ^ "/" ^ m.id ^ "@" ^ pf m.released ^ ":"
         ^ string_of_bool m.enabled)
       ms)
let pcost (c : MC.cost) =
  Printf.sprintf "%s|%s|%s|%s|%s" (pio c.tier_size) (pf c.input)
    (pf c.output) (pf c.cache_read) (pf c.cache_write)
let pcosts cs = String.concat ";" (List.map pcost cs)
let ppromo = function
  | None -> "none"
  | Some (f, u) -> pf f ^ "@" ^ u
let pdc (d : MC.date_cost) = pj (MC.date_cost_to_json d)
let pdcs ds = String.concat ";" (List.map pdc ds)

let parse s =
  match Json.parse s with
  | Ok j -> j
  | Error e -> failwith ("parse: " ^ Json.error_to_string e)

let getenv_of pairs name = List.assoc_opt name pairs

let cost_json =
  {|{"text":{"input":{"price":0.000003,"cache":{"read":0.0000003,"write":0.00000375},"overrides":[{"when":{"context":{"gt":200000}},"price":0.000006,"cache":{"read":0.0000006}}]},"output":{"price":0.000015,"overrides":[{"when":{"context":{"gte":200000}},"price":0.00003}]}}}|}

let source_model ~id ~api ?(status = "beta") ?(extra = "") () =
  Printf.sprintf
    {|{"id":"%s","type":"chat","name":"Model %s","release_date":"2025-03-04","modalities":{"input":["text/plain","image/png","application/pdf"],"output":["text/plain"]},"capabilities":{"tools":{"supported":true,"async":true},"reasoning":{"supported":true,"toggle":true,"effort":["low","medium","high"],"budget":{"min":1024,"max":8192}},"temperature":true},"api":%s,"family":"fam-%s","status":"%s","limit":{"context":200000,"input":180000,"output":64000},"cost":%s%s}|}
    id id api id status cost_json extra

let api_chat =
  {|{"chat-completions":{"base_url":"https://api.example.com/v1","sdk":{"opencodeai":"@opencode/ai/providers/openai-compatible"},"capabilities":{"effort_updates":true,"system_updates":true,"tools":{"freeform":["text","bogus","lark"]}},"compatibility":{"reasoning_field":"reasoning_content","max_tokens_field":"max_completion_tokens","media_input":"assets"}}}|}

let catalog_json =
  Printf.sprintf
    {|{"prov-a":{"id":"prov-a","name":"Provider A","env":["PROV_A_KEY"],"models":{"m1":%s,"m2":%s}},"prov-b":{"id":"prov-b","name":"Provider B","env":[],"models":{"m3":%s}},"openai-codex":{"id":"openai-codex","name":"Codex","env":[],"models":{"m9":%s}}}|}
    (source_model ~id:"m1" ~api:api_chat ())
    (source_model ~id:"m2"
       ~api:
         {|{"responses":{"sdk":{"aisdk":"@ai-sdk/openai"}},"chat-completions":{"sdk":{"aisdk":"aisdk:@ai-sdk/anthropic"}}}|}
       ~extra:{|,"recommended_api":"chat-completions"|} ())
    (source_model ~id:"m3"
       ~api:{|{"chat-completions":{"sdk":{"aisdk":"@ai-sdk/google"}}}|} ())
    (source_model ~id:"m9" ~api:api_chat ())

let () =
  case "constants";
  print_endline MC.default_source;
  print_endline (String.concat "," MC.model_types);
  print_endline MC.catalog_path;
  Printf.printf "%d\n" MC.cache_ttl_ms;
  print_endline (MC.cache_key MC.default_source);
  print_endline (MC.cache_key "https://example.com/x");
  print_endline (MC.cache_meta_key "https://example.com/x");
  print_endline (String.concat "," MC.preferred_free);
  print_endline (String.concat "," MC.provider_settings_keys);
  print_endline (String.concat "," MC.model_settings_keys);

  case "empty";
  let p = MC.empty_provider "p1" in
  print_endline (pj (MC.provider_to_json p));
  let m = MC.empty_model "p1" "m1" in
  print_endline (pj (MC.model_to_json m));
  Printf.printf "%b %b\n" (MC.supports_text m)
    (MC.supports_text
       { m with capabilities = { m.capabilities with input = [ "audio" ] } });

  case "json-helpers";
  let j = parse {|{"a":"x","b":2,"c":[1,"s"],"d":["a","b"],"e":true}|} in
  print_endline (pso (MC.field_string_list "d" j |> Option.map (String.concat ",")));
  print_endline (pso (MC.field_string_list "c" j |> Option.map (String.concat ",")));
  print_endline (pso (MC.field_string_list "a" j |> Option.map (String.concat ",")));
  let h = parse {|{"X-A":"1","X-B":2,"x-c":"3"}|} in
  (match MC.headers_of_json h with
   | None -> print_endline "none"
   | Some hs ->
       print_endline
         (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) hs)));
  print_endline (pso (MC.headers_of_json (parse {|[]|}) |> Option.map (fun _ -> "some")));
  List.iter
    (fun f -> print_endline (pj (MC.json_number f)))
    [ 0.; 1.; -2.5; 0.000003; 1e15; 9.007199254740992e15; 123456789.123456789; 1e-7; 3.14159265358979 ];
  let base = parse {|{"a":{"x":1,"y":2},"b":1}|} in
  let over = parse {|{"a":{"y":3,"z":4},"c":5}|} in
  print_endline (pj (MC.merge_json base over));
  print_endline (pj (MC.merge_json base (parse {|7|})));
  print_endline (pjo (MC.merge_overlay None (Some base)));
  print_endline (pjo (MC.merge_overlay (Some base) None));
  print_endline (pjo (MC.merge_overlay None None));
  let settings = parse {|{"apiKey":"k","z":1}|} in
  let compat = parse {|{"supportsPromptCacheKey":true,"reasoningField":"rf","maxTokensField":"mt","mediaInput":"root","other":1}|} in
  let with_pcc = MC.with_prompt_cache_compatibility (Some settings) (Some compat) in
  print_endline (pjo with_pcc);
  print_endline (pbo (MC.prompt_cache_compatibility with_pcc));
  print_endline (pjo (MC.without_prompt_cache_compatibility with_pcc));
  print_endline (pjo (MC.order_settings with_pcc));
  print_endline (pjo (MC.without_prompt_cache_compatibility (Some (parse {|{"supportsPromptCacheKey":false}|}))));
  print_endline (pjo (MC.without_prompt_cache_compatibility (Some (parse {|[]|}))));
  let ha = Some [ ("X-A", "1"); ("b", "2") ] in
  let hb = Some [ ("x-a", "9"); ("C", "3"); ("B", "8") ] in
  (match MC.merge_headers ha hb with
   | None -> print_endline "none"
   | Some hs -> print_endline (String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ v) hs)));
  Printf.printf "%b %b\n" (MC.merge_headers None hb = hb) (MC.merge_headers ha None = ha);

  case "modality-released";
  List.iter
    (fun s -> print_endline (MC.modality s))
    [ "application/pdf"; "text/plain"; "image/png"; "audio/mp3"; "video/mp4"; "font/woff"; "text"; "" ];
  print_endline (String.concat "," (MC.modalities [ "text/plain"; "text/html"; "image/png"; "text/plain" ]));
  List.iter
    (fun s -> print_endline (pf (MC.released_ms s)))
    [ "2025-03-04"; "1970-01-01"; "1969-12-31"; "2024-02-29"; "2025-13-01"; "bad"; "2025-3-4"; "2025/03/04"; "0001-01-01" ];
  print_endline (MC.utc_day_of_ms 0.);
  print_endline (MC.utc_day_of_ms 1741000000000.);
  print_endline (MC.utc_day_of_ms (-86400000.));
  List.iter
    (fun s -> print_endline (pso (MC.next_day s)))
    [ "2026-06-15"; "1970-01-01"; "bad"; "2026-12-31"; "2024-02-28" ];
  let range = { MC.lt = Some "2026-07-01"; lte = None; gt = Some "2026-06-01"; gte = None } in
  List.iter
    (fun d -> Printf.printf "%b\n" (MC.matches_date range d))
    [ "2026-06-15"; "2026-07-01"; "2026-06-01"; "2026-05-31" ];
  print_endline (pj (MC.date_range_to_json range));
  (match MC.date_range_of_json (parse {|{"lt":"2026-07-01","gte":"2026-06-01"}|}) with
   | Some r -> print_endline (pj (MC.date_range_to_json r))
   | None -> print_endline "none");
  Printf.printf "%b %b %b\n"
    (MC.date_range_of_json (parse {|{"lt":3}|}) = None)
    (MC.date_range_of_json (parse {|[]|}) = None)
    (MC.date_range_of_json (parse {|{}|}) <> None);

  case "cost";
  print_endline (pcosts (MC.decode_cost (Some (parse cost_json))));
  print_endline (pcosts (MC.decode_cost None));
  print_endline (pcosts (MC.decode_cost (Some (parse {|{"text":{"input":{"price":1,"unit":"image"},"output":{"price":2}}}|}))));
  print_endline (pcosts (MC.decode_cost (Some (parse {|{"text":{"input":{"price":1,"cache":{"write":{"5m":0.5,"1h":0.9}}},"output":{"price":2}}}|}))));
  print_endline (pcosts (MC.decode_cost (Some (parse {|{"text":{"input":{"price":1,"cache":{"explicit":{"write":0.7}}},"output":{"price":2}}}|}))));
  print_endline (pcosts (MC.decode_cost (Some (parse {|{"text":{"input":{"cache":{}},"output":{"price":2}}}|}))));
  let base_costs = MC.decode_cost (Some (parse cost_json)) in
  print_endline (pf (MC.factor_at (parse {|0.5|}) [ "text" ]));
  print_endline (pf (MC.factor_at (parse {|{"text":{"input":{"price":0.25}}}|}) [ "text"; "input"; "price" ]));
  print_endline (pf (MC.factor_at (parse {|{"text":{"input":{"price":0.25}}}|}) [ "text"; "output"; "price" ]));
  print_endline (pf (MC.factor_at (parse {|{"5m":0.5,"1h":0.9}|}) []));
  print_endline (pf (MC.factor_at (parse {|"x"|}) [ "a" ]));
  List.iter
    (fun s -> Printf.printf "%b\n" (MC.valid_factor (parse s)))
    [ {|0.5|}; {|{"a":0.5,"b":{"c":2}}|}; {|{"a":"x"}|}; {|[]|}; {|{}|} ];
  print_endline (pcosts (MC.scale_mode_cost base_costs (parse {|0.5|})));
  print_endline (pcosts (MC.scale_mode_cost base_costs (parse {|{"text":{"input":{"price":0.333333333333}}}|})));
  print_endline (pcosts (MC.scale_mode_cost [] (parse {|0.5|})));

  case "promotions";
  let dated_cost =
    parse
      {|{"text":{"input":{"price":0.000004},"output":{"price":0.00002}},"multipliers":[{"when":{"date":{"lt":"2026-07-01"}},"factor":0.5},{"when":{"date":{"gte":"2026-08-01","lt":"2026-09-01"}},"factor":0.25},{"when":{"service_tier":{"equals":"priority"}},"factor":2}]}|}
  in
  let dated_base = MC.decode_cost (Some dated_cost) in
  let promo, dc =
    MC.base_promotion ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some dated_cost) dated_base
  in
  print_endline (ppromo promo);
  print_endline (match dc with None -> "none" | Some d -> pdc d);
  let promo2, dc2 =
    MC.base_promotion ~collect:true ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some dated_cost) dated_base
  in
  print_endline (ppromo promo2);
  print_endline (match dc2 with None -> "none" | Some d -> pdc d);
  let promo3, _ =
    MC.base_promotion ~collect:false ~today:"2026-08-15" ~provider_id:"p"
      ~model_id:"m" ~source_cost:(Some dated_cost) dated_base
  in
  print_endline (ppromo promo3);
  let promo4, dc4 =
    MC.base_promotion ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:None dated_base
  in
  print_endline (ppromo promo4 ^ " " ^ (match dc4 with None -> "none" | Some d -> pdc d));
  let cases =
    MC.with_promotions
      [
        { MC.date = Some { MC.lt = Some "2026-07-01"; lte = None; gt = None; gte = None };
          case_cost = MC.scale_mode_cost dated_base (parse {|0.5|});
          case_promotion = None };
        { MC.date = Some { MC.lt = None; lte = Some "2026-06-30"; gt = None; gte = None };
          case_cost = MC.scale_mode_cost dated_base (parse {|0.5|});
          case_promotion = None };
        { MC.date = None; case_cost = dated_base; case_promotion = None };
      ]
  in
  List.iter
    (fun (c : MC.date_case) -> print_endline (ppromo c.case_promotion))
    cases;
  print_endline
    (string_of_int
       (List.length
          (MC.multipliers_of_cost
             (Some
                (parse
                   {|{"multipliers":[{"when":{},"factor":0.5},{"when":{},"factor":"x"},{"factor":0.5},{"when":[],"factor":0.5}]}|})))));

  case "tier-mode";
  let tier_cost =
    parse
      {|{"text":{"input":{"price":1,"cache":{"read":0.1,"write":0.2},"overrides":[{"when":{"service_tier":{"equals":"priority"}},"price":2,"cache":{"read":0.3}},{"when":{"context":{"gt":100},"service_tier":{"equals":"priority"}},"price":3}]},"output":{"price":10,"overrides":[{"when":{"service_tier":{"equals":"priority"}},"price":20},{"when":{"context":{"gte":100},"service_tier":{"equals":"priority"}},"price":30}]}}}|}
  in
  let tier_base = MC.decode_cost (Some tier_cost) in
  print_endline (pcosts tier_base);
  List.iter
    (fun c -> print_endline (pcost (MC.tier_prices ~source_cost:(Some tier_cost) c "priority")))
    tier_base;
  List.iter
    (fun c -> print_endline (pcost (MC.tier_prices ~source_cost:(Some tier_cost) c "flex")))
    tier_base;
  print_endline (pcost (MC.tier_prices ~source_cost:None (List.hd tier_base) "priority"));
  let mode_costs, mode_promo, mode_dc =
    MC.mode_cost ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some tier_cost) ~base:tier_base ~name:"priority"
      ~service_tier:None ~mode_cost_json:None
  in
  print_endline (pcosts mode_costs);
  print_endline (ppromo mode_promo ^ " " ^ (match mode_dc with None -> "none" | Some d -> pdc d));
  let mode_costs2, _, _ =
    MC.mode_cost ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some tier_cost) ~base:tier_base ~name:"x"
      ~service_tier:(Some "priority") ~mode_cost_json:(Some (parse cost_json))
  in
  print_endline (pcosts mode_costs2);
  let dated_tier =
    parse
      {|{"text":{"input":{"price":1},"output":{"price":10}},"multipliers":[{"when":{"service_tier":{"equals":"priority"},"date":{"lt":"2026-07-01"}},"factor":0.5},{"when":{"service_tier":{"equals":"priority"}},"factor":2}]}|}
  in
  let dt_base = MC.decode_cost (Some dated_tier) in
  let mc1, mp1, mdc1 =
    MC.mode_cost ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some dated_tier) ~base:dt_base ~name:"priority"
      ~service_tier:None ~mode_cost_json:None
  in
  print_endline (pcosts mc1);
  print_endline (ppromo mp1 ^ " " ^ (match mdc1 with None -> "none" | Some d -> pdc d));
  let mc2, mp2, mdc2 =
    MC.mode_cost ~collect:true ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some dated_tier) ~base:dt_base ~name:"priority"
      ~service_tier:None ~mode_cost_json:None
  in
  print_endline (pcosts mc2);
  print_endline (ppromo mp2 ^ " " ^ (match mdc2 with None -> "none" | Some d -> pdc d));
  let mc3, _, _ =
    MC.mode_cost ~collect:false ~today ~provider_id:"p" ~model_id:"m"
      ~source_cost:(Some dated_tier) ~base:[] ~name:"priority"
      ~service_tier:None ~mode_cost_json:None
  in
  print_endline (pcosts mc3);

  case "bundled";
  List.iter
    (fun (p, m) -> print_endline (String.concat "," (MC.bundled_tool_updates p m)))
    [
      ("anthropic", "claude-opus-5");
      ("anthropic", "claude-other");
      ("openai", "gpt-6-sol");
      ("opencode", "kimi-k3");
      ("opencode", "gemini-4-neon");
      ("opencode", "claude-opus-5");
      ("other", "gpt-6-sol");
    ];

  case "decode";
  let catalog = MC.decode_catalog ~today (parse catalog_json) in
  print_endline (pcat catalog);
  let catalog_c, dcs = MC.decode_catalog_for_compile ~today (parse catalog_json) in
  print_endline (pcat catalog_c);
  print_endline (pdcs dcs);
  print_endline (pcat (MC.decode_catalog ~today (parse {|[]|})));
  print_endline (pcat (MC.decode_catalog ~today (parse {|{"x":{"id":"x"}}|})));
  (match MC.decode_source_model ~collect:false ~today ~provider_id:"p"
           (parse (source_model ~id:"solo" ~api:api_chat ()))
   with
   | None -> print_endline "none"
   | Some (route, model, dc) ->
       print_endline (pso route.package);
       print_endline (pso route.base_url);
       print_endline (pj (MC.model_to_json model));
       print_endline (match dc with None -> "none" | Some d -> pdc d));
  (match MC.decode_source_model ~collect:false ~today ~provider_id:"p"
           (parse {|{"id":"x","type":"bogus","name":"X","release_date":"2025-01-01","modalities":{"input":[],"output":[]},"capabilities":{"tools":{"supported":true},"reasoning":{}},"api":{}}|})
   with
   | None -> print_endline "none"
   | Some _ -> print_endline "some");
  (match MC.decode_route ~provider_id:"google-vertex" ~model_id:"m"
           ~type_:"chat" ~recommended:(Some "responses")
           (parse {|{"api":{"responses":{"sdk":{"aisdk":"@ai-sdk/google-vertex"}},"chat-completions":{"sdk":{"aisdk":"@ai-sdk/google"}}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package));
  (match MC.decode_route ~provider_id:"p" ~model_id:"m" ~type_:"realtime"
           ~recommended:None
           (parse {|{"api":{"live":{"base_url":"wss://x"},"other":{}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package ^ " " ^ pso r.base_url));
  (match MC.decode_route ~provider_id:"p" ~model_id:"m" ~type_:"speech"
           ~recommended:None
           (parse {|{"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode/ai/providers/openai/speech"}}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package));
  (match MC.decode_route ~provider_id:"p" ~model_id:"m" ~type_:"image"
           ~recommended:None
           (parse {|{"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode/ai/providers/openai/images"}}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package));
  (match MC.decode_route ~provider_id:"p" ~model_id:"m" ~type_:"chat"
           ~recommended:None
           (parse {|{"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode-ai/ai/providers/openai-compatible"}}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package));
  (match MC.decode_route ~provider_id:"p" ~model_id:"m" ~type_:"chat"
           ~recommended:None
           (parse {|{"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode/ai/providers/not-a-package"}}}}|})
   with
   | None -> print_endline "none"
   | Some r -> print_endline (pso r.package));
  Printf.printf "%b %b\n" (MC.is_v1_provider (parse {|{"npm":"x"}|}))
    (MC.is_v1_provider (parse {|{}|}));

  case "v1";
  let v1 =
    parse
      {|{"id":"v1p","name":"V1 Provider","env":["V1_KEY"],"npm":"@ai-sdk/openai","api":"https://v1.example.com","models":{"a":{"id":"a","name":"A","release_date":"2024-01-02","tool_call":false,"reasoning":true,"temperature":0.5,"family":"fam","status":"beta","limit":{"context":1000,"output":100},"cost":{"input":1,"output":2,"cache_read":0.1},"provider":{"npm":"@ai-sdk/anthropic","api":"https://a.example.com"},"modalities":{"input":["text","image"],"output":["text"]}},"b":{"id":"b","name":"B","release_date":"2024-01-03"},"c":{"name":"no id"}}}|}
  in
  (match MC.convert_v1_provider v1 with
   | None -> print_endline "none"
   | Some j -> print_endline (pj j));
  print_endline (pcat (MC.decode_catalog ~today (parse (Printf.sprintf {|{"v1p":%s}|} (pj v1)))));
  print_endline (pso (MC.convert_v1_provider (parse {|{"id":"x"}|}) |> Option.map pj));

  case "text";
  let text = "{\n// comment\n\"prov-a\": " ^ Printf.sprintf {|{"id":"prov-a","name":"Provider A","env":[],"models":{"m1":%s}}|} (source_model ~id:"m1" ~api:api_chat ()) ^ ",\n\"bad\": 3,\n}" in
  (match MC.decode_catalog_text_collect ~today ~collect:false text with
   | Ok (c, d, n) ->
       Printf.printf "%d\n" n;
       print_endline (pcat c);
       print_endline (pdcs d)
   | Error e -> print_endline ("error " ^ Json.error_to_string e));
  (match MC.decode_catalog_text_collect ~today ~collect:false {|[]|} with
   | Ok (c, _, n) -> Printf.printf "%d %s\n" n (pcat c)
   | Error e -> print_endline ("error " ^ Json.error_to_string e));
  (match MC.decode_catalog_text {|{"a": }|} with
   | Ok c -> print_endline (pcat c)
   | Error e -> print_endline ("error " ^ Json.error_to_string e));
  (match MC.decode_catalog_text "not json" with
   | Ok c -> print_endline (pcat c)
   | Error e -> print_endline ("error " ^ Json.error_to_string e));
  (match MC.decode_catalog_text {|{"a": {"id": "a", "name": "A", "env": [], "models": {}}}|} with
   | Ok c -> print_endline (pcat c)
   | Error e -> print_endline ("error " ^ Json.error_to_string e));
  Printf.printf "%b %b %b\n"
    (MC.scan_spans "{}" ~kind:`Object = Some [])
    (MC.scan_spans "[]" ~kind:`Array = Some [])
    (MC.scan_spans "{" ~kind:`Object = None);
  (match MC.scan_spans {|{"a":1,"b":[2,3]}|} ~kind:`Object with
   | Some spans ->
       print_endline
         (String.concat ","
            (List.map (fun (a, b) -> string_of_int a ^ "-" ^ string_of_int b) spans))
   | None -> print_endline "none");

  case "prepare";
  let prep_catalog =
    MC.decode_catalog ~today
      (parse
         (Printf.sprintf
            {|{"azure-cognitive-services":{"id":"azure-cognitive-services","name":"Az","env":[],"models":{"m1":%s}},"amazon-bedrock":{"id":"amazon-bedrock","name":"Bed","env":[],"models":{"m1":%s,"m2":%s}},"prov-a":{"id":"prov-a","name":"Provider A","env":[],"models":{"m1":%s,"m2":%s}}}|}
            (source_model ~id:"m1" ~api:api_chat ())
            (source_model ~id:"anthropic.claude-opus-5" ~api:api_chat ())
            (source_model ~id:"other" ~api:api_chat ())
            (source_model ~id:"dep" ~api:api_chat ~status:"deprecated" ())
            (source_model ~id:"m2" ~api:api_chat ())))
  in
  print_endline (pcat (MC.prepare prep_catalog));

  case "overlay";
  print_endline (pcosts (MC.overlay_cost (parse {|{"input":1,"output":2,"cache":{"read":0.1,"write":0.2},"tier":{"size":100}}|})));
  print_endline (pcosts (MC.overlay_cost (parse {|[{"input":1,"output":2},{"input":3},{"output":4}]|})));
  print_endline (pcosts (MC.overlay_cost (parse {|{"output":2}|})));
  let base_model = MC.find_model catalog "prov-a" "m1" in
  let overlay_cfg =
    parse
      {|{"modelID":"m1-renamed","name":"Renamed","family":"newfam","package":"@opencode/ai/providers/anthropic","settings":{"temperature":0.7,"apiKey":"secret"},"headers":{"X-Test":"1"},"body":{"extra":true},"realtime":{"voice":"alloy"},"releaseDate":"2025-06","cost":{"input":9,"output":8},"disabled":false,"limit":{"context":500000,"output":1000},"capabilities":{"tools":false,"input":["text"],"freeform":["lark","bogus"],"reasoning":{"supported":true,"effort":["low","high"]}},"compatibility":{"supportsEffortUpdates":false,"supportsAsyncTools":true,"supportsThinkingBlockBinding":true,"supportsSystemUpdates":false,"supportsPromptCacheKey":true},"variants":[{"id":"low","settings":{"reasoningEffort":"minimal"},"headers":{"X-V":"1"}},{"id":"custom","settings":{"x":1},"body":{"y":2}}]}|}
  in
  let overlaid =
    MC.overlay_model ~provider_package:"@opencode/ai/providers/openai-compatible"
      "prov-a" "m1" base_model overlay_cfg
  in
  print_endline (pj (MC.model_to_json overlaid));
  let custom =
    MC.overlay_model "prov-a" "custom-1" None
      (parse {|{"package":"@opencode/ai/providers/openai","name":"Custom"}|})
  in
  print_endline (pj (MC.model_to_json custom));
  let legacy =
    MC.overlay_model "prov-a" "m1" base_model
      (parse {|{"variants":{"v1":{"temperature":0.1},"v2":{"settings":{"a":1},"headers":{"H":"v"}},"low":{"settings":{"z":9}}}}|})
  in
  print_endline (pj (MC.model_to_json legacy));
  let repackaged =
    MC.overlay_model "prov-a" "m1" base_model
      (parse {|{"package":"@opencode/ai/providers/anthropic"}|})
  in
  print_endline (pj (MC.model_to_json repackaged));
  let same_package =
    MC.overlay_model "prov-a" "m1" base_model (parse {|{"name":"Same"}|})
  in
  print_endline (pj (MC.model_to_json same_package));
  print_endline (pjo (MC.remove_base_url (Some (parse {|{"baseURL":"x","a":1}|}))));
  print_endline (pjo (MC.remove_base_url (Some (parse {|{"baseURL":"x"}|}))));
  print_endline (pjo (MC.remove_base_url (Some (parse {|[]|}))));
  print_endline (pjo (MC.remove_base_url None));

  case "rewrite";
  let legacy_provider =
    { (MC.empty_provider "openai") with
      package = "@ai-sdk/openai";
      settings = Some (parse {|{"apiKey":"k","reasoningEffort":"high"}|});
      headers = Some [ ("X-A", "1") ] }
  in
  print_endline (pj (MC.provider_to_json (MC.rewrite_provider legacy_provider)));
  print_endline
    (pj
       (MC.provider_to_json
          (MC.rewrite_provider
             { (MC.empty_provider "p") with package = "@opencode/ai/providers/openai" })));
  print_endline (pj (MC.provider_to_json (MC.rewrite_provider (MC.empty_provider "p"))));
  let legacy_model =
    { (MC.empty_model "openai" "gpt-x") with
      package = Some "@ai-sdk/openai";
      settings = Some (parse {|{"reasoningEffort":"low"}|});
      variants =
        [ { MC.id = "low"; settings = Some (parse {|{"reasoningEffort":"low"}|}); headers = None; body = None } ] }
  in
  print_endline
    (pj
       (MC.model_to_json
          (MC.rewrite_model ~provider_package:"@ai-sdk/openai"
             ~provider_canonical:None legacy_model)));
  print_endline
    (pj
       (MC.model_to_json
          (MC.rewrite_model ~provider_package:"" ~provider_canonical:None
             (MC.empty_model "p" "m"))));
  print_endline
    (pj
       (MC.model_to_json
          (MC.rewrite_model ~provider_package:"@ai-sdk/anthropic"
             ~provider_canonical:(Some "anthropic")
             (MC.empty_model "anthropic" "claude-x"))));

  case "apply-config";
  let config =
    { Config.empty with
      model = Some { Model_ref.provider_id = "prov-a"; model_id = "m1"; variant = None };
      providers =
        Some
          [
            ( "prov-a",
              { Config.canonical = None;
                name = Some "Renamed A";
                env = Some [ "NEW_KEY" ];
                package = None;
                settings = Some (parse {|{"baseURL":"https://cfg.example.com","apiKey":"cfg-key"}|});
                headers = Some [ ("X-Cfg", "1") ];
                body = None;
                identity = Some "ident-1";
                discovery = None;
                models =
                  Some
                    [
                      ("m1", parse {|{"name":"Cfg M1","settings":{"temperature":0.2}}|});
                      ("new-model", parse {|{"name":"New Model","modelID":"m2"}|});
                    ];
                compatibility = Some (parse {|{"supportsEffortUpdates":true,"supportsThinkingBlockBinding":false}|}) } );
            ( "prov-a-copy",
              { Config.canonical = Some "prov-a";
                name = None;
                env = None;
                package = None;
                settings = None;
                headers = None;
                body = None;
                identity = None;
                discovery = None;
                models = None;
                compatibility = None } );
            ( "brand-new",
              { Config.canonical = None;
                name = Some "Brand New";
                env = None;
                package = Some "@ai-sdk/openai";
                settings = None;
                headers = None;
                body = None;
                identity = None;
                discovery = None;
                models = Some [ ("solo", parse {|{"name":"Solo"}|}) ];
                compatibility = None } );
          ] }
  in
  let applied, configured = MC.apply_config catalog config in
  print_endline (pcat applied);
  (match configured with
   | Some r -> print_endline (r.provider_id ^ "/" ^ r.model_id)
   | None -> print_endline "none");
  let applied2, _ = MC.apply_config applied config in
  print_endline (pcat applied2);

  case "availability";
  let env = getenv_of [ ("PROV_A_KEY", "secret"); ("EMPTY_KEY", "") ] in
  List.iter
    (fun (snap : MC.snapshot) ->
      Printf.printf "%s %b\n" snap.provider.id
        (MC.provider_available ~getenv:env ~connected_ids:[ "prov-b" ] snap))
    applied;
  print_endline (pcat (MC.available_catalog ~getenv:env ~connected_ids:[] catalog));
  let disabled_cat =
    List.map
      (fun (s : MC.snapshot) ->
        { s with provider = { s.provider with activation = MC.Disabled } })
      catalog
  in
  print_endline (pcat (MC.available_catalog ~getenv:env ~connected_ids:[ "prov-a"; "prov-b" ] disabled_cat));
  (match MC.find_model catalog "prov-a" "m1" with
   | Some m -> print_endline (m.id ^ " " ^ m.name)
   | None -> print_endline "none");
  print_endline (pmodels (MC.all_models catalog));
  let free_cat =
    MC.decode_catalog ~today
      (parse
         (Printf.sprintf
            {|{"opencode":{"id":"opencode","name":"OC","env":[],"models":{"big-pickle":%s,"muse-spark-1.3-contributor-free":%s,"zzz":%s}}}|}
            (source_model ~id:"big-pickle" ~api:api_chat ())
            (source_model ~id:"muse-spark-1.3-contributor-free" ~api:api_chat ())
            (source_model ~id:"zzz" ~api:api_chat ())))
  in
  print_endline (pmodels (MC.available_models free_cat));
  print_endline (pmodels (MC.prefer_free (MC.all_models free_cat)));
  print_endline (pmodels (MC.available_models catalog));
  print_endline (pmodels (MC.available_of_types catalog []));
  print_endline (pmodels (MC.available_of_types catalog [ "chat"; "image" ]));
  (match MC.find_model catalog "prov-a" "m1" with
   | Some m -> Printf.printf "%b\n" (MC.speed_offered catalog m)
   | None -> print_endline "none");
  let speed_cat =
    MC.decode_catalog ~today
      (parse
         (Printf.sprintf
            {|{"prov-a":{"id":"prov-a","name":"A","env":[],"models":{"base":%s,"fast":%s}}}|}
            (source_model ~id:"base" ~api:api_chat ())
            (source_model ~id:"fast" ~api:api_chat
               ~extra:{|,"experimental":{"speed":{"base":"base","id":"fast","faster":true}}|} ())))
  in
  print_endline (pmodels (MC.available_models speed_cat));
  let speed_cat2 =
    List.map
      (fun (s : MC.snapshot) ->
        { s with
          models =
            List.map
              (fun (m : MC.model_info) ->
                if m.id = "base" then { m with enabled = false } else m)
              s.models })
      speed_cat
  in
  print_endline (pmodels (MC.available_models speed_cat2));

  case "default-small-resolve";
  let dm configured recent =
    match MC.default_model catalog ~configured ~recent with
    | Some m -> m.provider_id ^ "/" ^ m.id
    | None -> "none"
  in
  print_endline (dm (Some { Model_ref.provider_id = "prov-b"; model_id = "m3"; variant = None }) None);
  print_endline (dm (Some { Model_ref.provider_id = "prov-b"; model_id = "nope"; variant = None }) (Some ("prov-a", "m2")));
  print_endline (dm None None);
  print_endline (dm None (Some ("prov-a", "m2")));
  (match MC.small_model catalog "prov-a" with
   | Some m -> print_endline m.id
   | None -> print_endline "none");
  let small_cat =
    MC.decode_catalog ~today
      (parse
         (Printf.sprintf
            {|{"prov-a":{"id":"prov-a","name":"A","env":[],"models":{"haiku":%s,"luna":%s}}}|}
            (source_model ~id:"haiku" ~api:api_chat ~status:"active" ())
            (source_model ~id:"luna" ~api:api_chat ~status:"active" ())))
  in
  let small_cat =
    List.map
      (fun (s : MC.snapshot) ->
        { s with
          models =
            List.map
              (fun (m : MC.model_info) ->
                { m with
                  family = Some (if m.id = "haiku" then "claude-haiku" else "gpt-luna") })
              s.models })
      small_cat
  in
  (match MC.small_model small_cat "prov-a" with
   | Some m -> print_endline m.id
   | None -> print_endline "none");
  List.iter
    (fun input ->
      match MC.resolve_ref catalog input with
      | Ok r ->
          print_endline
            ("ok " ^ r.provider_id ^ "/" ^ r.model_id ^ " "
            ^ pso r.variant)
      | Error e -> print_endline ("error " ^ e))
    [
      "prov-a/m1";
      "prov-a/m1#low";
      "prov-a/m1#nope";
      "prov-a/nope";
      "bad ref";
      "prov-a/m1#";
      "/m1";
    ];
  let image_cat =
    MC.decode_catalog ~today
      (parse
         {|{"prov-a":{"id":"prov-a","name":"A","env":[],"models":{"img":{"id":"img","type":"image","name":"Img","release_date":"2025-01-01","modalities":{"input":["text"],"output":["image"]},"capabilities":{"tools":{"supported":false},"reasoning":{}},"api":{"chat-completions":{"sdk":{"opencodeai":"@opencode/ai/providers/openai/images"}}}}}}}|})
  in
  (match MC.resolve_ref image_cat "prov-a/img" with
   | Ok _ -> print_endline "ok"
   | Error e -> print_endline ("error " ^ e));
  let novariant_cat =
    MC.decode_catalog ~today
      (parse
         (Printf.sprintf
            {|{"prov-a":{"id":"prov-a","name":"A","env":[],"models":{"plain":%s}}}|}
            (source_model ~id:"plain"
               ~api:{|{"chat-completions":{"sdk":{"aisdk":"@ai-sdk/unknown-pkg"}}}|} ())))
  in
  (match MC.resolve_ref novariant_cat "prov-a/plain#low" with
   | Ok _ -> print_endline "ok"
   | Error e -> print_endline ("error " ^ e));

  case "settings-timeouts";
  let settings =
    Some (parse {|{"timeout":5000,"headerTimeout":false,"chunkTimeout":0,"compaction":{},"cache":{},"encoding":"x","tls":{},"apiKey":"k","transport":"ws"}|})
  in
  print_endline (pjo (MC.native_settings settings));
  print_endline (pjo (MC.model_settings settings));
  print_endline (pjo (MC.native_settings (Some (parse {|[]|}))));
  print_endline (pjo (MC.omit_settings [ "a" ] (Some (parse {|{"a":1,"b":2}|}))));
  let pt s fam =
    let t, h, c = MC.provider_timeouts s fam in
    pio t ^ "," ^ pio h ^ "," ^ pio c
  in
  print_endline (pt settings None);
  print_endline (pt settings (Some "gemini-2"));
  print_endline (pt settings (Some "deepseek-v3"));
  print_endline (pt None None);
  print_endline (pt (Some (parse {|{"timeout":-5,"headerTimeout":"x","chunkTimeout":1500.9}|})) None);
  print_endline (pt (Some (parse {|{"timeout":0.5}|})) (Some "gpt"));
  (match MC.timeout_value settings "headerTimeout" with
   | Some None -> print_endline "disabled"
   | Some (Some n) -> Printf.printf "some %d\n" n
   | None -> print_endline "drop");

  case "json-roundtrip";
  let model = MC.find_model applied "prov-a" "m1" in
  (match model with
   | Some m ->
       print_endline (pj (MC.model_to_json m));
       (match MC.model_of_json (MC.model_to_json m) with
        | Some m2 -> print_endline (pj (MC.model_to_json m2))
        | None -> print_endline "none")
   | None -> print_endline "none");
  print_endline (pj (MC.catalog_to_json (MC.catalog_of_json (MC.catalog_to_json applied))));
  print_endline (pj (MC.cost_to_json (List.hd base_costs)));
  (match MC.cost_of_json (MC.cost_to_json (List.hd base_costs)) with
   | Some c -> print_endline (pcost c)
   | None -> print_endline "none");
  print_endline (pso (MC.cost_of_json (parse {|{"input":1}|}) |> Option.map pcost));
  let variant_json = parse {|{"id":"v","settings":{"a":1},"headers":{"H":"x"},"body":{"b":2}}|} in
  (match MC.variant_of_json variant_json with
   | Some v -> print_endline (pj (MC.variant_to_json v))
   | None -> print_endline "none");
  print_endline (pso (MC.variant_of_json (parse {|{}|}) |> Option.map MC.variant_to_json |> Option.map pj));
  (match MC.provider_of_json (parse {|{"id":"p","name":"P","activation":"bogus","integrationID":"int-1","identity":"idn"}|}) with
   | Some p -> print_endline (pj (MC.provider_to_json p))
   | None -> print_endline "none");
  print_endline (pso (MC.snapshot_of_json (parse {|{"info":{"id":"p","name":"P"},"models":[],"environment":["E"]}|}) |> Option.map MC.snapshot_to_json |> Option.map pj));
  print_endline (pso (MC.snapshot_of_json (parse {|{"info":{"id":"p"}}|}) |> Option.map MC.snapshot_to_json |> Option.map pj));
  print_endline (pj (MC.catalog_to_json (MC.catalog_of_json (parse {|{}|}))));
  List.iter
    (fun s -> print_endline (MC.activation_to_string (MC.activation_of_string s)))
    [ "enabled"; "disabled"; "auto"; "bogus" ];
  (match (MC.find_model applied "prov-a" "m1", List.find_opt (fun (s : MC.snapshot) -> s.provider.id = "prov-a") applied) with
   | Some m, Some snap ->
       print_endline (pj (MC.snapshot_model_json snap.provider m));
       print_endline (pj (MC.model_to_json (MC.snapshot_model snap.provider m)))
   | _ -> print_endline "none");

  case "discovery";
  let snap_a = List.hd catalog in
  let snap_a2 =
    { snap_a with
      models =
        List.map
          (fun (m : MC.model_info) ->
            { m with capabilities = { m.capabilities with tools_async = Some false } })
          snap_a.models }
  in
  Printf.printf "%b %b %b\n" (MC.snapshot_changed snap_a snap_a)
    (MC.snapshot_changed snap_a snap_a2)
    (MC.snapshot_changed snap_a
       { snap_a with provider = { snap_a.provider with name = "Changed" } });
  Printf.printf "%b %b %b\n"
    (MC.discovery_changed catalog catalog)
    (MC.discovery_changed [ snap_a2 ] [ snap_a ])
    (MC.discovery_changed (List.rev catalog) catalog);
  print_endline (pcat (MC.discovery_overlay ~base:catalog applied));
  print_endline (pcat (MC.discovery_overlay ~base:catalog catalog));
  let overlay = MC.discovery_overlay ~base:catalog applied in
  print_endline (pcat (MC.apply_discovery_overlay catalog overlay));
  print_endline
    (pcat
       (MC.merge_discovery_overlay ~previous:overlay ~failed:[ "prov-a" ]
          (MC.discovery_overlay ~base:applied catalog)));
  print_endline
    (pcat
       (MC.merge_discovery_overlay ~previous:overlay ~failed:[ "prov-a"; "ghost" ] []));

  case "date-costs-apply";
  let dated_catalog_json =
    Printf.sprintf
      {|{"prov-a":{"id":"prov-a","name":"Provider A","env":[],"models":{"m1":%s}}}|}
      (source_model ~id:"m1" ~api:api_chat ())
  in
  let dated_catalog_json =
    (* swap in a dated-multiplier cost for m1 *)
    let j = parse dated_catalog_json in
    match j with
    | Json.Object providers ->
        Json.to_string
          (Json.Object
             (List.map
                (fun (pid, pv) ->
                  ( pid,
                    match pv with
                    | Json.Object pf ->
                        Json.Object
                          (List.map
                             (fun (k, v) ->
                               if k = "models" then
                                 ( k,
                                   match v with
                                   | Json.Object models ->
                                       Json.Object
                                         (List.map
                                            (fun (mid, mv) ->
                                              ( mid,
                                                match mv with
                                                | Json.Object mf ->
                                                    Json.Object
                                                      (List.map
                                                         (fun (mk, mvv) ->
                                                           if mk = "cost" then
                                                             ( mk,
                                                               parse
                                                                 {|{"text":{"input":{"price":0.000004},"output":{"price":0.00002}},"multipliers":[{"when":{"date":{"lt":"2026-07-01"}},"factor":0.5}]}|} )
                                                           else (mk, mvv))
                                                         mf)
                                                | other -> other ))
                                            models)
                                   | other -> other )
                               else (k, v))
                             pf)
                    | other -> other ))
                providers))
    | _ -> dated_catalog_json
  in
  let dated_catalog = MC.decode_catalog ~today (parse dated_catalog_json) in
  print_endline (pcat dated_catalog);
  let dated_catalog_c, compile_dcs =
    MC.decode_catalog_for_compile ~today (parse dated_catalog_json)
  in
  print_endline (pcat dated_catalog_c);
  print_endline (pdcs compile_dcs);
  print_endline (pcat (MC.apply_date_costs ~today dated_catalog_c compile_dcs));
  print_endline (pcat (MC.apply_date_costs ~today:"2027-01-01" dated_catalog_c compile_dcs));
  print_endline (pcat (MC.apply_date_costs ~today catalog []));
  print_endline (pcat (MC.view catalog));
  print_endline (pcat (MC.view ~promotions:true catalog));
  print_endline (pj (MC.promotion_to_json (0.5, "2026-07-01")));
  (match MC.promotion_of_json (parse {|{"factor":0.25,"until":"2026-08-01"}|}) with
   | Some p -> print_endline (ppromo (Some p))
   | None -> print_endline "none");
  print_endline (pso (MC.promotion_of_json (parse {|{"factor":0.25}|}) |> Option.map (fun p -> ppromo (Some p))));
  let case_json = MC.date_case_to_json (List.hd (List.hd compile_dcs).cases) in
  print_endline (pj case_json);
  (match MC.date_case_of_json case_json with
   | Some c -> print_endline (pj (MC.date_case_to_json c))
   | None -> print_endline "none");
  print_endline (pso (MC.date_case_of_json (parse {|{"cost":[{"input":1}]}|}) |> Option.map MC.date_case_to_json |> Option.map pj));
  print_endline (pso (MC.date_case_of_json (parse {|{"cost":[],"date":{"lt":3}}|}) |> Option.map MC.date_case_to_json |> Option.map pj));
  print_endline (pj (MC.date_costs_to_json compile_dcs));
  (match MC.date_costs_of_json (MC.date_costs_to_json compile_dcs) with
   | Some ds -> print_endline (pdcs ds)
   | None -> print_endline "none");
  print_endline (pso (MC.date_costs_of_json (parse {|[{"providerID":"p"}]|}) |> Option.map pdcs));
  print_endline (pso (MC.date_costs_of_json (parse {|{}|}) |> Option.map pdcs));
  let compiled = { MC.base = "aGVsbG8="; date_costs = compile_dcs } in
  print_endline (pj (MC.compiled_snapshot_to_json compiled));
  (match MC.compiled_snapshot_of_json (MC.compiled_snapshot_to_json compiled) with
   | Some c -> print_endline (c.base ^ " " ^ pdcs c.date_costs)
   | None -> print_endline "none");
  print_endline (pso (MC.compiled_snapshot_of_json (parse {|{"base":"x"}|}) |> Option.map (fun (c : MC.compiled_snapshot) -> c.base)));

  case "cache";
  let meta = { MC.updated_at = 1000.; digest = Some "d1"; etag = Some "e1"; version = Some "v1" } in
  print_endline (pj (MC.cache_meta_to_json meta));
  (match MC.cache_meta_of_json (MC.cache_meta_to_json meta) with
   | Some m -> print_endline (pj (MC.cache_meta_to_json m))
   | None -> print_endline "none");
  print_endline (pso (MC.cache_meta_of_json (parse {|{}|}) |> Option.map MC.cache_meta_to_json |> Option.map pj));
  let entry =
    MC.make_cache_entry ~date_costs:compile_dcs ~updated_at:1000.
      ~version:"v1" ~digest:(Some "d1") ~etag:None dated_catalog_c
  in
  print_endline (pj (MC.cache_entry_to_json entry));
  (match MC.cache_entry_of_json (MC.cache_entry_to_json entry) with
   | Some e -> print_endline (pj (MC.cache_entry_to_json e))
   | None -> print_endline "none");
  print_endline (pso (MC.cache_entry_of_json (parse {|{"updatedAt":1,"version":"v","base":"[]","dateCosts":{}}|}) |> Option.map MC.cache_entry_to_json |> Option.map pj));
  (match MC.catalog_of_cache_entry ~today entry with
   | Some c -> print_endline (pcat c)
   | None -> print_endline "none");
  (match MC.catalog_of_cache_entry ~today { entry with base = "not json" } with
   | Some c -> print_endline (pcat c)
   | None -> print_endline "none");
  (match MC.catalog_of_cache_entry ~today { entry with date_costs = parse {|[{"bad":1}]|} } with
   | Some c -> print_endline (pcat c)
   | None -> print_endline "none");
  Printf.printf "%b %b %b %b\n" (MC.cache_usable ~app_version:"v1" entry)
    (MC.cache_usable ~app_version:"v2" entry)
    (MC.cache_fresh ~now_ms:1000. meta)
    (MC.cache_fresh ~now_ms:301000. meta);
  let tmp = Filename.temp_file "mc-cache" ".json" in
  MC.write_cache_file tmp entry;
  (match MC.read_cache_file tmp with
   | Some e -> print_endline (pj (MC.cache_entry_to_json e))
   | None -> print_endline "none");
  Sys.remove tmp;
  (match MC.read_cache_file "/nonexistent/mc-cache.json" with
   | Some _ -> print_endline "some"
   | None -> print_endline "none");

  case "catalog-text";
  let array_text = Json.to_string (MC.catalog_to_json applied) in
  (match MC.catalog_of_json_text array_text with
   | Some c -> print_endline (pcat c)
   | None -> print_endline "none");
  List.iter
    (fun t ->
      match MC.catalog_of_json_text t with
      | Some c -> print_endline (pcat c)
      | None -> print_endline "none")
    [
      {|[]|};
      {|{}|};
      {|[{"info":{"id":"p"},"models":[]}]|};
      {|[{"info":{},"models":[]}]|};
      {|[{"info":{"id":"p"}}]|};
      {|[{"info":{"id":"p","name":"P"},"models":[]},{"bad":1}]|};
      {|[{"info":{"id":"p","name":"P"},"models":[]},]|};
    ];
  print_endline "done"
