(* ai_core differential oracle: mirrors ai_core_harness.sla
   case for case against the real lib/ai_core.ml. *)

open Ai_core

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 92 then Buffer.add_string buf "\\\\"
      else if b = 10 then Buffer.add_string buf "\\n"
      else if b = 13 then Buffer.add_string buf "\\r"
      else if b = 9 then Buffer.add_string buf "\\t"
      else if b < 32 || b > 126 then
        Buffer.add_string buf (Printf.sprintf "\\x%02x" b)
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let case id = print_endline ("case " ^ id)
let line s = print_endline s
let bool_s b = if b then "true" else "false"
let opt_str = function None -> "-" | Some s -> "+" ^ esc s
let opt_bool = function
  | None -> "-"
  | Some b -> if b then "+true" else "+false"
let optf = function None -> "-" | Some f -> "+" ^ string_of_float f
let json_s j = Json.to_string j
let msg_s j = Turn.json_text j
let native_s = function
  | None -> "-"
  | Some fields -> "+" ^ msg_s (Message.Object fields)
let usage_s (u : Turn.usage) =
  Printf.sprintf
    "ctx=%s in=%s out=%s nc=%s cr=%s cw=%s rs=%s tot=%s cost=%s src=%s"
    (optf u.Turn.contextTokens) (optf u.Turn.inputTokens)
    (optf u.Turn.outputTokens) (optf u.Turn.nonCachedInputTokens)
    (optf u.Turn.cacheReadInputTokens) (optf u.Turn.cacheWriteInputTokens)
    (optf u.Turn.reasoningTokens) (optf u.Turn.totalTokens)
    (optf u.Turn.cost_usd) (opt_str u.Turn.cost_source)
let opt_usage_s = function None -> "-" | Some u -> "+" ^ usage_s u
let finish_s (f : Turn.finish_details) =
  Turn.finish_reason_to_string f.Turn.reason ^ "/" ^ opt_str f.Turn.detail
  ^ "/" ^ opt_str f.Turn.raw
let repr_s = function
  | Turn.Encrypted s -> "enc:" ^ esc s
  | Turn.Summary None -> "sum:-"
  | Turn.Summary (Some s) -> "sum:+" ^ esc s
let metadata_s = function
  | None -> "-"
  | Some fields -> "+" ^ msg_s (Message.Object fields)

let event_s = function
  | Turn.Step_start { index } -> "step-start:" ^ string_of_int index
  | Turn.Text_start { id; native } -> "text-start:" ^ id ^ ":" ^ native_s native
  | Turn.Text_delta { id; text; native } ->
      "text-delta:" ^ id ^ ":" ^ esc text ^ ":" ^ native_s native
  | Turn.Text_end { id; text; native } ->
      "text-end:" ^ id ^ ":" ^ opt_str text ^ ":" ^ native_s native
  | Turn.Reasoning_start { id; native } ->
      "reasoning-start:" ^ id ^ ":" ^ native_s native
  | Turn.Reasoning_delta { id; text; native } ->
      "reasoning-delta:" ^ id ^ ":" ^ esc text ^ ":" ^ native_s native
  | Turn.Reasoning_end { id; text; native } ->
      "reasoning-end:" ^ id ^ ":" ^ opt_str text ^ ":" ^ native_s native
  | Turn.Tool_input_start { id; name; namespace; providerExecuted; native } ->
      "tool-input-start:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ opt_bool providerExecuted ^ ":" ^ native_s native
  | Turn.Tool_input_delta { id; name; namespace; text } ->
      "tool-input-delta:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ esc text
  | Turn.Tool_input_end { id; name; namespace; native } ->
      "tool-input-end:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ native_s native
  | Turn.Tool_input_error { id; name; namespace; raw } ->
      "tool-input-error:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ esc raw
  | Turn.Tool_call { id; name; namespace; input; providerExecuted; native } ->
      "tool-call:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ msg_s input ^ ":" ^ opt_bool providerExecuted ^ ":" ^ native_s native
  | Turn.Tool_result
      { id; name; namespace; result; providerExecuted; native; metadata } ->
      "tool-result:" ^ id ^ ":" ^ name ^ ":" ^ opt_str namespace ^ ":"
      ^ msg_s result ^ ":" ^ opt_bool providerExecuted ^ ":"
      ^ native_s native ^ ":" ^ metadata_s metadata
  | Turn.Tool_progress { id; metadata } ->
      "tool-progress:" ^ id ^ ":" ^ msg_s (Message.Object metadata)
  | Turn.Step_finish { index; finish; usage; native } ->
      "step-finish:" ^ string_of_int index ^ ":" ^ finish_s finish ^ ":"
      ^ opt_usage_s usage ^ ":" ^ native_s native
  | Turn.Finish { finish; usage; native } ->
      "finish:" ^ finish_s finish ^ ":" ^ opt_usage_s usage ^ ":"
      ^ native_s native
  | Turn.Compaction { provider; id; representation } ->
      "compaction:" ^ provider ^ ":" ^ opt_str id ^ ":" ^ repr_s representation
  | Turn.Raw j -> "raw:" ^ msg_s j

let j s = match Json.parse s with Ok v -> v | Error _ -> Json.Null

let bytes_of_list xs =
  let buf = Buffer.create (List.length xs) in
  List.iter (fun b -> Buffer.add_char buf (Char.chr b)) xs;
  Buffer.contents buf

(* --- usage helpers + float formatting --- *)

let () =
  case "usage";
  let sub total part = line (optf (subtract_tokens total part)) in
  sub None (Some 5.);
  sub (Some 10.) None;
  sub (Some 10.) (Some 3.);
  sub (Some 10.) (Some 20.);
  sub (Some 0.) (Some 0.);
  let sum vs = line (optf (sum_tokens vs)) in
  sum [];
  sum [ None ];
  sum [ Some 1.5; None; Some 2.25 ];
  sum [ Some (-1.); Some 1. ];
  let vis out rsn =
    line
      (string_of_float
         (visible_output_tokens
            { Turn.empty_usage with
              outputTokens = out; reasoningTokens = rsn }))
  in
  vis (Some 10.) (Some 3.);
  vis None (Some 3.);
  vis (Some 2.) (Some 5.);
  vis None None;
  case "float-fmt";
  List.iter
    (fun f -> line (string_of_float f))
    [ 0.1; 1e20; 123456789.123; -0.; 1e-5; 100.; 1.5; 2.5e-10; 1234567.891;
      0.30000000000000004; 1e15; 1e16; 5e-324; 1.7976931348623157e308 ];
  List.iter
    (fun s -> line (optf (float_of_string_opt s)))
    [ "1.5"; "0x1.8p1"; "inf"; "-Infinity"; "nan"; "1_000.5"; "abc"; " 2.5 ";
      "1e999"; "0x1p-1075"; "5e-324"; "+3."; ".5"; "0x1p10"; "1e"; ""; "1_";
      "_1"; "0x"; "infinity"; "INFINITY"; "-0"; "2.5e-1"; "0b101"; "1.5e310";
      "0x1.fffffffffffffp1023"; "0x1p-1074"; "123456789012345678901234567890" ]

(* --- ToolResultValue --- *)

let () =
  case "trv";
  line (json_s (tool_result_value (Json.String "hello")));
  line (json_s (tool_result_value (j "42")));
  line (json_s (tool_result_value ~result_type:"error" (Json.String "x")));
  line (json_s (tool_result_value ~result_type:"content" (j "[1]")));
  line (json_s (tool_result_value (j "{\"a\":1}")));
  let is s = line (bool_s (is_tool_result_value (j s))) in
  is "{\"type\":\"json\",\"value\":42}";
  is "{\"type\":\"json\"}";
  is "{\"type\":\"text\",\"value\":\"x\"}";
  is "{\"type\":\"text\",\"value\":42}";
  is "{\"type\":\"error\",\"value\":\"x\"}";
  is "{\"type\":\"content\",\"value\":[{\"type\":\"text\",\"text\":\"a\"},{\"type\":\"file\",\"uri\":\"u\",\"mime\":\"m\"}]}";
  is "{\"type\":\"content\",\"value\":[{\"type\":\"text\"}]}";
  is "{\"type\":\"content\",\"value\":[{\"type\":\"file\",\"uri\":\"u\"}]}";
  is "{\"type\":\"content\",\"value\":[{\"type\":\"other\"}]}";
  is "{\"type\":\"content\",\"value\":[42]}";
  is "{\"type\":\"content\",\"value\":[]}";
  is "{\"type\":\"unknown\",\"value\":\"x\"}";
  is "{\"value\":\"x\"}";
  is "{\"type\":42,\"value\":\"x\"}";
  is "[1]";
  is "\"x\""

(* --- sanitize --- *)

let () =
  case "sanitize-str";
  let san xs = line (esc (sanitize_surrogates (bytes_of_list xs))) in
  san [ 104; 105 ];
  san [ 0xED; 0xA0; 0xBD; 0xED; 0xB8; 0x80 ];
  san [ 0xED; 0xA0; 0xBD ];
  san [ 0xED; 0xB8; 0x80 ];
  san [ 0xED ];
  san [ 0xED; 0xA0 ];
  san [ 97; 0xED; 0xA0; 0xBD; 0xED; 0xB8; 0x80; 98 ];
  san [ 0xC3; 0xA9 ];
  san [ 0xC0; 0xAF ];
  san [ 0xED; 0xA0; 0xBD; 97 ];
  san [ 0xED; 0xAF; 0xBF; 0xED; 0xBF; 0xBF ];
  san [ 0xED; 0xB0; 0x80; 0xED; 0xB0; 0x80 ];
  san [ 0xF0; 0x9F; 0x98; 0x80 ];
  san [];
  san [ 0xED; 0x9F; 0xBF ];
  san [ 0xEE; 0x80; 0x80 ];
  case "sanitize-json";
  let sj s =
    let v = j s in
    let out = sanitize_json v in
    line (json_s out ^ " changed=" ^ bool_s (not (out == v)))
  in
  sj "{\"a\":1}";
  sj "\"\\ud83d\\ude00\"";
  sj "\"\\ud83d\"";
  sj "[\"ok\",\"\\ude00\",{\"k\":\"\\ud83d\"}]";
  sj "{\"\\ud83d\":1}";
  sj "42";
  sj "null";
  sj "[1,{\"x\":[true,null]}]";
  sj "\"plain\""

(* --- repair_json --- *)

let () =
  case "repair";
  let rep s = line (esc (repair_json s)) in
  rep "{\"a\":1}";
  rep "\"a\tb\"";
  rep "\"a\\xb\"";
  rep "\"\\u00e9\"";
  rep "\"\\u12zz\"";
  rep "\"abc\\";
  rep "\"a\\\"b\"";
  rep "\"\\u12\"";
  rep "\"\\u\"";
  rep "plain\\ntext";
  rep "\"\\q\\w\"";
  rep "\"\001\031\"";
  rep "\"\\u0041\\ud83d\"";
  rep "\"\\\\\""

(* --- parse_partial --- *)

let pp_result f =
  try "ok " ^ json_s (f ()) with
  | Partial_json m -> "partial " ^ esc m
  | Malformed_json m -> "malformed " ^ esc m
  | Failure m -> "failure " ^ esc m
  | Invalid_argument m -> "invalid " ^ esc m

let () =
  case "parse-partial";
  let pp s = line (pp_result (fun () -> parse_partial s)) in
  pp "{\"a\":1}";
  pp "[1,2]";
  pp "\"str\"";
  pp "42";
  pp "true";
  pp "null";
  pp "{\"a\":1";
  pp "{\"a\":";
  pp "{\"a\"";
  pp "[1,2";
  pp "[1,";
  pp "\"abc";
  pp "\"ab\\";
  pp "tru";
  pp "fals";
  pp "nul";
  pp "Infinit";
  pp "-Infinit";
  pp "Na";
  pp "1e";
  pp "1e+";
  pp "12.";
  pp "-";
  pp "{";
  pp "[";
  pp "";
  pp "   ";
  pp "{\"a\":1}x";
  pp "[1]x";
  pp "{\"a\":1 \"b\":2}";
  pp "{a:1}";
  pp "'single'";
  pp "{\"a\":01}";
  pp "{\"a\":1,}";
  pp "{\"a\":1/*c*/}";
  pp "{\"a\":1//x\n}";
  pp "[1,2,]";
  pp "NaN";
  pp "Infinity";
  pp "-Infinity";
  pp "{\"a\":[1,{\"b\":\"x\"}]}";
  pp "{\"a\" : }";
  pp "{\"a\":1,,\"b\":2}";
  pp "[,1]";
  pp "{\"a\":tru}";
  pp "{\"a\":nul}";
  pp "  {\"a\":1}  ";
  pp "\"a\\u00e9\"";
  pp "\"a\\u00\"";
  pp "12e3.4";
  pp "0x10";
  pp "+1";
  pp ".5";
  pp "{\"a\":1,\"b\"}";
  pp "[{\"x\":1},{\"y\":2}";
  case "parse-partial-allow";
  let ppa allow s = line (pp_result (fun () -> parse_partial ~allow s)) in
  ppa 0 "{";
  ppa 0 "\"abc\"";
  ppa 0 "12";
  ppa 0 "true";
  ppa 0 "tru";
  ppa 0 "null";
  ppa 0 "nul";
  ppa Allow.str "\"abc";
  ppa Allow.str "12";
  ppa Allow.num "12";
  ppa Allow.num "\"abc";
  ppa Allow.obj "{";
  ppa Allow.arr "[1";
  ppa Allow.bool "tru";
  ppa Allow.null "nul";
  ppa Allow.nan "Na";
  ppa Allow.infinity "Infinit";
  ppa Allow.neg_infinity "-Infinit";
  ppa Allow.neg_infinity "-";
  ppa Allow.all "-Inf";
  ppa (Allow.all land lnot Allow.obj) "{\"a\":1";
  ppa (Allow.all land lnot Allow.str) "\"abc";
  ppa Allow.atom "{\"a\":1}";
  ppa Allow.collection "42"

(* --- cost --- *)

let fact_s = function
  | Fact_string s -> "s:" ^ esc s
  | Fact_number n -> "n:" ^ string_of_float n
  | Fact_bool b -> "b:" ^ bool_s b

let facts_s facts =
  String.concat ";" (List.map (fun (k, f) -> k ^ "=" ^ fact_s f) facts)

let () =
  case "cost-merge";
  let mg a b = line (json_s (merge_json (j a) (j b))) in
  mg "{\"a\":1,\"b\":{\"x\":1,\"y\":2}}" "{\"b\":{\"y\":3,\"z\":4},\"c\":5}";
  mg "{\"when\":{\"a\":1},\"v\":1}" "{\"when\":{\"b\":2},\"v\":2}";
  mg "{\"a\":{\"x\":1}}" "{\"a\":5}";
  mg "{\"a\":5}" "{\"a\":{\"x\":1}}";
  mg "42" "{\"a\":1}";
  mg "{\"a\":1}" "42";
  mg "{}" "{\"b\":1,\"a\":2}";
  mg "{\"a\":1,\"b\":2}" "{\"b\":3,\"c\":4,\"a\":5}";
  mg "{\"a\":{\"when\":1}}" "{\"a\":{\"when\":2,\"z\":3}}";
  mg "null" "null";
  case "cost-matches";
  let facts =
    [ ("n", Fact_number 10.); ("s", Fact_string "fast"); ("b", Fact_bool true);
      ("z", Fact_number 0.) ]
  in
  let cm w = line (match cost_matches (j w) facts with
    | None -> "-"
    | Some b -> "+" ^ bool_s b)
  in
  cm "{}";
  cm "{\"n\":{\"equals\":10}}";
  cm "{\"n\":{\"equals\":11}}";
  cm "{\"n\":{\"equals\":\"10\"}}";
  cm "{\"s\":{\"equals\":\"fast\"}}";
  cm "{\"b\":{\"equals\":true}}";
  cm "{\"missing\":{\"equals\":1}}";
  cm "{\"n\":{\"gt\":5}}";
  cm "{\"n\":{\"gt\":10}}";
  cm "{\"n\":{\"gte\":10}}";
  cm "{\"n\":{\"lt\":20}}";
  cm "{\"n\":{\"lte\":10}}";
  cm "{\"n\":{\"gt\":\"x\"}}";
  cm "{\"s\":{\"gt\":\"aaa\"}}";
  cm "{\"s\":{\"lt\":\"aaa\"}}";
  cm "{\"n\":{\"in\":[1,10,20]}}";
  cm "{\"n\":{\"in\":[1,2]}}";
  cm "{\"n\":{\"in\":10}}";
  cm "{\"n\":{\"unknown\":1}}";
  cm "{\"n\":5}";
  cm "{\"all\":[{\"n\":{\"gt\":5}},{\"s\":{\"equals\":\"fast\"}}]}";
  cm "{\"all\":[{\"n\":{\"gt\":5}},{\"missing\":{}}]}";
  cm "{\"all\":[]}";
  cm "{\"any\":[{\"n\":{\"gt\":50}},{\"s\":{\"equals\":\"fast\"}}]}";
  cm "{\"any\":[{\"n\":{\"gt\":50}},{\"s\":{\"equals\":\"slow\"}}]}";
  cm "{\"any\":[]}";
  cm "{\"any\":[{\"missing\":{}}]}";
  cm "{\"not\":{\"n\":{\"gt\":50}}}";
  cm "{\"not\":{\"n\":{\"gt\":5}}}";
  cm "{\"not\":{\"missing\":{}}}";
  cm "{\"n\":{\"gt\":5},\"s\":{\"equals\":\"fast\"}}";
  cm "{\"n\":{\"gt\":50},\"s\":{\"equals\":\"fast\"}}";
  cm "42";
  cm "\"x\"";
  cm "{\"z\":{\"equals\":0}}";
  cm "{\"n\":{\"equals\":10,\"gt\":50}}";
  case "cost-override";
  let co p = line (json_s (cost_override (j p) facts)) in
  co "{\"price\":1}";
  co "{\"price\":1,\"overrides\":[{\"when\":{\"n\":{\"gt\":5}},\"price\":2}]}";
  co "{\"price\":1,\"overrides\":[{\"when\":{\"n\":{\"gt\":50}},\"price\":2}]}";
  co "{\"price\":1,\"overrides\":[{\"when\":{\"n\":{\"gt\":5}},\"price\":2},{\"when\":{\"s\":{\"equals\":\"fast\"}},\"price\":3,\"extra\":9}]}";
  co "{\"price\":1,\"overrides\":[{\"price\":2}]}";
  co "{\"price\":1,\"overrides\":42}";
  co "42";
  case "cost-factor";
  let cf f path =
    line (string_of_float (cost_factor_at (j f) path))
  in
  cf "2" [];
  cf "2" [ "a" ];
  cf "{\"a\":3}" [ "a" ];
  cf "{\"a\":{\"b\":4}}" [ "a"; "b" ];
  cf "{\"a\":{\"b\":4}}" [ "a" ];
  cf "{\"a\":5}" [ "a"; "b" ];
  cf "{\"a\":{}}" [ "a" ];
  cf "{\"a\":\"x\"}" [ "a" ];
  cf "{}" [ "a" ];
  cf "null" [ "a" ];
  cf "{\"a\":{\"x\":7,\"y\":8}}" [ "a" ];
  cf "\"3\"" [];
  cf "{\"a\":null}" [ "a" ]

let () =
  case "cost-estimate";
  let est cost usage facts =
    line (string_of_float (estimate_cost (j cost) usage facts))
  in
  let u1 =
    { empty_cost_usage with
      input_tokens = Some 1000000.; output_tokens = Some 500000. }
  in
  est "{\"text\":{\"input\":{\"price\":3},\"output\":{\"price\":15}}}" u1 [];
  let u2 =
    { u1 with
      non_cached_input_tokens = Some 400000.;
      cache_read_input_tokens = Some 300000.;
      cache_write_input_tokens = Some 100000.;
      reasoning_tokens = Some 100000. }
  in
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"read\":0.3,\"write\":3.75}},\"output\":{\"price\":15,\"reasoning\":20}}}"
    u2 [];
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"read\":0.3,\"write\":3.75}},\"output\":{\"price\":15}}}"
    u2 [];
  let u3 = { u1 with cache_read_input_tokens = Some 200000. } in
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"explicit\":{\"read\":0.5,\"write\":4}}},\"output\":{\"price\":15}}}"
    u3 [];
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"write\":{\"5m\":3.75,\"1h\":6}}},\"output\":{\"price\":15}}}"
    { u3 with cache_write_input_tokens = Some 100000. }
    [ ("cacheTTL", Fact_string "1h") ];
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"write\":{\"5m\":3.75,\"1h\":6}}},\"output\":{\"price\":15}}}"
    { u3 with cache_write_input_tokens = Some 100000. }
    [ ("cacheTTL", Fact_string "30m") ];
  est
    "{\"text\":{\"input\":{\"price\":3,\"cache\":{\"write\":{\"5m\":3.75,\"1h\":6}}},\"output\":{\"price\":15}}}"
    { u3 with cache_write_input_tokens = Some 100000. }
    [];
  let u4 =
    { u1 with
      media =
        [ ("image", "input", [ ("tokens", 100000.); ("images", 4.) ]);
          ("audio", "input", [ ("seconds", 120.) ]) ] }
  in
  est
    "{\"text\":{\"input\":{\"price\":3},\"output\":{\"price\":15}},\"image\":{\"input\":{\"price\":2}},\"audio\":{\"input\":{\"unit\":\"minute\",\"price\":0.5}}}"
    u4 [];
  est
    "{\"image\":{\"input\":{\"unit\":\"image\",\"price\":0.04},\"output\":{\"unit\":\"megapixel\",\"price\":1}}}"
    { empty_cost_usage with
      media =
        [ ("image", "input", [ ("images", 10.) ]);
          ("image", "output", [ ("megapixels", 2.5) ]) ] }
    [];
  est
    "{\"text\":{\"input\":{\"unit\":\"character\",\"price\":0.5}}}"
    { empty_cost_usage with input_characters = Some 2000000. } [];
  est
    "{\"text\":{\"input\":{\"price\":3}},\"webSearch\":{\"price\":10}}"
    { u1 with web_searches = Some 5. } [];
  est
    "{\"text\":{\"input\":{\"price\":3}},\"multipliers\":[{\"when\":{\"s\":{\"equals\":\"fast\"}},\"factor\":{\"text\":{\"input\":{\"price\":2}}}}]}"
    u1 [ ("s", Fact_string "fast") ];
  est
    "{\"text\":{\"input\":{\"price\":3}},\"multipliers\":[{\"when\":{\"s\":{\"equals\":\"fast\"}},\"factor\":{\"text\":{\"input\":{\"price\":2}}}}]}"
    u1 [ ("s", Fact_string "slow") ];
  est
    "{\"text\":{\"input\":{\"price\":3,\"overrides\":[{\"when\":{\"n\":{\"gt\":5}},\"price\":6}]}}}"
    u1 [ ("n", Fact_number 10.) ];
  est "{}" u1 [];
  est "{\"text\":{\"input\":{\"price\":\"x\"}}}" u1 [];
  est "{\"text\":{\"input\":{\"unit\":\"token\",\"price\":1e-6}}}" u1 [];
  est "{\"video\":{\"output\":{\"unit\":\"second\",\"price\":0.1}}}"
    { empty_cost_usage with
      media = [ ("video", "output", [ ("seconds", 30.) ]) ] } [];
  case "cost-facts";
  let cf usage body ttl =
    line
      (facts_s
         (cost_facts ~usage ~body:(j body) ~date:"2026-01-02"
            ~utc_days:"3" ~utc_hours:"4" ?cache_ttl:ttl ()))
  in
  cf
    { Turn.empty_usage with
      contextTokens = Some 100.; inputTokens = Some 50. }
    "{\"service_tier\":\"priority\"}" (Some "1h");
  cf
    { Turn.empty_usage with inputTokens = Some 50. }
    "{\"speed\":\"fast\"}" None;
  cf Turn.empty_usage "{}" None;
  cf Turn.empty_usage "{\"speed\":\"slow\"}" (Some "5m");
  cf
    { Turn.empty_usage with contextTokens = Some 7.5 }
    "{\"service_tier\":42,\"speed\":\"fast\"}" None

(* --- endpoint --- *)

let () =
  case "endpoint";
  let tb s = line (esc (trim_base_url s)) in
  tb "http://x///";
  tb "/";
  tb "";
  tb "abc";
  tb "a/b/";
  let enc s = line (esc (encode_uri_component s)) in
  enc "a b&c=d";
  enc "-_.!~*'()";
  enc "%";
  enc (bytes_of_list [ 0xC3; 0xA9 ]);
  enc "a+b";
  enc "";
  let vu s = line (bool_s (valid_url s)) in
  vu "https://api.example.com";
  vu "https://";
  vu "https://a b";
  vu "foo://x";
  vu "1http://x";
  vu "http:/x";
  vu "http://";
  vu "a+b-c.d://h";
  vu "https://xy";
  vu "https://x";
  vu "://x";
  vu "http:// x";
  vu "HTTP://EXAMPLE.COM";
  vu "http://x/y z";
  vu "http://x?y=1";
  vu "";
  vu "http: //x";
  vu "a://b c";
  let aq url q = line (esc (apply_query url q)) in
  aq "http://x/p" [];
  aq "http://x/p" [ ("a", [ "1" ]) ];
  aq "http://x/p?a=0&b=2" [ ("a", [ "1" ]) ];
  aq "http://x/p?a=0&b=2" [ ("c", [ "3" ]) ];
  aq "http://x/p" [ ("a", [ "1"; "2" ]) ];
  aq "http://x/p?a=0" [ ("a", []) ];
  aq "http://x/p?a%20b=0" [ ("a b", [ "1" ]) ];
  aq "http://x/p?" [ ("a", [ "1" ]) ];
  aq "http://x/p?a=1&&b=2" [ ("c", [ "3" ]) ];
  aq "http://x/p?a" [ ("a", [ "1" ]) ];
  aq "http://x/p?b=2&a=0&b=3" [ ("b", [ "9" ]) ];
  aq "http://x/p" [ ("k&", [ "v=" ]) ];
  let er base path q =
    line
      (match endpoint_render ?base_url:base ~path ~query:q () with
       | Ok u -> "ok " ^ esc u
       | Error e -> "err " ^ esc e)
  in
  er (Some "https://api.example.com/") "/v1/chat" [ ("q", [ "x y" ]) ];
  er None "/v1" [];
  er (Some "not a url") "/v1" [];
  er (Some "https://h") "" [];
  er (Some "") "https://h/p" []

(* --- tool history --- *)

let hist_part_s = function
  | History_text t -> "text:" ^ esc t
  | History_tool_call c ->
      "call:" ^ c.id ^ "/" ^ c.name ^ "/" ^ opt_str c.namespace ^ "/"
      ^ bool_s c.provider_executed
  | History_tool_result r ->
      "result:" ^ r.id ^ "/" ^ r.name ^ "/" ^ opt_str r.namespace ^ "/"
      ^ bool_s r.provider_executed ^ ":" ^ json_s r.result
  | History_file f -> "file:" ^ json_s f

let hist_s messages =
  String.concat "\n"
    (List.map
       (fun (m : history_message) ->
         m.role ^ "[" ^ String.concat "," (List.map hist_part_s m.content)
         ^ "]")
       messages)

let hmsg role content : history_message = { role; content }
let hcall id name ns pe =
  History_tool_call { id; name; namespace = ns; provider_executed = pe }
let hresult id name ns pe result =
  History_tool_result
    { id; name; namespace = ns; provider_executed = pe; result }

let () =
  case "history";
  let run msgs = line (hist_s (normalize_tool_history msgs)) in
  run
    [ hmsg "user" [ History_text "hi" ];
      hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool" [ hresult "c1" "f" None false (j "\"done\"") ];
      hmsg "user" [ History_text "next" ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "user" [ History_text "next" ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" (Some "ns") false ];
      hmsg "tool" [ hresult "c1" "g" None false (j "1") ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None true ];
      hmsg "user" [ History_text "next" ] ];
  run
    [ hmsg "tool" [ hresult "c9" "f" None true (j "\"x\"") ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false (j "{\"type\":\"text\",\"value\":\"\"}") ]
    ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false (j "{\"type\":\"error\",\"value\":\"\"}") ]
    ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool" [ hresult "c1" "f" None false (j "{\"type\":\"json\"}") ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false
            (j
               "{\"type\":\"content\",\"value\":[{\"type\":\"text\",\"text\":\"\"},{\"type\":\"text\",\"text\":\"keep\"}]}") ]
    ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false
            (j
               "{\"type\":\"content\",\"value\":[{\"type\":\"text\",\"text\":\"\"}]}") ]
    ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false
            (j
               "{\"type\":\"content\",\"value\":[{\"type\":\"text\",\"text\":\"a\"}]}") ]
    ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "system" [ History_text "sys" ];
      hmsg "tool" [ hresult "c1" "f" None false (j "1") ];
      hmsg "user" [ History_text "u" ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "system" [ History_text "sys" ];
      hmsg "user" [ History_text "u" ] ];
  run
    [ hmsg "assistant"
        [ hcall "c1" "f" None false; hcall "c1" "g" (Some "n") false ];
      hmsg "user" [ History_text "u" ] ];
  run [ hmsg "tool" []; hmsg "user" [ History_text "u" ] ];
  run [ hmsg "tool" [ hresult "cx" "f" None false (j "1") ] ];
  run
    [ hmsg "assistant"
        [ hcall "c1" "f" None false; hcall "c2" "g" None false ];
      hmsg "tool" [ hresult "c2" "g" None false (j "2") ];
      hmsg "assistant" [ History_text "a" ] ];
  run
    [ hmsg "system" [ History_text "s" ];
      hmsg "assistant" [ History_text "a"; History_file (j "{\"uri\":\"u\"}") ];
      hmsg "tool" [ History_text "t" ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool"
        [ hresult "c1" "f" None false
            (j "{\"type\":\"content\",\"value\":[42]}") ] ];
  run
    [ hmsg "assistant" [ hcall "c1" "f" None false ];
      hmsg "tool" [ hresult "c1" "f" None false (j "{\"type\":\"json\",\"value\":null}") ] ]

(* --- ResponseFold --- *)

let fold_content_s = function
  | Fold_text t -> "text:" ^ esc t.text ^ ":" ^ native_s t.native
  | Fold_reasoning r -> "reasoning:" ^ esc r.text ^ ":" ^ native_s r.native
  | Fold_tool_call c ->
      "call:" ^ c.id ^ "/" ^ c.name ^ "/" ^ opt_str c.namespace ^ ":"
      ^ msg_s c.input ^ ":" ^ opt_bool c.provider_executed ^ ":"
      ^ native_s c.native
  | Fold_tool_result r ->
      "result:" ^ r.id ^ "/" ^ r.name ^ "/" ^ opt_str r.namespace ^ ":"
      ^ msg_s r.result ^ ":" ^ opt_bool r.provider_executed ^ ":"
      ^ native_s r.native
  | Fold_compaction c ->
      "compaction:" ^ c.provider ^ ":" ^ opt_str c.id ^ ":"
      ^ repr_s c.representation

let fold_report state =
  line
    ("content=["
    ^ String.concat "," (List.map fold_content_s (fold_content state))
    ^ "]");
  line ("text=" ^ esc (fold_text state));
  line ("reasoning=" ^ esc (fold_reasoning state));
  line
    ("calls=["
    ^ String.concat ","
        (List.map
           (fun (c : fold_tool_call) ->
             c.id ^ "/" ^ c.name ^ ":" ^ msg_s c.input)
           (fold_tool_calls state))
    ^ "]");
  line
    ("invalid=["
    ^ String.concat ","
        (List.map
           (fun (id, name, raw) -> id ^ "/" ^ name ^ ":" ^ esc raw)
           state.invalid)
    ^ "]");
  line ("partial=" ^ esc (fold_partial state));
  match fold_complete state with
  | None -> line "complete=-"
  | Some r ->
      line
        ("complete=+" ^ finish_s r.finish ^ " usage=" ^ opt_usage_s r.usage
        ^ " events=["
        ^ String.concat "," (List.map event_s r.events)
        ^ "]")

let nat fields = Some fields
let mobj fields = Message.Object fields
let mstr s = Message.String s

let () =
  case "fold-basic";
  let st = fold_empty () in
  ignore (fold_reduce st (Turn.Text_start { id = "t1"; native = None }));
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "Hel"; native = None }));
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "lo"; native = nat [ ("a", Message.Int 1) ] }));
  ignore (fold_reduce st (Turn.Text_end { id = "t1"; text = None; native = None }));
  fold_report st;
  ignore
    (fold_reduce st
       (Turn.Finish
          { finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
            usage = None; native = None }));
  fold_report st;
  case "fold-final-override";
  let st = fold_empty () in
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "abc"; native = None }));
  ignore (fold_reduce st (Turn.Text_end { id = "t1"; text = Some "final"; native = None }));
  fold_report st;
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "more"; native = None }));
  fold_report st;
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = ""; native = None }));
  fold_report st;
  ignore (fold_reduce st (Turn.Text_end { id = "t2"; text = Some "new"; native = None }));
  ignore (fold_reduce st (Turn.Text_end { id = "t3"; text = None; native = None }));
  fold_report st;
  case "fold-mixed";
  let st = fold_empty () in
  ignore (fold_reduce st (Turn.Reasoning_delta { id = "r1"; text = "think"; native = None }));
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "say"; native = None }));
  ignore (fold_reduce st (Turn.Reasoning_end { id = "r1"; text = Some "thought"; native = None }));
  ignore
    (fold_reduce st
       (Turn.Tool_call
          { id = "c1"; name = "f"; namespace = Some "ns";
            input = mobj [ ("x", Message.Int 3) ];
            providerExecuted = Some true; native = None }));
  ignore
    (fold_reduce st
       (Turn.Tool_input_error
          { id = "c2"; name = "g"; namespace = None; raw = "{bad" }));
  ignore
    (fold_reduce st
       (Turn.Tool_result
          { id = "c1"; name = "f"; namespace = Some "ns";
            result = mstr "ok"; providerExecuted = None; native = None;
            metadata = Some [ ("m", Message.Bool true) ] }));
  ignore
    (fold_reduce st
       (Turn.Compaction
          { provider = "p"; id = Some "k1";
            representation = Turn.Summary (Some "sum") }));
  ignore (fold_reduce st (Turn.Step_start { index = 0 }));
  ignore
    (fold_reduce st
       (Turn.Step_finish
          { index = 0;
            finish = { Turn.reason = Turn.Tool_calls; detail = Some "d"; raw = None };
            usage =
              Some
                { Turn.empty_usage with
                  inputTokens = Some 10.; outputTokens = Some 5. };
            native = None }));
  fold_report st;
  ignore
    (fold_reduce st
       (Turn.Finish
          { finish = { Turn.reason = Turn.Stop; detail = None; raw = Some "stop" };
            usage = None; native = None }));
  fold_report st;
  case "fold-usage-replace";
  let st = fold_empty () in
  ignore
    (fold_reduce st
       (Turn.Step_finish
          { index = 0;
            finish = { Turn.reason = Turn.Length; detail = None; raw = None };
            usage = Some { Turn.empty_usage with inputTokens = Some 1. };
            native = None }));
  ignore
    (fold_reduce st
       (Turn.Finish
          { finish = { Turn.reason = Turn.Length; detail = None; raw = None };
            usage = Some { Turn.empty_usage with inputTokens = Some 2. };
            native = None }));
  fold_report st;
  case "fold-native-update";
  let st = fold_empty () in
  ignore (fold_reduce st (Turn.Text_start { id = "t1"; native = nat [ ("v", Message.Int 1) ] }));
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "x"; native = None }));
  fold_report st;
  ignore (fold_reduce st (Turn.Text_delta { id = "t1"; text = "y"; native = nat [ ("v", Message.Int 2) ] }));
  fold_report st;
  ignore (fold_reduce st (Turn.Text_end { id = "t1"; text = None; native = nat [ ("v", Message.Int 3) ] }));
  fold_report st

(* --- partial / ai_error --- *)

let () =
  case "partial";
  let err : ai_error = { reason_tag = "Provider"; message = "boom"; partial = None } in
  let show e =
    line
      (e.reason_tag ^ ":" ^ esc e.message ^ ":"
      ^ (match e.partial with None -> "-" | Some p -> "+" ^ esc p.text))
  in
  show (with_partial err None);
  show (with_partial err (Some { text = "part" }));
  let st = fold_empty () in
  line
    (match partial_of_fold st with None -> "-" | Some p -> "+" ^ esc p.text);
  ignore (fold_reduce st (Turn.Text_delta { id = "t"; text = "hi"; native = None }));
  line
    (match partial_of_fold st with None -> "-" | Some p -> "+" ^ esc p.text);
  line (json_s (partial_to_json { text = "x" }));
  let pj s =
    line
      (match partial_of_json (j s) with
       | None -> "-"
       | Some p -> "+" ^ esc p.text)
  in
  pj "{\"text\":\"x\"}";
  pj "{\"text\":42}";
  pj "{}";
  pj "[1]";
  pj "{\"other\":\"x\",\"text\":\"y\"}"

(* --- Secret / Auth --- *)

let headers_s hs =
  "[" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ esc v) hs) ^ "]"

let apply_s = function
  | Ok hs -> "ok " ^ headers_s hs
  | Error (m : Auth.missing) -> "err " ^ esc m.source ^ ":" ^ esc m.message

let cred_s r =
  match r with
  | Ok s -> "ok " ^ esc (Secret.value s)
  | Error (m : Auth.missing) -> "err " ^ esc m.source ^ ":" ^ esc m.message

let () =
  case "secret";
  let s = Secret.make "hunter2" in
  line (esc (Secret.value s));
  line (Secret.to_string s);
  line (json_s (Secret.to_json s));
  line (bool_s (Secret.is_placeholder s));
  line (bool_s (Secret.is_placeholder (Secret.make "<redacted>")));
  case "auth-headers";
  let h0 = [ ("X-A", "1"); ("authorization", "old"); ("x-a", "2") ] in
  line (headers_s (Auth.set_header h0 "X-A" "9"));
  line (headers_s (Auth.set_header h0 "new" "v"));
  line (headers_s (Auth.remove_header h0 "AUTHORIZATION"));
  line (headers_s (Auth.remove_header h0 "zzz"));
  line (opt_str (Auth.get_header h0 "x-a"));
  line (opt_str (Auth.get_header h0 "zzz"));
  line (headers_s (Auth.set_header [] "A" "b"));
  case "auth-cred";
  let env pairs name = List.assoc_opt name pairs in
  let load c = line (cred_s (c.Auth.load ())) in
  load (Auth.optional (Some "k1"));
  load (Auth.optional None);
  load (Auth.optional (Some ""));
  load (Auth.optional (Some "<redacted>"));
  load (Auth.optional ~source:"src" None);
  load (Auth.config ~env:(env [ ("K", "v") ]) "K");
  load (Auth.config ~env:(env []) "K");
  load (Auth.config ~env:(env [ ("K", "") ]) "K");
  load (Auth.credential_or_else (Auth.optional None) (Auth.config ~env:(env [ ("K", "v") ]) "K"));
  load (Auth.credential_or_else (Auth.optional (Some "a")) (Auth.config ~env:(env [ ("K", "v") ]) "K"));
  load (Auth.credential_or_else (Auth.optional None) (Auth.optional ~source:"second" None));
  line (cred_s (Auth.secret_result (Secret.make "") "s1"));
  line (cred_s (Auth.secret_result (Secret.make "<redacted>") "s1"));
  line (cred_s (Auth.secret_result (Secret.make "ok") "s1"));
  case "auth-defs";
  let apply d hs = line (apply_s (d.Auth.apply hs)) in
  let h1 = [ ("authorization", "old"); ("x", "1") ] in
  apply Auth.none h1;
  apply (Auth.remove "Authorization") h1;
  apply (Auth.bearer "tok") h1;
  apply (Auth.bearer "") h1;
  apply (Auth.bearer "<redacted>") h1;
  apply (Auth.header "x-api-key" "k") h1;
  apply (Auth.credential_bearer (Auth.config ~env:(env [ ("K", "v") ]) "K")) [];
  apply (Auth.credential_header (Auth.optional None) "x-k") [];
  apply (Auth.custom (fun hs -> Ok (Auth.set_header hs "x-custom" "yes"))) h1;
  apply (Auth.custom (fun _ -> Error (Auth.missing "custom"))) h1;
  apply (Auth.custom (fun hs -> Ok (Auth.remove_header hs "authorization"))) h1;
  apply (Auth.and_then (Auth.bearer "t") (Auth.header "x-k" "v")) [];
  apply (Auth.and_then (Auth.bearer "") (Auth.header "x-k" "v")) [];
  apply (Auth.and_then (Auth.bearer "t") (Auth.header "x-k" "")) [];
  apply (Auth.or_else (Auth.bearer "") (Auth.header "x-k" "v")) [];
  apply (Auth.or_else (Auth.bearer "t") (Auth.header "x-k" "v")) [];
  apply (Auth.or_else (Auth.bearer "") (Auth.header "x-k" "")) [];
  apply (Auth.and_then (Auth.remove "x") (Auth.bearer "t")) h1;
  case "auth-apikey";
  let fmt_s (f : Auth.api_key) =
    line
      ("env=[" ^ String.concat "," f.Auth.env ^ "] header=" ^ f.Auth.header
      ^ " prefix=" ^ esc f.Auth.prefix ^ " auth_token="
      ^ opt_bool f.Auth.auth_token)
  in
  fmt_s (Auth.api_key [ "K1"; "K2" ]);
  fmt_s (Auth.api_key ~header:"x-api-key" [ "K" ]);
  fmt_s (Auth.api_key ~header:"Authorization" [ "K" ]);
  fmt_s (Auth.api_key ~header:"x-k" ~prefix:"P " [ "K" ]);
  fmt_s (Auth.api_key ~auth_token:true []);
  let akc key names pairs =
    line (cred_s ((Auth.api_key_credential ~env:(env pairs) key names).Auth.load ()))
  in
  akc (Some "direct") [ "K1" ] [ ("K1", "envv") ];
  akc None [ "K1"; "K2" ] [ ("K2", "v2") ];
  akc None [ "K1"; "K2" ] [];
  akc (Some "") [ "K1" ] [ ("K1", "v1") ];
  akc None [] [];
  apply (Auth.from_api_key (Auth.api_key [ "K" ]) (Auth.optional (Some "s"))) [];
  apply (Auth.from_api_key (Auth.api_key ~header:"x-k" [ "K" ]) (Auth.optional (Some "s"))) [];
  case "auth-from-authentication";
  let fmt = Auth.api_key [ "K1" ] in
  let env1 = env [ ("K1", "envkey") ] in
  let d_none = Auth.from_authentication ~env:env1 fmt (Some None) in
  apply d_none [];
  let keyed d =
    match d.Auth.with_key with
    | Some f -> apply (f (Auth.optional (Some "kk"))) []
    | None -> line "no-with-key"
  in
  keyed d_none;
  let d_some = Auth.from_authentication ~env:env1 fmt (Some (Some "explicit")) in
  apply d_some [];
  keyed d_some;
  let d_env = Auth.from_authentication ~env:env1 fmt None in
  apply d_env [];
  let d_missing = Auth.from_authentication ~env:(env []) fmt None in
  apply d_missing [];
  case "auth-with-key-compose";
  let render cred = Auth.from_api_key fmt cred in
  let left = Auth.with_key (Auth.bearer "base") render in
  let right = Auth.header "x-r" "rv" in
  let both = Auth.and_then left right in
  apply both [];
  keyed both;
  let right_keyed = Auth.with_key (Auth.header "x-r" "rv") render in
  let both2 = Auth.and_then (Auth.bearer "base") right_keyed in
  apply both2 [];
  keyed both2;
  let oe = Auth.or_else (Auth.bearer "") right_keyed in
  apply oe [];
  keyed oe;
  let oe2 = Auth.or_else left right in
  keyed oe2;
  let plain = Auth.bearer "x" in
  keyed plain;
  let nested =
    Auth.and_then (Auth.and_then left right) (Auth.remove "x-r")
  in
  apply nested [ ("x-r", "old") ];
  keyed nested;
  case "auth-to-ai-error";
  let tag, msg = Auth.to_ai_error (Auth.missing "mysrc") in
  line (tag ^ ":" ^ esc msg)

(* --- Media --- *)

let media_result_s r =
  match r with
  | a -> "ok " ^ json_s (Media.asset_to_json a) ^ " kind=" ^ Media.kind a
      ^ " mt=" ^ a.Media.media_type

let media_try f = try media_result_s (f ()) with Media.Invalid m -> "err " ^ esc m

let () =
  case "media-kind";
  List.iter
    (fun mt -> line (Media.kind_of mt))
    [ "image/png"; "IMAGE/PNG"; "video/mp4"; "audio/mpeg"; "application/pdf";
      "text/plain"; "application/json"; ""; "text"; "image"; "application/pdfx" ];
  case "media-detect";
  let det xs = line (opt_str (Media.detect_media_type (bytes_of_list xs))) in
  det [ 0x89; 0x50; 0x4E; 0x47; 0x0D; 0x0A; 0x1A; 0x0A ];
  det [ 0xFF; 0xD8; 0xFF; 0xE0 ];
  det [ 0x47; 0x49; 0x46; 0x38; 0x39; 0x61 ];
  det [ 0x25; 0x50; 0x44; 0x46; 0x2D ];
  det [ 104; 101; 108; 108; 111 ];
  det [];
  det [ 0x52; 0x49; 0x46; 0x46; 0; 0; 0; 0; 0x57; 0x45; 0x42; 0x50 ];
  let fmt xs p = line (opt_str (Media.file_media_type (bytes_of_list xs) p)) in
  fmt [ 104 ] "x.png";
  fmt [ 0x89; 0x50; 0x4E; 0x47; 0x0D; 0x0A; 0x1A; 0x0A ] "x.txt";
  fmt [ 104 ] "x.unknown";
  fmt [ 104 ] "noext";
  List.iter
    (fun mt -> line (opt_str (Media.media_type_extension mt)))
    [ "image/png"; "image/jpeg"; "application/pdf"; "text/plain"; "x/y";
      "audio/mpeg"; "video/mp4"; "image/gif"; "image/webp" ];
  case "media-ctors";
  line (media_try (fun () -> Media.bytes "hello"));
  line (media_try (fun () -> Media.bytes ~media_type:"text/plain" "hello"));
  line (media_try (fun () -> Media.bytes (bytes_of_list [ 0x89; 0x50; 0x4E; 0x47; 0x0D; 0x0A; 0x1A; 0x0A; 1; 2 ])));
  line (media_try (fun () -> Media.base64 "aGk=" "image/png"));
  line (media_try (fun () -> Media.url "https://x/y.png"));
  line (media_try (fun () -> Media.url ~media_type:"image/png" ~expires_at:123.5 "https://x/y"));
  line (media_try (fun () -> Media.url ~expires_at:1e20 "https://x/y"));
  line (media_try (fun () -> Media.ref_ "prov" "id1"));
  line (media_try (fun () -> Media.ref_ ~media_type:"audio/mpeg" "prov" "id1"));
  line (json_s (Media.asset_to_json ~info:(j "{\"w\":3}") (Media.base64 "aGk=" "image/png")));
  line (optf (Media.expires_at (Media.url ~expires_at:42. "https://x")));
  line (optf (Media.expires_at (Media.base64 "aGk=" "image/png")));
  let inl a =
    line
      (match Media.inline a with
       | None -> "-"
       | Some (mt, enc, du) -> mt ^ "|" ^ enc ^ "|" ^ esc du)
  in
  inl (Media.bytes ~media_type:"IMAGE/PNG" "hi");
  inl (Media.base64 "aGk=" "Image/Png");
  inl (Media.url "https://x");
  inl (Media.ref_ "p" "i");
  line (bool_s (Media.is_image_asset (Media.bytes ~media_type:"image/png" "x")));
  line (bool_s (Media.is_image_asset (Media.url "https://x")));
  line (bool_s (Media.is_image_asset (Media.url ~media_type:"text/plain" "https://x")));
  line (bool_s (Media.is_image_asset (Media.ref_ "p" "i")));
  line (bool_s (Media.is_image_asset (Media.base64 "aGk=" "audio/mpeg")));
  line (opt_str (Media.local_file_rejection (Media.url "file:///etc/passwd")));
  line (opt_str (Media.local_file_rejection (Media.url "  FILE:x")));
  line (opt_str (Media.local_file_rejection (Media.url "https://x")));
  line (opt_str (Media.local_file_rejection (Media.ref_ "p" "file:id")));
  line (opt_str (Media.local_file_rejection (Media.base64 "aGk=" "image/png")));
  case "media-data-url";
  let pdu s =
    line
      (match Media.parse_data_url s with
       | None -> "-"
       | Some a -> "+" ^ json_s (Media.asset_to_json a))
  in
  pdu "data:image/png;base64,aGk=";
  pdu "DATA:image/png;base64,aGk=";
  pdu "data:image/png;charset=utf-8;base64,aGk=";
  pdu "data:image/png,aGk=";
  pdu "data:;base64,aGk=";
  pdu "data:image/png;;base64,aGk=";
  pdu "data:image/png;base64";
  pdu "data:image/png;BASE64,aGk=";
  pdu "data:text/plain;base64,";
  pdu "http://x";
  pdu "data:";
  line (media_try (fun () -> Media.from_data_url "data:image/png;base64,aGk="));
  line (media_try (fun () -> Media.from_data_url "nope"));
  let tf uri mime = line (media_try (fun () -> Media.from_tool_file ~uri ~mime)) in
  tf "data:image/png;base64,aGk=" "image/jpeg";
  tf "https://x/y" "image/png";
  tf "aGk=" "image/png";
  tf "a://b" "text/plain";
  tf "x" "image/png";
  case "media-base64";
  List.iter
    (fun s -> line (bool_s (Media.is_base64 s)))
    [ "aGk="; "aGk"; "aGk=="; "aGk==="; "a Gk="; "aGk= "; "aGk=x"; "aGk=\n";
      "ab-_"; "ab+/"; "ab!"; ""; "="; "===="; "YWI="; "YQ==" ];
  List.iter
    (fun s -> line (esc (Media.base64_decode_head s)))
    [ "aGk="; "YWI="; "YQ=="; "YQ"; "YWI"; "aG k="; "!!!!"; "";
      "aGVsbG8gd29ybGQ="; "aGVsbG8gd29ybGQhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEhISEh" ];
  List.iter
    (fun s -> line (Media.base64_encode s))
    [ ""; "f"; "fo"; "foo"; "foob"; "fooba"; "foobar"; "hello world" ];
  case "media-make";
  let mk mt input = line (media_try (fun () -> Media.make ?media_type:mt input)) in
  mk None (Media.Asset (Media.base64 "aGk=" "image/png"));
  mk (Some "text/plain") (Media.Asset (Media.base64 "aGk=" "image/png"));
  mk None (Media.Bytes_input (bytes_of_list [ 0x89; 0x50; 0x4E; 0x47; 0x0D; 0x0A; 0x1A; 0x0A ]));
  mk None (Media.Bytes_input "hello");
  mk (Some "text/plain") (Media.Bytes_input "hello");
  mk None (Media.Url_input "data:image/png;base64,aGk=");
  mk (Some "image/jpeg") (Media.Url_input "data:image/png;base64,aGk=");
  mk None (Media.Url_input "data:bad");
  mk None (Media.Url_input "https://x/y");
  mk (Some "image/png") (Media.Url_input "https://x/y");
  mk None (Media.String_input "data:image/png;base64,aGk=");
  mk None (Media.String_input "HTTPS://x/y");
  mk None (Media.String_input "http://x/y");
  mk None (Media.String_input "iVBORw0KGgo=");
  mk None (Media.String_input "aGk=");
  mk (Some "image/png") (Media.String_input "aGk=");
  mk None (Media.String_input "not base64!!");
  mk None (Media.String_input "data:bad");
  let img mt input =
    line (media_try (fun () -> Media.image ?media_type:mt input))
  in
  img None (Media.Bytes_input (bytes_of_list [ 0x89; 0x50; 0x4E; 0x47; 0x0D; 0x0A; 0x1A; 0x0A ]));
  img None (Media.String_input "aGVsbG8=");
  img None (Media.Url_input "https://x/y");
  img (Some "audio/mpeg") (Media.Url_input "https://x/y");
  case "media-source-json";
  let soj s =
    line
      (match Media.source_of_json (j s) with
       | None -> "-"
       | Some src -> "+" ^ json_s (Media.source_to_json src))
  in
  soj "{\"type\":\"base64\",\"data\":\"aGk=\",\"mediaType\":\"image/png\"}";
  soj "{\"type\":\"bytes\",\"data\":\"aGk=\",\"mediaType\":\"image/png\"}";
  soj "{\"type\":\"bytes\",\"data\":\"aGk\",\"mediaType\":\"image/png\"}";
  soj "{\"type\":\"bytes\",\"data\":\"!!!\",\"mediaType\":\"image/png\"}";
  soj "{\"type\":\"url\",\"url\":\"  https://x  \",\"mediaType\":\"image/png\",\"expiresAt\":42.5}";
  soj "{\"type\":\"url\",\"url\":\"https://x\"}";
  soj "{\"type\":\"url\",\"url\":\"https://x\",\"expiresAt\":\"soon\"}";
  soj "{\"type\":\"ref\",\"provider\":\"p\",\"id\":\"i\"}";
  soj "{\"type\":\"ref\",\"provider\":\"p\"}";
  soj "{\"type\":\"base64\",\"data\":\"aGk=\"}";
  soj "{\"type\":\"other\"}";
  soj "{}";
  soj "[1]";
  soj "{\"type\":\"url\",\"mediaType\":\"image/png\"}"

(* --- Cache_policy --- *)

module CP = Cache_policy

let hint_s = function
  | None -> "-"
  | Some (h : CP.hint) -> "+" ^ opt_str h.CP.ttl

let rec tool_entry_s = function
  | CP.Tool t -> "T(" ^ t.name ^ hint_s t.cache ^ ")"
  | CP.Namespace ns ->
      "N(" ^ ns.name ^ "[" ^ String.concat "," (List.map tool_entry_s ns.tools)
      ^ "])"

let part_s (p : CP.part) = p.CP.kind ^ hint_s p.CP.cache

let cp_request_s (r : CP.request) =
  "tools=[" ^ String.concat "," (List.map tool_entry_s r.CP.tools)
  ^ "] system=[" ^ String.concat "," (List.map part_s r.CP.system)
  ^ "] messages=["
  ^ String.concat ","
      (List.map
         (fun (m : CP.message) ->
           m.CP.role ^ (if m.CP.marker then "*" else "") ^ "["
           ^ String.concat "," (List.map part_s m.CP.content) ^ "]")
         r.CP.messages)
  ^ "]"

let resolved_s (r : CP.resolved) =
  bool_s r.CP.r_tools ^ "/" ^ bool_s r.CP.r_system ^ "/"
  ^ (match r.CP.r_messages with
     | None -> "-"
     | Some CP.Latest_user_message -> "latest-user"
     | Some CP.Latest_assistant -> "latest-assistant"
     | Some (CP.Tail n) -> "tail" ^ string_of_int n)

let explicit_s = function
  | CP.No_explicit -> "none"
  | CP.Explicit_all -> "all"
  | CP.Explicit_targets t ->
      "targets[" ^ String.concat "," t.targets ^ "]cap="
      ^ (match t.max_breakpoints with None -> "-" | Some n -> string_of_int n)

let cp_tool name cache : CP.tool_entry = CP.Tool { name; cache }
let cp_ns name tools : CP.tool_entry = CP.Namespace { name; tools }
let cp_part kind cache : CP.part = { CP.kind; cache }
let cp_msg role marker content : CP.message = { CP.role; content; marker }
let hint ttl : CP.hint = { CP.ttl }
let obj_policy tools system messages ttl : CP.policy =
  CP.Object { tools; system; messages; ttl }

let () =
  case "cache-gateway";
  List.iter
    (fun id -> line (explicit_s (CP.gateway_cache id)))
    [ "anthropic/claude"; "~anthropic/x"; "qwen/xx"; "alibaba/qwen3";
      "openai/gpt"; "~qwen/"; ""; "anthropic"; "qwenx/y"; "~" ];
  case "cache-resolve";
  let rs p = line (resolved_s (CP.resolve p)) in
  rs None;
  rs (Some CP.Auto);
  rs (Some CP.None_policy);
  rs (Some (obj_policy (Some false) None None None));
  rs (Some (obj_policy None (Some false) (Some None) None));
  rs (Some (obj_policy None None (Some (Some CP.Latest_user_message)) None));
  rs (Some (obj_policy None None (Some (Some (CP.Tail 3))) (Some "1h")));
  let sp e p = line (resolved_s (CP.select_policy e p)) in
  sp CP.No_explicit (Some CP.Auto);
  sp CP.Explicit_all (Some CP.Auto);
  sp CP.qwen (Some CP.Auto);
  sp (CP.Explicit_targets { targets = [ "tools" ]; max_breakpoints = Some 2 }) (Some CP.Auto);
  sp (CP.Explicit_targets { targets = []; max_breakpoints = None }) (Some CP.Auto);
  sp CP.Explicit_all (Some CP.None_policy);
  case "cache-request-ttl";
  let req cache explicit : CP.request =
    { CP.tools = []; system = []; messages = []; cache; explicit }
  in
  line (opt_str (CP.request_ttl (req (Some (obj_policy None None None (Some "5m"))) CP.Explicit_all)));
  line (opt_str (CP.request_ttl (req (Some CP.Auto) CP.Explicit_all)));
  line (opt_str (CP.request_ttl (req None CP.Explicit_all)));
  line (bool_s (CP.places_markers (req (Some CP.Auto) CP.Explicit_all)));
  line (bool_s (CP.places_markers (req (Some CP.Auto) CP.No_explicit)));
  line (bool_s (CP.places_markers_for CP.qwen (Some (obj_policy (Some true) (Some false) (Some None) None))));
  line (bool_s (CP.places_markers_for CP.qwen (Some (obj_policy (Some true) (Some true) (Some None) None))));
  List.iter
    (fun k -> line (bool_s (CP.is_cacheable (cp_part k None))))
    [ "text"; "compaction"; "effort"; "media"; "reasoning" ];
  case "cache-count";
  let tools =
    [ cp_tool "a" (Some (hint None));
      cp_ns "ns" [ cp_tool "b" None; cp_tool "c" (Some (hint (Some "1h"))) ];
      cp_tool "d" None ]
  in
  line (string_of_int (CP.count_tool_hints tools));
  let req2 : CP.request =
    { CP.tools;
      system = [ cp_part "text" (Some (hint None)); cp_part "text" None ];
      messages =
        [ cp_msg "user" false
            [ cp_part "text" (Some (hint None));
              cp_part "compaction" (Some (hint None)) ] ];
      cache = Some CP.Auto; explicit = CP.Explicit_all }
  in
  line (string_of_int (CP.count_hints req2));
  case "cache-mark-tools";
  let mt tools budget =
    let b = ref budget in
    let out = CP.mark_last_tool tools (hint None) b in
    line
      ("[" ^ String.concat "," (List.map tool_entry_s out) ^ "] budget="
      ^ string_of_int !b)
  in
  mt [] 4;
  mt [ cp_tool "a" None ] 4;
  mt [ cp_tool "a" None; cp_tool "b" None ] 4;
  mt [ cp_tool "a" None; cp_tool "b" (Some (hint None)) ] 4;
  mt [ cp_tool "a" None ] 0;
  mt [ cp_ns "ns" [ cp_tool "a" None; cp_tool "b" None ] ] 4;
  mt [ cp_tool "a" None; cp_ns "ns" [] ] 4;
  mt [ cp_ns "ns" [ cp_tool "a" (Some (hint None)) ] ] 4;
  mt [ cp_ns "o" [ cp_ns "i" [ cp_tool "a" None ] ] ] 4;
  case "cache-mark-system";
  let ms parts budget =
    let b = ref budget in
    let out = CP.mark_system parts (hint (Some "5m")) b in
    line
      ("[" ^ String.concat "," (List.map part_s out) ^ "] budget="
      ^ string_of_int !b)
  in
  ms [] 4;
  ms [ cp_part "text" None ] 4;
  ms [ cp_part "text" None; cp_part "text" None ] 4;
  ms [ cp_part "text" None; cp_part "text" None; cp_part "text" None ] 4;
  ms [ cp_part "text" None; cp_part "text" None; cp_part "text" None ] 1;
  ms [ cp_part "text" (Some (hint None)); cp_part "text" None ] 4;
  case "cache-mark-messages";
  let mm msgs strategy budget =
    let b = ref budget in
    let out = CP.mark_messages msgs strategy (hint None) b in
    line
      ("["
      ^ String.concat ","
          (List.map
             (fun (m : CP.message) ->
               m.CP.role ^ (if m.CP.marker then "*" else "") ^ "["
               ^ String.concat "," (List.map part_s m.CP.content) ^ "]")
             out)
      ^ "] budget=" ^ string_of_int !b)
  in
  let m1 = cp_msg "user" false [ cp_part "media" None; cp_part "text" None ] in
  let m2 = cp_msg "assistant" false [ cp_part "text" None ] in
  let m3 = cp_msg "user" false [ cp_part "compaction" None ] in
  let m4 = cp_msg "user" true [ cp_part "text" None ] in
  mm [ m1; m2 ] CP.Latest_user_message 4;
  mm [ m1; m2 ] CP.Latest_assistant 4;
  mm [ m1; m2; m3 ] CP.Latest_user_message 4;
  mm [ m1; m2 ] (CP.Tail 1) 4;
  mm [ m1; m2; m4 ] (CP.Tail 2) 4;
  mm [ m1; m2; m4 ] (CP.Tail 0) 4;
  mm [ m2 ] CP.Latest_user_message 4;
  mm [] CP.Latest_user_message 4;
  mm [ cp_msg "user" false [] ] CP.Latest_user_message 4;
  mm [ cp_msg "user" false [ cp_part "media" None ] ] CP.Latest_user_message 4;
  mm [ cp_msg "user" false [ cp_part "text" (Some (hint None)) ] ]
    CP.Latest_user_message 4;
  mm [ m1; m2 ] (CP.Tail 5) 1;
  case "cache-apply";
  let ap (r : CP.request) = line (cp_request_s (CP.apply r)) in
  let base : CP.request =
    { CP.tools = [ cp_tool "a" None; cp_tool "b" None ];
      system = [ cp_part "text" None; cp_part "text" None ];
      messages = [ m1; m2 ];
      cache = Some CP.Auto; explicit = CP.Explicit_all }
  in
  ap base;
  ap { base with cache = Some CP.None_policy };
  ap { base with explicit = CP.No_explicit };
  ap { base with explicit = CP.qwen };
  ap
    { base with
      explicit =
        CP.Explicit_targets { targets = [ "tools"; "system"; "messages" ];
                              max_breakpoints = Some 2 } };
  ap
    { base with
      tools = [ cp_tool "a" (Some (hint None)); cp_tool "b" None ];
      explicit =
        CP.Explicit_targets { targets = [ "tools"; "system"; "messages" ];
                              max_breakpoints = Some 2 } };
  ap
    { base with
      cache = Some (obj_policy None None None (Some "1h")) };
  ap
    { base with
      cache =
        Some (obj_policy (Some false) None (Some (Some CP.Latest_assistant)) None) };
  ap
    { base with
      explicit =
        CP.Explicit_targets { targets = [ "tools"; "system"; "messages" ];
                              max_breakpoints = Some 0 } };
  ap
    { base with
      messages = [ m4; m2 ];
      cache = Some (obj_policy None None (Some (Some (CP.Tail 1))) None) };
  case "cache-manual";
  let manual_s (m : CP.manual) =
    "tools=["
    ^ String.concat ","
        (List.map (fun (i, h) -> string_of_int i ^ hint_s (Some h)) m.CP.tool_hints)
    ^ "] system=["
    ^ String.concat ","
        (List.map (fun (i, h) -> string_of_int i ^ hint_s (Some h)) m.CP.system_hints)
    ^ "] messages=["
    ^ String.concat ","
        (List.map
           (fun ((mi, pi), h) ->
             string_of_int mi ^ "." ^ string_of_int pi ^ hint_s (Some h))
           m.CP.message_hints)
    ^ "]"
  in
  let wm (r : CP.request) (m : CP.manual) =
    line (cp_request_s (CP.with_manual r m))
  in
  let req3 : CP.request =
    { CP.tools =
        [ cp_tool "a" None;
          cp_ns "ns" [ cp_tool "b" None; cp_ns "in" [ cp_tool "c" None ]; cp_tool "d" None ];
          cp_tool "e" None ];
      system = [ cp_part "text" None; cp_part "text" None ];
      messages = [ m1; m2 ];
      cache = Some CP.Auto; explicit = CP.Explicit_all }
  in
  wm req3
    { CP.tool_hints = [ (1, hint (Some "1h")) ]; system_hints = [ (0, hint None) ];
      message_hints = [ ((0, 1), hint None) ] };
  wm req3
    { CP.tool_hints = [ (2, hint None); (3, hint None); (4, hint None) ];
      system_hints = []; message_hints = [] };
  wm req3 CP.empty_manual;
  line (manual_s (CP.manual_of_applied (CP.apply req3)));
  line (manual_s (CP.manual_of_applied req3));
  let req4 : CP.request =
    { req3 with
      tools =
        [ cp_ns "ns" [ cp_tool "b" (Some (hint None)) ];
          cp_tool "e" (Some (hint (Some "5m"))) ] }
  in
  line (manual_s (CP.manual_of_applied req4));
  case "cache-breakpoints";
  let bp = CP.new_breakpoints () in
  line (bool_s (CP.take bp));
  line (msg_s (match CP.cache_control bp (Some (hint None)) with Some j -> j | None -> Message.Null));
  line (msg_s (match CP.cache_control bp (Some (hint (Some "1h"))) with Some j -> j | None -> Message.Null));
  line (msg_s (match CP.cache_control bp None with Some j -> j | None -> Message.Null));
  line (string_of_int bp.CP.remaining ^ "/" ^ string_of_int bp.CP.dropped);
  line (bool_s (CP.take bp));
  line (bool_s (CP.take bp));
  line (string_of_int bp.CP.remaining ^ "/" ^ string_of_int bp.CP.dropped);
  let bp2 = CP.new_breakpoints ~cap:1 () in
  line (msg_s (match CP.cache_control bp2 (Some (hint None)) with Some j -> j | None -> Message.Null));
  line (msg_s (match CP.cache_control bp2 (Some (hint None)) with Some j -> j | None -> Message.Null));
  line (string_of_int bp2.CP.remaining ^ "/" ^ string_of_int bp2.CP.dropped);
  case "cache-openai-ttl";
  let ot e p =
    line
      ("["
      ^ String.concat ","
          (List.map (fun (k, v) -> k ^ "=" ^ msg_s v) (CP.openai_ttl_fields e p))
      ^ "]")
  in
  ot CP.No_explicit (Some (obj_policy None None None (Some "24h")));
  ot CP.No_explicit (Some (obj_policy None None None (Some "1h")));
  ot CP.Explicit_all (Some (obj_policy None None None (Some "24h")));
  ot CP.No_explicit (Some CP.Auto);
  ot CP.No_explicit None;
  ot CP.No_explicit (Some (obj_policy None None None None))

(* --- Extraction --- *)

module EX = Extraction

let ext_result_s = function
  | Ok v -> "ok " ^ json_s v
  | Error (e : EX.error) -> "err " ^ e.tag ^ ":" ^ esc e.message

let () =
  case "ext-validate";
  let vf fields =
    line
      (match EX.validate_fields fields with
       | Ok () -> "ok"
       | Error (e : EX.error) -> "err " ^ e.tag ^ ":" ^ esc e.message)
  in
  vf [];
  vf [ ("a", j "{}") ];
  line (EX.route_name ^ "/" ^ EX.provider);
  List.iter
    (fun t -> line (bool_s (EX.is_answer_type t)))
    [ "text"; "number"; "date"; "time"; "datetime"; "duration"; "list";
      "estimate"; "forecast"; "other"; "" ];
  line (EX.endpoint_path "model-1");
  case "ext-body";
  let bd model input fields refd native http =
    line
      (json_s
         (EX.body ~model_id:model ~input ~fields ?reference_date:refd
            ~native ~http_body:http ()))
  in
  bd "m" "in" [ ("a", j "{\"type\":\"text\"}") ] None [] [];
  bd "m" "in" [ ("a", j "{\"type\":\"number\",\"nullThreshold\":0.5}") ]
    (Some "2026-01-01") [] [];
  bd "m" "in" [ ("a", j "{\"nullThreshold\":1,\"type\":\"text\"}") ] None [] [];
  bd "m" "in" [ ("a", j "42") ] None [] [];
  bd "m" "in" [] None [ ("x", j "1"); ("model", j "\"old\"") ]
    [ ("x", j "2"); ("y", j "3") ];
  bd "m" "in" [] None [ ("state", j "\"s\""); ("keep", j "true") ]
    [ ("fields", j "{}"); ("reference_date", j "\"d\"") ];
  bd "m" "in" [] None [ ("a", j "1"); ("b", j "2"); ("a", j "3") ] [];
  bd "m" "in" [ ("f", j "{\"type\":\"list\",\"nullThreshold\":0.1,\"extra\":[1]}") ]
    None [] [];
  case "ext-decode-answer";
  let da t a =
    line
      (match EX.decode_answer t (j a) with
       | Ok v -> "ok " ^ json_s v
       | Error () -> "err")
  in
  da "text" "{\"value\":\"hi\"}";
  da "text" "{\"value\":42}";
  da "text" "{\"value\":null}";
  da "text" "{\"value\":\"hi\",\"guess\":\"yo\",\"p_null\":0.1,\"confidence\":0.9,\"span\":[0,2],\"extra\":1}";
  da "text" "{\"value\":\"hi\",\"guess\":42}";
  da "text" "{\"value\":\"hi\",\"p_null\":\"x\"}";
  da "text" "{\"value\":\"hi\",\"span\":[0]}";
  da "text" "{\"value\":\"hi\",\"span\":[0,\"x\"]}";
  da "text" "{}";
  da "text" "[1]";
  da "number" "{\"value\":3.5}";
  da "number" "{\"value\":\"3.5\"}";
  da "duration" "{\"value\":10}";
  da "date" "{\"value\":\"2026-01-01\"}";
  da "time" "{\"value\":\"10:00\"}";
  da "datetime" "{\"value\":null,\"guess\":\"2026-01-01\"}";
  da "list" "{\"value\":null}";
  da "list" "{\"value\":[\"a\",1]}";
  da "list" "{\"value\":[\"a\",true]}";
  da "list" "{\"value\":[\"a\"],\"spans\":[[0,1],[2,3]],\"confidence\":0.5}";
  da "list" "{\"value\":[\"a\"],\"spans\":[[0]]}";
  da "list" "{\"value\":\"a\"}";
  da "list" "{}";
  da "estimate" "{\"value\":10,\"median\":9,\"p10\":5,\"p90\":15}";
  da "estimate" "{\"value\":10,\"mean\":11,\"median\":9,\"p10\":5,\"p90\":15,\"p_below\":0.2,\"p_above\":0.3,\"quantiles\":[1,2]}";
  da "estimate" "{\"value\":10,\"mean\":\"x\",\"median\":9,\"p10\":5,\"p90\":15}";
  da "estimate" "{\"value\":\"2026-01-01\",\"median\":\"2026-01-02\",\"p10\":\"2026-01-01\",\"p90\":\"2026-01-03\"}";
  da "estimate" "{\"value\":10,\"p10\":5,\"p90\":15}";
  da "estimate" "{\"value\":10,\"median\":9,\"p10\":5,\"p90\":15,\"p_below\":\"x\"}";
  da "estimate" "{\"value\":10,\"median\":9,\"p10\":5,\"p90\":15,\"quantiles\":[1,\"x\"]}";
  da "estimate" "{\"value\":10,\"median\":9,\"p10\":5,\"p90\":15,\"quantiles\":42}";
  da "forecast" "{\"value\":[1,2],\"steps\":[{\"value\":1,\"median\":1,\"p10\":1,\"p90\":1},{\"value\":2,\"median\":2,\"p10\":2,\"p90\":2}]}";
  da "forecast" "{\"value\":[1],\"steps\":[42]}";
  da "forecast" "{\"value\":[true],\"steps\":[]}";
  da "forecast" "{\"value\":[1]}";
  da "unknown" "{\"value\":1}";
  case "ext-decode-response";
  let fields =
    [ ("name", j "{\"type\":\"text\"}"); ("age", j "{\"type\":\"number\"}");
      ("misc", j "{\"type\":\"other\"}"); ("plain", j "{}") ]
  in
  let dr env =
    line
      (match EX.decode_response ~fields (j env) with
       | Error (e : EX.error) -> "err " ^ e.tag ^ ":" ^ esc e.message
       | Ok r ->
           "ok answers=["
           ^ String.concat ","
               (List.map (fun (k, v) -> k ^ "=" ^ json_s v) r.EX.answers)
           ^ "] usage=" ^ opt_usage_s r.EX.usage ^ " usage_native="
           ^ (match r.EX.usage_native with None -> "-" | Some u -> "+" ^ json_s u)
           ^ " native=" ^ json_s r.EX.native)
  in
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":\"bob\"},\"age\":{\"value\":30},\"misc\":{\"anything\":1},\"plain\":[1,2],\"extra\":{\"value\":\"dropped\"}},\"usage\":{\"input_tokens\":10,\"output_tokens\":5},\"model\":\"cf-model\",\"truncated\":true,\"state_text\":\"hello\"}}";
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":\"bob\"}}}}";
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":42},\"age\":{\"value\":30},\"misc\":1,\"plain\":2}}}";
  dr "{}";
  dr "{\"result\":42}";
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":\"bob\"},\"age\":{\"value\":30},\"misc\":1,\"plain\":2},\"usage\":{\"input_tokens\":\"x\"}}}";
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":\"bob\"},\"age\":{\"value\":30},\"misc\":1,\"plain\":2},\"model\":42,\"truncated\":\"yes\",\"state_text\":42}}";
  dr "{\"result\":{\"answers\":{\"name\":{\"value\":\"bob\"},\"age\":{\"value\":30},\"misc\":1,\"plain\":2},\"usage\":{}}}";
  dr "{\"result\":{\"answers\":[1]}}"

(* --- Compaction --- *)

module CM = Compaction

let () =
  case "compaction";
  let ptj p = line (msg_s (CM.part_to_json p)) in
  ptj (CM.make ~provider:"openai" (Turn.Encrypted "abc"));
  ptj (CM.make ~provider:"anthropic" ~id:"k1" (Turn.Summary (Some "sum")));
  ptj (CM.make ~provider:"anthropic" (Turn.Summary None));
  let pfj s =
    line
      (match CM.part_of_json (match j s with
         | Json.Object fs ->
             Message.Object
               (List.map
                  (fun (k, v) ->
                    ( k,
                      match v with
                      | Json.String x -> Message.String x
                      | Json.Number _ -> Message.Int 0
                      | Json.Bool b -> Message.Bool b
                      | Json.Null -> Message.Null
                      | _ -> Message.Null ))
                  fs)
         | _ -> Message.Null)
       with
       | None -> "-"
       | Some p ->
           "+" ^ p.CM.provider ^ ":" ^ opt_str p.CM.id ^ ":"
           ^ repr_s p.CM.representation)
  in
  pfj "{\"type\":\"compaction\",\"provider\":\"p\",\"encrypted\":\"e\"}";
  pfj "{\"type\":\"compaction\",\"provider\":\"p\",\"id\":\"i\",\"text\":\"t\"}";
  pfj "{\"type\":\"compaction\",\"provider\":\"p\",\"text\":null}";
  pfj "{\"type\":\"compaction\",\"provider\":\"p\",\"encrypted\":\"e\",\"text\":\"t\"}";
  pfj "{\"type\":\"compaction\",\"provider\":\"p\"}";
  pfj "{\"type\":\"compaction\",\"encrypted\":\"e\"}";
  pfj "{\"type\":\"compaction\",\"provider\":42,\"encrypted\":\"e\"}";
  pfj "{\"type\":\"compaction\",\"provider\":\"p\",\"id\":42,\"encrypted\":\"e\"}";
  pfj "{\"provider\":\"p\",\"encrypted\":\"e\"}";
  pfj "[1]";
  let ic s =
    line
      (bool_s
         (CM.is_compaction
            (match j s with
             | Json.Object fs ->
                 Message.Object
                   (List.map
                      (fun (k, v) ->
                        ( k,
                          match v with
                          | Json.String x -> Message.String x
                          | Json.Null -> Message.Null
                          | _ -> Message.Int 0 ))
                      fs)
             | _ -> Message.Null)))
  in
  ic "{\"type\":\"compaction\",\"provider\":\"p\",\"encrypted\":\"e\"}";
  ic "{\"type\":\"compaction\",\"provider\":\"p\"}";
  ic "{\"type\":\"other\",\"provider\":\"p\",\"encrypted\":\"e\"}";
  ic "{\"provider\":\"p\",\"encrypted\":\"e\"}";
  line
    (msg_s
       (CM.response_to_json
          ~replacement:[ mobj [ ("role", mstr "user") ] ]
          ~usage:(mobj [ ("in", Message.Int 3) ]) ()));
  line (msg_s (CM.response_to_json ~replacement:[] ()));
  let rfj (v : Message.json) =
    line
      (match CM.response_of_json v with
       | None -> "-"
       | Some (repl, usage) ->
           "+[" ^ String.concat "," (List.map msg_s repl) ^ "] usage="
           ^ (match usage with None -> "-" | Some u -> "+" ^ msg_s u))
  in
  rfj (mobj [ ("replacement", Message.Array [ mstr "a" ]); ("usage", Message.Int 1) ]);
  rfj (mobj [ ("replacement", Message.Array []) ]);
  rfj (mobj [ ("replacement", Message.Int 1) ]);
  rfj (mobj []);
  rfj (Message.Array []);
  let cc mech api = line (bool_s (CM.can_compact ?mechanism:mech api)) in
  cc None CM.responses_api;
  cc (Some "endpoint") CM.responses_api;
  cc (Some "trigger") CM.responses_api;
  cc (Some "trigger") CM.xai_responses_api;
  cc None CM.xai_responses_api;
  cc None CM.no_compact_api;
  cc (Some "other") CM.responses_api;
  let uc mech =
    line
      (match CM.unsupported_compaction ~provider:"prov" ~route:"rt"
               ?mechanism:mech () with
       | Ok u ->
           "ok " ^ u.CM.tag ^ "/" ^ u.CM.operation ^ "/" ^ u.CM.provider ^ "/"
           ^ u.CM.route ^ ":" ^ esc u.CM.message
       | Error e -> "err " ^ esc e)
  in
  uc None;
  uc (Some "endpoint");
  uc (Some "trigger");
  uc (Some "bogus")

(* --- Request_encoding --- *)

module RE = Request_encoding

let () =
  case "req-enc-of-string";
  List.iter
    (fun s ->
      line
        (match RE.of_string s with
         | None -> "-"
         | Some e -> "+" ^ RE.to_string e))
    [ "zstd"; "gzip"; "none"; "br"; ""; "GZIP" ];
  line (string_of_int RE.fast_gzip_threshold);
  let fakebin = Sys.getenv "AC_FAKEBIN" in
  let emptybin = Sys.getenv "AC_EMPTYBIN" in
  let with_path p f =
    Unix.putenv "PATH" p;
    f ()
  in
  let comp_s = function
    | None -> "-"
    | Some (e, body) -> "+" ^ RE.to_string e ^ ":" ^ esc body
  in
  case "req-enc-compress";
  with_path fakebin (fun () ->
      line (comp_s (RE.compress "hello" None));
      line (comp_s (RE.compress "hello" (Some RE.None_encoding)));
      line (comp_s (RE.compress "hello" (Some RE.Gzip)));
      line (comp_s (RE.compress "hello" (Some RE.Zstd)));
      line (comp_s (RE.compress "" (Some RE.Gzip)));
      let big = String.make (RE.fast_gzip_threshold + 1) 'x' in
      (match RE.compress big (Some RE.Gzip) with
       | Some (e, body) ->
           line
             ("big " ^ RE.to_string e ^ " len=" ^ string_of_int (String.length body)
             ^ " prefix=" ^ String.sub body 0 4)
       | None -> line "big -");
      let edge = String.make RE.fast_gzip_threshold 'y' in
      (match RE.compress edge (Some RE.Gzip) with
       | Some (_, body) -> line ("edge prefix=" ^ String.sub body 0 3)
       | None -> line "edge -"));
  with_path emptybin (fun () ->
      line (comp_s (RE.compress "hello" (Some RE.Gzip)));
      line (comp_s (RE.compress "hello" (Some RE.Zstd))));
  case "req-enc-decompress";
  with_path fakebin (fun () ->
      let dec e body =
        line
          (match RE.decompress e body with
           | None -> "-"
           | Some s -> "+" ^ esc s)
      in
      dec RE.Gzip "GZ:hello";
      dec RE.Gzip "GZ1:hello";
      dec RE.Gzip "hello";
      dec RE.Zstd "ZS:hello";
      dec RE.Zstd "hello";
      dec RE.None_encoding "hello";
      dec RE.Gzip "GZ:";
      dec RE.Zstd "ZS:");
  with_path emptybin (fun () ->
      line
        (match RE.decompress RE.Gzip "GZ:hello" with
         | None -> "-"
         | Some s -> "+" ^ esc s));
  case "req-enc-headers";
  with_path fakebin (fun () ->
      let hd enc body =
        let hs, b = RE.headers ?encoding:enc body in
        line (headers_s hs ^ " body=" ^ esc b)
      in
      hd None "hello";
      hd (Some RE.None_encoding) "hello";
      hd (Some RE.Gzip) "hello";
      hd (Some RE.Zstd) "hello");
  with_path emptybin (fun () ->
      let hs, b = RE.headers ~encoding:RE.Gzip "hello" in
      line (headers_s hs ^ " body=" ^ esc b))

(* --- Route_adapter --- *)

module RA = Route_adapter

let proto_body_from messages tools =
  let text_of parts =
    String.concat ""
      (List.map
         (function RA.Text t -> t | RA.Other j -> Json.to_string j)
         parts)
  in
  Json.Object
    [ ( "messages",
        Json.Array
          (List.map
             (fun (m : RA.message) ->
               Json.Object
                 [ ("role", Json.String m.RA.role);
                   ("text", Json.String (text_of m.RA.content)) ])
             messages) );
      ( "tools",
        Json.Array (List.map (fun (t : RA.tool) -> Json.String t.RA.name) tools) )
    ]

let proto_step usage frame =
  if frame = "finish" then
    [ Turn.Finish
        { finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
          usage; native = None } ]
  else if String.length frame >= 5 && String.sub frame 0 5 = "text:" then
    [ Turn.Text_delta
        { id = "t1";
          text = String.sub frame 5 (String.length frame - 5); native = None } ]
  else if frame = "raw" then [ Turn.Raw Message.Null ]
  else if frame = "tool" then
    [ Turn.Tool_call
        { id = "c1"; name = "f"; namespace = None;
          input = Message.Object []; providerExecuted = None; native = None } ]
  else []

let proto_echo : (Json.t, string, unit) RA.protocol =
  { RA.id = "echo"; body_from = proto_body_from; body_json = (fun b -> b);
    frame = String.split_on_char '\n'; initial = (fun () -> ());
    step = (fun () f -> ((), proto_step None f)) }

let proto_semi : (Json.t, string, unit) RA.protocol =
  { proto_echo with RA.id = "semi"; frame = String.split_on_char ';' }

let proto_silent : (Json.t, string, unit) RA.protocol =
  { proto_echo with RA.id = "silent"; frame = (fun _ -> []) }

let proto_usage : (Json.t, string, unit) RA.protocol =
  { proto_echo with
    RA.id = "usage";
    step =
      (fun () f ->
        ( (),
          proto_step
            (Some
               { Turn.empty_usage with
                 inputTokens = Some 3.; outputTokens = Some 7. })
            f )) }

let ra_error_s (e : RA.error) =
  e.RA.tag ^ ":" ^ esc e.RA.message ^ ":" ^ opt_str e.RA.problem ^ ":"
  ^ opt_str e.RA.route

let content_s = function
  | Message.Text t -> "text:" ^ esc t.text ^ ":" ^ native_s t.native
  | Message.Reasoning r -> "reasoning:" ^ esc r.text ^ ":" ^ native_s r.native
  | Message.Compaction_part c ->
      "compaction:" ^ c.provider ^ ":" ^ opt_str c.id ^ ":"
      ^ opt_str c.encrypted ^ ":" ^ opt_str c.text
  | Message.Tool t ->
      let state_s =
        match t.state with
        | Message.Streaming s -> "streaming:" ^ esc s.input
        | Message.Running r ->
            "running:" ^ msg_s (Message.Object r.input) ^ ":"
            ^ msg_s (Message.Object r.metadata)
        | Message.Completed c ->
            "completed:" ^ msg_s (Message.Object c.input) ^ ":["
            ^ String.concat ","
                (List.map
                   (function
                     | Message.ToolText tt -> "text:" ^ esc tt.text
                     | Message.ToolFile f ->
                         "file:" ^ f.uri ^ "/" ^ f.mime ^ "/" ^ opt_str f.name)
                   c.content)
            ^ "]:" ^ metadata_s c.metadata
        | Message.Error e ->
            "error:" ^ esc e.error.Message.message ^ ":"
            ^ msg_s (Message.Object e.input)
      in
      "tool:" ^ t.id ^ "/" ^ t.name ^ ":" ^ opt_bool t.executed ^ ":"
      ^ native_s t.native ^ ":" ^ state_s

let () =
  case "route-compile";
  let api = RA.http ~name:"chat" ~kind:"http" ~protocol:proto_echo ~path:"/v1" in
  let model : (Json.t, string, unit) RA.model =
    { RA.id = "m1"; provider = "prov"; api }
  in
  let req = RA.request ~model ~prompt:"hello" in
  line
    (match RA.compile req with
     | Ok p -> "ok " ^ p.RA.api ^ " " ^ p.RA.url ^ " " ^ json_s p.RA.body
     | Error e -> "err " ^ ra_error_s e);
  let api2 = RA.with_base_url api "https://h" in
  let model2 = { model with RA.api = api2 } in
  let req2 = RA.request ~model:model2 ~prompt:"hello" in
  line
    (match RA.compile req2 with
     | Ok p -> "ok " ^ p.RA.api ^ " " ^ p.RA.url ^ " " ^ json_s p.RA.body
     | Error e -> "err " ^ ra_error_s e);
  line
    (match RA.compile req with
     | Ok _ -> "ok"
     | Error e -> "err " ^ ra_error_s e);
  let req3 =
    { req2 with
      RA.messages =
        [ { RA.role = "user";
            content = [ RA.Text "a"; RA.Other (j "{\"k\":1}"); RA.Text "b" ] };
          { RA.role = "system"; content = [ RA.Text "s" ] } ];
      tools = [ { RA.name = "f"; description = "d" } ] }
  in
  line
    (match RA.compile req3 with
     | Ok p -> "ok " ^ json_s p.RA.body
     | Error e -> "err " ^ ra_error_s e);
  case "route-terminal";
  let term evs =
    line
      (match RA.require_terminal ~route:"chat" evs with
       | Ok evs -> "ok [" ^ String.concat "," (List.map event_s evs) ^ "]"
       | Error e -> "err " ^ ra_error_s e)
  in
  let fin =
    Turn.Finish
      { finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
        usage = None; native = None }
  in
  let td = Turn.Text_delta { id = "t"; text = "x"; native = None } in
  term [ fin ];
  term [ fin; Turn.Raw Message.Null ];
  term [ fin; td ];
  term [ td ];
  term [];
  term [ Turn.Raw Message.Null ];
  term [ td; fin; Turn.Raw Message.Null; Turn.Raw (Message.String "done") ];
  term
    [ Turn.Step_finish
        { index = 0;
          finish = { Turn.reason = Turn.Stop; detail = None; raw = None };
          usage = None; native = None } ];
  case "route-stream";
  let send_of rows ~url ~body =
    match List.find_opt (fun (u, b, _) -> u = url && b = body) rows with
    | Some (_, _, r) -> r
    | None -> ""
  in
  let stream_s proto response =
    let api = RA.with_base_url (RA.http ~name:"chat" ~kind:"http" ~protocol:proto ~path:"/v1") "https://h" in
    let model : (Json.t, string, unit) RA.model =
      { RA.id = "m1"; provider = "prov"; api }
    in
    let req = RA.request ~model ~prompt:"hello" in
    let body =
      match RA.compile req with Ok p -> Json.to_string p.RA.body | Error _ -> ""
    in
    let rows = [ ("https://h/v1", body, response) ] in
    line
      (match RA.stream ~send:(send_of rows) req with
       | Ok evs -> "ok [" ^ String.concat "," (List.map event_s evs) ^ "]"
       | Error e -> "err " ^ ra_error_s e)
  in
  stream_s proto_echo "text:hi\nfinish";
  stream_s proto_echo "text:hi";
  stream_s proto_echo "";
  stream_s proto_echo "finish\ntext:late";
  stream_s proto_echo "tool\ntext:x\nfinish\nraw";
  stream_s proto_echo "unknown\nfinish";
  stream_s proto_semi "text:hi;finish";
  stream_s proto_semi "text:hi\nfinish";
  stream_s proto_silent "finish";
  stream_s proto_usage "text:hi\nfinish";
  case "route-generate";
  let gen_s proto response =
    let api = RA.with_base_url (RA.http ~name:"chat" ~kind:"http" ~protocol:proto ~path:"/v1") "https://h" in
    let model : (Json.t, string, unit) RA.model =
      { RA.id = "m1"; provider = "prov"; api }
    in
    let req = RA.request ~model ~prompt:"hello" in
    let body =
      match RA.compile req with Ok p -> Json.to_string p.RA.body | Error _ -> ""
    in
    let rows = [ ("https://h/v1", body, response) ] in
    line
      (match RA.generate ~send:(send_of rows) req with
       | Error e -> "err " ^ ra_error_s e
       | Ok r ->
           "ok finish=" ^ finish_s r.Turn.finish ^ " usage="
           ^ opt_usage_s r.Turn.usage ^ " tokens=in:"
           ^ string_of_float r.Turn.tokens.Message.input ^ ",out:"
           ^ string_of_float r.Turn.tokens.Message.output ^ ",rs:"
           ^ string_of_float r.Turn.tokens.Message.reasoning ^ ",cr:"
           ^ string_of_float r.Turn.tokens.Message.cache_read ^ ",cw:"
           ^ string_of_float r.Turn.tokens.Message.cache_write ^ " content=["
           ^ String.concat "," (List.map content_s r.Turn.content)
           ^ "] invalid=["
           ^ String.concat ","
               (List.map (fun (i, n, raw) -> i ^ "/" ^ n ^ ":" ^ esc raw) r.Turn.invalid)
           ^ "]")
  in
  gen_s proto_echo "text:hi\nfinish";
  gen_s proto_echo "tool\nfinish";
  gen_s proto_echo "text:hi";
  gen_s proto_usage "text:hi\nfinish";
  gen_s proto_silent "finish";
  gen_s proto_echo "finish";
  gen_s proto_semi "text:a;text:b;finish"
