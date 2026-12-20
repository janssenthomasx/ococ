(* Differential oracle for provider_compact: compiles the real
   lib/provider_compact.ml (oracle_src/provider_compact.ml)
   against verbatim dependency extracts and scripted transport
   / wire-body surfaces; mirrors provider_compact_harness.sla
   case for case. *)

module PC = Provider_compact
module M = Message

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let raw label value = Printf.printf "%s=%s\n" label value
let bool_s b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> esc s
let opt_i = function None -> "-" | Some i -> string_of_int i
let float_bits f =
  match Float.classify_float f with
  | FP_nan -> "nan"
  | _ -> Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let opt_f = function None -> "-" | Some f -> float_bits f
let pairs_s ps =
  String.concat "," (List.map (fun (k, v) -> esc k ^ ":" ^ esc v) ps)
let http_s = function
  | None -> "-"
  | Some (h : Provider_error.http_context) ->
      Printf.sprintf "%s|%d|%s" (esc h.url) h.status (pairs_s h.headers)
let error_s (e : PC.error) =
  String.concat "|"
    [ esc e.message; esc e.problem; opt_i e.status; opt_s e.code;
      opt_i e.retry_after_ms; opt_s e.body; http_s e.http;
      opt_s e.cause ]
let auth_s = function
  | Provider_transport.No_auth -> "none"
  | Provider_transport.Bearer k -> "bearer:" ^ esc k
  | Provider_transport.Header (n, s) -> "header:" ^ esc n ^ ":" ^ esc s
  | Provider_transport.Api_key r ->
      "api_key:" ^ esc r.header ^ ":" ^ esc r.prefix ^ ":" ^ esc r.key
let timeouts_s (t : Provider_transport.timeouts) =
  String.concat "," [ opt_i t.total_ms; opt_i t.headers_ms; opt_i t.chunk_ms ]
let encoding_s = function
  | None -> "-"
  | Some Ai_core.Request_encoding.Zstd -> "zstd"
  | Some Ai_core.Request_encoding.Gzip -> "gzip"
  | Some Ai_core.Request_encoding.None_encoding -> "none"
let request_s (r : Provider_transport.request) =
  String.concat "|"
    [ esc r.url; esc r.body; pairs_s r.headers; auth_s r.auth;
      timeouts_s r.timeouts; esc r.curl_path; esc r.method_;
      esc r.content_type; encoding_s r.encoding ]
let usage_s = function
  | None -> "-"
  | Some (u : Turn.usage) ->
      String.concat ","
        [ opt_f u.contextTokens; opt_f u.inputTokens;
          opt_f u.outputTokens; opt_f u.nonCachedInputTokens;
          opt_f u.cacheReadInputTokens; opt_f u.cacheWriteInputTokens;
          opt_f u.reasoningTokens; opt_f u.totalTokens;
          opt_f u.cost_usd; opt_s u.cost_source ]
let part_s (p : Ai_core.Compaction.part) =
  let repr =
    match p.representation with
    | Turn.Encrypted e -> "enc:" ^ esc e
    | Turn.Summary s -> "sum:" ^ opt_s s
  in
  String.concat "|" [ esc p.provider; opt_s p.id; repr ]
let asset_s (a : Ai_core.Media.asset) =
  let src =
    match a.source with
    | Ai_core.Media.Bytes r -> "bytes:" ^ esc r.data ^ ":" ^ esc r.media_type
    | Ai_core.Media.Base64 r ->
        "base64:" ^ esc r.data ^ ":" ^ esc r.media_type
    | Ai_core.Media.Url r ->
        "url:" ^ esc r.url ^ ":" ^ opt_s r.media_type ^ ":"
        ^ opt_f r.expires_at
    | Ai_core.Media.Ref r ->
        "ref:" ^ esc r.provider ^ ":" ^ esc r.id ^ ":"
        ^ opt_s r.media_type
  in
  src ^ "@" ^ esc a.media_type
let content_part_s = function
  | Ai_core.Content_part.Text t -> "text:" ^ esc t
  | Ai_core.Content_part.Media r ->
      "media:" ^ asset_s r.asset ^ ":" ^ opt_s r.filename ^ ":"
      ^ (match r.native with
         | None -> "-"
         | Some j -> esc (Provider_openai.json_to_string j))
let replacement_s = function
  | PC.Assistant_compaction p -> "compaction:" ^ part_s p
  | PC.Assistant_reasoning r ->
      "reasoning:" ^ esc r.text ^ ":" ^ opt_s r.item_id ^ ":"
      ^ opt_s r.encrypted_content
  | PC.User_parts parts ->
      "user:[" ^ String.concat ";" (List.map content_part_s parts) ^ "]"
  | PC.Assistant_text t -> "assistant:" ^ esc t
let endpoint_resp_s (r : PC.endpoint_response) =
  "[" ^ String.concat ";" (List.map replacement_s r.replacement)
  ^ "] usage=" ^ usage_s r.usage
let trigger_resp_s (r : PC.trigger_response) =
  part_s r.checkpoint ^ " id=" ^ esc r.response_id ^ " usage="
  ^ usage_s r.usage
let json_s j = esc (Provider_openai.json_to_string j)

(* constructors *)
let obj fields = M.Object fields
let str s = M.String s
let req body : Provider_responses.request = { body_json = body }

let captured : Provider_transport.request option ref = ref None
let calls = ref 0
let reset_capture () =
  captured := None;
  calls := 0;
  Provider_transport.last_request := None;
  Provider_transport.send_calls := 0
let capture_s () =
  let request =
    match !captured with
    | Some _ as r -> r
    | None -> !Provider_transport.last_request
  in
  Printf.sprintf "calls=%d req=%s" (!calls + !Provider_transport.send_calls)
    (match request with None -> "-" | Some r -> request_s r)

let full_transport_error : Provider_transport.error =
  { message = "boom\tmsg"; problem = "rate-limit"; status = Some 429;
    code = Some "slow_down"; retry_after_ms = Some 1500; retryable = true;
    scope = Some "headers"; timeout_ms = Some 300000;
    headers = [ ("retry-after", "2") ]; body = Some "{\"e\":1}";
    http =
      Some
        { Provider_error.url = "https://api.example/v1/responses";
          status = 429; headers = [ ("x-req", "r1") ] };
    cause = Some "curl exit 28"; delivery = Some "ambiguous";
    operation = Some "read" }

let script_collect result : PC.config -> PC.config =
 fun config ->
  { config with
    send_collect =
      Some
        (fun request ->
          incr calls;
          captured := Some request;
          result) }
let script_payloads result : PC.config -> PC.config =
 fun config ->
  { config with
    send_payloads =
      Some
        (fun request ->
          incr calls;
          captured := Some request;
          result) }

let apis =
  [ ("openai", PC.Openai_responses); ("xai", PC.Xai_responses);
    ("azure", PC.Azure_responses);
    ("unsup", PC.Unsupported_api { provider = "acme"; route = "chat" });
    ("unsup2", PC.Unsupported_api { provider = ""; route = "" }) ]
let mechanisms =
  [ ("none", None); ("endpoint", Some "endpoint");
    ("trigger", Some "trigger"); ("bogus", Some "bogus");
    ("empty", Some ""); ("case", Some "Trigger") ]

let () =
  (* capabilities / provider / route / can_compact / unsupported *)
  List.iter
    (fun (aname, api) ->
      let caps = PC.capabilities api in
      raw ("caps_" ^ aname)
        (bool_s caps.endpoint ^ "," ^ bool_s caps.trigger ^ ","
        ^ esc (PC.provider_of api) ^ "," ^ esc (PC.route_of api));
      List.iter
        (fun (mname, mechanism) ->
          raw ("can_" ^ aname ^ "_" ^ mname)
            (bool_s (PC.can_compact ?mechanism api));
          raw ("unsup_" ^ aname ^ "_" ^ mname)
            (error_s (PC.unsupported_error api mechanism)))
        mechanisms)
    apis;
  raw "invalid_request" (error_s (PC.invalid_request "bad\ninput"));
  raw "invalid_output_none" (error_s (PC.invalid_output "oops"));
  raw "invalid_output_status"
    (error_s (PC.invalid_output ~status:502 "oops"));
  raw "transport_error" (error_s (PC.transport_error full_transport_error));

  (* default_config + make_transport *)
  let dc = PC.default_config ~base_url:"https://api.example/v1" in
  raw "default_config"
    (String.concat "|"
       [ esc dc.base_url; pairs_s dc.headers; auth_s dc.auth;
         timeouts_s dc.timeouts; esc dc.curl_path; encoding_s dc.encoding;
         bool_s (dc.send_collect <> None);
         bool_s (dc.send_payloads <> None) ]);
  let body_json =
    obj
      [ ("model", str "m-1"); ("temp", M.Float 0.5);
        ("whole", M.Float 2.0); ("big", M.Float 1e30);
        ("small", M.Float 1e-7); ("negzero", M.Float (-0.0));
        ("int", M.Int (-42)); ("t", M.Bool true); ("f", M.Bool false);
        ("n", M.Null);
        ("s", str "a\"b\\c\nd\te\001f\195\169");
        ("arr", M.Array [ M.Int 1; str "x" ]) ]
  in
  let auths =
    [ ("none", Provider_transport.No_auth);
      ("bearer", Provider_transport.Bearer "sk-secret");
      ("header", Provider_transport.Header ("x-api-key", "k2"));
      ("apikey", Provider_transport.Api_key
          { header = "authorization"; prefix = "Bearer "; key = "k3" });
      ("apikey2", Provider_transport.Api_key
          { header = "x-key"; prefix = ""; key = "" }) ]
  in
  List.iter
    (fun (name, auth) ->
      let config =
        { dc with headers = [ ("x-a", "1"); ("x-b", "2") ]; auth;
          timeouts =
            { total_ms = Some 5000; headers_ms = None;
              chunk_ms = Some 0 };
          curl_path = "/usr/bin/curl";
          encoding = Some Ai_core.Request_encoding.Gzip }
      in
      raw ("transport_" ^ name)
        (request_s
           (PC.make_transport config ~url:"https://u/v1/responses/compact"
              ~body:body_json)))
    auths;
  List.iter
    (fun (name, encoding) ->
      raw ("transport_enc_" ^ name)
        (request_s
           (PC.make_transport { dc with encoding }
              ~url:"https://u" ~body:(obj []))))
    [ ("none", None); ("zstd", Some Ai_core.Request_encoding.Zstd);
      ("gzip", Some Ai_core.Request_encoding.Gzip);
      ("none_enc", Some Ai_core.Request_encoding.None_encoding) ];
  (* surrogate sanitization in the JSON body *)
  let cesu = "a\xed\xa0\x80b\xed\xb0\x80c\xed\xa0\x80\xed\xb0\x80d\xc3\xa9e\xff f" in
  raw "transport_cesu"
    (request_s
       (PC.make_transport dc ~url:"https://u"
          ~body:(obj [ ("s", str cesu) ])));
  raw "json_to_string" (json_s body_json);
  List.iter
    (fun (name, f) ->
      raw ("json_float_" ^ name) (json_s (M.Float f)))
    [ ("zero", 0.0); ("negzero", -0.0); ("one", 1.0); ("half", 0.5);
      ("third", 1.0 /. 3.0); ("big", 1e30); ("huge", 1.7976931348623157e308);
      ("tiny", 5e-324); ("exp", 1234567.0); ("exp2", 12345678.0);
      ("g1", 0.0001); ("g2", 0.00001); ("inf", infinity);
      ("neginf", neg_infinity); ("nan", nan); ("pi", 3.141592653589793) ];

  (* urls *)
  let urls =
    [ "https://api.example/v1"; "https://api.example/v1/";
      "https://api.example/v1///"; "https://api.example/v1/responses";
      "https://api.example/v1/responses/";
      "  https://api.example/v1  "; "\thttps://x/responses\n";
      ""; "/"; "///"; "responses"; "/responses"; "https://x/Responses";
      "https://x/responses2"; "https://x/a/responses/b" ]
  in
  List.iteri
    (fun i u ->
      line (Printf.sprintf "compact_url_%d" i) (PC.compact_url u);
      line (Printf.sprintf "responses_url_%d" i) (PC.responses_url u))
    urls;

  (* endpoint_fields / overlay / endpoint_body *)
  List.iter
    (fun key ->
      raw ("endpoint_field_" ^ key)
        (bool_s (List.mem key PC.endpoint_fields)))
    [ "model"; "input"; "instructions"; "previous_response_id";
      "service_tier"; "reasoning"; "text"; "include";
      "parallel_tool_calls"; "tools"; "prompt_cache_key";
      "prompt_cache_retention"; "prompt_cache_options"; "stream";
      "store"; "temperature"; "model2"; ""; "MODEL" ];
  let full_body =
    obj
      [ ("model", str "m"); ("stream", M.Bool true);
        ("input", M.Array [ obj [ ("role", str "user") ] ]);
        ("temperature", M.Float 0.7); ("instructions", str "be terse");
        ("store", M.Bool false); ("tools", M.Array []);
        ("model", str "m-dup"); ("reasoning", obj [ ("effort", str "low") ]) ]
  in
  let overlays =
    [ ("none", None); ("null", Some M.Null); ("arr", Some (M.Array []));
      ("str", Some (str "x"));
      ("obj", Some (obj [ ("stream", M.Bool true); ("store", M.Bool true);
                           ("model", str "m2"); ("temperature", M.Float 1.0);
                           ("text", obj [ ("format", str "json") ]) ]));
      ("dup", Some (obj [ ("model", str "first"); ("input", M.Array []);
                           ("model", str "second") ]));
      ("empty", Some (obj [])) ]
  in
  List.iter
    (fun (name, overlay) ->
      raw ("overlay_" ^ name)
        (json_s (M.Object (PC.compact_overlay overlay)));
      raw ("endpoint_body_" ^ name)
        (json_s (PC.endpoint_body ?overlay (req full_body))))
    overlays;
  List.iter
    (fun (name, body) ->
      raw ("endpoint_body_shape_" ^ name)
        (json_s (PC.endpoint_body ~overlay:(obj [ ("model", str "ov") ])
                   (req body))))
    [ ("arr", M.Array [ M.Int 1 ]); ("str", str "x"); ("null", M.Null);
      ("int", M.Int 3); ("empty_obj", obj []) ];

  (* replay_media *)
  List.iteri
    (fun i (value, fallback) ->
      raw (Printf.sprintf "replay_%d" i)
        (asset_s (PC.replay_media value fallback)))
    [ ("data:image/png;base64,iVBORw==", "image/*");
      ("DATA:IMAGE/PNG;BASE64,AAAA", "image/*");
      ("data:image/png;charset=utf-8;base64,AAAA", "image/*");
      ("data:;base64,AAAA", "image/*");
      ("data:image/png,AAAA", "image/*");
      ("data:image/png;base64", "image/*");
      ("data:image/png;;base64,AAAA", "image/*");
      ("data:image/png;base64,", "image/*");
      ("data:,AAAA", "image/*");
      ("http://example.com/a.png", "image/*");
      ("HTTPS://example.com/a.png", "application/octet-stream");
      ("http:/one-slash", "image/*");
      ("ftp://example.com/a", "image/*");
      ("aGVsbG8=", "image/*"); ("", "image/*");
      ("data:text/plain;base64;charset=x,SGVsbG8=", "text/*") ];

  (* replacement_part / replacement_of_item *)
  let part_cases =
    [ ("user", obj [ ("type", str "input_text"); ("text", str "hi") ]);
      ("assistant", obj [ ("type", str "output_text"); ("text", str "yo") ]);
      ("user", obj [ ("type", str "output_text"); ("text", str "yo") ]);
      ("user", obj [ ("type", str "input_text") ]);
      ("user", obj [ ("type", str "input_text"); ("text", M.Int 1) ]);
      ("user", obj [ ("type", str "input_image");
                     ("image_url", str "data:image/gif;base64,R0lG") ]);
      ("assistant", obj [ ("type", str "input_image");
                          ("image_url", str "http://x/y.png") ]);
      ("user", obj [ ("type", str "input_image") ]);
      ("user", obj [ ("type", str "input_file");
                     ("file_url", str "https://x/f.pdf");
                     ("filename", str "f.pdf") ]);
      ("user", obj [ ("type", str "input_file");
                     ("file_data", str "data:application/pdf;base64,JVBER");
                     ("filename", M.Int 3) ]);
      ("user", obj [ ("type", str "input_file");
                     ("file_url", M.Int 1); ("file_data", str "QUJD") ]);
      ("user", obj [ ("type", str "input_file") ]);
      ("assistant", obj [ ("type", str "input_file");
                          ("file_url", str "https://x/f") ]);
      ("user", obj [ ("type", str "audio") ]);
      ("user", obj []); ("user", M.Array []); ("user", str "x") ]
  in
  List.iteri
    (fun i (role, part) ->
      raw (Printf.sprintf "repl_part_%d" i)
        (match PC.replacement_part ~role part with
         | Ok p -> "ok:" ^ content_part_s p
         | Error e -> "err:" ^ esc e))
    part_cases;
  let item_cases =
    [ obj [ ("type", str "compaction"); ("id", str "c1");
            ("encrypted_content", str "ENC") ];
      obj [ ("type", str "compaction"); ("encrypted_content", str "") ];
      obj [ ("type", str "compaction"); ("id", M.Int 1) ];
      obj [ ("type", str "reasoning");
            ("summary", M.Array [ obj [ ("text", str "th") ];
                                  obj [ ("type", str "summary_text") ];
                                  obj [ ("text", str "ink") ]; M.Int 1 ]);
            ("id", str "r1"); ("encrypted_content", str "RENC") ];
      obj [ ("type", str "reasoning") ];
      obj [ ("type", str "reasoning"); ("summary", M.Array []) ];
      obj [ ("type", str "reasoning"); ("summary", str "nope");
            ("id", M.Int 2) ];
      obj [ ("type", str "message"); ("role", str "developer");
            ("content", M.Array [ obj [ ("type", str "input_text");
                                        ("text", str "dev") ] ]) ];
      obj [ ("type", str "message"); ("role", str "user");
            ("content", M.Array
               [ obj [ ("type", str "input_text"); ("text", str "q") ];
                 obj [ ("type", str "input_image");
                       ("image_url", str "https://x/i.png") ] ]) ];
      obj [ ("type", str "message"); ("role", str "assistant");
            ("content", M.Array
               [ obj [ ("type", str "output_text"); ("text", str "a") ];
                 obj [ ("type", str "input_text"); ("text", str "b") ] ]) ];
      obj [ ("type", str "message"); ("role", str "system");
            ("content", M.Array [ obj [ ("type", str "input_text");
                                        ("text", str "s") ] ]) ];
      obj [ ("type", str "message"); ("role", str "user");
            ("content", M.Array []) ];
      obj [ ("type", str "message"); ("role", str "user") ];
      obj [ ("type", str "message"); ("role", str "user");
            ("content", str "x") ];
      obj [ ("type", str "message");
            ("content", M.Array [ obj [ ("type", str "input_text");
                                        ("text", str "s") ] ]) ];
      obj [ ("type", str "function_call"); ("name", str "f") ];
      obj []; M.Array []; M.Null;
      obj [ ("type", str "message"); ("role", str "assistant");
            ("content", M.Array [ obj [ ("type", str "input_image");
                                        ("image_url", str "http://x") ] ]) ] ]
  in
  List.iteri
    (fun i item ->
      raw (Printf.sprintf "repl_item_%d" i)
        (match PC.replacement_of_item ~provider:"openai" item with
         | Ok None -> "none"
         | Ok (Some m) -> "some:" ^ replacement_s m
         | Error e -> "err:" ^ esc e))
    item_cases;

  (* parse_endpoint_response *)
  let window_text =
    "{\"object\":\"response.compaction\",\"output\":["
    ^ "{\"type\":\"message\",\"role\":\"developer\",\"content\":[{\"type\":\"input_text\",\"text\":\"dev\"}]},"
    ^ "{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"q\"},{\"type\":\"input_image\",\"image_url\":\"data:image/png;base64,AA==\"}]},"
    ^ "{\"type\":\"reasoning\",\"id\":\"r1\",\"summary\":[{\"text\":\"th\"}],\"encrypted_content\":\"RE\"},"
    ^ "{\"type\":\"compaction\",\"id\":\"c1\",\"encrypted_content\":\"ENC\"},"
    ^ "{\"type\":\"message\",\"role\":\"assistant\",\"content\":[{\"type\":\"output_text\",\"text\":\"ans\"}]}"
    ^ "],\"usage\":{\"input_tokens\":100,\"output_tokens\":20,"
    ^ "\"input_tokens_details\":{\"cached_tokens\":30,\"cache_write_tokens\":10},"
    ^ "\"output_tokens_details\":{\"reasoning_tokens\":5}}}"
  in
  let endpoint_texts =
    [ window_text; ""; "not json"; "{}"; "[]"; "null"; "42";
      "{\"object\":\"response\",\"output\":[]}";
      "{\"object\":\"response.compaction\"}";
      "{\"object\":\"response.compaction\",\"output\":{}}";
      "{\"object\":\"response.compaction\",\"output\":[]}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"message\",\"role\":\"developer\",\"content\":[{\"type\":\"input_text\",\"text\":\"d\"}]}]}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"bogus\"}]}";
      window_text ^ " trailing";
      "  " ^ window_text ^ "\n";
      "{\"object\":\"response.compaction\",\"object\":\"other\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}]}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":null}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":\"x\"}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"input_tokens\":10.5,\"output_tokens\":\"x\",\"total_tokens\":99}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"input_tokens\":10,\"input_tokens_details\":{\"cached_tokens\":25}}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"cost\":0.25,\"copilot_usage\":{\"total_nano_aiu\":50000000000}}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"cost\":-1,\"copilot_usage\":{\"total_nano_aiu\":50000000000}}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"copilot_usage\":{\"total_nano_aiu\":-5}}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"\\u0041\\ud83d\\ude00\\ud800x\\udc00\"}]},{\"type\":\"compaction\",\"encrypted_content\":\"E\"}]}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"\\u00zz\"}]}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"input_tokens\":9999999999999999999999,\"output_tokens\":1e999}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"input_tokens\":-0,\"output_tokens\":-0.0}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}],\"usage\":{\"input_tokens\":1_000}}";
      "{\"object\":\"response.compaction\",\"output\":[{\"type\":\"compaction\",\"encrypted_content\":\"\\u1_23\"}]}";
      "{\"object\":\"response.compaction\",\"output\":[[[[[[[[[[\"deep\"]]]]]]]]]]}" ]
  in
  List.iteri
    (fun i text ->
      raw (Printf.sprintf "parse_endpoint_%d" i)
        (match PC.parse_endpoint_response ~provider:"xai" ~status:200 text with
         | Ok r -> "ok:" ^ endpoint_resp_s r
         | Error e -> "err:" ^ error_s e))
    endpoint_texts;
  raw "parse_endpoint_nostatus"
    (match PC.parse_endpoint_response ~provider:"azure" "junk" with
     | Ok r -> "ok:" ^ endpoint_resp_s r
     | Error e -> "err:" ^ error_s e);

  (* compact_endpoint *)
  let endpoint_config result =
    script_collect result
      { dc with base_url = "https://api.example/v1/responses/";
        headers = [ ("authorization", "Bearer x") ] }
  in
  let run_endpoint name config api overlay =
    reset_capture ();
    let result =
      PC.compact_endpoint config api ?overlay (req full_body)
    in
    raw name
      ((match result with
        | Ok r -> "ok:" ^ endpoint_resp_s r
        | Error e -> "err:" ^ error_s e)
       ^ " " ^ capture_s ())
  in
  run_endpoint "compact_endpoint_ok"
    (endpoint_config (Ok ({ status = 200; headers = [ ("x", "y") ] },
                          window_text)))
    PC.Openai_responses
    (Some (obj [ ("model", str "m2"); ("stream", M.Bool true) ]));
  run_endpoint "compact_endpoint_err"
    (endpoint_config (Error full_transport_error))
    PC.Xai_responses None;
  run_endpoint "compact_endpoint_azure"
    (endpoint_config (Ok ({ status = 201; headers = [] }, window_text)))
    PC.Azure_responses None;
  run_endpoint "compact_endpoint_unsup"
    (endpoint_config (Ok ({ status = 200; headers = [] }, window_text)))
    (PC.Unsupported_api { provider = "acme"; route = "chat" }) None;
  run_endpoint "compact_endpoint_badjson"
    (endpoint_config (Ok ({ status = 500; headers = [] }, "<html>")))
    PC.Openai_responses None;
  (* default send_collect path (scripted host) *)
  reset_capture ();
  Provider_transport.script_collect :=
    (fun _ -> Ok ({ status = 200; headers = [] }, window_text));
  let default_result =
    PC.compact_endpoint dc PC.Openai_responses (req full_body) in
  raw "compact_endpoint_default"
    ((match default_result with
      | Ok r -> "ok:" ^ endpoint_resp_s r
      | Error e -> "err:" ^ error_s e)
     ^ " " ^ capture_s ());
  reset_capture ();
  Provider_transport.script_collect := (fun _ -> Error full_transport_error);
  let default_result =
    PC.compact_endpoint dc PC.Openai_responses (req full_body) in
  raw "compact_endpoint_default_err"
    ((match default_result with
      | Ok r -> "ok:" ^ endpoint_resp_s r
      | Error e -> "err:" ^ error_s e)
     ^ " " ^ capture_s ());

  (* trigger_body *)
  let trigger_req_body =
    obj
      [ ("model", str "m");
        ("input", M.Array [ obj [ ("role", str "user") ] ]);
        ("stream", M.Bool true); ("store", M.Bool false) ]
  in
  List.iter
    (fun (name, overlay) ->
      raw ("trigger_body_" ^ name)
        (match PC.trigger_body ?overlay (req trigger_req_body) with
         | Ok j -> "ok:" ^ json_s j
         | Error e -> "err:" ^ error_s e))
    [ ("none", None); ("empty", Some (obj []));
      ("input", Some (obj [ ("input", M.Array []) ]));
      ("prev", Some (obj [ ("previous_response_id", str "r") ]));
      ("conv", Some (obj [ ("conversation", str "c") ]));
      ("stream_true", Some (obj [ ("stream", M.Bool true) ]));
      ("stream_false", Some (obj [ ("stream", M.Bool false) ]));
      ("stream_str", Some (obj [ ("stream", str "yes") ]));
      ("stream_null", Some (obj [ ("stream", M.Null) ]));
      ("nonobj", Some (M.Array []));
      ("both_bad", Some (obj [ ("input", M.Array []);
                               ("stream", M.Bool false) ])) ];
  List.iter
    (fun (name, body) ->
      raw ("trigger_body_shape_" ^ name)
        (match PC.trigger_body (req body) with
         | Ok j -> "ok:" ^ json_s j
         | Error e -> "err:" ^ error_s e))
    [ ("no_input", obj [ ("model", str "m") ]);
      ("input_str", obj [ ("input", str "x") ]);
      ("dup_input", obj [ ("input", M.Array [ M.Int 1 ]);
                           ("input", M.Array [ M.Int 2 ]) ]);
      ("arr", M.Array []); ("str", str "x"); ("null", M.Null) ];

  (* parse_trigger_payloads *)
  let created id =
    Printf.sprintf
      "{\"type\":\"response.created\",\"response\":{\"id\":\"%s\"}}" id
  in
  let done_item index id encrypted =
    Printf.sprintf
      "{\"type\":\"response.output_item.done\",\"output_index\":%d,\"item\":{\"type\":\"compaction\",\"id\":\"%s\",\"encrypted_content\":\"%s\"}}"
      index id encrypted
  in
  let completed id output usage =
    Printf.sprintf
      "{\"type\":\"response.completed\",\"response\":{\"id\":\"%s\",\"status\":\"completed\",\"output\":%s,\"usage\":%s}}"
      id output usage
  in
  let comp_item id encrypted =
    Printf.sprintf
      "{\"type\":\"compaction\",\"id\":\"%s\",\"encrypted_content\":\"%s\"}"
      id encrypted
  in
  let payload_cases : (string * string list) list =
    [ ("empty", []);
      ("garbage", [ "junk"; ""; "[]" ]);
      ("happy", [ created "resp1"; done_item 0 "c1" "ENC";
                  completed "resp1"
                    ("[" ^ comp_item "c1" "ENC" ^ "]")
                    "{\"input_tokens\":10,\"output_tokens\":2}" ]);
      ("completed_only",
       [ completed "resp2" ("[" ^ comp_item "c9" "E9" ^ "]") "null" ]);
      ("no_checkpoint",
       [ created "r"; completed "r" "[]" "null" ]);
      ("two_checkpoints",
       [ completed "r"
           ("[" ^ comp_item "a" "E1" ^ "," ^ comp_item "b" "E2" ^ "]")
           "null" ]);
      ("changed",
       [ done_item 0 "c1" "ENC1";
         completed "r" ("[" ^ comp_item "c1" "ENC2" ^ "]") "null" ]);
      ("missing_enc",
       [ "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"compaction\",\"id\":\"c1\"}}" ]);
      ("empty_enc", [ done_item 0 "c1" "" ]);
      ("multi_slot",
       [ done_item 0 "c1" "ENC"; done_item 1 "c1" "ENC" ]);
      ("same_slot_repeat",
       [ done_item 0 "c1" "ENC"; done_item 0 "c1" "ENC";
         completed "r" ("[" ^ comp_item "c1" "ENC" ^ "]") "null" ]);
      ("id_change", [ created "a"; created "b" ]);
      ("id_change_completed",
       [ created "a"; completed "b" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("error_event",
       [ "{\"type\":\"error\",\"error\":{\"message\":\"kaput\"}}" ]);
      ("failed_resp_error",
       [ "{\"type\":\"response.failed\",\"response\":{\"id\":\"r\",\"error\":{\"message\":\"nope\"}}}" ]);
      ("failed_both",
       [ "{\"type\":\"response.failed\",\"error\":{\"message\":\"top\"},\"response\":{\"error\":{\"message\":\"nested\"}}}" ]);
      ("failed_nomsg", [ "{\"type\":\"response.failed\"}" ]);
      ("error_nonstring",
       [ "{\"type\":\"error\",\"error\":{\"message\":42}}" ]);
      ("error_nonobj", [ "{\"type\":\"error\",\"error\":\"str\"}" ]);
      ("incomplete", [ "{\"type\":\"response.incomplete\"}" ]);
      ("added_ignored",
       [ "{\"type\":\"response.output_item.added\",\"output_index\":0,\"item\":{\"type\":\"compaction\",\"id\":\"c\",\"encrypted_content\":\"E\"}}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("unknown_type",
       [ "{\"type\":\"response.output_text.delta\",\"delta\":\"hi\"}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("completed_noid",
       [ "{\"type\":\"response.completed\",\"response\":{\"status\":\"completed\",\"output\":[]}}" ]);
      ("completed_blankid",
       [ completed "   " ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("completed_badstatus",
       [ "{\"type\":\"response.completed\",\"response\":{\"id\":\"r\",\"status\":\"failed\",\"output\":[]}}" ]);
      ("completed_nostatus",
       [ "{\"type\":\"response.completed\",\"response\":{\"id\":\"r\",\"output\":["
         ^ comp_item "c" "E" ^ "]}}" ]);
      ("completed_output_nonarr",
       [ "{\"type\":\"response.completed\",\"response\":{\"id\":\"r\",\"status\":\"completed\",\"output\":{}}}" ]);
      ("completed_no_response",
       [ "{\"type\":\"response.completed\"}" ]);
      ("done_no_item",
       [ "{\"type\":\"response.output_item.done\",\"output_index\":0}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("done_float_index",
       [ "{\"type\":\"response.output_item.done\",\"output_index\":0.0,\"item\":"
         ^ comp_item "c" "E" ^ "}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("done_str_index",
       [ "{\"type\":\"response.output_item.done\",\"output_index\":\"0\",\"item\":"
         ^ comp_item "c" "E" ^ "}" ]);
      ("done_no_index",
       [ "{\"type\":\"response.output_item.done\",\"item\":"
         ^ comp_item "c" "E" ^ "}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("done_noncompaction",
       [ "{\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"message\",\"id\":\"m1\"}}";
         completed "r"
           ("[{\"type\":\"message\",\"id\":\"m1\"}," ^ comp_item "c" "E" ^ "]")
           "null" ]);
      ("empty_id_checkpoint",
       [ completed "r"
           "[{\"type\":\"compaction\",\"encrypted_content\":\"E\"}]" "null" ]);
      ("error_after_result",
       [ completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null";
         "{\"type\":\"error\",\"error\":{\"message\":\"late\"}}" ]);
      ("second_completed",
       [ completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("created_no_id",
       [ "{\"type\":\"response.created\",\"response\":{}}";
         completed "r" ("[" ^ comp_item "c" "E" ^ "]") "null" ]);
      ("created_then_completed_other_id",
       [ "{\"type\":\"response.created\",\"response\":{\"id\":\"a\"}}";
         "{\"type\":\"response.output_item.done\",\"response\":{\"id\":\"a\"},\"output_index\":0,\"item\":"
         ^ comp_item "c" "E" ^ "}";
         completed "a" ("[" ^ comp_item "c" "E" ^ "]") "null" ]) ]
  in
  List.iter
    (fun (name, payloads) ->
      raw ("trigger_payloads_" ^ name)
        (match PC.parse_trigger_payloads ~provider:"openai" payloads with
         | Ok r -> "ok:" ^ trigger_resp_s r
         | Error e -> "err:" ^ error_s e))
    payload_cases;

  (* compact_trigger + compact dispatch *)
  let happy_payloads =
    [ created "resp1"; done_item 0 "c1" "ENC";
      completed "resp1" ("[" ^ comp_item "c1" "ENC" ^ "]")
        "{\"input_tokens\":3}" ]
  in
  let run_trigger name config api overlay =
    reset_capture ();
    let result = PC.compact_trigger config api ?overlay (req trigger_req_body) in
    raw name
      ((match result with
        | Ok r -> "ok:" ^ trigger_resp_s r
        | Error e -> "err:" ^ error_s e)
       ^ " " ^ capture_s ())
  in
  let trigger_config result =
    script_payloads result
      { dc with base_url = "https://api.example/v1/" }
  in
  run_trigger "compact_trigger_ok"
    (trigger_config (Ok happy_payloads)) PC.Openai_responses None;
  run_trigger "compact_trigger_err"
    (trigger_config (Error full_transport_error)) PC.Openai_responses None;
  run_trigger "compact_trigger_xai"
    (trigger_config (Ok happy_payloads)) PC.Xai_responses None;
  run_trigger "compact_trigger_azure"
    (trigger_config (Ok happy_payloads)) PC.Azure_responses None;
  run_trigger "compact_trigger_body_err"
    (trigger_config (Ok happy_payloads)) PC.Openai_responses
    (Some (obj [ ("stream", M.Bool false) ]));
  reset_capture ();
  Provider_transport.script_payloads := (fun _ -> Ok happy_payloads);
  let default_result =
    PC.compact_trigger dc PC.Openai_responses (req trigger_req_body) in
  raw "compact_trigger_default"
    ((match default_result with
      | Ok r -> "ok:" ^ trigger_resp_s r
      | Error e -> "err:" ^ error_s e)
     ^ " " ^ capture_s ());
  reset_capture ();
  Provider_transport.script_payloads := (fun _ -> Error full_transport_error);
  let default_result =
    PC.compact_trigger dc PC.Openai_responses (req trigger_req_body) in
  raw "compact_trigger_default_err"
    ((match default_result with
      | Ok r -> "ok:" ^ trigger_resp_s r
      | Error e -> "err:" ^ error_s e)
     ^ " " ^ capture_s ());

  let dispatch_config =
    { dc with base_url = "https://api.example/v1" }
    |> script_collect
         (Ok ({ status = 200; headers = [] }, window_text))
    |> script_payloads (Ok happy_payloads)
  in
  List.iter
    (fun (aname, api) ->
      List.iter
        (fun (mname, mechanism) ->
          reset_capture ();
          let result =
            PC.compact dispatch_config api ?mechanism (req trigger_req_body)
          in
          raw ("dispatch_" ^ aname ^ "_" ^ mname)
            ((match result with
              | Ok (`Endpoint r) -> "endpoint:" ^ endpoint_resp_s r
              | Ok (`Trigger r) -> "trigger:" ^ trigger_resp_s r
              | Error e -> "err:" ^ error_s e)
             ^ " " ^ capture_s ()))
        mechanisms)
    apis;

  (* native window JSON *)
  let assets : (string * Ai_core.Media.asset * string option) list =
    [ ("bytes", { Ai_core.Media.source =
                    Ai_core.Media.Bytes
                      { data = "hello"; media_type = "text/plain" };
                  media_type = "text/plain" }, Some "a.txt");
      ("bytes_bin", { Ai_core.Media.source =
                        Ai_core.Media.Bytes
                          { data = "\000\001\002\253\254\255";
                            media_type = "application/octet-stream" };
                      media_type = "application/octet-stream" }, None);
      ("bytes_empty", { Ai_core.Media.source =
                          Ai_core.Media.Bytes
                            { data = ""; media_type = "x/y" };
                        media_type = "x/y" }, None);
      ("bytes_1", { Ai_core.Media.source =
                      Ai_core.Media.Bytes
                        { data = "f"; media_type = "x/y" };
                    media_type = "x/y" }, None);
      ("bytes_2", { Ai_core.Media.source =
                      Ai_core.Media.Bytes
                        { data = "fo"; media_type = "x/y" };
                    media_type = "x/y" }, None);
      ("bytes_4", { Ai_core.Media.source =
                      Ai_core.Media.Bytes
                        { data = "foob"; media_type = "x/y" };
                    media_type = "x/y" }, None);
      ("base64", Ai_core.Media.base64 "aGVsbG8=" "image/png", Some "i.png");
      ("url_full", Ai_core.Media.url ~media_type:"image/png"
          ~expires_at:1893456000.5 "https://x/i.png", None);
      ("url_bare", Ai_core.Media.url "https://x/i.png", Some "i.png");
      ("url_exp_int", Ai_core.Media.url ~expires_at:100.0 "https://x", None);
      ("ref_full", Ai_core.Media.ref_ ~media_type:"image/png" "openai"
          "file-1", None);
      ("ref_bare", Ai_core.Media.ref_ "azure" "file-2", Some "f") ]
  in
  List.iter
    (fun (name, asset, filename) ->
      raw ("media_json_" ^ name) (json_s (PC.media_part_json asset filename));
      raw ("content_json_" ^ name)
        (json_s
           (PC.content_part_json
              (Ai_core.Content_part.Media
                 { asset; filename; native = Some (obj [ ("x", M.Int 1) ]) }))))
    assets;
  raw "content_json_text"
    (json_s (PC.content_part_json (Ai_core.Content_part.Text "hi\n")));
  let parts =
    [ ("enc_id", { Ai_core.Compaction.provider = "openai";
                   id = Some "c1";
                   representation = Turn.Encrypted "ENC" });
      ("enc_noid", { Ai_core.Compaction.provider = "xai"; id = None;
                     representation = Turn.Encrypted "" });
      ("summary", { Ai_core.Compaction.provider = "azure";
                    id = Some "c2";
                    representation = Turn.Summary (Some "sum text") });
      ("summary_none", { Ai_core.Compaction.provider = "azure";
                         id = None;
                         representation = Turn.Summary None }) ]
  in
  List.iter
    (fun (name, part) ->
      raw ("checkpoint_json_" ^ name) (json_s (PC.checkpoint_json part)))
    parts;
  let window : PC.replacement_message list =
    [ PC.User_parts
        [ Ai_core.Content_part.Text "q";
          Ai_core.Content_part.Media
            { asset = Ai_core.Media.base64 "AA==" "image/png";
              filename = None; native = None } ];
      PC.Assistant_reasoning
        { text = "think"; item_id = Some "r1";
          encrypted_content = Some "RE" };
      PC.Assistant_reasoning
        { text = ""; item_id = None; encrypted_content = None };
      PC.Assistant_compaction
        { Ai_core.Compaction.provider = "openai"; id = Some "c1";
          representation = Turn.Encrypted "ENC" };
      PC.Assistant_text "final answer";
      PC.User_parts [] ]
  in
  raw "window_json"
    (json_s (M.Array (PC.replacement_window_json window)));
  raw "window_json_empty"
    (json_s (M.Array (PC.replacement_window_json [])));
  print_endline "done=1"
