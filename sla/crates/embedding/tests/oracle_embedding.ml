(* Differential oracle for embedding: runs the real lib/embedding.ml
   (oracle_src copy) and prints one canonical line per case; the SLA
   harness mirrors it case-for-case. Floats print as unsigned IEEE
   bits; JSON via Json.to_string. *)
open Embedding

let line label payload = Printf.printf "%s:%s\n" label payload

let bits f = Printf.sprintf "%Lu" (Int64.bits_of_float f)

let opt_str = function Some s -> s | None -> "-"

let err_show e =
  "err:" ^ e.tag ^ "|" ^ opt_str e.operation ^ "|" ^ opt_str e.provider
  ^ "|" ^ opt_str e.route ^ "|" ^ e.message

let jtext j = Json.to_string j

let j text = Json.parse_exn text

let result_json = function
  | Ok j -> "ok:" ^ jtext j
  | Error e -> err_show e

let row_show row = String.concat "," (List.map bits row)

let opt_bits = function Some f -> bits f | None -> "-"

let usage_show = function
  | None -> "none"
  | Some u ->
      "in=" ^ opt_bits u.input_tokens ^ ",tot=" ^ opt_bits u.total_tokens

let resp_show r =
  "emb=["
  ^ String.concat ";" (List.map row_show r.embeddings)
  ^ "] usage=" ^ usage_show r.usage ^ " native="
  ^ (match r.native with Some j -> jtext j | None -> "-")

let result_resp = function
  | Ok r -> "ok:" ^ resp_show r
  | Error e -> err_show e

let headers_show headers =
  String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) headers)

let model_show m =
  "model:" ^ m.provider ^ "|" ^ m.metadata_key ^ "|" ^ m.model_id ^ "|"
  ^ m.api_name ^ "|" ^ m.base_url ^ "|" ^ m.path ^ "|auth="
  ^ (match m.auth_header with
     | Some (k, v) -> k ^ "=" ^ v
     | None -> "-")
  ^ "|hdrs=" ^ headers_show m.headers ^ "|defaults="
  ^ (match m.body_defaults with Some j -> jtext j | None -> "-")
  ^ "|max="
  ^ (match m.max_values with Some n -> string_of_int n | None -> "-")

let value_show = function
  | Text s -> "text:" ^ s
  | Media m ->
      "media:" ^ m.media_type ^ "|" ^ m.kind ^ "|" ^ opt_str m.data ^ "|"
      ^ opt_str m.file_uri ^ "|" ^ m.source_type

let model api_name =
  {
    provider = "p";
    metadata_key = "mk";
    model_id = "m1";
    api_name;
    base_url = "https://b.example/v1";
    path = "/embed";
    auth_header = None;
    headers = [];
    body_defaults = None;
    max_values = None;
  }

let req m values = request ~model:m ~values ()

let media data file_uri source_type =
  Media
    {
      media_type = "image/png";
      kind = "image";
      data;
      file_uri;
      source_type;
    }

let bytes_of_list l =
  String.init (List.length l) (fun i -> Char.chr (List.nth l i))

let texts2 a b = [ text a; text b ]

let vals5 = [ text "a"; text "b"; text "c"; text "d"; text "e" ]

(* ---------- constructors ---------- *)

let constructors_a () =
  line "text-empty" (value_show (text ""));
  line "text-hello" (value_show (text "hello"));
  line "media-bytes-empty"
    (value_show (media_bytes ~media_type:"image/png" ""));
  line "media-bytes-f" (value_show (media_bytes ~media_type:"image/png" "f"));
  line "media-bytes-fo"
    (value_show (media_bytes ~media_type:"image/png" "fo"));
  line "media-bytes-foo"
    (value_show (media_bytes ~media_type:"image/png" "foo"));
  line "media-bytes-foob"
    (value_show (media_bytes ~media_type:"image/png" "foob"));
  line "media-bytes-bin"
    (value_show
       (media_bytes ~media_type:"application/octet-stream"
          (bytes_of_list [ 0; 255; 16; 128; 7 ])));
  line "media-b64" (value_show (media_base64 ~media_type:"image/jpeg" "Zm9v"));
  line "media-b64-empty"
    (value_show (media_base64 ~media_type:"image/jpeg" ""));
  line "media-b64-junk"
    (value_show (media_base64 ~media_type:"image/jpeg" "!!not-b64!!"))

let constructors_b () =
  line "error-none" (err_show (make_error ~tag:"T" "msg"));
  line "error-full"
    (err_show
       (make_error ~tag:"T" ~operation:"op" ~provider:"prov" ~route:"route"
          "msg"));
  line "error-op-only" (err_show (make_error ~tag:"T" ~operation:"op" ""));
  let r = req (model "openai-embeddings") (texts2 "a" "b") in
  line "request-defaults"
    (string_of_int (List.length r.values) ^ "/" ^ opt_str r.input_type);
  let r2 =
    request ~model:(model "openai-embeddings") ~values:[] ~dimensions:0
      ~input_type:"query" ~native:(j "{\"x\":1}") ~http_body:(j "{\"y\":2}")
      ()
  in
  line "request-full"
    (string_of_int (List.length r2.values)
    ^ "/" ^ opt_str r2.input_type ^ "/"
    ^ (match r2.dimensions with Some d -> string_of_int d | None -> "-"));
  line "num-1.5" (jtext (num 1.5));
  line "num-int" (jtext (num 1000000.));
  line "num-small" (jtext (num 0.000012345678));
  line "num-tie" (jtext (num 1234565.));
  line "num-tie2" (jtext (num 1234575.));
  line "num-negzero" (jtext (num (-0.)));
  line "num-inf" (jtext (num infinity));
  line "num-neginf" (jtext (num neg_infinity));
  line "num-nan" (jtext (num nan));
  line "num-negnan" (jtext (num (Int64.float_of_bits 0xFFF8000000000000L)));
  line "num-third" (jtext (num (1. /. 3.)));
  line "int-num-neg" (jtext (int_num (-42)));
  line "int-num-zero" (jtext (int_num 0))

(* ---------- merge ---------- *)

let merge_show label items =
  match merge_json_records items with
  | Some j -> line label (jtext j)
  | None -> line label "none"

let dup_obj =
  Json.Object
    [ ("a", Json.Number "1"); ("a", Json.Number "2"); ("b", Json.Number "3") ]

let merge_a () =
  merge_show "merge-empty" [];
  merge_show "merge-nones" [ None; None ];
  merge_show "merge-nonobject" [ Some (j "1") ];
  merge_show "merge-emptyobj" [ Some (j "{}") ];
  merge_show "merge-two" [ Some (j "{\"a\":1}"); Some (j "{\"b\":2}") ];
  merge_show "merge-override-order"
    [ Some (j "{\"a\":1,\"b\":2}"); Some (j "{\"a\":3}") ];
  merge_show "merge-nested"
    [ Some (j "{\"a\":{\"x\":1,\"y\":2}}"); Some (j "{\"a\":{\"y\":3,\"z\":4}}") ];
  merge_show "merge-nested-replace"
    [ Some (j "{\"a\":{\"x\":1}}"); Some (j "{\"a\":5}") ];
  merge_show "merge-scalar-to-obj"
    [ Some (j "{\"a\":5}"); Some (j "{\"a\":{\"x\":1}}") ];
  merge_show "merge-array-replace"
    [ Some (j "{\"a\":[1]}"); Some (j "{\"a\":[2]}") ];
  merge_show "merge-null-replace"
    [ Some (j "{\"a\":{\"x\":1}}"); Some (j "{\"a\":null}") ]

let merge_b () =
  merge_show "merge-deep3"
    [
      Some (j "{\"a\":{\"b\":{\"c\":1,\"d\":2}}}");
      Some (j "{\"a\":{\"b\":{\"d\":3,\"e\":4}}}");
    ];
  merge_show "merge-dup-in-obj" [ Some dup_obj ];
  merge_show "merge-dup-merge" [ Some dup_obj; Some (j "{\"a\":9}") ];
  merge_show "merge-interleaved"
    [ Some (j "{\"a\":1}"); Some (j "[1,2]"); Some (j "{\"b\":2}") ];
  merge_show "merge-both-empty-nested"
    [ Some (j "{\"a\":{}}"); Some (j "{\"a\":{}}") ];
  merge_show "merge-empty-then-full"
    [ Some (j "{\"a\":{}}"); Some (j "{\"a\":{\"x\":1}}") ];
  merge_show "merge-three"
    [
      Some (j "{\"a\":1,\"b\":1}");
      Some (j "{\"b\":2,\"c\":2}");
      Some (j "{\"a\":3}");
    ];
  merge_show "merge-string-item" [ Some (j "\"x\""); Some (j "{\"a\":1}") ];
  (match
     merge_native_options [ Some (j "{\"a\":1}"); Some (j "{\"a\":2}") ]
   with
   | Some j -> line "merge-native" (jtext j)
   | None -> line "merge-native" "none");
  line "fields-none" (string_of_int (List.length (fields_of None)));
  line "fields-number"
    (string_of_int (List.length (fields_of (Some (j "5")))));
  line "fields-obj"
    (string_of_int (List.length (fields_of (Some (j "{\"a\":1,\"b\":2}")))))

let effective () =
  let r = req (model "openai-embeddings") [] in
  (match effective_http_body r with
   | Some j -> line "eff-none" (jtext j)
   | None -> line "eff-none" "none");
  let m2 =
    { (model "openai-embeddings") with body_defaults = Some (j "{\"a\":1,\"n\":{\"x\":1}}") }
  in
  let r2 =
    request ~model:m2 ~values:[]
      ~http_body:(j "{\"n\":{\"y\":2},\"b\":3}") ()
  in
  (match effective_http_body r2 with
   | Some j -> line "eff-merge" (jtext j)
   | None -> line "eff-merge" "none");
  let m3 = { (model "openai-embeddings") with body_defaults = Some (j "[1]") } in
  let r3 = req m3 [] in
  match effective_http_body r3 with
  | Some j -> line "eff-nonobject" (jtext j)
  | None -> line "eff-nonobject" "none"

(* ---------- texts_only / gemini ---------- *)

let texts_show label = function
  | Ok texts ->
      line label
        ("ok:" ^ string_of_int (List.length texts)
        ^ String.concat "" (List.map (fun t -> "|" ^ t) texts))
  | Error e -> line label (err_show e)

let texts_only_cases () =
  let r = req (model "openai-embeddings") (texts2 "a" "b") in
  texts_show "texts-ok" (texts_only r "OpenAI Embeddings");
  let r2 =
    req (model "openai-embeddings")
      [ text "a"; media (Some "Zm9v") None "base64" ]
  in
  texts_show "texts-media" (texts_only r2 "OpenAI Embeddings");
  let r3 = req (model "openai-embeddings") [] in
  texts_show "texts-empty" (texts_only r3 "OpenAI Embeddings");
  line "unsupported-direct"
    (match unsupported_media r3 "custom msg" with
     | Error e -> err_show e
     | Ok _ -> "ok")

let gemini_content_cases () =
  line "gc-text"
    (result_json (gemini_content "Google embedContent" (text "hi")));
  line "gc-text-empty"
    (result_json (gemini_content "Google embedContent" (text "")));
  line "gc-file"
    (result_json
       (gemini_content "Google embedContent"
          (media None (Some "gs://b/f") "url")));
  line "gc-inline"
    (result_json
       (gemini_content "Google embedContent"
          (media (Some "Zm9v") None "base64")));
  line "gc-both"
    (result_json
       (gemini_content "Google embedContent"
          (media (Some "Zm9v") (Some "gs://b/f") "base64")));
  line "gc-neither"
    (result_json
       (gemini_content "Google embedContent" (media None None "url")));
  line "gc-empty-data"
    (result_json
       (gemini_content "Google Vertex embedContent"
          (media (Some "") None "base64")));
  line "gc-bytes"
    (result_json
       (gemini_content "Google embedContent"
          (media_bytes ~media_type:"image/png" "foo")))

let config_show label r = line label (jtext (Json.Object (gemini_config r)))

let gemini_config_cases () =
  line "tt-query" (opt_str (task_type_of (Some "query")));
  line "tt-document" (opt_str (task_type_of (Some "document")));
  line "tt-other" (opt_str (task_type_of (Some "classification")));
  line "tt-none" (opt_str (task_type_of None));
  line "tt-case" (opt_str (task_type_of (Some "Query")));
  line "tt-empty" (opt_str (task_type_of (Some "")));
  config_show "cfg-none" (req (model "google-embed-content") []);
  config_show "cfg-basic"
    (request ~model:(model "google-embed-content") ~values:[]
       ~dimensions:768 ~input_type:"query" ());
  config_show "cfg-native-wins"
    (request ~model:(model "google-embed-content") ~values:[]
       ~dimensions:0 ~input_type:"document"
       ~native:(j "{\"taskType\":\"CUSTOM\",\"extra\":true}") ());
  config_show "cfg-dim-override"
    (request ~model:(model "google-embed-content") ~values:[]
       ~dimensions:(-5) ~native:(j "{\"outputDimensionality\":99}") ());
  config_show "cfg-native-nonobject"
    (request ~model:(model "google-embed-content") ~values:[]
       ~input_type:"other" ~native:(j "[1]") ())

(* ---------- bodies ---------- *)

let body_show label r = line label (result_json (body_of r))

let bodies_openai () =
  body_show "body-openai-basic" (req (model "openai-embeddings") (texts2 "a" "b"));
  body_show "body-openai-dim"
    (request ~model:(model "openai-embeddings") ~values:(texts2 "x" "y")
       ~dimensions:256 ());
  body_show "body-openai-native"
    (request ~model:(model "openai-embeddings") ~values:(texts2 "x" "y")
       ~native:
         (j
            "{\"encoding_format\":\"base64\",\"model\":\"evil\",\"input\":[\"z\"],\"user\":\"u1\"}")
       ());
  let m4 =
    {
      (model "openai-embeddings") with
      body_defaults = Some (j "{\"temperature\":0.5,\"model\":\"dflt\"}");
    }
  in
  body_show "body-openai-http"
    (request ~model:m4 ~values:(texts2 "x" "y")
       ~http_body:(j "{\"temperature\":0.9,\"extra\":[1,2]}") ());
  body_show "body-openai-media-err"
    (req (model "openai-embeddings") [ media (Some "Zm9v") None "base64" ]);
  body_show "body-openai-empty" (req (model "openai-embeddings") []);
  body_show "body-openai-dim-native"
    (request ~model:(model "openai-embeddings") ~values:(texts2 "x" "y")
       ~dimensions:(-1) ~native:(j "{\"dimensions\":512}") ())

let bodies_google () =
  body_show "body-google-basic"
    (request ~model:(model "google-embed-content") ~values:(texts2 "a" "b")
       ~dimensions:128 ~input_type:"query" ());
  body_show "body-google-media"
    (req (model "google-embed-content")
       [
         text "t";
         media None (Some "gs://b/f") "url";
         media (Some "Zm9v") None "base64";
       ]);
  body_show "body-google-media-err"
    (req (model "google-embed-content") [ media None None "url" ]);
  body_show "body-google-http-replace"
    (request ~model:(model "google-embed-content") ~values:(texts2 "a" "b")
       ~http_body:(j "{\"requests\":[],\"top\":1}") ());
  body_show "body-google-empty" (req (model "google-embed-content") []);
  body_show "body-google-native-dup"
    (request ~model:(model "google-embed-content") ~values:(texts2 "a" "b")
       ~native:(j "{\"model\":\"evil\",\"content\":{\"parts\":[]}}") ())

let bodies_vertex () =
  body_show "body-vertex-embed-two"
    (request ~model:(model "google-vertex-embed-content")
       ~values:(texts2 "a" "b") ~dimensions:64 ~input_type:"document" ());
  body_show "body-vertex-embed-empty"
    (req (model "google-vertex-embed-content") []);
  body_show "body-vertex-embed-media"
    (req (model "google-vertex-embed-content")
       [ media (Some "Zm9v") None "base64" ]);
  body_show "body-predict-basic"
    (request ~model:(model "google-vertex-predict-embeddings")
       ~values:(texts2 "a" "b") ~input_type:"query" ());
  body_show "body-predict-native"
    (request ~model:(model "google-vertex-predict-embeddings")
       ~values:(texts2 "a" "b") ~dimensions:32 ~input_type:"document"
       ~native:
         (j
            "{\"taskType\":\"SEMANTIC_SIMILARITY\",\"title\":\"T\",\"autoTruncate\":true,\"outputDimensionality\":99}")
       ());
  body_show "body-predict-media-err"
    (req (model "google-vertex-predict-embeddings")
       [ media (Some "Zm9v") None "base64" ]);
  body_show "body-predict-empty"
    (req (model "google-vertex-predict-embeddings") []);
  body_show "body-unknown-api" (req (model "bogus-api") (texts2 "a" "b"))

(* ---------- float_of_string / as_int ---------- *)

let fos label text =
  match float_of_string_opt text with
  | Some f -> line label (bits f)
  | None -> line label "-"

let float_decimal_a () =
  fos "fos-0" "0";
  fos "fos-neg0" "-0";
  fos "fos-plus" "+1.5";
  fos "fos-dot5" ".5";
  fos "fos-5dot" "5.";
  fos "fos-exp" "1e3";
  fos "fos-exp-plus" "1E+3";
  fos "fos-exp-neg" "1e-3";
  fos "fos-third" "0.333333333333333333333333333333";
  fos "fos-tenth" "0.1";
  fos "fos-sum" "0.30000000000000004";
  fos "fos-big" "123456789012345678901234567890";
  fos "fos-2pow53" "9007199254740992";
  fos "fos-2pow53p1" "9007199254740993";
  fos "fos-max" "1.7976931348623157e308";
  fos "fos-overflow" "1e309";
  fos "fos-overflow-edge" "1.7976931348623159e308";
  fos "fos-underflow" "1e-400";
  fos "fos-minsub" "5e-324";
  fos "fos-minsub-half" "2.4703282292062327e-324";
  fos "fos-minsub-below" "2.4e-324";
  fos "fos-minnormal" "2.2250738585072014e-308"

let float_decimal_b () =
  fos "fos-midpoint"
    "1.00000000000000011102230246251565404236316680908203125";
  fos "fos-midpoint-up"
    "1.0000000000000001110223024625156540423631668090820312500000000000000000000001";
  fos "fos-midpoint-down"
    "1.0000000000000001110223024625156540423631668090820312499999999999999999999999";
  fos "fos-long-tail"
    "1.0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000001";
  fos "fos-underscore" "1_000.5";
  fos "fos-underscore-exp" "1e1_0";
  fos "fos-underscore-lead" "_1";
  fos "fos-underscore-trail" "1_";
  fos "fos-underscore-dot" "1_.5";
  fos "fos-underscore-after-dot" "1._5";
  fos "fos-underscore-double" "1__0";
  fos "fos-underscore-sign" "-_1";
  fos "fos-underscore-exp-sign" "1e-_1";
  fos "fos-empty" "";
  fos "fos-sign-only" "-";
  fos "fos-dot-only" ".";
  fos "fos-exp-only" "1e";
  fos "fos-exp-sign-only" "1e+";
  fos "fos-space-lead" " 1";
  fos "fos-space-trail" "1 ";
  fos "fos-space-mid" "1 2";
  fos "fos-trailing-junk" "1.5x";
  fos "fos-two-dots" "1.2.3";
  fos "fos-hexdigits-dec" "12a"

let float_special () =
  fos "fos-inf" "inf";
  fos "fos-infinity" "infinity";
  fos "fos-INF" "INF";
  fos "fos-InfInItY" "InfInItY";
  fos "fos-neg-inf" "-inf";
  fos "fos-infi" "infi";
  fos "fos-infinityx" "infinityx";
  fos "fos-nan" "nan";
  fos "fos-NaN" "NaN";
  fos "fos-neg-nan" "-nan";
  fos "fos-nan-payload" "nan(123)";
  fos "fos-nan-payload0" "nan(0)";
  fos "fos-nan-payload-alpha" "nan(abc)";
  fos "fos-nan-payload-empty" "nan()";
  fos "fos-nan-payload-max" "nan(4503599627370495)";
  fos "fos-nan-payload-over" "nan(4503599627370496)";
  fos "fos-nan-unclosed" "nan(12";
  fos "fos-nanx" "nanx";
  fos "fos-nan-space" "nan (1)";
  fos "fos-nan-payload-neg" "-nan(7)";
  fos "fos-hex" "0x1.8p1";
  fos "fos-hex-int" "0x10";
  fos "fos-hex-plain-frac" "0x1.8";
  fos "fos-hex-neg" "-0x1p-2";
  fos "fos-hex-cap" "0X1P4";
  fos "fos-hex-minsub" "0x1p-1074";
  fos "fos-hex-minsub-half" "0x1p-1075";
  fos "fos-hex-3minsub" "0x1.8p-1073";
  fos "fos-hex-overflow" "0x1p1024";
  fos "fos-hex-max" "0x1.fffffffffffffp1023";
  fos "fos-hex-round" "0x1.00000000000008p0";
  fos "fos-hex-underscore" "0x1_0p0";
  fos "fos-hex-underscore-bad" "0x_1p0";
  fos "fos-hex-no-digits" "0xp1";
  fos "fos-hex-exp-nodigits" "0x1p";
  fos "fos-hex-dot-only" "0x.p1";
  fos "fos-hex-trailing" "0x1p1x"

let asint label text =
  match Json.as_int (j text) with
  | Some n -> line label (string_of_int n)
  | None -> line label "none"

let as_float_bits label text =
  match Json.as_float (j text) with
  | Some f -> line label (bits f)
  | None -> line label "-"

let asint_cases () =
  asint "ai-5" "5.0";
  asint "ai-5.5" "5.5";
  asint "ai-neg5" "-5";
  asint "ai-2pow53m1" "9007199254740991";
  asint "ai-2pow53" "9007199254740992";
  asint "ai-1e15" "1e15";
  asint "ai-1e16" "1e16";
  asint "ai-0.5" "0.5";
  asint "ai-neg0" "-0";
  asint "ai-string" "\"5\"";
  asint "ai-null" "null";
  asint "ai-bool" "true";
  as_float_bits "af-string-num" "\"2.5\"";
  as_float_bits "af-string-junk" "\"junk\"";
  as_float_bits "af-string-hex" "\"0x1p4\"";
  as_float_bits "af-bool" "false";
  as_float_bits "af-array" "[1]";
  as_float_bits "af-number" "2.5"

(* ---------- base64 / float32 ---------- *)

let b64_show label text =
  match base64_decode text with
  | None -> line label "none"
  | Some bytes ->
      let codes =
        List.init (String.length bytes) (fun i -> Char.code bytes.[i])
      in
      line label ("ok:" ^ String.concat "," (List.map string_of_int codes))

let b64_cases () =
  b64_show "b64-empty" "";
  b64_show "b64-f" "Zg==";
  b64_show "b64-fo" "Zm8=";
  b64_show "b64-foo" "Zm9v";
  b64_show "b64-foob" "Zm9vYg==";
  b64_show "b64-nopad1" "Zg";
  b64_show "b64-nopad2" "Zm8";
  b64_show "b64-pad3" "Zg===";
  b64_show "b64-pad4" "====";
  b64_show "b64-padlead" "=AAA";
  b64_show "b64-padmid" "AB=C";
  b64_show "b64-extra-pad" "Zm9v====";
  b64_show "b64-concat" "Zg==Zg==";
  b64_show "b64-space" "Zm 9v";
  b64_show "b64-newline" "Zm9v\n";
  b64_show "b64-tab" "\tZm9v";
  b64_show "b64-badchar" "Zm9*";
  b64_show "b64-len5" "Zm9vY";
  b64_show "b64-len1" "Z";
  b64_show "b64-urlsafe" "-w==";
  b64_show "b64-plus" "+w==";
  b64_show "b64-zeros" "AAAA";
  b64_show "b64-ones" "////";
  b64_show "b64-pad-then-data" "Zg==Zg";
  b64_show "b64-3pad" "Z==="

let f32_show label bytes offset = line label (bits (float32_le bytes offset))

let f32_cases () =
  f32_show "f32-one" (bytes_of_list [ 0; 0; 128; 63 ]) 0;
  f32_show "f32-neg25" (bytes_of_list [ 0; 0; 32; 192 ]) 0;
  f32_show "f32-zero" (bytes_of_list [ 0; 0; 0; 0 ]) 0;
  f32_show "f32-negzero" (bytes_of_list [ 0; 0; 0; 128 ]) 0;
  f32_show "f32-inf" (bytes_of_list [ 0; 0; 128; 127 ]) 0;
  f32_show "f32-neginf" (bytes_of_list [ 0; 0; 128; 255 ]) 0;
  f32_show "f32-nan" (bytes_of_list [ 0; 0; 192; 127 ]) 0;
  f32_show "f32-snan" (bytes_of_list [ 1; 0; 128; 127 ]) 0;
  f32_show "f32-negnan" (bytes_of_list [ 0; 0; 192; 255 ]) 0;
  f32_show "f32-minsub" (bytes_of_list [ 1; 0; 0; 0 ]) 0;
  f32_show "f32-maxsub" (bytes_of_list [ 255; 255; 127; 0 ]) 0;
  f32_show "f32-minnormal" (bytes_of_list [ 0; 0; 128; 0 ]) 0;
  f32_show "f32-max" (bytes_of_list [ 255; 255; 127; 127 ]) 0;
  f32_show "f32-tenth" (bytes_of_list [ 205; 204; 204; 61 ]) 0;
  f32_show "f32-offset" (bytes_of_list [ 9; 0; 0; 128; 63 ]) 1;
  f32_show "f32-third" (bytes_of_list [ 171; 170; 170; 62 ]) 0

(* ---------- decoders ---------- *)

let decode_show label api text =
  line label (result_resp (decode (req (model api) []) (j text)))

let decode_openai_a () =
  decode_show "dec-oai-basic" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[1,2.5]},{\"index\":1,\"embedding\":[-0.5]}],\"model\":\"m\",\"usage\":{\"prompt_tokens\":3,\"total_tokens\":3}}";
  decode_show "dec-oai-reorder" "openai-embeddings"
    "{\"data\":[{\"index\":2,\"embedding\":[3]},{\"index\":0,\"embedding\":[1]},{\"index\":1,\"embedding\":[2]}]}";
  decode_show "dec-oai-noindex" "openai-embeddings"
    "{\"data\":[{\"embedding\":[1]},{\"embedding\":[2]}]}";
  decode_show "dec-oai-mixed-index" "openai-embeddings"
    "{\"data\":[{\"embedding\":[10]},{\"index\":0,\"embedding\":[20]}]}";
  decode_show "dec-oai-frac-index" "openai-embeddings"
    "{\"data\":[{\"index\":1.5,\"embedding\":[1]},{\"index\":0,\"embedding\":[2]}]}";
  decode_show "dec-oai-str-index" "openai-embeddings"
    "{\"data\":[{\"index\":\"0\",\"embedding\":[1]},{\"index\":1,\"embedding\":[2]}]}";
  decode_show "dec-oai-neg-index" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[1]},{\"index\":-1,\"embedding\":[2]}]}";
  decode_show "dec-oai-dup-index" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[1]},{\"index\":0,\"embedding\":[2]}]}";
  decode_show "dec-oai-nonnum" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[1,\"x\",null,true,2.5,{\"a\":1},[3]]}]}";
  decode_show "dec-oai-strnum" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[\"1.5\",\"junk\",\"0x1p4\"]}]}";
  decode_show "dec-oai-noembedding" "openai-embeddings"
    "{\"data\":[{\"index\":0}]}";
  decode_show "dec-oai-emb-number" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":5}]}";
  decode_show "dec-oai-emb-null" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":null}]}";
  decode_show "dec-oai-nodata" "openai-embeddings" "{\"model\":\"m\"}";
  decode_show "dec-oai-data-obj" "openai-embeddings"
    "{\"data\":{\"index\":0}}";
  decode_show "dec-oai-empty" "openai-embeddings" "{}"

let decode_openai_b () =
  decode_show "dec-oai-b64" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"AACAPw==\"}]}";
  decode_show "dec-oai-b64-two" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"AACAPwAAIEA=\"}]}";
  decode_show "dec-oai-b64-bad" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"***\"}]}";
  decode_show "dec-oai-b64-len3" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"Zm9v\"}]}";
  decode_show "dec-oai-b64-len5" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"Zm9vYg==\"}]}";
  decode_show "dec-oai-b64-empty" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":\"\"}]}";
  decode_show "dec-oai-usage-total-only" "openai-embeddings"
    "{\"data\":[],\"usage\":{\"total_tokens\":9}}";
  decode_show "dec-oai-usage-str" "openai-embeddings"
    "{\"data\":[],\"usage\":{\"prompt_tokens\":\"4\"}}";
  decode_show "dec-oai-usage-nonobj" "openai-embeddings"
    "{\"data\":[],\"usage\":5}";
  decode_show "dec-oai-model-num" "openai-embeddings"
    "{\"data\":[],\"model\":7}";
  decode_show "dec-oai-usage-extra" "openai-embeddings"
    "{\"data\":[],\"usage\":{\"prompt_tokens\":1,\"total_tokens\":2,\"extra\":[1]}}";
  decode_show "dec-oai-bad-second" "openai-embeddings"
    "{\"data\":[{\"index\":0,\"embedding\":[1]},{\"index\":1,\"embedding\":\"***\"}]}";
  decode_show "dec-oai-big-index" "openai-embeddings"
    "{\"data\":[{\"index\":9007199254740993,\"embedding\":[1]},{\"index\":0,\"embedding\":[2]}]}";
  decode_show "dec-oai-nan-index" "openai-embeddings"
    "{\"data\":[{\"index\":\"nan\",\"embedding\":[1]}]}"

let decode_google_cases () =
  decode_show "dec-goog-basic" "google-embed-content"
    "{\"embeddings\":[{\"values\":[1,2]},{\"values\":[3]}],\"usageMetadata\":{\"promptTokenCount\":5,\"x\":1}}";
  decode_show "dec-goog-empty" "google-embed-content" "{}";
  decode_show "dec-goog-novalues" "google-embed-content"
    "{\"embeddings\":[{}]}";
  decode_show "dec-goog-values-num" "google-embed-content"
    "{\"embeddings\":[{\"values\":5}]}";
  decode_show "dec-goog-meta-str" "google-embed-content"
    "{\"embeddings\":[],\"usageMetadata\":{\"promptTokenCount\":\"7\"}}";
  decode_show "dec-goog-meta-nonobj" "google-embed-content"
    "{\"embeddings\":[],\"usageMetadata\":3}";
  decode_show "dec-goog-nonnum" "google-embed-content"
    "{\"embeddings\":[{\"values\":[1,\"a\",2]}]}";
  decode_show "dec-vex-basic" "google-vertex-embed-content"
    "{\"embedding\":{\"values\":[1,2]},\"usageMetadata\":{\"promptTokenCount\":2},\"truncated\":true}";
  decode_show "dec-vex-empty" "google-vertex-embed-content" "{}";
  decode_show "dec-vex-noemb" "google-vertex-embed-content"
    "{\"usageMetadata\":{\"promptTokenCount\":1}}";
  decode_show "dec-vex-truncated-obj" "google-vertex-embed-content"
    "{\"embedding\":{\"values\":[]},\"truncated\":{\"a\":1}}"

let decode_predict_cases () =
  decode_show "dec-pred-basic" "google-vertex-predict-embeddings"
    "{\"predictions\":[{\"embeddings\":{\"values\":[1,2],\"statistics\":{\"token_count\":3,\"truncated\":false}}},{\"embeddings\":{\"values\":[4],\"statistics\":{\"token_count\":2}}}],\"metadata\":{\"m\":1}}";
  decode_show "dec-pred-empty" "google-vertex-predict-embeddings" "{}";
  decode_show "dec-pred-nostat" "google-vertex-predict-embeddings"
    "{\"predictions\":[{\"embeddings\":{\"values\":[1]}}]}";
  decode_show "dec-pred-partial-token" "google-vertex-predict-embeddings"
    "{\"predictions\":[{\"embeddings\":{\"values\":[1],\"statistics\":{\"token_count\":3}}},{\"embeddings\":{\"values\":[2],\"statistics\":{}}}]}";
  decode_show "dec-pred-zero" "google-vertex-predict-embeddings"
    "{\"predictions\":[]}";
  decode_show "dec-pred-noemb" "google-vertex-predict-embeddings"
    "{\"predictions\":[{}]}";
  decode_show "dec-pred-frac-token" "google-vertex-predict-embeddings"
    "{\"predictions\":[{\"embeddings\":{\"values\":[1],\"statistics\":{\"token_count\":0.1}}},{\"embeddings\":{\"values\":[2],\"statistics\":{\"token_count\":0.2}}}]}";
  decode_show "dec-pred-stat-num" "google-vertex-predict-embeddings"
    "{\"predictions\":[{\"embeddings\":{\"values\":[1],\"statistics\":5}}]}";
  decode_show "dec-unknown-api" "bogus-api" "{}"

(* ---------- url / headers ---------- *)

let url_case label base path =
  let m = { (model "openai-embeddings") with base_url = base; path } in
  line label (url_of (req m []))

let url_cases () =
  url_case "url-basic" "https://b.example/v1" "/embed";
  url_case "url-slash" "https://b.example/v1/" "/embed";
  url_case "url-root-slash" "/" "/embed";
  url_case "url-empty-base" "" "/embed";
  url_case "url-double-slash" "https://b.example//" "/embed";
  url_case "url-empty-path" "https://b.example/" ""

let header_case label auth headers =
  let m =
    { (model "openai-embeddings") with auth_header = auth; headers }
  in
  line label (headers_show (headers_of (req m [])))

let header_cases () =
  header_case "hdr-none" None [];
  header_case "hdr-auth-only" (Some ("authorization", "Bearer k")) [];
  header_case "hdr-custom" None [ ("x-a", "1"); ("x-b", "2") ];
  header_case "hdr-override-case" (Some ("authorization", "Bearer k"))
    [ ("Authorization", "Bearer z"); ("x-a", "1") ];
  header_case "hdr-dup-custom" None [ ("x-a", "1"); ("X-A", "2") ];
  header_case "hdr-auth-dup" (Some ("authorization", "Bearer k"))
    [ ("authorization", "Bearer z"); ("authorization", "Bearer w") ]

(* ---------- usage / join ---------- *)

let usage_of input total = Some { input_tokens = input; total_tokens = total }

let add_usage_cases () =
  line "add-nn" (usage_show (add_usage None None));
  line "add-ns" (usage_show (add_usage None (usage_of (Some 1.5) None)));
  line "add-sn"
    (usage_show (add_usage (usage_of (Some 1.5) (Some 2.)) None));
  line "add-ss"
    (usage_show
       (add_usage (usage_of (Some 1.) (Some 2.)) (usage_of (Some 3.) (Some 4.))));
  line "add-partial"
    (usage_show (add_usage (usage_of (Some 1.) None) (usage_of None (Some 4.))));
  line "add-tenths"
    (usage_show (add_usage (usage_of (Some 0.1) None) (usage_of (Some 0.2) None)));
  line "add-negzero"
    (usage_show
       (add_usage (usage_of None None) (usage_of (Some (-0.)) (Some (-0.)))));
  line "add-negzero2"
    (usage_show
       (add_usage (usage_of (Some (-0.)) None) (usage_of (Some (-0.)) None)));
  line "add-inf"
    (usage_show
       (add_usage (usage_of (Some 1.) None) (usage_of (Some infinity) None)));
  line "add-empty-usages"
    (usage_show (add_usage (usage_of None None) (usage_of None None)))

let resp_of embeddings usage native = { embeddings; usage; native }

let join_cases () =
  line "join-empty" (resp_show (join_responses []));
  line "join-single"
    (resp_show
       (join_responses
          [
            resp_of [ [ 1. ] ] (usage_of (Some 2.) None)
              (Some (j "{\"mk\":{\"a\":1}}"));
          ]));
  line "join-two"
    (resp_show
       (join_responses
          [
            resp_of [ [ 1. ] ] (usage_of (Some 2.) (Some 3.))
              (Some (j "{\"mk\":{\"a\":1}}"));
            resp_of [ [ 4. ] ] (usage_of (Some 5.) (Some 6.))
              (Some (j "{\"mk\":{\"b\":2}}"));
          ]));
  line "join-usage-partial"
    (resp_show
       (join_responses
          [
            resp_of [ [ 1. ] ] (usage_of (Some 2.) None)
              (Some (j "{\"mk\":{\"a\":1}}"));
            resp_of [ [ 4. ] ] None (Some (j "{\"mk\":{\"b\":2}}"));
          ]));
  line "join-keys"
    (resp_show
       (join_responses
          [
            resp_of [ [ 1. ] ] None (Some (j "{\"z\":{\"a\":1},\"a\":{\"b\":2}}"));
            resp_of [ [ 4. ] ] None (Some (j "{\"a\":{\"c\":3},\"m\":{\"d\":4}}"));
          ]));
  line "join-nonobj-native"
    (resp_show
       (join_responses
          [
            resp_of [ [ 1. ] ] None (Some (j "[1]"));
            resp_of [ [ 4. ] ] None (Some (j "{\"mk\":{\"b\":2}}"));
          ]));
  line "join-no-native"
    (resp_show
       (join_responses [ resp_of [ [ 1. ] ] None None; resp_of [ [ 4. ] ] None None ]));
  line "join-empty-rows"
    (resp_show
       (join_responses
          [
            resp_of [] (usage_of (Some 1.) None) (Some (j "{\"mk\":{}}"));
            resp_of [] (usage_of (Some 2.) None) (Some (j "{\"mk\":{}}"));
          ]))

(* ---------- chunks / generate ---------- *)

let chunks_show label max_values values =
  let chunks = chunks_of max_values values in
  line label
    ("n=" ^ string_of_int (List.length chunks)
    ^ String.concat ""
        (List.map (fun c -> "|" ^ string_of_int (List.length c)) chunks))

let chunks_cases () =
  chunks_show "chunks-2of5" 2 vals5;
  chunks_show "chunks-5of5" 5 vals5;
  chunks_show "chunks-9of5" 9 vals5;
  chunks_show "chunks-0" 0 vals5;
  chunks_show "chunks-neg" (-3) vals5;
  chunks_show "chunks-empty-pos" 2 [];
  chunks_show "chunks-empty-zero" 0 [];
  chunks_show "chunks-1of5" 1 vals5

let gen_show label outcomes r =
  let calls = ref [] in
  let script = ref outcomes in
  let send url headers body =
    calls := !calls @ [ (url, headers, body) ];
    match !script with
    | [] ->
        Error (make_error ~tag:"SendScriptExhausted" "send script exhausted")
    | outcome :: rest ->
        script := rest;
        outcome
  in
  let result = generate ~send r in
  (match result with
   | Ok resp ->
       line label
         ("ok:" ^ resp_show resp ^ " calls="
         ^ string_of_int (List.length !calls))
   | Error e ->
       line label
         (err_show e ^ " calls=" ^ string_of_int (List.length !calls)));
  List.iteri
    (fun i (url, headers, body) ->
      Printf.printf "call:%s#%d:%s|%s|%s\n" label i url
        (headers_show headers) (jtext body))
    !calls

let oai_reply n =
  let data =
    List.init n (fun i ->
        Json.Object
          [
            ("index", Json.Number (string_of_int i));
            ( "embedding",
              Json.Array [ Json.Number (string_of_int (i + 1)) ] );
          ])
  in
  Ok
    (Json.Object
       [
         ("data", Json.Array data);
         ( "usage",
           Json.Object
             [
               ("prompt_tokens", Json.Number (string_of_int n));
               ("total_tokens", Json.Number (string_of_int n));
             ] );
       ])

let generate_a () =
  gen_show "gen-empty" [] (req (model "openai-embeddings") []);
  gen_show "gen-single" [ oai_reply 2 ]
    (req (model "openai-embeddings") (texts2 "a" "b"));
  let m3 = { (model "openai-embeddings") with max_values = Some 2 } in
  gen_show "gen-split" [ oai_reply 2; oai_reply 2; oai_reply 1 ] (req m3 vals5);
  gen_show "gen-body-error" [ oai_reply 1 ]
    (req (model "openai-embeddings") [ media (Some "Zm9v") None "base64" ]);
  gen_show "gen-send-error"
    [
      Error
        (make_error ~tag:"NetworkError" ~operation:"send" ~provider:"p"
           "boom");
    ]
    (req (model "openai-embeddings") (texts2 "a" "b"))

let generate_b () =
  let m = { (model "openai-embeddings") with max_values = Some 2 } in
  gen_show "gen-second-error"
    [
      oai_reply 2;
      Error (make_error ~tag:"NetworkError" "second failed");
      oai_reply 1;
    ]
    (req m vals5);
  gen_show "gen-count-short" [ oai_reply 1 ]
    (req (model "openai-embeddings") (texts2 "a" "b"));
  gen_show "gen-count-over" [ oai_reply 3 ]
    (req (model "openai-embeddings") (texts2 "a" "b"));
  let m4 = { (model "openai-embeddings") with max_values = Some 0 } in
  gen_show "gen-max0" [ oai_reply 5 ] (req m4 vals5);
  let m5 = { (model "openai-embeddings") with max_values = Some 2 } in
  gen_show "gen-exhausted" [ oai_reply 2 ] (req m5 vals5);
  let m6 = { (model "openai-embeddings") with max_values = Some 5 } in
  gen_show "gen-max-eq" [ oai_reply 5 ] (req m6 vals5);
  let m7 =
    {
      (model "openai-embeddings") with
      auth_header = Some ("authorization", "Bearer k");
      headers = [ ("x-a", "1"); ("Authorization", "Bearer z") ];
    }
  in
  gen_show "gen-headers" [ oai_reply 2 ] (req m7 (texts2 "a" "b"))

(* ---------- model constructors ---------- *)

let model_result_show label = function
  | Ok m -> line label (model_show m)
  | Error e -> line label (err_show e)

let models_a () =
  line "model-openai-default"
    (model_show (openai_model ~api_key:"sk-1" "text-embedding-3-small"));
  line "model-openai-nokey" (model_show (openai_model "m"));
  line "model-openai-custom"
    (model_show
       (openai_model ~provider:"azure" ~metadata_key:"azmk"
          ~base_url:"https://az.example/v1/" ~api_key:"k"
          ~headers:[ ("api-key", "k2"); ("x", "y") ]
          ~body_defaults:(j "{\"dimensions\":8}") "dep1"));
  line "model-google-default"
    (model_show (google_model ~api_key:"gk" "gemini-embedding-001"));
  line "model-google-nokey" (model_show (google_model "m"));
  line "model-google-custom"
    (model_show
       (google_model ~api_key:""
          ~headers:[ ("x-goog-api-key", "override"); ("x-a", "1") ]
          ~body_defaults:(j "{\"taskType\":\"X\"}")
          "gemini-embedding-2-preview"));
  line "host-global" (vertex_host "global");
  line "host-eu" (vertex_host "eu");
  line "host-us" (vertex_host "us");
  line "host-region" (vertex_host "us-central1");
  line "host-empty" (vertex_host "");
  line "host-case" (vertex_host "Global")

let models_b () =
  model_result_show "vertex-embed2-project"
    (vertex_model ~access_token:"tok" ~project:"proj"
       "gemini-embedding-2-preview");
  model_result_show "vertex-embed2-exact"
    (vertex_model ~access_token:"tok" ~project:"proj"
       ~location:"europe-west4" "gemini-embedding-2");
  model_result_show "vertex-001"
    (vertex_model ~access_token:"tok" ~project:"proj"
       "gemini-embedding-001");
  model_result_show "vertex-predict"
    (vertex_model ~access_token:"tok" ~project:"proj" ~location:"us"
       "text-embedding-005");
  model_result_show "vertex-tuned"
    (vertex_model ~access_token:"tok" ~project:"proj" "endpoints/12345");
  model_result_show "vertex-express-predict"
    (vertex_model ~api_key:"k" "text-embedding-005");
  model_result_show "vertex-express-embed2"
    (vertex_model ~api_key:"k" "gemini-embedding-2-preview");
  model_result_show "vertex-express-tuned"
    (vertex_model ~api_key:"k" "endpoints/12345");
  model_result_show "vertex-express-embed2-base"
    (vertex_model ~api_key:"k" ~base_url:"https://custom.example"
       "gemini-embedding-2-preview");
  model_result_show "vertex-express-embed2-tuned"
    (vertex_model ~api_key:"k" "endpoints/gemini-embedding-2");
  model_result_show "vertex-noproject"
    (vertex_model ~access_token:"tok" "text-embedding-005");
  model_result_show "vertex-emptykey-project"
    (vertex_model ~api_key:"" ~project:"proj" "text-embedding-005");
  model_result_show "vertex-emptykey-noproject"
    (vertex_model ~api_key:"" "text-embedding-005");
  model_result_show "vertex-both-creds"
    (vertex_model ~api_key:"k" ~access_token:"tok" ~project:"proj"
       "text-embedding-005");
  model_result_show "vertex-eu"
    (vertex_model ~access_token:"tok" ~project:"proj" ~location:"eu"
       "text-embedding-005");
  model_result_show "vertex-base-override"
    (vertex_model ~base_url:"https://x.example/base" "gemini-embedding-001");
  model_result_show "vertex-emptykey-embed2"
    (vertex_model ~api_key:"" ~project:"proj" "gemini-embedding-2-preview");
  model_result_show "vertex-001-prefix"
    (vertex_model ~access_token:"tok" ~project:"proj"
       "gemini-embedding-001-v2")

let generate_vertex () =
  (match
     vertex_model ~access_token:"tok" ~project:"proj"
       "gemini-embedding-2-preview"
   with
   | Ok m ->
       gen_show "gen-vertex-split"
         [
           Ok
             (j
                "{\"embedding\":{\"values\":[1]},\"usageMetadata\":{\"promptTokenCount\":1}}");
           Ok
             (j
                "{\"embedding\":{\"values\":[2]},\"usageMetadata\":{\"promptTokenCount\":2}}");
         ]
         (req m (texts2 "a" "b"))
   | Error e -> line "gen-vertex-split" (err_show e));
  (match vertex_model ~access_token:"tok" ~project:"proj" "text-embedding-005" with
   | Ok m ->
       gen_show "gen-predict"
         [
           Ok
             (j
                "{\"predictions\":[{\"embeddings\":{\"values\":[1],\"statistics\":{\"token_count\":3}}},{\"embeddings\":{\"values\":[2],\"statistics\":{\"token_count\":4}}}]}");
         ]
         (req m (texts2 "a" "b"))
   | Error e -> line "gen-predict" (err_show e));
  gen_show "gen-google"
    [
      Ok
        (j
           "{\"embeddings\":[{\"values\":[1]},{\"values\":[2]}],\"usageMetadata\":{\"promptTokenCount\":6}}");
    ]
    (req (google_model ~api_key:"gk" "gemini-embedding-001") (texts2 "a" "b"))

let () =
  constructors_a ();
  constructors_b ();
  merge_a ();
  merge_b ();
  effective ();
  texts_only_cases ();
  gemini_content_cases ();
  gemini_config_cases ();
  bodies_openai ();
  bodies_google ();
  bodies_vertex ();
  float_decimal_a ();
  float_decimal_b ();
  float_special ();
  asint_cases ();
  b64_cases ();
  f32_cases ();
  decode_openai_a ();
  decode_openai_b ();
  decode_google_cases ();
  decode_predict_cases ();
  url_cases ();
  header_cases ();
  add_usage_cases ();
  join_cases ();
  chunks_cases ();
  generate_a ();
  generate_b ();
  generate_vertex ();
  models_a ();
  models_b ()
