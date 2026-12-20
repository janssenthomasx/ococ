(* Differential oracle for decision: runs the real
   lib/decision.ml (oracle_src copy, with real lib/json.ml
   and the verbatim Ai_core trim_base_url/apply_query pure
   entries) and prints one line per case; the SLA harness
   mirrors it case for case. *)
open Decision

let j s = Json.parse_exn s

let items s = match j s with Json.Array xs -> xs | _ -> []

let show_json v = Json.to_string v

let show_err e = "ERR " ^ e.tag ^ ":" ^ e.message

let show_res = function Ok v -> "OK " ^ show_json v | Error e -> show_err e

let show_fields fields = show_json (Json.Object fields)

let show_resp = function
  | Error e -> show_err e
  | Ok r ->
      "OK "
      ^ show_json
          (Json.Object
             [
               ("answers", Json.Array r.answers);
               ("usage?", Json.Bool (r.usage <> None));
               ("usage", Option.value r.usage ~default:Json.Null);
               ("native?", Json.Bool (r.native <> None));
               ("native", Option.value r.native ~default:Json.Null);
             ])

let line label value = Printf.printf "%s=%s\n" label value

let media ?base64 ?url ?ref_provider ?ref_id kind media_type =
  { kind; media_type; base64; url; ref_provider; ref_id }

let img = media ~base64:"QUJD" "image" "image/png"
let img_url = media ~url:"https://x.test/a.png" "image" "image/jpeg"
let img_ref = media "image" "image/webp"
let aud = media ~base64:"UklGRg==" "audio" "audio/x-wav"
let vid = media ~base64:"AAAA" "video" "video/mp4"
let fil = media ~base64:"JVBERg==" "file" "application/pdf"

let questions1 =
  items
    {|[{"name":"p","type":"predicate","instructions":"Is it?"},
       {"name":"c","type":"choice","instructions":"Pick",
        "choices":[{"value":"a","description":"A"},{"value":true,"description":"T"}]},
       {"name":"s","type":"score","instructions":"Rate",
        "levels":[{"label":"low"},{"label":"high","description":"top"}]}]|}

let () =
  (* error constructors, path_of_api, audio_formats *)
  line "err.ir" (show_err (invalid_request "bad thing"));
  line "err.io" (show_err (invalid_output "nope"));
  line "err.un" (show_err (unsupported ~provider:"prov" ~route:"rt" "why"));
  List.iter
    (fun api -> line ("path." ^ api) (path_of_api api))
    [ "system-one"; "openai-decisions"; "google-decisions";
      "cloudflare-run-decisions"; ""; "other" ];
  line "audio_formats"
    (String.concat ";" (List.map (fun (a, b) -> a ^ ">" ^ b) audio_formats));
  (* field / str_field / num_field *)
  let doc = j {|{"a":"x","n":"2.5","m":3,"o":{"k":1}}|} in
  List.iter
    (fun name ->
      line ("field." ^ name)
        (match field name doc with
         | Some v -> show_json v
         | None -> "none");
      line ("str_field." ^ name)
        (Option.value (str_field name doc) ~default:"none"))
    [ "a"; "n"; "m"; "o"; "zz" ];
  line "field.nonobj"
    (match field "a" (j {|"str"|}) with Some v -> show_json v | None -> "none");
  List.iter
    (fun raw ->
      let doc = Json.Object [ ("v", Json.Number raw) ] in
      line ("num_field." ^ raw)
        (match num_field "v" doc with
         | Some f -> string_of_float f
         | None -> "none"))
    [ "1e3"; "abc"; "0x1p4"; "inf"; "-inf"; "-0"; "2.5"; "1_000"; "nan";
      "1e999"; "0.1"; ".5"; "5."; "+3"; " 4 "; "1e-3"; "0b101" ];
  line "num_field.str"
    (match num_field "v" (j {|{"v":"3"}|}) with
     | Some f -> string_of_float f
     | None -> "none");
  (* num over float bit patterns *)
  List.iter
    (fun bits ->
      line
        (Printf.sprintf "num.%Ld" bits)
        (show_json (num (Int64.float_of_bits bits))))
    [
      0L; -9223372036854775808L; 4607182418800017408L; -4611686018427387904L;
      4611686018427387904L; 4611686018427387903L; 4609434218613702656L;
      4591870180066957722L; 4636737291354636288L; 4652007308841189376L;
      4770232979799555584L; 9218868437227405312L; -4503599627370496L;
      9219994336272220160L; 1L; -9223372036854775807L; 9218868437227405311L;
      4532249570000000000L; 4602678819172646912L; 4621819117588971520L;
      4633641066612748288L; 4655256043190398976L; 4673309071362076672L;
      4576918229304087675L; 4607182418800017409L; 4599676419421066581L;
      4609434218613702657L; 4557430888798830399L; 4669207300792553472L;
      4711637898575966215L;
    ];
  (* obj / str / opt_field *)
  line "obj.str" (show_json (obj [ ("k", str "v") ]));
  line "opt_field.some" (show_fields (opt_field "k" (Some (str "v"))));
  line "opt_field.none" (show_fields (opt_field "k" None));
  (* merge_records *)
  let merges =
    [
      (None, None);
      (Some (j {|{"a":1,"b":2}|}), None);
      (None, Some (j {|{"a":1}|}));
      (Some (j {|{"a":{"x":1,"y":2},"b":[1]}|}),
       Some (j {|{"a":{"y":3,"z":4},"b":[2],"c":null}|}));
      (Some (j {|{"a":1}|}), Some (j {|{"a":null}|}));
      (Some (j {|{"a":{"deep":{"v":1,"w":1}}}|}),
       Some (j {|{"a":{"deep":{"w":2}}}|}));
      (Some (j {|{"a":1,"b":2}|}), Some (j {|{"b":3,"c":4,"d":5}|}));
      (Some (j {|[1,2]|}), Some (j {|{"a":1}|}));
      (Some (j {|{"a":1}|}), Some (j {|[1]|}));
      (Some (j {|[1]|}), None);
      (None, Some (j {|[1]|}));
      (Some (j {|{"a":[1,{"x":1}]}|}), Some (j {|{"a":[2]}|}));
      (Some (j {|{"a":{"b":1}}|}), Some (j {|{"a":5}|}));
      (Some (j {|{"a":5}|}), Some (j {|{"a":{"b":1}}|}));
    ]
  in
  List.iteri
    (fun i (base, patch) ->
      line (Printf.sprintf "merge.%d" i) (show_fields (merge_records base patch)))
    merges;
  (* duplicate keys, built by hand (parser dedups) *)
  let dup_left =
    Json.Object [ ("a", Json.Number "1"); ("a", Json.Number "2"); ("b", Json.Number "3") ]
  in
  let dup_right =
    Json.Object [ ("a", Json.Number "9"); ("c", Json.Number "4"); ("c", Json.Number "5") ]
  in
  line "merge.dup" (show_fields (merge_records (Some dup_left) (Some dup_right)));
  line "merge.dup2"
    (show_fields
       (merge_records (Some (j {|{"x":1}|}))
          (Some (Json.Object [ ("y", Json.Number "1"); ("y", Json.Number "2") ]))));
  (* validate_questions *)
  List.iteri
    (fun i qs ->
      line (Printf.sprintf "validate.%d" i)
        (match validate_questions (items qs) with
         | Ok () -> "ok"
         | Error e -> show_err e))
    [
      "[]";
      {|[{"name":"a"}]|};
      {|[{"name":"a"},{"name":"a"}]|};
      {|[{"name":"a"},{"type":"x"},{"name":"b"}]|};
      {|[{"type":"x"},{"type":"y"}]|};
      {|[1,"x",null]|};
      {|[{"name":1},{"name":1}]|};
    ];
  (* answers_match *)
  let match_cases =
    [
      ({|[{"name":"p","type":"predicate"}]|},
       {|[{"name":"p","type":"predicate","probability":0.5}]|});
      ({|[{"name":"p","type":"predicate"}]|},
       {|[{"name":"p","type":"error","reason":"refusal"}]|});
      ({|[{"name":"p","type":"predicate"}]|},
       {|[{"name":"q","type":"predicate"}]|});
      ({|[{"name":"p","type":"predicate"}]|}, {|[{"name":"p","type":"choice"}]|});
      ({|[{"name":"p","type":"predicate"}]|}, "[]");
      ({|[{"name":"p","type":"wat"}]|}, {|[{"name":"p","type":"wat"}]|});
      ({|[{"type":"predicate"}]|}, {|[{"type":"predicate"}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":"a"},{"value":"b"}]}]|},
       {|[{"name":"c","type":"choice","choice":"a",
           "probabilities":[{"value":"a","probability":0.7},
                            {"value":"b","probability":0.3}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":"a"},{"value":"b"}]}]|},
       {|[{"name":"c","type":"choice","choice":"z",
           "probabilities":[{"value":"a"},{"value":"b"}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":"a"},{"value":"b"}]}]|},
       {|[{"name":"c","type":"choice","choice":"a",
           "probabilities":[{"value":"a"},{"value":"a"}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":"a"},{"value":"b"}]}]|},
       {|[{"name":"c","type":"choice","choice":"a",
           "probabilities":[{"value":"b"}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":1},{"value":2.0}]}]|},
       {|[{"name":"c","type":"choice","choice":2,
           "probabilities":[{"value":1.0},{"value":2}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":true},{"value":false}]}]|},
       {|[{"name":"c","type":"choice","choice":true,
           "probabilities":[{"value":false},{"value":true}]}]|});
      ({|[{"name":"c","type":"choice","choices":[{"value":"a"}]}]|},
       {|[{"name":"c","type":"choice",
           "probabilities":[{"value":"a"}]}]|});
      ({|[{"name":"c","type":"choice"}]|},
       {|[{"name":"c","type":"choice","choice":"a","probabilities":[]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{},{}]}]|},
       {|[{"name":"s","type":"score","score":1.5,
           "probabilities":[{"value":0},{"value":1},{"value":2}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{},{}]}]|},
       {|[{"name":"s","type":"score","score":2,
           "probabilities":[{"value":2},{"value":0},{"value":1}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{},{}]}]|},
       {|[{"name":"s","type":"score","score":2.1,
           "probabilities":[{"value":0},{"value":1},{"value":2}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{},{}]}]|},
       {|[{"name":"s","type":"score","score":-0.1,
           "probabilities":[{"value":0},{"value":1},{"value":2}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{},{}]}]|},
       {|[{"name":"s","type":"score",
           "probabilities":[{"value":0},{"value":1},{"value":2}]}]|});
      ({|[{"name":"s","type":"score","levels":[]}]|},
       {|[{"name":"s","type":"score","score":0,"probabilities":[]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{}]}]|},
       {|[{"name":"s","type":"score","score":1,
           "probabilities":[{"value":0.9},{"value":1.9}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{}]}]|},
       {|[{"name":"s","type":"score","score":1,
           "probabilities":[{"value":"0"},{"value":1}]}]|});
      ({|[{"name":"s","type":"score","levels":[{},{}]}]|},
       {|[{"name":"s","type":"score","score":1,
           "probabilities":[{"value":-0.5},{"value":1}]}]|});
    ]
  in
  List.iteri
    (fun i (qs, ans) ->
      line (Printf.sprintf "match.%d" i)
        (string_of_bool (answers_match (items qs) (items ans))))
    match_cases;
  (* Json.equal (used by answers_match choice arm) *)
  List.iteri
    (fun i (a, b) ->
      line (Printf.sprintf "jequal.%d" i) (string_of_bool (Json.equal (j a) (j b))))
    [
      ("1.0", "1"); ("-0", "0"); ("1e2", "100"); ("\"a\"", "\"a\"");
      ("[1,[2]]", "[1,[2.0]]"); ("{\"a\":1,\"b\":2}", "{\"b\":2,\"a\":1}");
      ("{\"a\":1}", "{\"a\":1,\"b\":2}"); ("null", "false"); ("true", "1");
      ("{\"a\":{\"x\":1}}", "{\"a\":{\"x\":2}}");
    ];
  line "jequal.nan"
    (string_of_bool (Json.equal (Json.Number "nan") (Json.Number "nan")));
  line "jequal.raw"
    (string_of_bool (Json.equal (Json.Number "abc") (Json.Number "abc")));
  (* encode_questions *)
  List.iteri
    (fun i qs ->
      line (Printf.sprintf "encq.%d" i) (show_res (encode_questions (items qs))))
    [
      {|[{"name":"p","type":"predicate","instructions":"I"}]|};
      {|[{"name":"p","type":"predicate","instructions":"I",
          "criteria":{"true":"yes","false":"no"}}]|};
      {|[{"name":"p","type":"predicate","criteria":null}]|};
      {|[{"name":"s","type":"score","instructions":"I",
          "levels":[{"label":"a"},{"label":"b","description":"B"},{}]}]|};
      {|[{"name":"s","type":"score"}]|};
      {|[{"name":"c","type":"choice","instructions":"I",
          "choices":[{"value":"a","description":"A"},{"value":true}]}]|};
      {|[{"name":"c","type":"choice",
          "choices":[{"value":true},{"value":"true"}]}]|};
      {|[{"name":"c","type":"choice",
          "choices":[{"value":1},{"value":2}]}]|};
      {|[{"name":"c","type":"choice","choices":[]}]|};
      {|[{"name":"x","type":"bogus"}]|};
      {|[{"type":"predicate"}]|};
      {|[42]|};
      "[]";
    ];
  (* %S quoting in the duplicate-choice error *)
  line "encq.quote"
    (show_res
       (encode_questions
          [
            Json.Object
              [
                ("name", Json.String "a\"b\\c\nd\001\127\195\169");
                ("type", Json.String "choice");
                ( "choices",
                  Json.Array
                    [
                      Json.Object [ ("value", Json.Bool true) ];
                      Json.Object [ ("value", Json.String "true") ];
                    ] );
              ];
          ]));
  (* plain / state_of *)
  line "plain.text" (show_json (plain (Text "hi")));
  line "plain.json" (show_json (plain (Json_part (j {|{"a":1}|}))));
  line "plain.media" (show_json (plain (Media_part { media = img; filename = None })));
  line "state_of.0" (show_json (state_of []));
  line "state_of.1" (show_json (state_of [ str "x" ]));
  line "state_of.2" (show_json (state_of [ str "x"; str "y" ]));
  (* require_inline / state_item direct *)
  line "inline.ok"
    (match require_inline ~provider:"p" ~route:"r" img with
     | Ok b -> b
     | Error e -> show_err e);
  line "inline.url"
    (match require_inline ~provider:"p" ~route:"r" img_url with
     | Ok b -> b
     | Error e -> show_err e);
  line "inline.ref"
    (match require_inline ~provider:"p" ~route:"r" img_ref with
     | Ok b -> b
     | Error e -> show_err e);
  let state_items =
    [
      (true, Media_part { media = img; filename = None });
      (true, Media_part { media = vid; filename = None });
      (true, Media_part { media = aud; filename = None });
      (true, Media_part { media = media ~base64:"AA" "audio" "audio/WAVE"; filename = None });
      (true, Media_part { media = media ~base64:"AA" "audio" "audio/mpeg"; filename = None });
      (true, Media_part { media = media ~base64:"AA" "audio" "sound/x-flac"; filename = None });
      (true, Media_part { media = media ~base64:"AA" "audio" "AUDIO/x-m4a"; filename = None });
      (true, Media_part { media = fil; filename = Some "doc.pdf" });
      (true, Media_part { media = fil; filename = None });
      (false, Media_part { media = fil; filename = Some "doc.pdf" });
      (false, Media_part { media = img; filename = None });
      (true, Text "hello");
      (true, Json_part (j {|{"k":1}|}));
      (true, Media_part { media = media ~base64:"AA" "model" "model/gltf"; filename = None });
    ]
  in
  List.iteri
    (fun i (files, part) ->
      line (Printf.sprintf "state_item.%d" i)
        (show_res (state_item ~provider:"p" ~route:"r" ~files part)))
    state_items;
  (* place_media across media_input modes and part mixes *)
  let part_mixes =
    [
      [];
      [ Text "only" ];
      [ Text "a"; Json_part (j {|{"k":1}|}) ];
      [ Text "a"; Media_part { media = img; filename = None } ];
      [ Media_part { media = img; filename = None };
        Text "mid";
        Media_part { media = img_url; filename = None } ];
      [ Media_part { media = aud; filename = None };
        Media_part { media = vid; filename = None };
        Media_part { media = img; filename = None } ];
      [ Media_part { media = fil; filename = Some "f.pdf" } ];
      [ Text "a"; Media_part { media = fil; filename = None }; Text "b" ];
      [ Json_part (j {|[1,2]|}); Media_part { media = img; filename = None } ];
      [ Media_part { media = img_ref; filename = None } ];
    ]
  in
  List.iter
    (fun mode ->
      List.iteri
        (fun i parts ->
          line
            (Printf.sprintf "place.%s.%d" mode i)
            (match place_media ~provider:"p" ~route:"r" ~media_input:mode parts with
             | Ok fields -> "OK " ^ show_fields fields
             | Error e -> show_err e))
        part_mixes)
    [ "assets"; "state"; "state.messages"; "root"; "bogus-mode" ];
  (* encode_system_one *)
  line "enc_sys.0"
    (show_res
       (encode_system_one ~provider:"p" ~route:"r" ~media_input:"assets"
          ~native:(Some (j {|{"temperature":0.5,"x":{"a":1}}|}))
          ~http_body:(Some (j {|{"x":{"b":2},"state":"override?"}|}))
          [ Text "hi" ] questions1));
  line "enc_sys.1"
    (show_res
       (encode_system_one ~provider:"p" ~route:"r" ~media_input:"root"
          ~native:None ~http_body:None
          [ Media_part { media = img; filename = None } ] questions1));
  line "enc_sys.badq"
    (show_res
       (encode_system_one ~provider:"p" ~route:"r" ~media_input:"assets"
          ~native:None ~http_body:None
          [ Media_part { media = aud; filename = None } ]
          (items {|[{"name":"x","type":"bogus"}]|})));
  (* to_answer *)
  let to_answer_cases =
    [
      ({|{"name":"p","type":"predicate"}|}, {|{"type":"refusal","message":"no"}|});
      ({|{"name":"p","type":"predicate"}|}, {|{"type":"refusal"}|});
      ({|{"name":"p","type":"predicate"}|}, {|{"type":"noul","noul":0.75}|});
      ({|{"name":"p","type":"predicate"}|}, {|{"type":"noul"}|});
      ({|{"name":"c","type":"choice","choices":[{"value":"a"},{"value":"b"},{"value":true}]}|},
       {|{"type":"choice","choice":"b","confidence":0.9,
          "probabilities":{"true":0.1,"a":0.2,"b":0.7}}|});
      ({|{"name":"c","type":"choice","choices":[{"value":"a"}]}|},
       {|{"type":"choice","choice":"zz",
          "probabilities":{"zz":0.5,"a":0.5,"mm":0.1}}|});
      ({|{"name":"c","type":"choice","choices":[{"value":1},{"value":"a"}]}|},
       {|{"type":"choice","choice":"","probabilities":{"":0.3,"a":0.7}}|});
      ({|{"name":"c","type":"choice","choices":[{"value":"a"}]}|},
       {|{"type":"choice"}|});
      ({|{"name":"s","type":"score","levels":[{"label":"lo"},{"label":"mid"},{"label":"hi"}]}|},
       {|{"type":"score","score":1.2,"confidence":0.8,
          "probabilities":{"2":0.2,"0":0.5,"1":0.3}}|});
      ({|{"name":"s","type":"score","levels":[{"label":"lo"},{}]}|},
       {|{"type":"score","score":0,
          "probabilities":{"1":0.4,"10":0.1,"-1":0.2,"x":0.3,"1.9":0.05,"1e2":0.01}}|});
      ({|{"name":"s","type":"score","levels":[]}|},
       {|{"type":"other","score":3,"probabilities":{"0":1}}|});
      ({|{"name":"s","type":"score","levels":[{"label":"lo"}]}|}, {|{}|});
      ({|{}|}, {|{"type":"noul","noul":1}|});
    ]
  in
  List.iteri
    (fun i (q, a) ->
      line (Printf.sprintf "to_answer.%d" i) (show_json (to_answer (j q) (j a))))
    to_answer_cases;
  (* total_tokens *)
  List.iteri
    (fun i (a, b, c) ->
      line (Printf.sprintf "total.%d" i)
        (match total_tokens a b c with
         | Some f -> string_of_float f
         | None -> "none"))
    [
      (Some 1., Some 2., None); (Some 1., None, None); (None, Some 2., None);
      (None, None, None); (Some 1., Some 2., Some 9.); (None, None, Some 0.);
      (Some 0.1, Some 0.2, None);
    ];
  (* decode_system_one *)
  let sys_data =
    j
      {|{"answers":{"p":{"type":"noul","noul":0.6},
                    "c":{"type":"choice","choice":"a","confidence":0.9,
                         "probabilities":{"a":0.9,"true":0.1}},
                    "s":{"type":"score","score":1,"confidence":0.8,
                         "probabilities":{"0":0.2,"1":0.8}}},
         "usage":{"input_tokens":10,"output_tokens":5,"total_tokens":999,
                  "cost":0.0125},
         "model":"m1","id":"resp1","provider":"prov",
         "provider_metadata":{"meta":{"extra":1,"model":"inner"}}}|}
  in
  line "dec_sys.0" (show_resp (decode_system_one ~metadata_key:"meta" questions1 sys_data));
  line "dec_sys.1"
    (show_resp
       (decode_system_one ~metadata_key:"meta" questions1
          (j {|{"answers":{"p":{"type":"noul","noul":1}}}|})));
  line "dec_sys.2"
    (show_resp
       (decode_system_one ~metadata_key:"meta"
          (items {|[{"name":"a","type":"predicate"},{"name":"a","type":"predicate"}]|})
          (j {|{"answers":{"a":{"type":"noul","noul":0.1},"b":{"type":"noul","noul":0.2}}}|})));
  line "dec_sys.3"
    (show_resp
       (decode_system_one ~metadata_key:"meta" questions1
          (j {|{"answers":{"p":{"type":"refusal"},"c":{"type":"choice","choice":"a","probabilities":{"a":1,"true":0}},"s":{"type":"score","score":0,"probabilities":{"0":1,"1":0}}},"usage":{"input_tokens":3}}|})));
  line "dec_sys.4"
    (show_resp (decode_system_one ~metadata_key:"meta" questions1 (j {|{"answers":[]}|})));
  line "dec_sys.5"
    (show_resp
       (decode_system_one ~metadata_key:"other" questions1
          (j {|{"answers":{"p":{"type":"noul","noul":0},"c":{"type":"choice","choice":true,"probabilities":{"a":0,"true":1}},"s":{"type":"score","score":1,"probabilities":{"0":0,"1":1}}},"provider_metadata":{"meta":{"x":1}}}|})));
  (* encode_openai *)
  let openai_parts =
    [
      Text "hello";
      Json_part (j {|{"k":1}|});
      Json_part (j {|[{"a":1},{"b":2}]|});
      Json_part (j {|[]|});
      Json_part (j {|[1,2]|});
      Json_part (j {|"str"|});
      Json_part (j {|42|});
      Json_part (j {|null|});
      Media_part { media = img; filename = None };
      Media_part { media = img_url; filename = None };
    ]
  in
  line "enc_oai.0"
    (show_res
       (encode_openai ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:
            (Some
               (Json.Object
                  [
                    ("promptCacheKey", Json.String "k1");
                    ("safetyIdentifier", Json.String "s1");
                    ("other", Json.Number "1");
                    ("promptCacheKey", Json.String "dup");
                  ]))
          ~http_body:(Some (j {|{"other":2,"extra":3}|}))
          openai_parts questions1));
  line "enc_oai.audio"
    (show_res
       (encode_openai ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part { media = aud; filename = None } ] questions1));
  line "enc_oai.imgref"
    (show_res
       (encode_openai ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part { media = img_ref; filename = None } ] questions1));
  line "enc_oai.q"
    (show_res
       (encode_openai ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None [ Text "x" ]
          (items
             {|[{"name":"c","type":"choice","instructions":"I",
                 "choices":[{"value":"a"},{"value":"b","description":"B"},"raw"]},
                {"name":"p","type":"predicate","instructions":"I","extra":1,
                 "criteria":{"true":"yes","false":"no"}},
                {"name":"p2","type":"predicate","instructions":"I",
                 "criteria":{"false":"only false"}},
                {"name":"p3","type":"predicate","instructions":"I",
                 "criteria":{"true":5}},
                {"name":"s","type":"score","levels":[{"label":"lo"}]},
                {"name":"u","type":"bogus","keep":true}]|})));
  line "enc_oai.native_nonobj"
    (show_res
       (encode_openai ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:(Some (j {|[1]|})) ~http_body:None [ Text "x" ] questions1));
  (* decode_openai *)
  line "dec_oai.0"
    (show_resp
       (decode_openai ~metadata_key:"meta" questions1
          (j {|{"answers":[
                 {"name":"s","type":"score","score":1,"probabilities":[{"value":0,"probability":0.2},{"value":1,"probability":0.8}]},
                 {"name":"p","type":"predicate","probability":0.6},
                 {"name":"c","type":"choice","choice":"a","probabilities":[{"value":"a","probability":0.9},{"value":true,"probability":0.1}]}],
               "usage":{"input_tokens":10,"output_tokens":5},
               "model":"m1"}|})));
  line "dec_oai.1"
    (show_resp
       (decode_openai ~metadata_key:"meta" questions1
          (j {|{"answers":[{"name":"p","type":"refusal","message":"no"},
                            {"name":"c","type":"choice","choice":"a","probabilities":[]}],
               "usage":{"input_tokens":1,"total_tokens":7}}|})));
  line "dec_oai.2"
    (show_resp
       (decode_openai ~metadata_key:"meta"
          (items {|[{"type":"predicate"},{"name":"x","type":"predicate"}]|})
          (j {|{"answers":[{"type":"predicate","probability":0.5},
                            {"name":"x","type":"refusal"}]}|})));
  line "dec_oai.3"
    (show_resp (decode_openai ~metadata_key:"meta" questions1 (j {|{}|})));
  line "dec_oai.4"
    (show_resp
       (decode_openai ~metadata_key:"meta" questions1
          (j {|{"answers":[{"type":"refusal"}]}|})));
  (* encode_google *)
  let google_parts =
    [
      Text "one";
      Json_part (j {|{"k":1}|});
      Text "two";
      Media_part { media = img; filename = None };
      Text "three";
      Media_part { media = media ~base64:"AA" "audio" "Audio/MP3"; filename = None };
      Media_part { media = vid; filename = None };
      Media_part { media = fil; filename = None };
      Media_part
        { media = media ~url:"HTTPS://x.test/v.mp4" "video" "video/mp4";
          filename = None };
      Media_part
        { media = media ~ref_provider:"google" ~ref_id:"files/abc" "image"
            "image/png";
          filename = None };
    ]
  in
  line "enc_goog.0"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:(Some (j {|{"mediaResolution":"high","temperature":1}|}))
          ~http_body:None google_parts questions1));
  line "enc_goog.ultra"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:(Some (j {|{"mediaResolution":"ultra_high"}|}))
          ~http_body:None
          [ Media_part { media = img; filename = None };
            Media_part { media = vid; filename = None };
            Media_part { media = aud; filename = None } ]
          questions1));
  line "enc_goog.pdf_upper"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part
              { media = media ~base64:"AA" "file" "Application/PDF";
                filename = None } ]
          questions1));
  line "enc_goog.badkind"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part
              { media = media ~base64:"AA" "file" "text/plain"; filename = None } ]
          questions1));
  line "enc_goog.http"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part
              { media = media ~url:"http://x.test/a.png" "image" "image/png";
                filename = None } ]
          questions1));
  line "enc_goog.refother"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part
              { media = media ~ref_provider:"other" ~ref_id:"x" "image"
                  "image/png";
                filename = None } ]
          questions1));
  line "enc_goog.q"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:(Some (j {|[1]|})) ~http_body:(Some (j {|{"z":1}|}))
          [ Text "x" ]
          (items
             {|[{"name":"p","type":"predicate","instructions":"I",
                 "criteria":{"true":"yes","false":"no"}},
                {"name":"p2","type":"predicate","instructions":"J"},
                {"name":"c","type":"choice","instructions":"K",
                 "choices":[{"value":"a","description":"A"}]}]|})));
  line "enc_goog.part_first"
    (show_res
       (encode_google ~provider:"p" ~route:"r" ~model_id:"m" ~native:None
          ~http_body:None
          [ Media_part
              { media = media ~base64:"AA" "file" "text/plain"; filename = None } ]
          (items {|[{"name":"x","type":"bogus"}]|})));
  (* decode_google *)
  line "dec_goog.0"
    (show_resp
       (decode_google ~metadata_key:"meta" questions1
          (j {|{"answers":{"p":{"type":"noul","noul":0.6},
                            "c":{"type":"choice","choice":"a","probabilities":{"a":0.9,"true":0.1}},
                            "s":{"type":"score","score":1,"probabilities":{"0":0.2,"1":0.8}}},
               "usage":{"total_input_tokens":10,"total_output_tokens":5,
                        "total_tokens":20}}|})));
  line "dec_goog.1"
    (show_resp
       (decode_google ~metadata_key:"meta" questions1
          (j {|{"answers":{"p":{"type":"noul","noul":0.6}}}|})));
  line "dec_goog.2"
    (show_resp
       (decode_google ~metadata_key:"meta" questions1
          (j {|{"answers":{"p":{"type":"noul","noul":0.6},
                            "c":{"type":"choice","choice":"a","probabilities":{"a":1,"true":0}},
                            "s":{"type":"score","score":0,"probabilities":{"0":1,"1":0}}}}|})));
  (* cloudflare *)
  line "enc_cf.0"
    (show_res
       (encode_cloudflare ~provider:"p" ~route:"r" ~model_id:"m"
          ~native:(Some (j {|{"x":1}|})) ~http_body:None
          [ Text "hi"; Media_part { media = img; filename = None } ]
          questions1));
  line "dec_cf.0"
    (show_resp
       (decode_cloudflare ~metadata_key:"meta" questions1
          (Json.Object [ ("result", sys_data) ])));
  line "dec_cf.1"
    (show_resp
       (decode_cloudflare ~metadata_key:"meta" questions1
          (Json.Object [ ("result", Json.Object [ ("result", sys_data) ]) ])));
  line "dec_cf.2"
    (show_resp (decode_cloudflare ~metadata_key:"meta" questions1 (j {|{}|})));
  line "dec_cf.3"
    (show_resp
       (decode_cloudflare ~metadata_key:"meta" questions1
          (j {|{"result":{"answers":{}}}|})));
  line "dec_cf.4"
    (show_resp
       (decode_cloudflare ~metadata_key:"meta" questions1
          (j {|{"result":42}|})));
  (* generate with scripted send *)
  let gen label ~send model ?native ?http_body ?(query = []) parts qs =
    let sent = ref None in
    let send' url body =
      sent := Some (url, body);
      send
    in
    let result =
      generate ~send:send' model ~native ~http_body ~query parts qs
    in
    (match !sent with
     | None -> line (label ^ ".sent") "none"
     | Some (url, body) ->
         line (label ^ ".url") url;
         line (label ^ ".body") (show_json body));
    line label (show_resp result)
  in
  let model provider api =
    { provider; api; model_id = "mid"; base_url = "https://api.test/v1///";
      metadata_key = "meta"; media_input = None }
  in
  gen "gen.sys" ~send:(Ok sys_data) (model "openrouter" "system-one")
    [ Text "hi"; Media_part { media = img; filename = None } ] questions1;
  gen "gen.sys.assets" ~send:(Ok sys_data) (model "someone" "system-one")
    [ Text "hi"; Media_part { media = img; filename = None } ] questions1;
  gen "gen.sys.baseten" ~send:(Ok sys_data) (model "baseten" "system-one")
    [ Text "hi"; Media_part { media = fil; filename = Some "f" } ] questions1;
  gen "gen.sys.root" ~send:(Ok sys_data)
    (model "openai-compatible" "system-one")
    [ Text "hi"; Media_part { media = aud; filename = None } ] questions1;
  gen "gen.sys.explicit" ~send:(Ok sys_data)
    { (model "openrouter" "system-one") with media_input = Some "assets" }
    [ Media_part { media = img; filename = None } ] questions1;
  gen "gen.oai"
    ~send:
      (Ok
         (j {|{"answers":[
                {"name":"p","type":"predicate","probability":0.6},
                {"name":"c","type":"choice","choice":"a","probabilities":[{"value":"a","probability":0.9},{"value":true,"probability":0.1}]},
                {"name":"s","type":"score","score":1,"probabilities":[{"value":0,"probability":0.2},{"value":1,"probability":0.8}]}],
              "usage":{"input_tokens":3,"output_tokens":4},"model":"m"}|}))
    (model "openai" "openai-decisions") [ Text "hi" ] questions1;
  gen "gen.goog"
    ~send:
      (Ok
         (j {|{"answers":{"p":{"type":"noul","noul":0.6},
                           "c":{"type":"choice","choice":"a","probabilities":{"a":0.9,"true":0.1}},
                           "s":{"type":"score","score":1,"probabilities":{"0":0.2,"1":0.8}}}}|}))
    (model "google" "google-decisions") [ Text "hi" ] questions1;
  gen "gen.cf"
    ~send:(Ok (Json.Object [ ("result", sys_data) ]))
    (model "cloudflare" "cloudflare-run-decisions") [ Text "hi" ] questions1;
  gen "gen.query" ~send:(Ok sys_data)
    { (model "openrouter" "system-one") with
      base_url = "https://api.test/v1?keep=1&x=old&empty=" }
    ~query:[ ("x", "new val"); ("y", "a+b&c"); ("keep", "2") ]
    [ Text "hi" ] questions1;
  gen "gen.query2" ~send:(Ok sys_data) (model "openrouter" "system-one")
    ~query:[ ("q", "caf\195\169") ] [ Text "hi" ] questions1;
  gen "gen.unknown" ~send:(Ok sys_data) (model "p" "bogus-api")
    [ Text "hi" ] questions1;
  gen "gen.emptyq" ~send:(Ok sys_data) (model "p" "system-one")
    [ Text "hi" ] [];
  gen "gen.dupq" ~send:(Ok sys_data) (model "p" "system-one") [ Text "hi" ]
    (items {|[{"name":"a","type":"predicate"},{"name":"a","type":"predicate"}]|});
  gen "gen.encerr" ~send:(Ok sys_data) (model "someone" "system-one")
    [ Media_part { media = aud; filename = None } ] questions1;
  gen "gen.senderr"
    ~send:(Error { tag = "Transport"; message = "boom" })
    (model "openrouter" "system-one") [ Text "hi" ] questions1;
  gen "gen.decoderr" ~send:(Ok (j {|{"answers":{}}|}))
    (model "openrouter" "system-one") [ Text "hi" ] questions1;
  gen "gen.mismatch"
    ~send:
      (Ok
         (j {|{"answers":{"p":{"type":"noul","noul":0.6},
                           "c":{"type":"choice","choice":"zz","probabilities":{"a":0.9,"true":0.1}},
                           "s":{"type":"score","score":1,"probabilities":{"0":0.2,"1":0.8}}}}|}))
    (model "openrouter" "system-one") [ Text "hi" ] questions1;
  gen "gen.native" ~send:(Ok sys_data) (model "openrouter" "system-one")
    ~native:(j {|{"temperature":0.2}|})
    ~http_body:(j {|{"temperature":0.9,"trace":"t1"}|})
    [ Text "hi" ] questions1
