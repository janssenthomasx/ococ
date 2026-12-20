(* Differential oracle for openapi: runs the real
   lib/openapi.ml over a fixed input set. Canonical lines
   mirror openapi_harness.sla: strings via Printf %S, long
   payloads as length + FNV-1a hash + quoted head/tail.
   Environment caliber: the runner exports FIXDIR (fixture
   root with xdg-empty/ and xdg-bin/opencode/bin/gzip),
   HOME and XDG_CACHE_HOME; this oracle drives PATH /
   XDG_CACHE_HOME via Unix.putenv per env case, exactly
   the values the harness passes as its EnvPair list. *)

module O = Openapi

let line tag payload = Printf.printf "%s %s\n%!" tag payload
let q s = Printf.sprintf "%S" s
let b2s b = if b then "true" else "false"

let fnv s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 0x100000001b3L)
    s;
  !h

let payload s =
  let n = String.length s in
  Printf.sprintf "len=%d hash=%016Lx head=%S tail=%S" n (fnv s)
    (String.sub s 0 (min 24 n))
    (String.sub s (max 0 (n - 24)) (min 24 n))

let opt_payload = function None -> "none" | Some s -> payload s
let opt_q = function None -> "none" | Some s -> q s

let fixdir = Sys.getenv "FIXDIR"

let set_env path xdg =
  Unix.putenv "PATH" path;
  Unix.putenv "XDG_CACHE_HOME" (fixdir ^ "/" ^ xdg)

let with_text f text =
  match Json.parse text with
  | Ok v -> f v
  | Error _ -> "parsefail"

let lift tag text =
  line tag (with_text (fun v -> Json.to_string (O.lift_parameter_descriptions v)) text)

let stab tag text =
  line tag
    (with_text
       (fun v ->
         try Json.to_string (O.stabilize v)
         with Failure msg -> "fail:" ^ msg)
       text)

let col tag text =
  line tag (with_text (fun v -> Json.to_string (O.collapse_copies v)) text)

let b64c tag text = line tag (opt_payload (O.base64_decode text))

let gz tag b64text =
  match O.base64_decode b64text with
  | Some raw -> line tag (opt_payload (O.gunzip_text raw))
  | None -> line tag "b64fail"

let obj fields = Json.Object fields
let str s = Json.String s
let num s = Json.Number s

let sec_lift () =

  lift "L01" "{\"openapi\":\"3.0.0\"}";
  lift "L02" "{\"paths\":[]}";
  lift "L03" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"type\":\"string\",\"description\":\"hi\"}}]}}}}";
  lift "L04" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"description\":\"own\",\"schema\":{\"type\":\"string\",\"description\":\"hi\"}}]}}}}";
  lift "L05" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"description\":5,\"schema\":{\"description\":\"hi\"}}]}}}}";
  lift "L06" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":\"str\"}]}}}}";
  lift "L07" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":5}}]}}}}";
  lift "L08" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\"}]}}]}}}}";
  lift "L09" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\"},{\"type\":\"string\"}]}}]}}}}";
  lift "L10" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\"},{\"type\":\"string\"},{\"type\":\"number\"}]}}]}}}}";
  lift "L11" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\"},{\"type\":\"string\"}],\"type\":\"object\"}}]}}}}";
  lift "L12" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":\"schema-d\",\"allOf\":[{\"description\":\"allof-d\"},{\"type\":\"string\"}]}}]}}}}";
  lift "L13" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"first\"},{\"description\":\"second\"},{\"type\":\"string\"}]}}]}}}}";
  lift "L14" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\",\"extra\":1},{\"type\":\"string\"}]}}]}}}}";
  lift "L15" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":5},{\"type\":\"string\"}]}}]}}}}";
  lift "L16" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":{\"description\":\"d\"},\"description\":\"sd\"}}]}}}}";
  lift "L17" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":\"sd\",\"allOf\":[{\"type\":\"string\"},{\"type\":\"number\"}]}}]}}}}";
  lift "L18" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[\"justastring\"]}}}}";
  lift "L19" "{\"paths\":{\"/a\":{\"get\":\"nope\"}}}";
  lift "L20" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":{}}}}}";
  lift "L21" "{\"paths\":{\"/a\":\"nope\"}}";
  lift "L22" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":\"d1\"}}]},\"post\":{\"parameters\":[{\"name\":\"y\",\"schema\":{\"allOf\":[{\"description\":\"d2\"}]}}]}},\"/b\":{\"delete\":{\"parameters\":[]}}}}";
  lift "L23" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{}}]}}}}";
  lift "L24" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"allOf\":[{\"description\":\"x\"}]}]}}]}}}}";
  lift "L25" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[],\"description\":\"d\",\"type\":\"string\"}}]}}}}";
  lift "L26" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"schema\":{\"description\":\"d\"},\"name\":\"x\"}]}}}}";
  lift "L27" "{\"z\":1,\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"schema\":{\"description\":\"d\"}}]}}},\"a\":2}";
  lift "L28" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":\"caf\\u00e9 \\u0001 end\"}}]}}}}";
  lift "L29" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"default\":1.50,\"description\":\"d\"}}]}}}}";
  lift "L30" "{";
  lift "L31" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",/*c*/\"schema\":{\"description\":\"d\",},},],},},},}";
  lift "L32" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"name\":\"y\",\"schema\":{\"description\":\"d\"}}]}}}}";
  lift "L33" "[]";
  lift "L34" "\"text\"";
  lift "L35" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{\"description\":\"d\"}],\"description\":\"sd\",\"type\":\"t\"}}]}}}}";
  lift "L36" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[{},{\"description\":\"d\"}]}}]}}}}";
  lift "L37" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"allOf\":[[{\"description\":\"d\"}]]}}]}}}}";
  lift "L38" "{\"paths\":{\"/a\":{\"get\":{\"parameters\":[{\"name\":\"x\",\"schema\":{\"description\":\"d\"}}],\"summary\":\"s\"}}}}";
  let p33 =
    obj
      [
        ("schema", obj [ ("description", str "first") ]);
        ("schema", obj [ ("description", str "second") ]);
        ("name", str "x");
      ]
  in
  line "L33c" (Json.to_string (O.lift_parameter p33));
  let param1 = obj [ ("schema", obj [ ("description", str "d1") ]) ] in
  let param2 = obj [ ("schema", obj [ ("description", str "d2") ]) ] in
  let op34 =
    obj [ ("parameters", Json.Array [ param1 ]); ("parameters", Json.Array [ param2 ]) ]
  in
  let doc34 = obj [ ("paths", obj [ ("/a", obj [ ("get", op34) ]) ]) ] in
  line "L34c" (Json.to_string (O.lift_parameter_descriptions doc34));
  let paths35 =
    obj [ ("/a", obj [ ("get", obj [ ("parameters", Json.Array [ param1 ]) ]) ]) ]
  in
  let doc35 = obj [ ("paths", paths35); ("paths", obj []) ] in
  line "L35c" (Json.to_string (O.lift_parameter_descriptions doc35));
  let p36 =
    obj
      [
        ( "schema",
          obj
            [
              ("description", str "a");
              ("description", str "b");
              ("type", str "t");
            ] );
      ]
  in
  line "L36c" (Json.to_string (O.lift_parameter p36));
  let p37a =
    obj [ ("description", str "x"); ("schema", obj [ ("description", str "d") ]) ]
  in
  line "L37c" (Json.to_string (O.lift_parameter p37a));
  let p37b =
    obj [ ("schema", obj [ ("description", str "d") ]); ("description", str "x") ]
  in
  line "L38c" (Json.to_string (O.lift_parameter p37b))

let sec_stab () =
  stab "S01" "{\"paths\":{}}";
  stab "S02" "{\"components\":{\"schemas\":{\"B\":{\"type\":\"string\"},\"A\":{\"type\":\"number\"}}}}";
  stab "S03" "{\"components\":{\"schemas\":{\"Union_1\":{\"type\":\"string\"}}}}";
  stab "S04" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"}}}}";
  stab "S05" "{\"components\":{\"schemas\":{\"Objects_\":{\"type\":\"object\"},\"Objects_2\":{\"type\":\"array\"},\"Arrays_\":{\"type\":\"object\"},\"Arrays_10\":{\"type\":\"string\"}}}}";
  stab "S06" "{\"components\":{\"schemas\":{\"FooEncoded_1\":{\"type\":\"string\"},\"FooEncoded_2\":{\"type\":\"number\"}}}}";
  stab "S07" "{\"components\":{\"schemas\":{\"FooEncoded\":{\"type\":\"boolean\"},\"FooEncoded_1\":{\"type\":\"string\"}}}}";
  stab "S08" "{\"components\":{\"schemas\":{\"XEncoded_\":{\"type\":\"string\"}}}}";
  stab "S09" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"},\"A\":{\"$ref\":\"#/components/schemas/Union_1\"}}}}";
  stab "S10" "{\"components\":{\"schemas\":{\"Union_\":{\"$ref\":\"#/components/schemas/Union_1\"},\"Union_1\":{\"$ref\":\"#/components/schemas/Union_\"}}}}";
  stab "S11" "{\"components\":{\"schemas\":{\"Union_\":{},\"Union_1\":{\"$ref\":\"#/components/schemas/Union_1\"}}}}";
  stab "S12" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\",\"properties\":{\"a\":{\"$ref\":\"#/components/schemas/Union_1\"},\"b\":{\"$ref\":\"#/components/schemas/Union_1\"}}},\"Union_1\":{\"type\":\"string\"}}}}";
  stab "S13" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"},\"Union_2\":{\"type\":\"string\"},\"R\":{\"$ref\":\"#/components/schemas/Union_2\"}}}}";
  stab "S15" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"},\"A_2\":{\"type\":\"number\"}}}}";
  stab "S16" "{\"components\":{\"schemas\":{\"a\":{\"type\":\"string\"},\"B\":{\"type\":\"string\"},\"_x\":{\"type\":\"string\"},\"A\":{\"type\":\"string\"}}}}";
  stab "S17" "{\"components\":{\"schemas\":{\"A\":{\"$ref\":\"#/components/parameters/X\"},\"B\":{\"$ref\":5},\"C\":{\"$ref\":\"#/components/schemas/\"}}}}";
  stab "S18" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"},\"Deep\":{\"allOf\":[{\"anyOf\":[{\"$ref\":\"#/components/schemas/Union_1\"}]}]}}}}";
  stab "S19" "{\"components\":[]}";
  stab "S20" "{\"components\":{\"schemas\":[]}}";
  stab "S21" "[{\"$ref\":\"#/components/schemas/A\"}]";
  stab "S22" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_12\":{\"type\":\"string\"}}}}";
  stab "S23" "{\"components\":{\"schemas\":{\"Union\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"},\"Union_\":{\"type\":\"boolean\"}}}}";
  stab "S24" "{\"components\":{\"schemas\":{\"BEncoded_1\":{\"type\":\"string\"},\"AEncoded_1\":{\"allOf\":[{\"$ref\":\"#/components/schemas/BEncoded_1\"}]}}}}";
  stab "S25" "{\"components\":{\"schemas\":{\"Plain\":{\"type\":\"string\"},\"Union_\":{},\"Union_1\":{\"$ref\":\"#/components/schemas/Plain\"}}}}";
  stab "S27" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\"},\"Union_1\":{\"type\":\"string\"}}},\"paths\":{\"/a\":{\"get\":{\"responses\":{\"200\":{\"$ref\":\"#/components/schemas/Union_1\"}}}}}}";
  stab "S28" "{\"components\":{\"schemas\":{\"Objects_1\":{\"type\":\"string\"}}}}";
  stab "S29" "{\"components\":{\"schemas\":{\"Arrays_\":{\"type\":\"object\"},\"Arrays_1\":{\"$ref\":\"#/components/schemas/Arrays_\"}}}}";
  stab "S30" "{\"components\":{\"schemas\":{\"ZEncoded_3\":{\"type\":\"string\"},\"ZEncoded_10\":{\"type\":\"string\"}}}}";
  stab "S31" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"}},\"other\":1},\"x\":2}";
  stab "S32" "{\"components\":{\"schemas\":{\"Union_\":{\"type\":\"object\",\"properties\":{\"u\":{\"$ref\":\"#/components/schemas/Union_1\"}}},\"Union_1\":{\"type\":\"object\",\"properties\":{\"v\":{\"$ref\":\"#/components/schemas/Union_2\"}}},\"Union_2\":{\"type\":\"string\"}}}}";
  let doc1 =
    obj
      [
        ( "components",
          obj
            [
              ( "schemas",
                obj
                  [
                    ("Union_", obj [ ("type", str "object") ]);
                    ("Union_1", obj [ ("type", str "string") ]);
                  ] );
            ] );
      ]
  in
  let out1 = O.stabilize doc1 in
  let target =
    fst
      (List.find
         (fun (_, v) -> v = obj [ ("type", str "string") ])
         (O.schemas_of out1))
  in
  let doc2 =
    obj
      [
        ( "components",
          obj
            [
              ( "schemas",
                obj
                  [
                    ("Union_", obj [ ("type", str "object") ]);
                    ("Union_1", obj [ ("type", str "string") ]);
                    (target, obj [ ("type", str "number") ]);
                  ] );
            ] );
      ]
  in
  line "S14"
    (try Json.to_string (O.stabilize doc2)
     with Failure msg -> "fail:" ^ msg);
  let dup_diff =
    obj
      [
        ( "components",
          obj
            [
              ( "schemas",
                obj
                  [
                    ("A", obj [ ("type", str "string") ]);
                    ("A", obj [ ("type", str "number") ]);
                  ] );
            ] );
      ]
  in
  line "S26a"
    (try Json.to_string (O.stabilize dup_diff)
     with Failure msg -> "fail:" ^ msg);
  let dup_same =
    obj
      [
        ( "components",
          obj
            [
              ( "schemas",
                obj
                  [
                    ("A", obj [ ("type", str "string") ]);
                    ("A", obj [ ("type", str "string") ]);
                  ] );
            ] );
      ]
  in
  line "S26b"
    (try Json.to_string (O.stabilize dup_same)
     with Failure msg -> "fail:" ^ msg)

let sec_collapse () =
  col "C01" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"B\":{\"type\":\"number\"}}}}";
  col "C02" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"},\"R\":{\"$ref\":\"#/components/schemas/A_1\"}}}}";
  col "C03" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"number\"}}}}";
  col "C04" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"},\"A_1_2\":{\"type\":\"string\"}}}}";
  col "C05" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"number\"},\"B\":{\"$ref\":\"#/components/schemas/A\"},\"B_1\":{\"$ref\":\"#/components/schemas/A_1\"}}}}";
  col "C06" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"},\"B\":{\"$ref\":\"#/components/schemas/A\"},\"B_1\":{\"$ref\":\"#/components/schemas/A_1\"}}}}";
  col "C07" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"}}},\"paths\":{\"/a\":{\"get\":{\"responses\":{\"200\":{\"$ref\":\"#/components/schemas/A_1\"}}}}}}";
  col "C08" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_0\":{\"type\":\"string\"}}}}";
  col "C09" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_\":{\"type\":\"string\"}}}}";
  col "C10" "{\"components\":{\"schemas\":{\"\":{\"type\":\"string\"},\"_1\":{\"type\":\"string\"}}}}";
  col "C11" "{\"z\":1,\"components\":{\"schemas\":{\"B\":{\"type\":\"number\"},\"A\":{\"type\":\"string\"}}},\"a\":2}";
  col "C12" "{\"components\":{\"schemas\":{\"A_1\":{\"type\":\"string\"}}}}";
  col "C13" "{\"components\":{\"schemas\":{\"A\":{\"b\":1,\"a\":2},\"A_1\":{\"a\":2,\"b\":1}}}}";
  col "C14" "{\"components\":{\"schemas\":{\"A\":{\"x\":1.0},\"A_1\":{\"x\":1}}}}";
  col "C15" "{\"components\":{\"schemas\":{\"A\":{\"$ref\":\"#/components/schemas/A_1\"},\"A_1\":{\"$ref\":\"#/components/schemas/A_1\"}}}}";
  col "C16" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_2\":{\"type\":\"string\"},\"A_10\":{\"type\":\"string\"}}}}";
  col "C17" "{\"components\":{\"schemas\":{\"A\":{\"type\":\"string\"},\"A_1\":{\"type\":\"string\"}},\"other\":{\"$ref\":\"#/components/schemas/A_1\"}}}"

let sec_units () =
  line "u00" (q (O.strip_suffix_digits "Union_1"));
  line "u01" (q (O.strip_suffix_digits "abc123"));
  line "u02" (q (O.strip_suffix_digits "123"));
  line "u03" (q (O.strip_suffix_digits ""));
  line "u04" (q (O.strip_suffix_digits "a1b2"));
  line "u05" (q (O.strip_suffix_digits "Union_"));
  line "u06" (q (O.strip_suffix_digits "9x9"));
  line "u07" (q (O.strip_suffix_digits "Arrays_10"));
  line "v00" (q (O.strip_underscore_digits "A_1"));
  line "v01" (q (O.strip_underscore_digits "A_"));
  line "v02" (q (O.strip_underscore_digits "_1"));
  line "v03" (q (O.strip_underscore_digits "_"));
  line "v04" (q (O.strip_underscore_digits ""));
  line "v05" (q (O.strip_underscore_digits "a__1"));
  line "v06" (q (O.strip_underscore_digits "a_1a"));
  line "v07" (q (O.strip_underscore_digits "A_12"));
  line "v08" (q (O.strip_underscore_digits "1"));
  line "v09" (q (O.strip_underscore_digits "A_B2"));
  line "v10" (q (O.strip_underscore_digits "FooEncoded_3"));
  line "w00" (opt_q (O.encoded_base "FooEncoded_1"));
  line "w01" (opt_q (O.encoded_base "FooEncoded"));
  line "w02" (opt_q (O.encoded_base "FooEncoded_"));
  line "w03" (opt_q (O.encoded_base "Encoded_1"));
  line "w04" (opt_q (O.encoded_base "XEncoded_12"));
  line "w05" (opt_q (O.encoded_base "Encoded"));
  line "w06" (opt_q (O.encoded_base "EEncoded_1"));
  line "w07" (opt_q (O.encoded_base "ncoded_1"));
  line "w08" (opt_q (O.encoded_base "Encoded1"));
  line "w09" (opt_q (O.encoded_base "Encoded_"));
  line "x00" (opt_q (O.ref_name (str "#/components/schemas/Foo")));
  line "x01" (opt_q (O.ref_name (str "#/components/schemas/")));
  line "x02" (opt_q (O.ref_name (str "#/components/schemas")));
  line "x03" (opt_q (O.ref_name (str "#/components/schemas/A/B")));
  line "x04" (opt_q (O.ref_name (str "#/components/schemasx/A")));
  line "x05" (opt_q (O.ref_name (str "#/components/schemas/A_1")));
  line "x10" (opt_q (O.ref_name (num "5")));
  let rename_assoc pairs n =
    match List.assoc_opt n pairs with Some v -> v | None -> n
  in
  let rec resolve pairs n =
    match List.assoc_opt n pairs with Some o -> resolve pairs o | None -> n
  in
  let rr tag pairs transitive text =
    line tag
      (with_text
         (fun v ->
           Json.to_string
             (O.rename_refs
                (if transitive then resolve pairs else rename_assoc pairs)
                v))
         text)
  in
  rr "y01" [ ("A", "B"); ("B", "C") ] false
    "{\"$ref\":\"#/components/schemas/A\",\"b\":{\"$ref\":\"#/components/schemas/B\"},\"c\":[{\"$ref\":\"#/components/schemas/C\"}]}";
  rr "y02" [ ("A", "B"); ("B", "C") ] true
    "{\"$ref\":\"#/components/schemas/A\",\"b\":{\"$ref\":\"#/components/schemas/B\"}}";
  rr "y03" [ ("A", "B") ] false
    "[{\"$ref\":\"#/components/schemas/A\"},{\"$ref\":\"#/other/A\"},{\"ref\":\"#/components/schemas/A\"}]";
  rr "y04" [] false "{\"$ref\":\"#/components/schemas/A\"}";
  let shape_c tag inline_text text =
    line tag
      (with_text
         (fun v ->
           match Json.parse inline_text with
           | Ok (Json.Object f) -> (
               try O.shape ~inline:f v with Failure msg -> "fail:" ^ msg)
           | _ -> "badinline")
         text)
  in
  shape_c "y10" "{}" "{\"b\":1,\"a\":{\"d\":4,\"c\":3}}";
  shape_c "y11" "{\"U1\":{\"type\":\"string\"}}" "{\"$ref\":\"#/components/schemas/U1\"}";
  shape_c "y12" "{\"U1\":{\"type\":\"string\"}}"
    "{\"x\":{\"$ref\":\"#/components/schemas/U1\"},\"y\":{\"$ref\":\"#/components/schemas/U1\"}}";
  shape_c "y13" "{\"U1\":{\"$ref\":\"#/components/schemas/U1\"}}"
    "{\"$ref\":\"#/components/schemas/U1\"}";
  shape_c "y14" "{\"U1\":{\"type\":\"string\"}}" "{\"$ref\":5}";
  shape_c "y15" "{}" "[3,1,{\"z\":0,\"a\":1}]";
  shape_c "y16" "{\"U1\":{\"x\":{\"$ref\":\"#/components/schemas/U2\"}},\"U2\":{\"type\":\"number\"}}"
    "{\"$ref\":\"#/components/schemas/U1\"}";
  let dupkeys = obj [ ("b", num "1"); ("a", num "2"); ("b", num "3") ] in
  line "y17" (Json.to_string (O.canonical [] [] dupkeys));
  let schemas_keys tag text =
    line tag
      (with_text
         (fun v -> String.concat "," (List.map fst (O.schemas_of v)))
         text)
  in
  schemas_keys "y20" "{\"components\":{\"schemas\":{\"B\":1,\"A\":2}}}";
  schemas_keys "y21" "{\"components\":{}}";
  schemas_keys "y22" "{\"components\":{\"schemas\":[]}}";
  schemas_keys "y23" "[]";
  let with_s tag text =
    line tag
      (with_text
         (fun v -> Json.to_string (O.with_schemas v [ ("X", num "1") ]))
         text)
  in
  with_s "y30" "{\"components\":{\"schemas\":{\"A\":1},\"other\":2}}";
  with_s "y31" "{\"components\":[]}";
  with_s "y32" "{\"components\":{\"other\":2}}";
  with_s "y33" "[]";
  let dup_schemas =
    obj
      [
        ( "components",
          obj [ ("schemas", obj [ ("A", num "1") ]); ("schemas", obj [ ("B", num "2") ]) ] );
      ]
  in
  line "y34" (Json.to_string (O.with_schemas dup_schemas [ ("X", num "1") ]));
  line "y40" (b2s (O.is_description (obj [ ("description", str "d") ])));
  line "y41" (b2s (O.is_description (obj [ ("description", str "d"); ("x", num "1") ])));
  line "y42" (opt_q (O.description_of (obj [ ("description", str "d") ])));
  line "y43" (opt_q (O.description_of (obj [])));
  line "y44"
    (Json.to_string
       (Json.Object
          (O.remove_field "a" [ ("a", num "1"); ("b", num "2"); ("a", num "3") ])))

let sec_b64 () =
  b64c "b01" "";
  b64c "b02" "QQ==";
  b64c "b03" "QUI=";
  b64c "b04" "QUJD";
  b64c "b05" "QUJDRA==";
  b64c "b06" "QQ";
  b64c "b07" "QQ==QQ==";
  b64c "b08" "Q===";
  b64c "b09" "=UJD";
  b64c "b10" "QU=J";
  b64c "b11" "QUJ=";
  b64c "b12" "QUJD\n";
  b64c "b13" "QUJ!";
  b64c "b14" "QUJDRA";
  b64c "b15" "QU JD";
  b64c "b16" "////";
  b64c "b17" "++++";
  b64c "b18" "LTCUxpZztQdTDJ14W/KCdVb4JX4/d3RCDRWA/yNlG0WDELyFZ6VO7QbkeuQxOJo7Wu+Nmu8NddxHtctQtzRVtUsTV3xmC7kJRO0wWZw5n+F6kZfw3xDivxae8+YrJvRVPewmcbY4RmLAEyFu3ICsffbfCNgAtK6ahZRF0TF4MfcAri9A1HwwoxFqLiyDmCr9bglnPCmhgaEL/QgunuvVmzU+xCx7Kx12UGi8Im7jOs9aWZs8m/neWaOGlu8sATL4OXYwdWzsLNtN9J4nefBOhz6oqrJAo0ricp9CuEFkaIFc1E3h8lCbFvlo6LPyccyTmsId/b/+iuE3eK0lVuqj+wWPIdg0hE/Y3FJcCiP9yt0HUlIQs7tcsaw7ieyEPbqP+A7thA/KtyVsuDA9";
  b64c "b19" "====";
  b64c "b20" "AB=C";
  b64c "b21" "QUJDRA==QUJD";
  b64c "b22" "qQ==";
  b64c "b23" "QQ==\n"

let sec_gunzip () =
  set_env "/usr/bin:/bin" "xdg-empty";
  gz "g01" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  gz "g02" "H4sIAAAAAAAA/wMAAAAAAAAAAAA=";
  gz "g03" "H4sIAAAAAAAA/+3BMQEAAADCoKzrX8IUfkABAAAAAG8Ddln0TIgTAAA=";
  gz "g04" "H4sIAAAAAAAA/wEsAdP+LTCUxpZztQdTDJ14W/KCdVb4JX4/d3RCDRWA/yNlG0WDELyFZ6VO7QbkeuQxOJo7Wu+Nmu8NddxHtctQtzRVtUsTV3xmC7kJRO0wWZw5n+F6kZfw3xDivxae8+YrJvRVPewmcbY4RmLAEyFu3ICsffbfCNgAtK6ahZRF0TF4MfcAri9A1HwwoxFqLiyDmCr9bglnPCmhgaEL/QgunuvVmzU+xCx7Kx12UGi8Im7jOs9aWZs8m/neWaOGlu8sATL4OXYwdWzsLNtN9J4nefBOhz6oqrJAo0ricp9CuEFkaIFc1E3h8lCbFvlo6LPyccyTmsId/b/+iuE3eK0lVuqj+wWPIdg0hE/Y3FJcCiP9yt0HUlIQs7tcsaw7ieyEPbqP+A7thA/KtyVsuDA99DMtKiwBAAA=";
  gz "g05" "H4sIAAAAAAAC/6tWyi9IzUssyFSyUjLWM9AzUNJRKkgsyShWsqpW0k8EkempJSCqILEoMTe1JLUIKBUdWwsE1aN6R/WO6h3VO6p3VO+o3lG9o3ox9AIA+vMnMWAJAAA=";
  gz "g06" "H4sIAAAAAAAA/wETAOz/c3RvcmVkIHBheWxvYWQgaGVyZdQ0rZoTAAAA";
  gz "g07" "H4sIAgAAAAAAA6d3S0xKBgDCQSQ1AwAAAA==";
  gz "g08" "H4sIAgAAAAAAAzQSS0xKBgDCQSQ1AwAAAA==";
  gz "g09" "H4sIHAAAAAAAAwgAWFgEAGFiY2RmLnR4dABoaQBLTEoGAMJBJDUDAAAA";
  gz "g10" "H4sIAQAAAAAAA0tMSgYAwkEkNQMAAAA=";
  gz "g11" "H4sIIAAAAAAAA0tMSgYAwkEkNQMAAAA=";
  gz "g12" "H4sIQAAAAAAAA0tMSgYAwkEkNQMAAAA=";
  gz "g13" "H4sIgAAAAAAAA0tMSgYAwkEkNQMAAAA=";
  gz "g14" "H4wIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  gz "g15" "H4sHAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  gz "g16" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAB+LCAAAAAAAAP/LSM3JyVcozy/KSQEAhRFKDQsAAAA=";
  gz "g17" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAEdBUkJBR0U=";
  gz "g18" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAAAAAA==";
  gz "g19" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAAAAH4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  gz "g20" "";
  gz "g21" "AA==";
  gz "g22" "AAAfiwgAAAAAAAD/y0jNyclXKM8vykkBAIURSg0LAAAA";
  gz "g23" "H4sIAAAAAAAA/8tIzcnJ";
  gz "g24" "H4sIAAAAAAAAA8tIzcnJVyjPL8pJAQAAAAAACwAAAA==";
  gz "g25" "H4sIAAAAAAAAA8tIzcnJVyjPL8pJAQCFEUoNAwAAAA==";
  gz "g26" "H4sIAAAAAAAAA8tIzcnJVyjPL8pJAQAAAAA=";
  gz "g27" "H4sIAAAAAAAAAwEDAAAAYWJjwkEkNQMAAAA=";
  gz "g28" "H4sIAAAAAAAAAwEDAPz/YWJjwkEkNQMAAAA=";
  gz "g29" "H4sIAAAAAAAAAwcAAAAAAAAAAA==";
  gz "g30" "H4sIAAAAAAAAA0sEQgBF5ZitBAAAAA==";
  gz "g31" "H4sIAAAAAAAAA0sEPgBF5ZitBAAAAA==";
  gz "g32" "H4sIAAAAAAAAAxsDAAAAAAAAAAAA";
  gz "g33" "H4sIAAAAAAAAA0sc+QAAVvrCNAMBAAA=";
  gz "g34" "H4sIAAAAAAAAAwMAAAAAAAAAAAA=";
  gz "g35" "H4sIAAAAAAAAAwACAP3/YWIBAQD+/2PCQSQ1AwAAAA==";
  gz "g36" "H4sIAAAAAAAAA0oELAkAbUiDngIAAAA=";
  gz "g37" "H4sIAAAAAAAAAwOAAAAAAAAAAAA=";
  gz "g38" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAFAAAAAAAAAAA=";
  gz "g39" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAARQ7636AEAAAA=";
  gz "g40" "H4sIAAAAAAAAAw3AtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAIBEC0XlmK0EAAAA";
  gz "g41" "H4sIAAAAAAAAAw3AtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAIAEC0XlmK0EAAAA";
  gz "g42" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAiAAAAAAAAAAA=";
  gz "g43" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAFAAAAAAAAAAA=";
  gz "g44" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAIAIAAAAAAAAAAA=";
  gz "g45" "H4sIAAAAAAAAA/XAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABAAAAAAAAQEO+t+gBAAAA";
  gz "g46" "H4sIAAAAAAAAAwXetwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAFAAAAAAAAAEO+t+gBAAAA";
  gz "g47" "H4sIAAAAAAAAAwXAtwkAAADAoOL/P2sAAAAAAAAAAA==";
  gz "g48" "H4sIAAAAAAAAAwXAtwkAAADAoP//BwAAAAAAAAAA";
  gz "g49" "H4sIAAAAAAAAAwXDtwkAAADAoCT/H52SAQAAAAAAAAAA";
  gz "g50" "H4sIAAAAAAAAAwXAtwkAAADAIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABQAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAUbUiDngIAAAA=";
  gz "g51" "H4sIAAAAAAAAA0tMSgYAwkEkNQMAAAAfiwgAAAAAAAADS0lNAwAAAAAAAwAAAA==";
  gz "g52" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAB+L";
  gz "g53" "H4sIBAAAAAAAAwIA";
  gz "g54" "H4sICAAAAAAAA3gASw==";
  gz "g55" "H4sIAAAAAAAE/2NgZGJmYWVj5+Dk4ubh5eMXEBQSFhEVE5eQlJKWkZWTV1BUUlZRVVPX0NTS1tHV0zcwNDI2MTUzt7C0sraxtbN3cHRydnF1c/fw9PL28fXzDwgMCg4JDQuPiIyKjomNi09ITEpOSU1Lz8jMys7JzcsvKCwqLiktK6+orKquqa2rb2hsam5pbWvv6Ozq7unt658wcdLkKVOnTZ8xc9bsOXPnzV+wcNHiJUuXLV+xctXqNWvXrd+wcdPmLVu3bd+xc9fuPXv37T9w8NDhI0ePHT9x8tTpM2fPnb9w8dLlK1evXb9x89btO3fv3X/w8NHjJ0+fPX/x8tXrN2/fvf/w8dPnL1+/ff/x89fvP3///WcY9f9o/I/g9A8AJkwLtwAEAAA=";
  gz "g56" "H4sIAAAAAAAAA+3GoREAIAwEsFU6HAgMCHr36zMGJlHJ2uOket6uuLu7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7u7+9c/0/VT4aCMAAA=";
  gz "g57" "H4sIAAAAAAAAA0scBQBW+sI0AwEAAA==";
  gz "g58" "H4sI";
  gz "g59" "Hw==";
  gz "g60" "UEsFBgAAAAAAAAAAAAAAAAAAAAAAAA==";
  gz "z01" "H52QYQKGAQ==";
  gz "z02" "H52QYcSMCThQIMGDBhMWXIiQocKGEB9KdEgxYsWJFjNi3Hixo0aPHD+KDKkQ";
  gz "z03" "H52QAAIIGECggIEDCBIoWMCggYMHECJImEChgoULGDJo2MChg4cPIEKIGEGihIkTKFKoWMGihYsXMGLImEGjho0bOHLo2MGjh48fQIIIGUKkiJEjSJIoWcKkiZMnUKJImUKlipUrWLJo2cKli5cvYMKIGUOmjJkzaNKoWcOmjZs3cOLImUOnjp07ePLo2cOnj58/gAIJGkSokKFDiBIpWsSokaNHkCJJmkSpkqVLmDJp2sSpk6dPoEKJGkWqlKlTqFKpWsWqlatXsGLJmkWrlq1buHLp2sWrl69fwIIJG0asmLFjyJIpW8asmbNn0KJJm0atmrVr2LJp28atm7dv4MKJG0eunLlz6NKpW8eunbt38OLJm0evnr17+PLp28evn79/AQ1U0EEJLdTQQxFNVNFFGW3U0UchjVTSSSmt1NJLMc1U00057dTTT0ENVdRRSS3V1FNRTVXVVVlt1dVXYY1V1llprdXWW3HNVdddee3V11+BDVbYYYkt1thjkU1W2WWZbdbZZ6GNVtppqa3W2muxzVbbbbnt1ttvwQ1X3HHJLdfcc9FNV9112W3X3XfhjVfeeemt19578c1X33357dfffwESZBBCCjHkEEQSUWQRRhpx5BFIIpFkEkoqseQSTDLRZBNOOvHkE1BCEWUUUkox5RRUUlFlFVZaceUVWGKRZRZaarHlFlxy0WUXXnrx5RdgghFmGGKKMeYYZJJRZhlmmnHmGWiikWYaaqqx5hpsstFmG2668eYbcMIRZxxyyjHnHHTSUWcddtpx5x144pFnHnrqsecefPLRZx9++vHn3z8=";
  gz "z04" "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";
  gz "z05" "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";
  gz "z06" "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";
  gz "z07" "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";
  gz "z08" "H50QYcSMASgw4ECDBRESVHhwYUKGDx1GbDgRIkWJFTFe1GiRY8aOGz2GBDnyY0mRJkmeVJmSJUqXK1+2hDlTZs2YN2lyBA==";
  gz "z09" "H52QAQocKFBAAIABAw8IEFAgwIEABgQcGEAAgIEABDICEGDggMaMAQYIGIAx5AEDAxAGABCAo8GRG1EGHBmgJcmCAjAKPHDAIgACGCUOpMjRYcyeJ1cyrBhzQEOgFgkYiHhR5cGVBJymzGkAwE+TBXwurAkQAAAAAQ4QMDCggICABwEIMEAwgAACDwkcUBgAQMECBQAQAACggAEBAwgMCEAgQIACAQ+cFGCQ4AABBzx6RFiyAIGbMEliHGDAIACCBgcMABCg54GJNgsy7GngZlGMD1/2LDBAoNCBBKP2HEn1pMCbRE/+ZFkxQEGLPCVqPFjwpsiTA4dWBPDV6UeUBxoGHMjyp0e6VBUeRdlxIES5HAscjflzqcbEDE0KILrRqkECGV+O5FtRpdmQBgIWbXx55IG2H1kyxPgWZMiMLh0KPZtUJVWhHhmWFLqwY0W+GDt2PABzKGaOBr6mdkh0IdWDKG0uNCnQpEaujRMGpyoxI8fJoXmadBjadcmmFzNOppvz4MeYkh2KrHoca8eHmUMGpErQotmmfdGV1VB5aRReXlAJ9RV1pymEkUPuYfSXfAcJABOAdJGU3Ib8OeUTUyiNVFhz3sWE2UcFmRVQeRJttBVIRWH222DlkcQcjBlpSJddQyUX0nwW3VXQQXCZVdJPEC3E031HfTQgShuZpFtGKjUXEFcCedcRgYqZBJFZGUFpAFrBpTUUR0QFWZVfJw01G2NnnpYUQzAJRJxzL1k42FV0+TcmSRZatBZESJr1k3wGSVkSTJOB5B9mR90E1JAWWSjfSyTFZFCDgX0kUVY2TVTlSDBJyJFaIuHHqIMwnZdiUwpxVFRMsCrGk03UbRiaRyG9BNiKKFnYkH+aNTiRgFmRFReuLvlo6UqMGQiohVQxJhCSPx11UVgn8edbj6GFlm1GkioE0pjIVSmWTwUtJpGqG03m3Zi8VshQVXNJRBx7oe1X4LltNgrXYhbJVJJnFYUZaLh7VZjZl0b1a9NAHElVVFMYRebQcy8tWpi4EL11F7VrKQQRRqetRxlJaFqU10aKWSXZRm/2RO1pJ7vFGkjPEWUUsVQlWhZ6+AX9HlcGsXVhTScqVitLizlMbVoDaRvSWNPJmJthQz3kskk+2ZQcSVVNBytveb2kLU4SNRwQRXkNWxWKHxP9pXcPPTRRm9liehh15N2M8pi7EnWr4Qam6OBUk0ladaRIxhTSZGXRhambmjWHIEVngkvuY5fdZRt8HUmoYFXY5Y2vaTZfFHKfJkOelKAIsXQhb67G2FNFhztNn2chZSmVWhnznbBOQlmnKXEDxchochIm96WHHi3k3lAyOYQUxtVK17WUI4HGHnF3CoTipzfZZLL2Vi040q52Ul4iig1dS9ZDPR180m8QNYXu6DYRW7UKgxDJ9YVek8sfSGjlNZptRCPlE9VIIASWzhCHK0+RkZ00Epwg9S88aMHfokQ0lr0Vp1+ZglBT3nWxubzNNTiymZyqkpeFHGxP1hvboaITHtFAhyVJ+hR6NgQhAqkEYqkynIv005W2NM0qLQKMUmp4p3Alp0+iAhlzLrgfuARpOskDj0hCBLOZsCQzlfJageRDsy7aRixQU9AZ0fIf9kTnZRqJ13P6hb/8nCYrg5HMxEKGM9BBpSeVmlydeHKUK23pJbgijmIC+JGKjIksmjvPZ7pzFPZMRjO7O2OXYJImlBkpLp7qCJ3ipZGU9KcpbeKhQCIyybCMqZO9UWVKfFW53PTNZ0L5yH38M5fbKWRsZONS9OQUKEI+MEoeSdIJJeQ7V0YkITVkSqz6FyvFOCherzvWTcq2QLARJFUL+dNd1MeRiUAseB800ZhE8hMCnWSeUbpkW17jlp/kMVxKykplmlOVneAFV70xH/luo701oaQ/KQtNyn70vgudqkm+0hf/CLK2JmFmakUJlBwJI6v9FMxCC/RfPSd6GPKxJTUxoRx8xLMxggiJPDdZUFOuRbE/WUo3HwXbLMeDmaI2tIZ4gc77irKkvU2ELWPZUv7WtZoxSlQpTgtPQTkIK0Kh65xAHEiOMIOX3wlKJT7iSUNOtqRu5pRRb0HOZ04ZIhORhFDpVBHf9qW+p/rMIDn6yw4zBCCxHBF6JeHLOY/DlDHRByTCEtsRvUTSHWXKIofpE4DSBpWSaMirALLdEgnUl4ek5DvUgtq5aqKgglEGY6mEVZZaOSdZofQ3glIZNesZIzBx548PNQsptxSX6hzkj0mCU9+ScxrJMYgiFnpVcSqGvCHZrJTi8R1ZwwefB9osZNFLpwCPY8Gu/PU6I2veVbaXMjP2j0BHCl5iqgUUyhxGooLJaJioJC/1XAVWYkFTTdrpkJVcMX0u6hBRvCXSgvBkMuRbUqKMdkkXEedPi9kpELN6GSMJEyifEaaDCLQaCE9sL51sSPZmcybesitPPyXsonKjpy7lRXKhgciFL4nW6unJKelUkkrAwyhwdY0ikrmV7w71xh/VZHmF2U3ZUNImdCm1re+z1YmMoi8UCgon0rFKYsYZnJw6xVdHNGiNrWeVrKAIuaVbW8ykIpXHHFd6GLMQxaqGWG9+7XfSgR5ksScVsZnLndGdpUiO0rgLRQcwrHFJ1xy4NwjOhyzimpJZkEIgNH0ySQZqIOosmR3D6JiQjpIKrWwEHjq9Zpa2U4xznPQfCC1YXpW6FlRUhBRCDcp6eEnfTviilkztil6eBvBErOweXA5UrdPiaF7IFibMmEYkYImpqMIia/DkZoOlG6Ok5nktUBpKIor7LNL6xFbHughSS5ESSzpNmyHLbFf/cYuccIWWl4GJ0TtxjsCmnV/fkIjKKPMmSHDC1HbWz7FEhYqdyqOpmlxpRsJ8ynSQKzYRPfQ0ITXvbSb3GVnrBEmw6fYtozs9pvSmUdOOEqHCNBH6hAeITYLP9dq0G1kvijgsG6Ov+MOTjkEpVnBxbMZSA0m0Fr0vHk1MSsqIa9ihxuK0KbpKUlxO7M2K5yi1ZSsrNkEWbnq9VpGpl/pXp9X0SD+UK5lp/fkfRm7p040iyoXB1iM0CTQwlvrO1p/jayqfBZopGxHD4sUhhsxw6tpsECmXkrF6+mdLNQ872PZLVs9kyFCbXcjW9TMsBNlUJJFpW9YMpJBb2c5LCXEQUQ1Ez/Y2b0V5RB1Qh1y8Rp3xnmGMTm5oiJwz0vuhZe7PGREoF32JR5WAadWF+lI1JbU+LicSEFPzRO7qbEZ4Oc68yYQCAA==";
  gz "z10" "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";
  gz "z11" "H52Q";
  gz "z12" "H52QLAE=";
  gz "z13" "H52QAMMA";
  gz "z14" "H52QYQACAAAAAAAALAE=";
  gz "z15" "H52QYQACAAAAAAAAAAEAAAAAAAAAYQA=";
  gz "z16" "H52QYQIC";
  gz "z17" "H52QYQQC";
  gz "z18" "H52QYcQIBA==";
  gz "z19" "H50R";
  gz "z20" "H52AYcQA";
  gz "z21" "H50QYQAGBA==";
  gz "z22" "H52QaMqwYfMGxJ03ctiQARFwYMGDCck=";
  gz "z23" "H50=";
  gz "z24" "H52QYcSMCTgGAAA=";
  gz "z25" "H52QYcSMCTgGWFk=";
  gz "z26" "H52QYQACAAAAAAAA";
  gz "p01" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p02" "UEsDBBQAAAAAAAAAAAARVdeZCwAAAAsAAAAFAAAAZi50eHRzdG9yZWQgZGF0YQ==";
  gz "p03" "UEsDBBQAAAAIAAAAAAAAAAAAEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p04" "UEsDBBQAAAAIAAAAAABdicLaEQAAAAMAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p05" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLBwhdicLaEQAAAA8AAAA=";
  gz "p06" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAO++rd5dicLaEQAAAA8AAAA=";
  gz "p07" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLBwgAAAAAEQAAAA8AAAA=";
  gz "p08" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLBwhdicLaEQAAAOcDAAA=";
  gz "p09" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLBwhdicLa5wMAAA8AAAA=";
  gz "p10" "UEsDBBQAAAAJAAAAAACDFtyMAQAAAAEAAAAFAAAAZi50eHR4";
  gz "p11" "UEsDBBQAAQAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p12" "UEsDBBQAAAAIAAAAAABX7nGSBwAAAAUAAAAFAAAAZi50eHRLyywqLgEAUEsDBBQAAAAIAAAAAABpER+2CAAAAAYAAAAFAAAAZi50eHQrTk3Oz0sBAA==";
  gz "p13" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLAQIAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA";
  gz "p14" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8=";
  gz "p15" "UEsDBBQAAAAIAAAAAABdicLaBQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p16" "UEsDBBQAAAAIAAAAAABdicLaDycAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p17" "UEsDBBQAAAAIAAAAAABj8/OtBgAAAAQAAAAAAAAAS0ksSQQA";
  gz "p18" "UEsDBBQAAAAIAAAAAABdicLa//////////8FAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p19" "UEsDBBQAAAAIAAAAAACDFtyMAwAAAAEAAAAFAAAAZi50eHT///8=";
  gz "p20" "UEsDBBQAAAAAAAAAAADCQSQ1AwAAAAUAAAAFAAAAZi50eHRhYmM=";
  gz "p21" "UEsDBBQACAAAAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHRzdG9yZWQgZGF0YVBLBwgRVdeZCwAAAAsAAAA=";
  gz "p22" "UEsDBBQAAAAIAAAAAABdicLaGQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAEpVTktKVU5L";
  gz "p23" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAEdBUkJBR0U=";
  gz "p24" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLAwQ=";
  gz "p25" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLAwQA";
  gz "p26" "UEsDBBQAAAAIAAAAAAAAAAAAAgAAAAAAAAAFAAAAZi50eHQDAA==";
  gz "p27" "UEsDBBQAAAAAAAAAAAAAAAAAAwAAAAMAAAAFAAAAZi50eHRhYmM=";
  gz "p28" "UEsDBBQAAAgIAAAAAABdicLaEQAAAA8AAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAA==";
  gz "p29" "UEsDBBQACAAIAAAAAAAAAAAAAAAAAAAAAAAFAAAAZi50eHTLSM3JyVeoyixQKM8vykkBAFBLBwhdicLa";
  gz "p30" "UEsDBA==";
  gz "p31" "UEsDBBQAAAAIAAAAAABdicLaEQAAAA8AAAAFAAkAZi50eHRVVAUAAQAAAADLSM3JyVeoyixQKM8vykkBAA==";
  gz "p32" "UEsDBBQACAAAAAAAAADCQSQ1AwAAAAMAAAABAAAAZmFiY1BLBwjCQSQ1AwAAAAMAAAA=";
  set_env "" "xdg-empty";
  gz "e01" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "/nonexistent" "xdg-empty";
  gz "e02" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "" "xdg-bin";
  gz "e03" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "/usr/bin" "xdg-empty";
  gz "e04" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "" "xdg-noexec";
  gz "e05" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "" "xdg-bindir";
  gz "e06" "H4sIAAAAAAAA/8tIzcnJVyjPL8pJAQCFEUoNCwAAAA==";
  set_env "/usr/bin:/bin" "xdg-empty"

let sec_sha () =
  line "h00" (Provider_bedrock.sha256_hex "");
  line "h01" (Provider_bedrock.sha256_hex "abc");
  line "h02" (Provider_bedrock.sha256_hex "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa");
  line "h03" (Provider_bedrock.sha256_hex "{\"a\":1}");
  line "h04" (Provider_bedrock.sha256_hex "The quick brown fox jumps over the lazy dog");
  line "h10"
    (match O.base64_decode "LTCUxpZztQdTDJ14W/KCdVb4JX4/d3RCDRWA/yNlG0WDELyFZ6VO7QbkeuQxOJo7Wu+Nmu8NddxHtctQtzRVtUsTV3xmC7kJRO0wWZw5n+F6kZfw3xDivxae8+YrJvRVPewmcbY4RmLAEyFu3ICsffbfCNgAtK6ahZRF0TF4MfcAri9A1HwwoxFqLiyDmCr9bglnPCmhgaEL/QgunuvVmzU+xCx7Kx12UGi8Im7jOs9aWZs8m/neWaOGlu8sATL4OXYwdWzsLNtN9J4nefBOhz6oqrJAo0ricp9CuEFkaIFc1E3h8lCbFvlo6LPyccyTmsId/b/+iuE3eK0lVuqj+wWPIdg0hE/Y3FJcCiP9yt0HUlIQs7tcsaw7ieyEPbqP+A7thA/KtyVsuDA9" with
     | Some s -> Provider_bedrock.sha256_hex s
     | None -> "b64fail")

let sec_texts () =
  line "d01" (payload Openapi_snapshot.gzip_base64);
  line "d02" (string_of_int Openapi_snapshot.raw_length);
  line "d03" (payload Web_shell_snapshot.gzip_base64);
  line "d04" (string_of_int Web_shell_snapshot.raw_length);
  set_env "" "xdg-empty";
  line "d05" (opt_payload (O.document_text ()));
  line "d06" (opt_payload (O.web_shell_text ()));
  set_env "" "xdg-bin";
  line "d07" (opt_payload (O.document_text ()));
  line "d08" (opt_payload (O.web_shell_text ()));
  set_env "" "xdg-empty";
  line "d09" (opt_payload (O.document_text ()));
  line "d10" (opt_payload (O.web_shell_text ()));
  set_env "/usr/bin:/bin" "xdg-empty";
  line "d11" (opt_payload (O.document_text ()));
  line "d12" (opt_payload (O.web_shell_text ()))

let () =
  sec_lift ();
  sec_stab ();
  sec_collapse ();
  sec_units ();
  sec_b64 ();
  sec_gunzip ();
  sec_sha ();
  sec_texts ()

