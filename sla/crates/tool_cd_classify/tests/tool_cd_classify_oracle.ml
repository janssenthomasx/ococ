(* Oracle for the tool_cd_classify differential: drives
   the real Tool_cd_classify module with the same cases
   as tool_cd_classify_harness.sla. Floats in canonical
   JSON print as IEEE-754 bit patterns (NaN
   canonicalized). *)
open Tool_cd_classify

let esc s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      let n = Char.code c in
      if n = 34 then Buffer.add_string b "\\\""
      else if n = 92 then Buffer.add_string b "\\\\"
      else if n < 32 then Buffer.add_string b (Printf.sprintf "\\x%02x" n)
      else Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let rec canon = function
  | Message.Null -> "null"
  | Message.Bool b -> string_of_bool b
  | Message.Int n -> string_of_int n
  | Message.Float f ->
      if Float.is_nan f then "f:nan"
      else Printf.sprintf "f:%016Lx" (Int64.bits_of_float f)
  | Message.String s -> esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ canon v) fields)
      ^ "}"

let ln label v = Printf.printf "%s=%s\n" label v

let js s = Message.String s
let ji n = Message.Int n
let jf x = Message.Float x
let jb b = Message.Bool b
let jn = Message.Null

let obj1 k v = Message.Object [ (k, v) ]
let obj2 k1 v1 k2 v2 = Message.Object [ (k1, v1); (k2, v2) ]
let obj3 k1 v1 k2 v2 k3 v3 = Message.Object [ (k1, v1); (k2, v2); (k3, v3) ]
let arr1 a = Message.Array [ a ]
let arr2 a b = Message.Array [ a; b ]
let arr3 a b c = Message.Array [ a; b; c ]

let text_part t = obj2 "type" (js "text") "text" (js t)
let json_part v = obj2 "type" (js "json") "value" v

let pred_q name =
  obj3 "type" (js "predicate") "name" (js name) "instructions" (js "I.")

let target_dump = function
  | Cd.Local s -> "Local(" ^ esc s ^ ")"
  | Cd.Machine (a, b) -> "Machine(" ^ esc a ^ "," ^ esc b ^ ")"
  | Cd.Refused s -> "Refused(" ^ esc s ^ ")"

let issues_dump issues =
  "["
  ^ String.concat ";" (List.map (fun (p, m) -> esc p ^ "|" ^ esc m) issues)
  ^ "]"

let cd_issues_dump = function
  | Ok None -> "Ok None"
  | Ok (Some p) -> "Ok Some(" ^ esc p ^ ")"
  | Error issues -> "Err " ^ issues_dump issues

let cd_decode_dump = function
  | Ok None -> "Ok None"
  | Ok (Some p) -> "Ok Some(" ^ esc p ^ ")"
  | Error e -> "Err(" ^ esc e ^ ")"

let cl_issues_dump = function
  | Ok payload -> "Ok " ^ canon payload
  | Error issues -> "Err " ^ issues_dump issues

let cl_decode_dump = function
  | Ok payload -> "Ok " ^ canon payload
  | Error e -> "Err(" ^ esc e ^ ")"

let classify_case label text = ln label (target_dump (Cd.classify text))

let cd_decode_case label input =
  ln label
    (cd_issues_dump (Cd.decode_issues input)
    ^ " // "
    ^ cd_decode_dump (Cd.decode input))

let cl_decode_case label input =
  ln label
    (cl_issues_dump (Classify.decode_issues input)
    ^ " // "
    ^ cl_decode_dump (Classify.decode input))

let cd_consts () =
  ln "cd01" (esc Cd.name);
  ln "cd02" (esc Cd.id);
  ln "cd03" (esc Cd.description);
  ln "cd04" (esc Cd.path_description);
  ln "cd05" (esc Cd.reset_content);
  ln "cd06" (esc (Cd.set_content "gpu:/work/app"));
  ln "cd07" (esc (Cd.set_content ""));
  ln "cd08" (esc (Cd.not_exist "/nope"));
  ln "cd09" (esc (Cd.not_directory "/etc/hosts"));
  ln "cd10" (esc (Cd.unable (Some "gpu:/x")));
  ln "cd11" (esc (Cd.unable None))

let cd_classify_1 () =
  classify_case "k01" "";
  classify_case "k02" "foo";
  classify_case "k03" "/abs/path";
  classify_case "k04" "~/x";
  classify_case "k05" "a:b";
  classify_case "k06" ":x";
  classify_case "k07" "foo:bar";
  classify_case "k08" "./x:y";
  classify_case "k09" "gpu:/x";
  classify_case "k10" "gpu:~/p";
  classify_case "k11" "gpu:~";
  classify_case "k12" "gpu:";
  classify_case "k13" "gpu:relative";
  classify_case "k14" "gpu:./rel";
  classify_case "k15" "local:/x";
  classify_case "k16" "local:~/x";
  classify_case "k17" "local:~";
  classify_case "k18" "local:";
  classify_case "k19" "local:rel";
  classify_case "k20" "local://x"

let cd_classify_2 () =
  classify_case "k21" "gpu://x";
  classify_case "k22" "wrk_abc:/ws";
  classify_case "k23" "wrk_:/x";
  classify_case "k24" "wrk_a:rel";
  classify_case "k25" "wrk_a:~";
  classify_case "k26" "wrk_a:/";
  classify_case "k27" "ab:/x";
  classify_case "k28" "a:/x";
  classify_case "k29" "a1:/x";
  classify_case "k30" "1a:/x";
  classify_case "k31" "-a:/x";
  classify_case "k32" "a-:/x";
  classify_case "k33" "a_b:/x";
  classify_case "k34" "a.b:/x";
  classify_case "k35" "AB:/x";
  classify_case "k36" "Ab:/x";
  classify_case "k37" "GPU:/x";
  classify_case "k38" "gpu-1:/x";
  classify_case "k39" "gpu_1:/x";
  classify_case "k40" "localx:/x"

let cd_classify_3 () =
  classify_case "k41" "LOCAL:/x";
  classify_case "k42" "l:/x";
  classify_case "k43" "gpu:/";
  classify_case "k44" "gpu:~user";
  classify_case "k45" "gpu:////x";
  classify_case "k46" "C:/x";
  classify_case "k47" "foo:/bar";
  classify_case "k48" "foo:~bar";
  classify_case "k49" "foo:";
  classify_case "k50" "x:y:z";
  classify_case "k51" "ab:cd:ef";
  classify_case "k52" "ab:/cd:ef";
  classify_case "k53" "gpu :/x";
  classify_case "k54" "gpu:/x y";
  classify_case "k55" "\xc3\xa9:/x";
  classify_case "k56" (String.make 63 'a' ^ ":/x");
  classify_case "k57" (String.make 64 'a' ^ ":/x");
  classify_case "k58" "wrk_abcdefghij:~/ws";
  classify_case "k59" "a:/";
  classify_case "k60" "ab:~";
  classify_case "k61" "local:~/";
  classify_case "k62" "gpu:~/../x";
  classify_case "k63" ":";
  classify_case "k64" "::";
  classify_case "k65" "a::/x"

let cd_names () =
  ln "n01" (string_of_bool (Cd.is_machine_name ""));
  ln "n02" (string_of_bool (Cd.is_machine_name "a"));
  ln "n03" (string_of_bool (Cd.is_machine_name "ab"));
  ln "n04" (string_of_bool (Cd.is_machine_name "local"));
  ln "n05" (string_of_bool (Cd.is_machine_name "localx"));
  ln "n06" (string_of_bool (Cd.is_machine_name "a-"));
  ln "n07" (string_of_bool (Cd.is_machine_name "-a"));
  ln "n08" (string_of_bool (Cd.is_machine_name "a_b"));
  ln "n09" (string_of_bool (Cd.is_machine_name "A"));
  ln "n10" (string_of_bool (Cd.is_machine_name "aB"));
  ln "n11" (string_of_bool (Cd.is_machine_name "a1"));
  ln "n12" (string_of_bool (Cd.is_machine_name "1a"));
  ln "n13" (string_of_bool (Cd.is_machine_name (String.make 63 'a')));
  ln "n14" (string_of_bool (Cd.is_machine_name (String.make 64 'a')));
  ln "n15" (string_of_bool (Cd.is_workspace_id "wrk_"));
  ln "n16" (string_of_bool (Cd.is_workspace_id "wrk_a"));
  ln "n17" (string_of_bool (Cd.is_workspace_id "wrk"));
  ln "n18" (string_of_bool (Cd.is_workspace_id "wrkXa"));
  ln "n19" (string_of_bool (Cd.is_workspace_id "WRK_a"));
  ln "n20" (string_of_bool (Cd.is_workspace_id "wrk_ab"))

let cd_decode_1 () =
  cd_decode_case "d01" jn;
  cd_decode_case "d02" (js "x");
  cd_decode_case "d03" (ji 5);
  cd_decode_case "d04" (arr1 (js "p"));
  cd_decode_case "d05" (jb true);
  cd_decode_case "d06" (jf 1.5);
  cd_decode_case "d07" (Message.Object []);
  cd_decode_case "d08" (obj1 "path" jn);
  cd_decode_case "d09" (obj1 "path" (js "/x"));
  cd_decode_case "d10" (obj1 "path" (js "  /x  "));
  cd_decode_case "d11" (obj1 "path" (js ""));
  cd_decode_case "d12" (obj1 "path" (js "   "));
  cd_decode_case "d13" (obj1 "path" (ji 5));
  cd_decode_case "d14" (obj1 "path" (jb true));
  cd_decode_case "d15" (obj1 "path" (Message.Array []));
  cd_decode_case "d16" (obj1 "path" (Message.Object []));
  cd_decode_case "d17" (obj1 "path" (jf 1.5));
  cd_decode_case "d18" (obj2 "other" (ji 1) "path" (js "/y"));
  cd_decode_case "d19" (obj1 "Path" (js "/x"));
  cd_decode_case "d20" (obj2 "path" (js "/first") "path" (js "/second"))

let cd_decode_2 () =
  cd_decode_case "d21" (obj1 "path" (js "\t /a\n"));
  cd_decode_case "d22" (obj1 "path" (js "\011/x"));
  cd_decode_case "d23" (obj1 "path" (js "\012/x\012"));
  cd_decode_case "d24" (obj1 "path" (js "gpu:/work"));
  cd_decode_case "d25" (obj2 "path" jn "extra" (js "e"));
  cd_decode_case "d26" (obj1 "path" (js " ~ "));
  cd_decode_case "d27" (obj1 "path" (js "\r\n"))

let cd_authorize () =
  let authorize : Cd.authorize =
    fun ~action ~resources ~save ~metadata ->
      ignore (action, resources, save, metadata);
      Ok ()
  in
  let deny : Cd.authorize =
    fun ~action ~resources ~save ~metadata ->
      ignore (action, resources, save, metadata);
      Error "denied"
  in
  let dump = function
    | Ok () -> "true|" ^ esc ""
    | Error e -> "false|" ^ esc e
  in
  ln "a01"
    (dump
       (authorize ~action:"external_directory" ~resources:[ "/data"; "/etc" ]
          ~save:(Some [ "/data" ]) ~metadata:[ ("cd", jb true) ]));
  ln "a02"
    (dump
       (deny ~action:"external_directory" ~resources:[ "/data"; "/etc" ]
          ~save:(Some [ "/data" ]) ~metadata:[ ("cd", jb true) ]));
  ln "a03" (esc "external_directory" ^ "|" ^ string_of_bool false)

let cl_consts () =
  ln "c01" (esc Classify.name);
  ln "c02" (esc Classify.id);
  ln "c03" (esc Classify.description);
  ln "c04" (esc Classify.input_description);
  ln "c05" (esc Classify.questions_description);
  ln "c06" (esc Classify.model_description);
  ln "c07" (esc Classify.part_message);
  ln "c08" (esc Classify.question_message);
  ln "c09" (esc Classify.no_model);
  ln "c10" (esc (Classify.invalid_model "x"));
  ln "c11" (esc (Classify.invalid_model ""));
  ln "c12" (esc (Classify.unavailable_model "prov" "mod"));
  ln "c13" (esc Classify.unable)

let is_part_case label p = ln label (string_of_bool (Classify.is_part p))

let cl_is_part () =
  is_part_case "p01" (text_part "hi");
  is_part_case "p02" (obj1 "type" (js "text"));
  is_part_case "p03" (obj2 "type" (js "text") "text" (ji 5));
  is_part_case "p04" (obj3 "type" (js "text") "text" (js "hi") "extra" (ji 1));
  is_part_case "p05" (json_part jn);
  is_part_case "p06" (obj1 "type" (js "json"));
  is_part_case "p07" (json_part (ji 3));
  is_part_case "p08" (obj2 "type" (js "image") "text" (js "hi"));
  is_part_case "p09" (obj1 "text" (js "hi"));
  is_part_case "p10" (obj2 "type" (ji 1) "text" (js "hi"));
  is_part_case "p11" (js "text");
  is_part_case "p12" jn;
  is_part_case "p13"
    (obj3 "type" (js "text") "type" (js "json") "text" (js "hi"));
  is_part_case "p14" (obj2 "type" (js "json") "type" (js "text"));
  is_part_case "p15" (arr1 (text_part "x"))

let norm_choice_case label c = ln label (canon (Classify.normalize_choice c))

let cl_norm_choice_1 () =
  norm_choice_case "nc01" (obj1 "value" (ji 0));
  norm_choice_case "nc02" (obj1 "value" (ji (-5)));
  norm_choice_case "nc03" (obj2 "value" (ji 7) "description" (js "d"));
  norm_choice_case "nc04" (obj1 "value" (jf 1.5));
  norm_choice_case "nc05" (obj1 "value" (jf 2.0));
  norm_choice_case "nc06" (obj1 "value" (jf (-0.0)));
  norm_choice_case "nc07" (obj1 "value" (jf 0.1));
  norm_choice_case "nc08" (obj1 "value" (jf 1e20));
  norm_choice_case "nc09" (obj1 "value" (jf 1e21));
  norm_choice_case "nc10" (obj1 "value" (jf 0.000001));
  norm_choice_case "nc11" (obj1 "value" (jf 0.0000001));
  norm_choice_case "nc12" (obj1 "value" (jf 123456789.123456789));
  norm_choice_case "nc13" (obj1 "value" (jf 2.5));
  norm_choice_case "nc14" (obj1 "value" (jf 100.0));
  norm_choice_case "nc15" (obj1 "value" (jf 1e15))

let cl_norm_choice_2 () =
  norm_choice_case "nc16" (obj1 "value" (jf 9.999999999999999e20));
  norm_choice_case "nc17" (obj1 "value" (jf nan));
  norm_choice_case "nc18" (obj1 "value" (jf infinity));
  norm_choice_case "nc19" (obj1 "value" (jf neg_infinity));
  norm_choice_case "nc20" (obj1 "value" (jf 1.0000000000000002));
  norm_choice_case "nc21" (obj1 "value" (jf 123.456e-10));
  norm_choice_case "nc22" (obj1 "value" (jf 0.30000000000000004));
  norm_choice_case "nc23" (obj1 "value" (jf 5e-324));
  norm_choice_case "nc24" (obj1 "value" (jf 1.7976931348623157e308));
  norm_choice_case "nc25" (obj1 "value" (js "x"));
  norm_choice_case "nc26" (obj1 "value" (jb true));
  norm_choice_case "nc27" (obj1 "value" jn);
  norm_choice_case "nc28" (obj1 "description" (js "d"));
  norm_choice_case "nc29" (ji 3);
  norm_choice_case "nc30" (obj2 "value" (ji 7) "value" (js "x"));
  norm_choice_case "nc31" (obj2 "value" (js "x") "value" (ji 7));
  norm_choice_case "nc32" (obj1 "value" (jf 9.999999999999998e14));
  norm_choice_case "nc33" (obj1 "value" (jf 1234567890123456789.0));
  norm_choice_case "nc34" (obj1 "value" (jf 0.5));
  norm_choice_case "nc35" (obj1 "value" (jf (-1.5)));
  norm_choice_case "nc36" (obj1 "value" (jf (-1e21)));
  norm_choice_case "nc37" (obj1 "value" (jf 0.0000015));
  norm_choice_case "nc38" (obj1 "value" (jf 1234567890123456.0));
  norm_choice_case "nc39" (obj1 "value" (jf 999999999999999999999.0))

let valid_case label q = ln label (string_of_bool (Classify.valid_question q))

let cl_valid_1 () =
  valid_case "v01" (pred_q "bug");
  valid_case "v02" (obj2 "type" (js "predicate") "instructions" (js "I."));
  valid_case "v03" (obj2 "type" (js "predicate") "name" (js "b"));
  valid_case "v04"
    (obj3 "type" (js "predicate") "name" (ji 1) "instructions" (js "I."));
  valid_case "v05"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", obj2 "true" (js "yes") "false" (js "no"));
       ]);
  valid_case "v06"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", obj2 "true" (js "yes") "maybe" (ji 5));
       ]);
  valid_case "v07"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", obj1 "false" (ji 0));
       ]);
  valid_case "v08"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", js "x");
       ]);
  valid_case "v09"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", jn);
       ]);
  valid_case "v10"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("extra", ji 1);
       ])

let cl_valid_2 () =
  let cq choices =
    Message.Object
      [
        ("type", js "choice");
        ("name", js "c");
        ("instructions", js "I.");
        ("choices", choices);
      ]
  in
  let sq levels =
    Message.Object
      [
        ("type", js "score");
        ("name", js "s");
        ("instructions", js "I.");
        ("levels", levels);
      ]
  in
  valid_case "v11"
    (cq (arr2 (obj1 "value" (js "a")) (obj2 "value" (ji 2) "description" (js "two"))));
  valid_case "v12" (cq (Message.Array []));
  valid_case "v13" (cq (js "x"));
  valid_case "v14" (cq (arr1 (obj1 "value" (jf infinity))));
  valid_case "v15" (cq (arr1 (obj1 "value" (jf nan))));
  valid_case "v16" (cq (arr1 (obj1 "value" jn)));
  valid_case "v17" (cq (arr1 (obj1 "description" (js "d"))));
  valid_case "v18" (cq (arr1 (obj2 "value" (jb false) "description" (ji 1))));
  valid_case "v19" (cq (arr1 (js "x")));
  valid_case "v20"
    (sq (arr2 (obj1 "label" (js "low")) (obj2 "label" (js "high") "description" (js "h"))));
  valid_case "v21" (sq (Message.Array []));
  valid_case "v22" (sq (arr1 (obj1 "description" (js "d"))));
  valid_case "v23" (sq (arr1 (obj2 "label" (ji 1) "description" (js "d"))));
  valid_case "v24" (obj3 "type" (js "rank") "name" (js "r") "instructions" (js "I."));
  valid_case "v25" (obj2 "name" (js "r") "instructions" (js "I."));
  valid_case "v26" (js "predicate");
  valid_case "v27" (obj3 "type" (js "choice") "name" (js "c") "instructions" (js "I."));
  valid_case "v28" (cq (arr1 (obj1 "value" (jf (-0.0)))))

let norm_q_case label q = ln label (canon (Classify.normalize_question q))

let cl_norm_q () =
  norm_q_case "nq01"
    (Message.Object
       [
         ("extra", ji 1);
         ("instructions", js "I.");
         ("name", js "b");
         ("type", js "predicate");
       ]);
  norm_q_case "nq02"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "b");
         ("instructions", js "I.");
         ("criteria", obj2 "true" (js "y") "other" (ji 3));
         ("junk", js "z");
       ]);
  norm_q_case "nq03"
    (Message.Object
       [
         ("type", js "choice");
         ("name", js "c");
         ("instructions", js "I.");
         ( "choices",
           arr3
             (Message.Object
                [
                  ("description", js "two");
                  ("value", ji 2);
                  ("extra", js "e");
                ])
             (obj1 "value" (jf 1.5)) (js "raw") );
         ("extra", ji 9);
       ]);
  norm_q_case "nq04"
    (Message.Object
       [
         ("type", js "choice");
         ("name", js "c");
         ("instructions", js "I.");
         ("choices", js "notarray");
       ]);
  norm_q_case "nq05"
    (Message.Object
       [
         ("type", js "score");
         ("name", js "s");
         ("instructions", js "I.");
         ( "levels",
           arr2
             (Message.Object
                [
                  ("extra", ji 1);
                  ("label", js "low");
                  ("description", js "d");
                ])
             (ji 4) );
       ]);
  norm_q_case "nq06" (obj3 "type" (js "rank") "name" (js "r") "extra" (ji 1));
  norm_q_case "nq07" (js "x");
  norm_q_case "nq08" (obj2 "name" (js "first") "name" (js "second"));
  norm_q_case "nq09"
    (Message.Object
       [
         ("type", js "predicate");
         ("name", js "first");
         ("name", js "second");
         ("instructions", js "I.");
       ]);
  norm_q_case "nq10" (obj1 "type" (js "score"))

let norm_part_case label p = ln label (canon (Classify.normalize_part p))

let cl_norm_part () =
  norm_part_case "np01" (obj3 "type" (js "text") "text" (js "hi") "extra" (ji 1));
  norm_part_case "np02" (obj1 "type" (js "text"));
  norm_part_case "np03" (obj2 "type" (js "text") "text" (ji 5));
  norm_part_case "np04" (json_part (obj1 "a" (ji 1)));
  norm_part_case "np05" (obj1 "type" (js "json"));
  norm_part_case "np06" (obj2 "type" (js "image") "url" (js "u"));
  norm_part_case "np07" (js "x");
  norm_part_case "np08" (obj2 "text" (js "hi") "type" (js "text"))

let cl_decode_1 () =
  cl_decode_case "e01" jn;
  cl_decode_case "e02" (js "x");
  cl_decode_case "e03" (Message.Object []);
  cl_decode_case "e04"
    (obj2 "input" (js "hello") "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e05"
    (obj2 "input" (Message.Array []) "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e06"
    (obj2 "input" (arr2 (text_part "a") (json_part (ji 3))) "questions"
       (arr1 (pred_q "bug")));
  cl_decode_case "e07"
    (obj2 "input" (arr2 (text_part "a") (js "bad")) "questions"
       (arr1 (pred_q "bug")));
  cl_decode_case "e08"
    (obj2 "input" (text_part "solo") "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e09"
    (obj2 "input" (obj2 "review" (js "great") "stars" (ji 5)) "questions"
       (arr1 (pred_q "bug")));
  cl_decode_case "e10"
    (obj2 "input" (json_part (arr1 (ji 1))) "questions" (arr1 (pred_q "bug")))

let cl_decode_2 () =
  cl_decode_case "e11" (obj2 "input" (ji 5) "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e12" (obj2 "input" jn "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e13" (obj1 "input" (js "x"));
  cl_decode_case "e14" (obj2 "input" (js "x") "questions" (Message.Array []));
  cl_decode_case "e15" (obj2 "input" (js "x") "questions" (js "nope"));
  cl_decode_case "e16"
    (obj2 "input" (js "x") "questions"
       (arr2 (pred_q "ok") (obj1 "type" (js "rank"))));
  cl_decode_case "e17"
    (obj3 "input" (js "x") "questions" (arr1 (pred_q "bug")) "model"
       (js "prov/mod"));
  cl_decode_case "e18"
    (obj3 "input" (js "x") "questions" (arr1 (pred_q "bug")) "model" (ji 3));
  cl_decode_case "e19"
    (obj3 "input" (js "x") "questions" (arr1 (obj1 "type" (js "rank"))) "model"
       (ji 3));
  cl_decode_case "e20" (obj2 "input" (js "x") "model" (jb true))

let cl_decode_3 () =
  cl_decode_case "e21" (obj2 "input" (ji 5) "model" (ji 3));
  cl_decode_case "e22"
    (Message.Object
       [
         ( "input",
           arr1 (obj3 "type" (js "text") "text" (js "body") "extra" (ji 7)) );
         ( "questions",
           arr3 (pred_q "bug")
             (Message.Object
                [
                  ("type", js "choice");
                  ("name", js "tone");
                  ("instructions", js "I.");
                  ( "choices",
                    arr2
                      (obj2 "value" (jf 2.0) "extra" (js "e"))
                      (obj1 "value" (js "b")) );
                  ("junk", ji 1);
                ])
             (Message.Object
                [
                  ("type", js "score");
                  ("name", js "sev");
                  ("instructions", js "I.");
                  ("levels", arr1 (obj2 "label" (js "low") "extra" (ji 2)));
                ]) );
         ("model", js "p/m");
       ]);
  cl_decode_case "e23" (obj2 "questions" (arr1 (pred_q "bug")) "model" (ji 1));
  cl_decode_case "e24"
    (obj2 "input" (obj1 "type" (js "text")) "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e25"
    (obj2 "input" (obj1 "type" (js "json")) "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e26" (arr1 (js "x"));
  cl_decode_case "e27" (obj2 "input" (js "") "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e28"
    (obj2 "input"
       (obj3 "type" (js "json") "value" (ji 5) "extra" (ji 1))
       "questions" (arr1 (pred_q "bug")));
  cl_decode_case "e29"
    (Message.Object
       [
         ("input", js "x");
         ("questions", arr1 (pred_q "first"));
         ("questions", arr1 (pred_q "second"));
       ]);
  cl_decode_case "e30"
    (obj3 "input" (js "x") "questions" (arr1 (pred_q "bug")) "model" jn)

let p_case label v = ln label (esc (Classify.p v))

let cl_p () =
  p_case "pp01" 0.0;
  p_case "pp02" 0.5;
  p_case "pp03" 0.005;
  p_case "pp04" 0.015;
  p_case "pp05" 0.125;
  p_case "pp06" 0.375;
  p_case "pp07" 0.995;
  p_case "pp08" 1.005;
  p_case "pp09" 2.675;
  p_case "pp10" 0.994;
  p_case "pp11" 0.999;
  p_case "pp12" 1.0;
  p_case "pp13" (-0.0);
  p_case "pp14" (-0.004);
  p_case "pp15" (-0.005);
  p_case "pp16" 12.345;
  p_case "pp17" 100.005;
  p_case "pp18" 0.1;
  p_case "pp19" 0.3333333333333333;
  p_case "pp20" 0.6666666666666666;
  p_case "pp21" 0.25;
  p_case "pp22" 0.75;
  p_case "pp23" 0.045;
  p_case "pp24" 0.055;
  p_case "pp25" 0.0049;
  p_case "pp26" 999.995;
  p_case "pp27" 1e20;
  p_case "pp28" 9e18;
  p_case "pp29" 4.6e18;
  p_case "pp30" infinity;
  p_case "pp31" neg_infinity;
  p_case "pp32" nan;
  p_case "pp33" 0.9950000000000001;
  p_case "pp34" 123456789.0;
  p_case "pp35" 0.004999999999999999;
  p_case "pp36" 2.5;
  p_case "pp37" 0.015000000000000001;
  p_case "pp38" 4503599627370496.0;
  p_case "pp39" 4503599627370497.0;
  p_case "pp40" 9007199254740992.0;
  p_case "pp41" 90071992547409.92;
  p_case "pp42" 1e17;
  p_case "pp43" 5e18;
  p_case "pp44" 0.575;
  p_case "pp45" 1.0050000000000000266

let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let cl_num_label () =
  ln "nl01" (bits (Classify.num (ji (-3))));
  ln "nl02" (bits (Classify.num (jf 2.5)));
  ln "nl03" (bits (Classify.num (js "2.5")));
  ln "nl04" (bits (Classify.num jn));
  ln "nl05" (bits (Classify.num (jb true)));
  ln "nl06" (esc (Classify.label_of (js "x")));
  ln "nl07" (esc (Classify.label_of (jb true)));
  ln "nl08" (esc (Classify.label_of (jb false)));
  ln "nl09" (esc (Classify.label_of (ji (-42))));
  ln "nl10" (esc (Classify.label_of (jf 0.1)));
  ln "nl11" (esc (Classify.label_of (jf 1e20)));
  ln "nl12" (esc (Classify.label_of (jf 2.5)));
  ln "nl13" (esc (Classify.label_of (jf (-0.0))));
  ln "nl14" (esc (Classify.label_of (jf infinity)));
  ln "nl15" (esc (Classify.label_of (jf nan)));
  ln "nl16" (esc (Classify.label_of (jf 5e-324)));
  ln "nl17" (esc (Classify.label_of (jf 1234567.0)));
  ln "nl18" (esc (Classify.label_of jn));
  ln "nl19" (esc (Classify.label_of (arr1 (ji 1))));
  ln "nl20" (esc (Classify.label_of (Message.Object [])));
  ln "nl21" (esc (Classify.label_of (jf 0.000012345)));
  ln "nl22" (esc (Classify.label_of (jf 999999.5)))

let line_case label a = ln label (esc (Classify.line a))

let prob_item label p = obj2 "label" label "probability" p

let cl_line_1 () =
  line_case "L01"
    (obj3 "name" (js "bug") "type" (js "error") "reason" (js "timeout"));
  line_case "L02"
    (Message.Object
       [
         ("name", js "bug");
         ("type", js "error");
         ("reason", js "timeout");
         ("message", js "slow");
       ]);
  line_case "L03"
    (obj3 "name" (js "bug") "type" (js "error") "message" (ji 5));
  line_case "L04" (obj1 "type" (js "error"));
  line_case "L05"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf 0.5));
  line_case "L06"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf 0.49));
  line_case "L07"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf 0.99));
  line_case "L08" (obj2 "name" (js "bug") "type" (js "predicate"));
  line_case "L09"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (js "0.9"));
  line_case "L10"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (ji 1));
  line_case "L11"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf nan));
  line_case "L12"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf infinity));
  line_case "L13"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf (-0.2)));
  line_case "L14"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf 1.7));
  line_case "L15" (js "x");
  line_case "L16" jn

let cl_line_2 () =
  line_case "L17"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "neg") (jf 0.7))
          (prob_item (js "pos") (jf 0.2))
          (prob_item (js "neu") (jf 0.05))));
  line_case "L18"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.4))
          (prob_item (js "b") (jf 0.4))
          (prob_item (js "c") (jf 0.2))));
  line_case "L19"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.5))
          (prob_item (js "a") (jf 0.5))
          (prob_item (js "b") (jf 0.3))));
  line_case "L20"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.6))
          (prob_item (js "b") (jf 0.1))
          (prob_item (js "c") (jf 0.0999))));
  line_case "L21"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.3))
          (prob_item (js "b") (jf 0.5))
          (prob_item (js "c") (jf 0.45))));
  line_case "L22"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr2
          (obj2 "value" (ji 7) "probability" (jf 0.8))
          (obj2 "value" (jb true) "probability" (jf 0.15))));
  line_case "L23"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3 (prob_item (jf 2.5) (jf 0.9)) (js "junk") (obj1 "label" (js "nopro"))));
  line_case "L24"
    (Message.Object
       [
         ("name", js "tone");
         ("type", js "choice");
         ("choice", js "neg");
         ("confidence", jf 0.83);
       ]);
  line_case "L25"
    (Message.Object
       [
         ("name", js "sev");
         ("type", js "score");
         ("score", js "high");
         ("confidence", jf 0.4);
       ]);
  line_case "L26"
    (Message.Object
       [
         ("name", js "sev");
         ("type", js "weird");
         ("score", js "mid");
         ("choice", js "neg");
         ("confidence", ji 1);
       ])

let cl_line_3 () =
  line_case "L27"
    (Message.Object
       [
         ("name", js "tone");
         ("type", js "choice");
         ("probabilities", js "nope");
         ("choice", js "pos");
         ("confidence", jf 0.25);
       ]);
  line_case "L28"
    (Message.Object
       [
         ("name", js "tone");
         ("type", js "choice");
         ("probabilities", Message.Array []);
         ("choice", ji 3);
       ]);
  line_case "L29"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf nan))
          (prob_item (js "b") (jf 0.5))
          (prob_item (js "c") (jf 0.3))));
  line_case "L30"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.5))
          (prob_item (js "b") (jf nan))
          (prob_item (js "c") (jf 0.3))));
  line_case "L31"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr2 (prob_item (js "a") (jf (-0.0))) (prob_item (js "b") (jf 0.0))));
  line_case "L32"
    (Message.Object
       [
         ("name", ji 9);
         ("type", js "choice");
         ("choice", js "x");
         ("confidence", jf 0.5);
       ]);
  line_case "L33"
    (obj2 "name" (js "tone") "probabilities" (arr1 (prob_item (js "a") (jf 1.0))));
  line_case "L34"
    (obj3 "name" (js "sev") "type" (js "score") "probabilities"
       (arr3
          (prob_item (js "low") (jf 0.2))
          (prob_item (js "mid") (jf 0.2))
          (prob_item (js "high") (jf 0.2))));
  line_case "L35"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr3
          (prob_item (js "a") (jf 0.9))
          (prob_item (js "b") (jf 0.2))
          (prob_item (js "c") (jf 0.2))));
  line_case "L36"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr2 (prob_item (js "a") (jf 1e20)) (prob_item (js "b") (jf 0.5))));
  line_case "L37"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (Message.Array
          [
            prob_item (js "b") (jf 0.2);
            prob_item (js "c") (jf 0.2);
            prob_item (js "d") (jf 0.2);
            prob_item (js "a") (jf 0.9);
          ]));
  line_case "L38"
    (obj3 "name" (js "bug") "type" (js "predicate") "probability" (jf 0.005));
  line_case "L39"
    (obj3 "name" (js "tone") "type" (js "choice") "probabilities"
       (arr1 (prob_item (js "a") (jf 0.995))))

let cl_output () =
  ln "o01"
    (canon
       (Classify.output_of_answers
          [
            obj3 "name" (js "bug") "type" (js "predicate") "probability"
              (jf 0.9);
            obj2 "type" (js "predicate") "probability" (jf 0.1);
            obj2 "name" (ji 5) "type" (js "score");
            js "junk";
            obj3 "name" (js "bug") "type" (js "choice") "name" (js "dupe");
          ]));
  ln "o02" (canon (Classify.output_of_answers []));
  ln "o03" (canon (Classify.output_of_answers [ obj1 "name" (js "only") ]));
  ln "o04"
    (canon
       (Classify.output_of_answers
          [ obj2 "name" (js "") "type" (js "score") ]))

let () =
  cd_consts ();
  cd_classify_1 ();
  cd_classify_2 ();
  cd_classify_3 ();
  cd_names ();
  cd_decode_1 ();
  cd_decode_2 ();
  cd_authorize ();
  cl_consts ();
  cl_is_part ();
  cl_norm_choice_1 ();
  cl_norm_choice_2 ();
  cl_valid_1 ();
  cl_valid_2 ();
  cl_norm_q ();
  cl_norm_part ();
  cl_decode_1 ();
  cl_decode_2 ();
  cl_decode_3 ();
  cl_p ();
  cl_num_label ();
  cl_line_1 ();
  cl_line_2 ();
  cl_line_3 ();
  cl_output ()
