(* Oracle for form_elicitation: prints the identical canonical
   lines as form_elicitation_harness.sla, from
   lib/form_elicitation.ml + lib/json.ml. *)
open Form_elicitation

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 && b <> 124 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bstr b = if b then "true" else "false"

let line3 a b c = Printf.printf "%s|%s|%s\n" a b c

let pj text = match Json.parse text with Ok v -> v | Error _ -> Json.Null

let opt_json_s = function
  | Some v -> Json.to_string v
  | None -> "-"

let ans_s = function
  | Some fields -> Json.to_string (Json.Object fields)
  | None -> "-"

let fld_dump text =
  match field_of_json (pj text) with
  | None -> "none"
  | Some f ->
      let ef = elicited f in
      String.concat "|"
        [ esc ef.key; esc ef.type_; bstr ef.required; bstr ef.custom;
          bstr ef.hidden; bstr (is_select ef); bstr (collects_secret ef);
          bstr (credential_like ef); bstr (representable ef []) ]

let num_probe text =
  match float_of_string_opt text with
  | Some f ->
      line3 "bits" (esc text) (Printf.sprintf "%016Lx" (Int64.bits_of_float f));
      line3 "num" (esc text) (Json.to_string (number_json f))
  | None ->
      line3 "bits" (esc text) "none";
      line3 "num" (esc text) "none"

let () =
  line3 "msg" "unshown" (esc unshown_question_message);
  line3 "sch" "s01" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s02" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"code\",\"type\":\"string\",\"format\":\"email\",\"minLength\":2,\"maxLength\":9,\"pattern\":\"^a+$\",\"default\":\"abc\"}"]));
  line3 "sch" "s03" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"req\",\"type\":\"string\",\"required\":true,\"minLength\":0}"]));
  line3 "sch" "s04" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"]));
  line3 "sch" "s05" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"]));
  line3 "sch" "s05b" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"title\":\"Colour\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"}]}"]));
  line3 "sch" "s06" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"required\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"}]}"]));
  line3 "sch" "s07" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"}],\"default\":\"x\"}"]));
  line3 "sch" "s08" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}],\"minItems\":1,\"maxItems\":3,\"required\":true}"]));
  line3 "sch" "s09" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"}],\"minItems\":1}"]));
  line3 "sch" "s10" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"]));
  line3 "sch" "s11" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"n\",\"type\":\"number\",\"minimum\":1.5,\"maximum\":10}"]));
  line3 "sch" "s12" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"i\",\"type\":\"integer\",\"minimum\":-3,\"maximum\":1e21}"]));
  line3 "sch" "s12b" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"i\",\"type\":\"integer\",\"minimum\":123456789.25,\"maximum\":0.1}"]));
  line3 "sch" "s12c" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"i\",\"type\":\"number\",\"minimum\":-0,\"maximum\":9007199254740993}"]));
  line3 "sch" "s13" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"ok\",\"type\":\"boolean\",\"default\":true}"]));
  line3 "sch" "s14" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"api_key\",\"type\":\"string\"}"]));
  line3 "sch" "s15" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"provider\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"API key A\"},{\"value\":\"b\",\"label\":\"B\"}]}"]));
  line3 "sch" "s16" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"token_ok\",\"type\":\"boolean\"}"]));
  line3 "sch" "s17" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true}"]));
  line3 "sch" "s18" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":\"dflt\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s19" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s20" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"ext\",\"type\":\"external\"}"]));
  line3 "sch" "s21" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"cond\",\"type\":\"string\",\"when\":{\"x\":1}}"]));
  line3 "sch" "s22" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"when_date\",\"type\":\"date\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s23" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"type\":\"string\"}"]));
  line3 "sch" "s24" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"x\"}"]));
  line3 "sch" "s25" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "42"]));
  line3 "sch" "s26" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"; pj "{\"key\":\"tags_custom\",\"type\":\"string\"}"]));
  line3 "sch" "s27" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"m\",\"type\":\"string\",\"options\":[{\"value\":\"a\"},{\"value\":\"b\",\"label\":\"B\"},42,{\"label\":\"C\"},{\"value\":\"d\",\"label\":\"D\",\"description\":5}]}"]));
  line3 "sch" "s28" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"x\",\"type\":\"string\",\"description\":\"enter your password\"}"]));
  line3 "sch" "s29a" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"minLength\":2.5}"]));
  line3 "sch" "s29b" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"minLength\":\"3\"}"]));
  line3 "sch" "s29c" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"minLength\":1e2}"]));
  line3 "sch" "s30" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"options\":[{\"value\":\"a\",\"label\":\"A\"}],\"default\":[\"a\",5,\"a\"]}"]));
  line3 "sch" "s31" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"options\":[]}"]));
  line3 "sch" "s32" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"multiselect\",\"options\":[]}"]));
  line3 "sch" "s33" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"other\"}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s34" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"websearch.provider\"}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s35" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s36" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:None ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s37" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "5")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s38" (opt_json_s (requested_schema ~form_elicitation:false ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s39" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":5}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s40" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"; pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"; pj "{\"key\":\"n\",\"type\":\"number\",\"minimum\":1.5,\"maximum\":10}"; pj "{\"key\":\"ok\",\"type\":\"boolean\",\"default\":true}"]));
  line3 "sch" "s41" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"}],\"default\":[\"r\"]}"]));
  line3 "sch" "s44" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"required\":true,\"minItems\":0,\"options\":[{\"value\":\"a\",\"label\":\"A\"}]}"]));
  line3 "sch" "s45" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"required\":true,\"minLength\":5}"]));
  line3 "sch" "s46" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"format\":\"date-time\"}"]));
  line3 "sch" "s47" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"x\",\"type\":\"string\",\"title\":\"Your token\"}"]));
  line3 "sch" "s48" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"provider\",\"type\":\"string\",\"options\":[{\"value\":\"a\",\"label\":\"API key A\"}]}"]));
  line3 "sch" "s49" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"secret sauce\"}]}"]));
  line3 "sch" "s50" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"default\":null}"]));
  line3 "sch" "s51" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"default\":true}"]));
  line3 "sch" "s52" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"c\",\"type\":\"string\",\"options\":[{\"value\":\"a\",\"label\":\"A\",\"description\":\"\"}]}"]));
  line3 "sch" "s53" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"c\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"R1\"},{\"value\":\"r\",\"label\":\"R2\"}]}"]));
  line3 "sch" "s54" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"caf\\u00e9\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"x\",\"label\":\"X\"}]}"]));
  line3 "sch" "s55" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"t\",\"type\":\"string\",\"title\":\"line1\\nline2 \\\"q\\\" \\\\ end\"}"]));
  line3 "sch" "s56" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"minLength\":-2,\"maxLength\":-1}"]));
  line3 "sch" "s57" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"n\",\"type\":\"number\",\"minimum\":2.5e-5,\"maximum\":0.00001}"]));
  line3 "sch" "s58" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"required\":true,\"minLength\":-5}"]));
  line3 "sch" "s59" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"minItems\":-1,\"maxItems\":-2,\"options\":[{\"value\":\"a\",\"label\":\"A\"}]}"]));
  line3 "sch" "s60" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"title\":\"\",\"description\":\"\"}"]));
  line3 "sch" "s61" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[]));
  line3 "sch" "s62" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\",\"extra\":[1,2]}")) ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s63" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":\"dflt\"}"]));
  line3 "sch" "s64" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"ext\",\"type\":\"external\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"]));
  line3 "sch" "s65" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"e\",\"type\":\"external\",\"hidden\":true}"]));
  line3 "sch" "s66" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"custom\":true}"]));
  line3 "sch" "s67" (opt_json_s (requested_schema ~form_elicitation:true ~metadata:(Some (pj "{\"kind\":\"question\"}")) ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"}],\"default\":\"zz\"}"]));
  line3 "ans" "a01" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"; pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"name\":\"bob\",\"color\":\"r\"}"))));
  line3 "ans" "a02" (ans_s (answer ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color\":\"r\",\"color_custom\":\"  pink  \"}"))));
  line3 "ans" "a03" (ans_s (answer ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color\":\"r\",\"color_custom\":\"   \"}"))));
  line3 "ans" "a04" (ans_s (answer ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"tags\":[\"a\"],\"tags_custom\":\"z\"}"))));
  line3 "ans" "a05" (ans_s (answer ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"tags\":\"nope\",\"tags_custom\":\"z\"}"))));
  line3 "ans" "a06" (ans_s (answer ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":\"dflt\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"accept" ~content:(Some (pj "{\"name\":\"x\",\"hid\":\"override\"}"))));
  line3 "ans" "a07" (ans_s (answer ~fields:[pj "{\"key\":\"ext\",\"type\":\"external\",\"hidden\":true}"] ~action:"accept" ~content:(Some (pj "{\"ext\":\"v\"}"))));
  line3 "ans" "a07b" (ans_s (answer ~fields:[pj "{\"key\":\"ext\",\"type\":\"external\"}"] ~action:"accept" ~content:(Some (pj "{\"ext\":\"v\"}"))));
  line3 "ans" "a08" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"decline" ~content:(Some (pj "{\"name\":\"x\"}"))));
  line3 "ans" "a09" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"cancel" ~content:(Some (pj "{\"name\":\"x\"}"))));
  line3 "ans" "a10" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"Accept" ~content:(Some (pj "{\"name\":\"x\"}"))));
  line3 "ans" "a11" (ans_s (answer ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":\"dflt\"}"] ~action:"accept" ~content:None));
  line3 "ans" "a12" (ans_s (answer ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":\"dflt\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"accept" ~content:(Some (pj "[\"x\"]"))));
  line3 "ans" "a13" (ans_s (answer ~fields:[pj "{\"type\":\"string\"}"; pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"accept" ~content:(Some (pj "{\"name\":\"x\"}"))));
  line3 "ans" "a14" (ans_s (answer ~fields:[pj "{\"key\":\"provider\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"API key A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"provider\":\"a\",\"provider_custom\":\"sekret\"}"))));
  line3 "ans" "a15" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"; pj "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color\":\"g\"}"))));
  line3 "ans" "a16" (ans_s (answer ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color\":\"r\",\"color_custom\":5}"))));
  line3 "ans" "a17" (ans_s (answer ~fields:[pj "{\"key\":\"s\",\"type\":\"string\",\"custom\":true}"] ~action:"accept" ~content:(Some (pj "{\"s\":\"v\",\"s_custom\":\"w\"}"))));
  line3 "ans" "a18" (ans_s (answer ~fields:[pj "{\"key\":\"ok\",\"type\":\"boolean\",\"default\":true}"; pj "{\"key\":\"n\",\"type\":\"number\",\"minimum\":1.5,\"maximum\":10}"] ~action:"accept" ~content:(Some (pj "{\"ok\":false,\"n\":3.5}"))));
  line3 "ans" "a19" (ans_s (answer ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true}"] ~action:"accept" ~content:(Some (pj "{\"hid\":\"v\"}"))));
  line3 "ans" "a20" (ans_s (answer ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"tags_custom\":\"z\"}"))));
  line3 "ans" "a21" (ans_s (answer ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color_custom\":\"\\t\\n\"}"))));
  line3 "ans" "a22" (ans_s (answer ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"tags\":[],\"tags_custom\":\"\"}"))));
  line3 "ans" "a23" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"accept" ~content:(Some (pj "{\"name\":null}"))));
  line3 "ans" "a24" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"accept" ~content:(Some (pj "{}"))));
  line3 "ans" "a25" (ans_s (answer ~fields:[] ~action:"accept" ~content:(Some (pj "{\"x\":1}"))));
  line3 "ans" "a26" (ans_s (answer ~fields:[pj "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}"] ~action:"" ~content:(Some (pj "{\"name\":\"x\"}"))));
  line3 "ans" "a27" (ans_s (answer ~fields:[pj "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true}"] ~action:"accept" ~content:(Some (pj "{\"hid\":\"v\"}"))));
  line3 "ans" "a28" (ans_s (answer ~fields:[pj "{\"key\":\"ext\",\"type\":\"external\",\"hidden\":true,\"default\":\"dd\"}"] ~action:"accept" ~content:(Some (pj "{}"))));
  line3 "ans" "a29" (ans_s (answer ~fields:[pj "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}"] ~action:"accept" ~content:(Some (pj "{\"color_custom\":\"only\"}"))));
  line3 "ans" "a30" (ans_s (answer ~fields:[pj "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}"] ~action:"accept" ~content:(Some (pj "{\"tags\":[\"a\",\"b\"],\"tags_custom\":\"  c  \"}"))));
  line3 "par" "p01" (Json.to_string (create_params ~session_id:"ses_1" ~tool_call_id:"call_9" ~message:"Pick one" ~requested_schema:(pj "{\"type\":\"object\"}") ()));
  line3 "par" "p02" (Json.to_string (create_params ~session_id:"ses_2" ~message:"Hello" ~requested_schema:(pj "{\"type\":\"object\",\"properties\":{}}") ()));
  line3 "par" "p03" (Json.to_string (create_params ~session_id:"s" ~tool_call_id:"" ~message:"msg with \"quotes\" and \\ slash" ~requested_schema:(pj "null") ()));
  line3 "par" "p04" (Json.to_string (create_params ~session_id:"" ~message:"" ~requested_schema:(pj "[]") ()));
  line3 "fld" "f00" (fld_dump "{\"key\":\"name\",\"type\":\"string\",\"title\":\"Name\",\"required\":true}");
  line3 "fld" "f01" (fld_dump "{\"key\":\"color\",\"type\":\"string\",\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}");
  line3 "fld" "f02" (fld_dump "{\"key\":\"color\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"r\",\"label\":\"Red\"},{\"value\":\"g\",\"label\":\"Green\",\"description\":\"go\"}],\"default\":\"g\"}");
  line3 "fld" "f03" (fld_dump "{\"key\":\"tags\",\"type\":\"multiselect\",\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}],\"minItems\":1,\"maxItems\":3,\"required\":true}");
  line3 "fld" "f04" (fld_dump "{\"key\":\"tags\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"},{\"value\":\"b\",\"label\":\"B\"}]}");
  line3 "fld" "f05" (fld_dump "{\"key\":\"api_key\",\"type\":\"string\"}");
  line3 "fld" "f06" (fld_dump "{\"key\":\"provider\",\"type\":\"string\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"API key A\"},{\"value\":\"b\",\"label\":\"B\"}]}");
  line3 "fld" "f07" (fld_dump "{\"key\":\"token_ok\",\"type\":\"boolean\"}");
  line3 "fld" "f08" (fld_dump "{\"key\":\"hid\",\"type\":\"string\",\"hidden\":true,\"required\":true}");
  line3 "fld" "f09" (fld_dump "{\"key\":\"ext\",\"type\":\"external\"}");
  line3 "fld" "f10" (fld_dump "{\"key\":\"when_date\",\"type\":\"date\"}");
  line3 "fld" "f11" (fld_dump "{\"key\":\"m\",\"type\":\"string\",\"options\":[{\"value\":\"a\"},{\"value\":\"b\",\"label\":\"B\"},42,{\"label\":\"C\"},{\"value\":\"d\",\"label\":\"D\",\"description\":5}]}");
  line3 "fld" "f12" (fld_dump "{\"key\":\"s\",\"type\":\"string\",\"options\":[]}");
  line3 "fld" "f13" (fld_dump "{\"key\":\"s\",\"type\":\"multiselect\",\"options\":[]}");
  line3 "fld" "f14" (fld_dump "{\"key\":\"x\"}");
  line3 "fld" "f15" (fld_dump "{\"type\":\"string\"}");
  line3 "fld" "f16" (fld_dump "[]");
  line3 "fld" "f17" (fld_dump "\"str\"");
  line3 "fld" "f18" (fld_dump "{\"key\":5,\"type\":\"string\"}");
  line3 "fld" "f19" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"required\":\"yes\"}");
  line3 "fld" "f20" (fld_dump "{\"key\":\"k\",\"type\":\"number\",\"minimum\":\"5\"}");
  line3 "fld" "f21" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"options\":\"x\"}");
  line3 "fld" "f22" (fld_dump "{\"key\":\"k\",\"type\":\"multiselect\",\"options\":[{\"value\":\"a\"}]}");
  line3 "fld" "f23" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"options\":[{\"value\":\"a\",\"label\":\"A\"}],\"custom\":true,\"required\":true}");
  line3 "fld" "f24" (fld_dump "{\"key\":\"k\",\"type\":\"multiselect\",\"custom\":true,\"options\":[{\"value\":\"a\",\"label\":\"A\"}],\"maxItems\":2}");
  line3 "fld" "f25" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"default\":[\"a\",\"b\"],\"options\":[{\"value\":\"a\",\"label\":\"A\"}]}");
  line3 "fld" "f26" (fld_dump "{\"key\":\"k\",\"type\":\"boolean\",\"custom\":true}");
  line3 "fld" "f27" (fld_dump "{\"key\":\"k\",\"type\":\"number\",\"custom\":true}");
  line3 "fld" "f28" (fld_dump "null");
  line3 "fld" "f29" (fld_dump "true");
  line3 "fld" "f30" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"when\":null}");
  line3 "fld" "f31" (fld_dump "{\"key\":\"k\",\"type\":\"string\",\"hidden\":true,\"required\":true,\"default\":null}");
  line3 "cred" (esc "Password") (bstr (credential_like_text "Password"));
  line3 "cred" (esc "my API-KEY here") (bstr (credential_like_text "my API-KEY here"));
  line3 "cred" (esc "tokens") (bstr (credential_like_text "tokens"));
  line3 "cred" (esc "privatekey") (bstr (credential_like_text "privatekey"));
  line3 "cred" (esc "pass") (bstr (credential_like_text "pass"));
  line3 "cred" (esc "SECRET") (bstr (credential_like_text "SECRET"));
  line3 "cred" (esc "credentials") (bstr (credential_like_text "credentials"));
  line3 "cred" (esc "api key") (bstr (credential_like_text "api key"));
  line3 "cred" (esc "monkey") (bstr (credential_like_text "monkey"));
  line3 "cred" (esc "tokenize") (bstr (credential_like_text "tokenize"));
  line3 "cred" (esc "APIKEY") (bstr (credential_like_text "APIKEY"));
  line3 "cred" (esc "private key") (bstr (credential_like_text "private key"));
  line3 "cred" (esc "passphrase") (bstr (credential_like_text "passphrase"));
  line3 "cred" (esc "auth") (bstr (credential_like_text "auth"));
  line3 "cred" (esc "bearer") (bstr (credential_like_text "bearer"));
  line3 "cred" (esc "x-api-key") (bstr (credential_like_text "x-api-key"));
  line3 "cred" (esc "credentialed") (bstr (credential_like_text "credentialed"));
  line3 "cred" (esc "secrets") (bstr (credential_like_text "secrets"));
  line3 "cred" (esc "mysecret") (bstr (credential_like_text "mysecret"));
  line3 "cred" (esc "token123") (bstr (credential_like_text "token123"));
  line3 "cred" (esc "123token") (bstr (credential_like_text "123token"));
  line3 "cred" (esc "pa55word") (bstr (credential_like_text "pa55word"));
  line3 "cred" (esc "pass word") (bstr (credential_like_text "pass word"));
  line3 "cred" (esc "key") (bstr (credential_like_text "key"));
  line3 "cred" (esc "api") (bstr (credential_like_text "api"));
  line3 "cred" (esc "private") (bstr (credential_like_text "private"));
  line3 "cred" (esc "public key") (bstr (credential_like_text "public key"));
  line3 "cred" (esc "") (bstr (credential_like_text ""));
  line3 "cred" (esc "a") (bstr (credential_like_text "a"));
  line3 "cred" (esc "TOKEN") (bstr (credential_like_text "TOKEN"));
  line3 "cred" (esc "api_key") (bstr (credential_like_text "api_key"));
  line3 "cred" (esc "api-key") (bstr (credential_like_text "api-key"));
  line3 "cred" (esc "private_key") (bstr (credential_like_text "private_key"));
  line3 "cred" (esc "private-key") (bstr (credential_like_text "private-key"));
  line3 "cred" (esc "passWORD") (bstr (credential_like_text "passWORD"));
  line3 "cred" (esc "sEcReT") (bstr (credential_like_text "sEcReT"));
  line3 "cred" (esc "tok") (bstr (credential_like_text "tok"));
  line3 "cred" (esc "en") (bstr (credential_like_text "en"));
  num_probe "0";
  num_probe "-0";
  num_probe "1.5";
  num_probe "-1.5";
  num_probe "1e21";
  num_probe "-1e21";
  num_probe "9223372036854775808";
  num_probe "4611686018427387904";
  num_probe "-4611686018427387904";
  num_probe "0.1";
  num_probe "123456789.25";
  num_probe "5e-324";
  num_probe "2.4703282292062327e-324";
  num_probe "2.4703282292062328e-324";
  num_probe "1.7976931348623157e308";
  num_probe "1.7976931348623159e308";
  num_probe "100";
  num_probe "-3";
  num_probe "2.5e-5";
  num_probe "1e15";
  num_probe "1e16";
  num_probe "0.0001";
  num_probe "0.00001";
  num_probe "9007199254740993";
  num_probe "0.30000000000000004";
  num_probe "3.141592653589793";
  num_probe "1e-7";
  num_probe "1234567.891";
  num_probe "0.5";
  num_probe "2.5";
  num_probe "1e100";
  num_probe "1e-100";
  num_probe "4.9e-324";
  num_probe "2.2250738585072014e-308";
  num_probe "2.2250738585072009e-308";
  num_probe "inf";
  num_probe "-inf";
  num_probe "nan";
  num_probe "-nan";
  num_probe "1_000.5";
  num_probe "0x1.8p1";
  num_probe "0x1p-1074";
  num_probe "0x1p-1075";
  num_probe " 2.5";
  num_probe "+2.5";
  num_probe ".5";
  num_probe "1.";
  num_probe "1e";
  num_probe "abc";
  num_probe "";
  num_probe "1.5 ";
  num_probe "0x";
  num_probe "0x1p";
  num_probe "1e999999999999999999";
  num_probe "1e-999999999999999999";
  num_probe "0.00000000000000000000000001";
  num_probe "123456789012345678901234567890.5";
  num_probe "0.17976931348623157e309";
  num_probe "17976931348623157e292";
  num_probe "0x1.fffffffffffffp1023";
  num_probe "0x1.00000000000008p0";
  num_probe "0x1.0000000000000800001p0";
  num_probe "Infinity";
  num_probe "INFINITY";
  num_probe "NaN";
  num_probe "_1";
  num_probe "1_";
  num_probe "1_.5";
  num_probe "1._5";
  num_probe "0X1P4";
  num_probe "0x1.8";
  num_probe "1E5";
  num_probe "1e+5";
  num_probe ".e5";
  num_probe "0.5e1";
  num_probe "007";
  num_probe "0.00700";
  num_probe "7e-3";
  num_probe "123.456e2";
  num_probe "9.999999999999999e99";
  num_probe "1.0000000000000002";
  num_probe "0.9999999999999999";
  num_probe "4503599627370496.5";
  num_probe "4503599627370497";
  num_probe "9007199254740992";
  num_probe "9007199254740994";
  num_probe "18446744073709551616";
  num_probe "0.1e-310";
  num_probe "2.5e-324";
  num_probe "7.4e-324";
  num_probe "1.5e-323";
  num_probe "3e-324";
  num_probe "6e-324";
  num_probe "1e-323";
  ()
