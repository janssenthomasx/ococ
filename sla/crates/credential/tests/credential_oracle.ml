(* Oracle for credential: identical canonical lines from
   lib/credential.ml + lib/json.ml + lib/message.ml. *)
open Credential

let bstr b = if b then "true" else "false"
let line3 a b c = Printf.printf "%s|%s|%s\n" a b c

let md_of text =
  match Json.parse text with
  | Ok (Json.Object fields) -> fields
  | _ -> []

let vres_s = function
  | Ok v -> value_to_string v
  | Error e -> "ERR:" ^ e

let eres_s = function
  | Ok e -> entry_to_string e
  | Error e -> "ERR:" ^ e

let vstr_s text =
  match Json.parse text with
  | Ok _ -> vres_s (value_of_string text)
  | Error _ -> "parse-error"

let estr_s text =
  match Json.parse text with
  | Ok _ -> eres_s (entry_of_string text)
  | Error _ -> "parse-error"

let vpub_s text =
  match Json.parse text with
  | Ok v -> vres_s (value_of_json_public v)
  | Error _ -> "parse-error"

let () =
  line3 "vdec" "v01" (vstr_s "{\"type\":\"key\",\"key\":\"abc\"}");
  line3 "vdec" "v02" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"a\":1}}");
  line3 "vdec" "v03" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":{\"b\":2}}");
  line3 "vdec" "v04" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"a\":1,\"b\":2},\"configuration\":{\"b\":3,\"c\":4}}");
  line3 "vdec" "v05" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{},\"configuration\":{}}");
  line3 "vdec" "v06" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":5}");
  line3 "vdec" "v07" (vstr_s "{\"type\":\"key\"}");
  line3 "vdec" "v08" (vstr_s "{\"type\":\"key\",\"key\":5}");
  line3 "vdec" "v09" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":123}");
  line3 "vdec" "v10" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":0}");
  line3 "vdec" "v11" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":-1}");
  line3 "vdec" "v12" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":1.5}");
  line3 "vdec" "v13" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":\"5\"}");
  line3 "vdec" "v14" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\"}");
  line3 "vdec" "v15" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":9007199254740993}");
  line3 "vdec" "v16" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":9007199254740991}");
  line3 "vdec" "v17" (vstr_s "{\"type\":\"oauth\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":1}");
  line3 "vdec" "v18" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"access\":\"a\",\"expires\":1}");
  line3 "vdec" "v19" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"expires\":1}");
  line3 "vdec" "v20" (vstr_s "{\"type\":\"external\",\"methodID\":\"e\"}");
  line3 "vdec" "v21" (vstr_s "{\"type\":\"external\"}");
  line3 "vdec" "v22" (vstr_s "{\"type\":\"weird\"}");
  line3 "vdec" "v23" (vstr_s "{\"key\":\"abc\"}");
  line3 "vdec" "v24" (vstr_s "{\"type\":5}");
  line3 "vdec" "v25" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":5}");
  line3 "vdec" "v26" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":null}");
  line3 "vdec" "v27" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":[]}");
  line3 "vdec" "v28" (vstr_s "[]");
  line3 "vdec" "v29" (vstr_s "\"str\"");
  line3 "vdec" "v30" (vstr_s "42");
  line3 "vdec" "v31" (vstr_s "null");
  line3 "vdec" "v32" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":1e3}");
  line3 "vdec" "v33" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":2.0}");
  line3 "vdec" "v34" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"extra\":true}");
  line3 "vdec" "v35" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"a\":1,\"a\":2}}");
  line3 "vdec" "v36" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"a\":1},\"configuration\":{\"a\":9,\"a\":10}}");
  line3 "vdec" "v37" (vstr_s "{\"type\":\"KEY\",\"key\":\"abc\"}");
  line3 "vdec" "v38" (vstr_s "{\"type\":\"key\",\"key\":\"\"}");
  line3 "vdec" "v39" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":123,\"configuration\":{\"z\":1}}");
  line3 "vdec" "v40" (vstr_s "{\"type\":\"external\",\"methodID\":\"e\",\"configuration\":{\"z\":1}}");
  line3 "vdec" "v41" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"nested\":{\"deep\":[true,null]}}}");
  line3 "vdec" "v42" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":-0}");
  line3 "vdec" "v43" (vstr_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":4611686018427387904}");
  line3 "vdec" "v44" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":null}");
  line3 "vdec" "v45" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":[]}");
  line3 "vpub" "p01" (vpub_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":{\"b\":2}}");
  line3 "vpub" "p02" (vpub_s "{\"type\":\"key\",\"key\":\"abc\",\"metadata\":{\"a\":1},\"configuration\":{\"b\":2}}");
  line3 "vpub" "p03" (vpub_s "{\"type\":\"oauth\",\"methodID\":\"m\",\"refresh\":\"r\",\"access\":\"a\",\"expires\":1,\"configuration\":{\"z\":1}}");
  line3 "vpub" "p04" (vpub_s "[]");
  line3 "vpub" "p05" (vpub_s "{\"type\":\"key\",\"key\":\"abc\"}");
  line3 "vpub" "p06" (vpub_s "{\"type\":\"key\",\"key\":\"abc\",\"configuration\":5}");
  line3 "edec" "e01" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e02" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":false,\"value\":{\"type\":\"external\",\"methodID\":\"e\"}}");
  line3 "edec" "e03" (estr_s "{\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e04" (estr_s "{\"id\":\"c1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e05" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e06" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e07" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":\"yes\",\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e08" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true}");
  line3 "edec" "e09" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"weird\"}}");
  line3 "edec" "e10" (estr_s "{\"id\":5,\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "edec" "e11" (estr_s "[]");
  line3 "edec" "e12" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":5}");
  line3 "edec" "e13" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\",\"configuration\":{\"z\":1}}}");
  line3 "edec" "e14" (estr_s "{\"id\":\"\",\"integrationID\":\"\",\"label\":\"\",\"active\":false,\"value\":{\"type\":\"key\",\"key\":\"\"}}");
  line3 "edec" "e15" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":1,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "vstr" "s01" (vstr_s "{\"type\":\"key\",\"key\":\"abc\"}");
  line3 "vstr" "s02" (vstr_s "  {\"type\":\"key\",\"key\":\"abc\"}  ");
  line3 "vstr" "s03" (vstr_s "{\"type\":\"key\",\"key\":\"abc\"}x");
  line3 "vstr" "s04" (vstr_s "{\"type\":\"key\",\"key\":\"abc\"");
  line3 "vstr" "s05" (vstr_s "");
  line3 "vstr" "s06" (vstr_s "{bad}");
  line3 "vstr" "s07" (vstr_s "{\"type\":\"key\",\"key\":\"abc\",}");
  line3 "vstr" "s08" (vstr_s "{\"type\":\"key\", /* c */ \"key\":\"abc\"}");
  line3 "vstr" "s09" (vstr_s "{\"type\":\"key\",\"key\":\"abc\"} {\"x\":1}");
  line3 "estr" "t01" (estr_s "{\"id\":\"c1\",\"integrationID\":\"i1\",\"label\":\"l\",\"active\":true,\"value\":{\"type\":\"key\",\"key\":\"k\"}}");
  line3 "estr" "t02" (estr_s "nope");
  line3 "estr" "t03" (estr_s "{\"id\":\"c1\"}");
  line3 "venc" "n01" (value_to_string (Key { key = "sk-test-123"; metadata = None }));
  line3 "venc" "n02" (value_to_string (Key { key = "sk-2"; metadata = (Some (md_of "{\"region\":\"eu\",\"tier\":2}")) }));
  line3 "venc" "n03" (value_to_string (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None }));
  line3 "venc" "n04" (value_to_string (OAuth { method_id = "m2"; refresh = "r"; access = "a"; expires = 0; metadata = (Some (md_of "{\"x\":[1,2]}")) }));
  line3 "venc" "n05" (value_to_string (External { method_id = "ext-1"; metadata = None }));
  line3 "venc" "n06" (value_to_string (External { method_id = "ext-2"; metadata = (Some (md_of "{}")) }));
  line3 "venc" "n07" (value_to_string (OAuth { method_id = "m"; refresh = "r"; access = "a"; expires = 4611686018427387903; metadata = None }));
  line3 "venc" "n08" (value_to_string (Key { key = ""; metadata = (Some (md_of "{\"k\":\"v\\n\\u00e9\"}")) }));
  line3 "eenc" "m01" (entry_to_string { id = "c1"; integration_id = "i1"; label = "lab"; active = true; value = (Key { key = "sk-test-123"; metadata = None }) });
  line3 "eenc" "m02" (entry_to_string { id = "c2"; integration_id = "i2"; label = ""; active = false; value = (OAuth { method_id = "m2"; refresh = "r"; access = "a"; expires = 0; metadata = (Some (md_of "{\"x\":[1,2]}")) }) });
  line3 "eenc" "m03" (entry_to_string { id = "c3"; integration_id = "i1"; label = "l\\u00e9"; active = true; value = (External { method_id = "ext-2"; metadata = (Some (md_of "{}")) }) });
  (let info = info_of_entry { id = "c1"; integration_id = "i1"; label = "lab"; active = true; value = (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None }) } in
   line3 "info" "i01" (String.concat "|" [ info.info_id; info.info_integration_id; info.info_label; value_to_string info.info_value ]));
  (let info = info_of_entry { id = "c2"; integration_id = "i2"; label = "x"; active = false; value = (Key { key = "sk-2"; metadata = (Some (md_of "{\"region\":\"eu\",\"tier\":2}")) }) } in
   line3 "info" "i02" (String.concat "|" [ info.info_id; info.info_integration_id; info.info_label; value_to_string info.info_value ]));
  line3 "method" "k01" (method_name (Key { key = "sk-test-123"; metadata = None }));
  line3 "method" "k02" (method_name (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None }));
  line3 "method" "k03" (method_name (External { method_id = "ext-1"; metadata = None }));
  line3 "exp" "x01" (bstr (expiring ~now_ms:1700000000000 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x02" (bstr (expiring ~now_ms:1699999700000 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x03" (bstr (expiring ~now_ms:1699999699999 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x04" (bstr (expiring ~now_ms:1800000000000 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x05" (bstr (expiring ~now_ms:1800000000000 (OAuth { method_id = "m2"; refresh = "r"; access = "a"; expires = 0; metadata = (Some (md_of "{\"x\":[1,2]}")) })));
  line3 "exp" "x06" (bstr (expiring ~now_ms:1800000000000 (Key { key = "sk-test-123"; metadata = None })));
  line3 "exp" "x07" (bstr (expiring ~now_ms:1800000000000 (External { method_id = "ext-1"; metadata = None })));
  line3 "exp" "x08" (bstr (expiring ~margin_ms:(0) ~now_ms:1700000000000 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x09" (bstr (expiring ~margin_ms:(0) ~now_ms:1699999999999 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x10" (bstr (expiring ~margin_ms:(-5) ~now_ms:1700000000000 (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })));
  line3 "exp" "x11" (bstr (expiring ~margin_ms:(50) ~now_ms:50 (OAuth { method_id = "m"; refresh = "r"; access = "a"; expires = 100; metadata = None })));
  line3 "exp" "x12" (bstr (expiring ~margin_ms:(50) ~now_ms:49 (OAuth { method_id = "m"; refresh = "r"; access = "a"; expires = 100; metadata = None })));
  let store = create_store () in
  let events = ref [] in
  let trace = ref [] in
  subscribe_switched store (fun ~integration_id cid ->
      events := !events @ [ integration_id ^ ":" ^ Option.value cid ~default:"-" ]);
  let sub_count = ref 0 in
  let subscribe kind =
    let idx = !sub_count in
    incr sub_count;
    subscribe_switched store (fun ~integration_id cid ->
        let tag = if kind = 1 then "raise" else "sub" in
        trace :=
          !trace
          @ [ Printf.sprintf "%s%d:%s:%s" tag idx integration_id
                (Option.value cid ~default:"-") ];
        if kind = 1 then failwith "boom")
  in
  let state_line label =
    line3 "st" label
      (String.concat "~"
         [ String.concat ";" (List.map entry_to_string (all store));
           String.concat ";" !events; String.concat ";" !trace ])
  in
  let id_shape id =
    let ok =
      String.length id = 31
      && String.sub id 0 5 = "cred_"
      &&
      let good = ref true in
      for i = 5 to String.length id - 1 do
        let c = id.[i] in
        if
          not
            ((c >= '0' && c <= '9') || (c >= 'A' && c <= 'Z')
            || (c >= 'a' && c <= 'z'))
        then good := false
      done;
      !good
    in
    bstr ok
  in
  subscribe 0;
  line3 "op" "o00" "sub";
  state_line "o00";
  subscribe 1;
  line3 "op" "o01" "sub";
  state_line "o01";
  subscribe 0;
  line3 "op" "o02" "sub";
  state_line "o02";
  (match (try Ok (create store ~id:"c1" ~integration_id:"int-a" (Key { key = "sk-test-123"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o03" (entry_to_string entry)
   | Error msg -> line3 "op" "o03" ("ERR:" ^ msg));
  state_line "o03";
  (match (try Ok (create store ~id:"c2" ~label:"second" ~activate:false ~integration_id:"int-a" (OAuth { method_id = "m1"; refresh = "ref-1"; access = "acc-1"; expires = 1700000000000; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o04" (entry_to_string entry)
   | Error msg -> line3 "op" "o04" ("ERR:" ^ msg));
  state_line "o04";
  (match (try Ok (create store ~id:"c3" ~activate:false ~integration_id:"int-b" (External { method_id = "ext-1"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o05" (entry_to_string entry)
   | Error msg -> line3 "op" "o05" ("ERR:" ^ msg));
  state_line "o05";
  (match (try Ok (create store ~id:"c1" ~integration_id:"int-a" (Key { key = "sk-test-123"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o06" (entry_to_string entry)
   | Error msg -> line3 "op" "o06" ("ERR:" ^ msg));
  state_line "o06";
  (match (try Ok (create store ~id:"c4" ~label:"second" ~integration_id:"int-a" (Key { key = "sk-2"; metadata = (Some (md_of "{\"region\":\"eu\",\"tier\":2}")) })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o07" (entry_to_string entry)
   | Error msg -> line3 "op" "o07" ("ERR:" ^ msg));
  state_line "o07";
  line3 "op" "o08" (match active_entry store "int-a" with Some e -> e.id | None -> "-");
  state_line "o08";
  line3 "op" "o09" (match active_entry store "int-b" with Some e -> e.id | None -> "-");
  state_line "o09";
  line3 "op" "o10" (match active_entry store "int-z" with Some e -> e.id | None -> "-");
  state_line "o10";
  line3 "op" "o11" (bstr (activate store "c2"));
  state_line "o11";
  line3 "op" "o12" (bstr (activate store "c2"));
  state_line "o12";
  line3 "op" "o13" (bstr (activate store "nope"));
  state_line "o13";
  line3 "op" "o14" (bstr (update store "c2" ~label:"renamed" ()));
  state_line "o14";
  line3 "op" "o15" (bstr (update store "c2" ~value:(OAuth { method_id = "m2"; refresh = "r"; access = "a"; expires = 0; metadata = (Some (md_of "{\"x\":[1,2]}")) }) ()));
  state_line "o15";
  line3 "op" "o16" (bstr (update store "nope" ~label:"x" ()));
  state_line "o16";
  line3 "op" "o17" (unique_label store ~integration_id:"int-a" "second");
  state_line "o17";
  line3 "op" "o18" (unique_label store ~integration_id:"int-a" "renamed");
  state_line "o18";
  line3 "op" "o19" (unique_label store ~integration_id:"int-a" "fresh");
  state_line "o19";
  line3 "op" "o20" (unique_label store ~integration_id:"int-b" "second");
  state_line "o20";
  line3 "op" "o21" (match get store "c3" with Some e -> entry_to_string e | None -> "-");
  state_line "o21";
  line3 "op" "o22" (match get store "nope" with Some e -> entry_to_string e | None -> "-");
  state_line "o22";
  line3 "op" "o23" (String.concat "," (List.map (fun e -> e.id) (list store "int-a")));
  state_line "o23";
  line3 "op" "o24" (bstr (remove store "c2"));
  state_line "o24";
  line3 "op" "o25" (bstr (remove store "c3"));
  state_line "o25";
  line3 "op" "o26" (bstr (remove store "c1"));
  state_line "o26";
  line3 "op" "o27" (bstr (remove store "c4"));
  state_line "o27";
  line3 "op" "o28" (bstr (remove store "c4"));
  state_line "o28";
  (match (try Ok (create store ~integration_id:"int-a" (Key { key = "sk-test-123"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o29" (entry_to_string entry)
       ; line3 "idshape" "o29" (id_shape entry.id)
   | Error msg -> line3 "op" "o29" ("ERR:" ^ msg));
  state_line "o29";
  (match (try Ok (create store ~activate:false ~integration_id:"int-a" (External { method_id = "ext-1"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o30" (entry_to_string entry)
       ; line3 "idshape" "o30" (id_shape entry.id)
   | Error msg -> line3 "op" "o30" ("ERR:" ^ msg));
  state_line "o30";
  (let cid = connection_credential_id store ~integration_id:"int-a" ~shared_integration_ids:[] ~env_names:[] ~getenv:(fun _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-a" ~shared_integration_ids:[] () with Some e -> e.id | None -> "-" in
   line3 "op" "o31" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o31";
  (let cid = connection_credential_id store ~integration_id:"int-a" ~shared_integration_ids:["int-b"] ~env_names:[] ~getenv:(fun _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-a" ~shared_integration_ids:["int-b"] () with Some e -> e.id | None -> "-" in
   line3 "op" "o32" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o32";
  (let cid = connection_credential_id store ~integration_id:"int-z" ~shared_integration_ids:[] ~env_names:["API_KEY"] ~getenv:(fun name -> match name with "API_KEY" -> Some "v" | _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-z" ~shared_integration_ids:[] () with Some e -> e.id | None -> "-" in
   line3 "op" "o33" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o33";
  (let cid = connection_credential_id store ~integration_id:"int-z" ~shared_integration_ids:[] ~env_names:["API_KEY"] ~getenv:(fun name -> match name with "API_KEY" -> Some "" | _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-z" ~shared_integration_ids:[] () with Some e -> e.id | None -> "-" in
   line3 "op" "o34" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o34";
  (let cid = connection_credential_id store ~integration_id:"int-a" ~shared_integration_ids:[] ~env_names:[] ~getenv:(fun _ -> None) ~identity_named:true () in
   let eid = match connection_entry store ~integration_id:"int-a" ~shared_integration_ids:[] () with Some e -> e.id | None -> "-" in
   line3 "op" "o35" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o35";
  (match (try Ok (create store ~id:"b1" ~integration_id:"int-b" (Key { key = "sk-test-123"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o36" (entry_to_string entry)
   | Error msg -> line3 "op" "o36" ("ERR:" ^ msg));
  state_line "o36";
  (match (try Ok (create store ~id:"b2" ~activate:false ~integration_id:"int-b" (Key { key = "sk-test-123"; metadata = None })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o37" (entry_to_string entry)
   | Error msg -> line3 "op" "o37" ("ERR:" ^ msg));
  state_line "o37";
  (let cid = connection_credential_id store ~integration_id:"int-a" ~shared_integration_ids:["int-b"; "int-a"] ~env_names:[] ~getenv:(fun _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-a" ~shared_integration_ids:["int-b"; "int-a"] () with Some e -> e.id | None -> "-" in
   line3 "op" "o38" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o38";
  (let cid = connection_credential_id store ~integration_id:"int-z" ~shared_integration_ids:["int-z"; "int-b"] ~env_names:[] ~getenv:(fun _ -> None) ~identity_named:false () in
   let eid = match connection_entry store ~integration_id:"int-z" ~shared_integration_ids:["int-z"; "int-b"] () with Some e -> e.id | None -> "-" in
   line3 "op" "o39" (Option.value cid ~default:"-" ^ "/" ^ eid));
  state_line "o39";
  subscribe 0;
  line3 "op" "o40" "sub";
  state_line "o40";
  line3 "op" "o41" (bstr (activate store "b2"));
  state_line "o41";
  line3 "op" "o42" (unique_label store ~integration_id:"int-b" "default");
  state_line "o42";
  (match (try Ok (create store ~id:"b3" ~label:"default" ~integration_id:"int-b" (External { method_id = "ext-2"; metadata = (Some (md_of "{}")) })) with Invalid_argument msg -> Error msg) with
   | Ok entry -> line3 "op" "o43" (entry_to_string entry)
   | Error msg -> line3 "op" "o43" ("ERR:" ^ msg));
  state_line "o43";
  line3 "op" "o44" (unique_label store ~integration_id:"int-b" "default");
  state_line "o44";
  line3 "op" "o45" (bstr (update store "b3" ()));
  state_line "o45";
  ()
