(* Differential oracle for the codemode_schema crate: runs the
   original lib/codemode_schema.ml over the same vectors as
   codemode_schema_harness.sla. *)

open Codemode_schema

let show s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\r' -> Buffer.add_string buf "\\r"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let ts name schema = Printf.printf "%s [%s]\n" name (show (to_typescript schema))
let tsp name schema =
  Printf.printf "%s [%s]\n" name (show (to_typescript ~pretty:true schema))

let props name schema =
  let ps = input_properties schema in
  Printf.printf "%s n=%d\n" name (List.length ps);
  List.iter
    (fun p ->
      Printf.printf "%s p [%s] req=%b desc=[%s]\n" name (show p.name) p.required
        (show (Option.value p.description ~default:"<none>")))
    ps

let sp name freeform schema =
  match string_parameter ~freeform schema with
  | None -> Printf.printf "%s none\n" name
  | Some (n, sig_) -> Printf.printf "%s [%s] [%s]\n" name (show n) (show sig_)

let sig' name path freeform input output =
  Printf.printf "%s [%s]\n" name (show (signature ~path ~freeform ~input ~output))

let empty name schema =
  Printf.printf "%s %b\n" name (is_empty_input schema)

let s x = Message.String x
let i x = Message.Int x
let f x = Message.Float x
let b x = Message.Bool x
let arr xs = Message.Array xs
let obj fs = Message.Object fs
let typ t = obj [ ("type", s t) ]

let deep_array n =
  let rec go k = if k = 0 then typ "string" else obj [ ("type", s "array"); ("items", go (k - 1)) ] in
  go n

let long_desc = String.make 130 'x'
let mid_desc = String.make 100 'y'

let () =
  (* primitive types *)
  ts "t_string" (typ "string");
  ts "t_number" (typ "number");
  ts "t_integer" (typ "integer");
  ts "t_bool" (typ "boolean");
  ts "t_null" (typ "null");
  ts "t_array_str" (obj [ ("type", s "array"); ("items", typ "string") ]);
  ts "t_array_noitems" (typ "array");
  ts "t_array_arr" (obj [ ("type", s "array"); ("items", obj [ ("type", s "array"); ("items", typ "number") ]) ]);
  ts "t_unknown_type" (typ "funky");
  ts "t_notype" (obj []);
  ts "t_notype_props" (obj [ ("properties", obj [ ("a", typ "string") ]) ]);
  ts "t_empty_struct" (obj [ ("not", obj [ ("type", s "null") ]) ]);
  ts "t_empty_struct_ann" (obj [ ("not", obj [ ("type", s "null") ]); ("title", s "T"); ("description", s "D") ]);
  ts "t_empty_struct_extra" (obj [ ("not", obj [ ("type", s "null") ]); ("type", s "string") ]);
  ts "t_not_other" (obj [ ("not", typ "string") ]);
  ts "t_not_two" (obj [ ("not", obj [ ("type", s "null"); ("x", i 1) ]) ]);
  (* const / enum *)
  ts "c_str" (obj [ ("const", s "hi") ]);
  ts "c_int" (obj [ ("const", i 42) ]);
  ts "c_neg" (obj [ ("const", i (-7)) ]);
  ts "c_bool" (obj [ ("const", b true) ]);
  ts "c_null" (obj [ ("const", Message.Null) ]);
  ts "c_float" (obj [ ("const", f 0.1) ]);
  ts "c_float_int" (obj [ ("const", f 3.0) ]);
  ts "c_float_big" (obj [ ("const", f 1e21) ]);
  ts "c_float_small" (obj [ ("const", f 1e-5) ]);
  ts "c_float_tiny" (obj [ ("const", f 0.000123456) ]);
  ts "c_float_round" (obj [ ("const", f 999999.5) ]);
  ts "c_float_neg0" (obj [ ("const", f (-0.0)) ]);
  ts "c_float_sub" (obj [ ("const", Message.Float (Int64.float_of_bits 1L)) ]);
  ts "c_float_inf" (obj [ ("const", f infinity) ]);
  ts "c_float_nan" (obj [ ("const", f nan) ]);
  ts "c_arr" (obj [ ("const", arr [ i 1; s "x"; b false ]) ]);
  ts "c_obj" (obj [ ("const", obj [ ("a", i 1); ("b", arr []) ]) ]);
  ts "c_esc" (obj [ ("const", s "a\"b\\c\nd\te\001f\233g") ]);
  ts "e_strs" (obj [ ("enum", arr [ s "a"; s "b" ]) ]);
  ts "e_mixed" (obj [ ("enum", arr [ i 1; s "x"; Message.Null; f 2.5 ]) ]);
  ts "e_empty" (obj [ ("enum", arr []) ]);
  ts "e_notarr" (obj [ ("enum", s "x"); ("type", s "string") ]);
  ts "c_and_enum" (obj [ ("const", i 1); ("enum", arr [ i 2 ]) ]);
  (* objects *)
  ts "o_simple" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string"); ("b", typ "number") ]); ("required", arr [ s "a" ]) ]);
  ts "o_noreq" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]) ]);
  ts "o_req_nonarr" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]); ("required", s "a") ]);
  ts "o_req_mixed" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]); ("required", arr [ i 3; s "a" ]) ]);
  ts "o_empty" (typ "object");
  ts "o_addl" (obj [ ("type", s "object"); ("additionalProperties", typ "number") ]);
  ts "o_addl_bool" (obj [ ("type", s "object"); ("additionalProperties", b false) ]);
  ts "o_props_addl" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]); ("additionalProperties", typ "boolean") ]);
  ts "o_key_quote" (obj [ ("type", s "object"); ("properties", obj [ ("a b", typ "string"); ("9x", typ "number"); ("$ok", typ "null"); ("_u", typ "boolean"); ("a-b", typ "string"); ("", typ "string") ]) ]);
  ts "o_nested" (obj [ ("type", s "object"); ("properties", obj [ ("inner", obj [ ("type", s "object"); ("properties", obj [ ("x", typ "string") ]); ("required", arr [ s "x" ]) ]) ]) ]);
  ts "o_props_notobj" (obj [ ("type", s "object"); ("properties", s "nope") ]);
  (* type arrays *)
  ts "ta_two" (obj [ ("type", arr [ s "string"; s "null" ]) ]);
  ts "ta_mixed" (obj [ ("type", arr [ s "string"; i 3; s "number" ]) ]);
  ts "ta_obj" (obj [ ("type", arr [ s "object"; s "null" ]); ("properties", obj [ ("a", typ "string") ]) ]);
  ts "ta_empty" (obj [ ("type", arr []) ]);
  ts "ta_arr_items" (obj [ ("type", arr [ s "array"; s "string" ]); ("items", typ "boolean") ]);
  (* anyOf / oneOf *)
  ts "any_two" (obj [ ("anyOf", arr [ typ "string"; typ "number" ]) ]);
  ts "any_one" (obj [ ("anyOf", arr [ typ "string" ]) ]);
  ts "any_empty" (obj [ ("anyOf", arr []) ]);
  ts "any_unknown" (obj [ ("anyOf", arr [ typ "string"; obj [] ]) ]);
  ts "any_numbers" (obj [ ("anyOf", arr [ typ "number"; typ "number" ]) ]);
  ts "any_sentinel" (obj [ ("anyOf", arr [ typ "number"; obj [ ("type", s "string"); ("enum", arr [ s "NaN"; s "Infinity" ]) ] ]) ]);
  ts "any_sentinel_only" (obj [ ("anyOf", arr [ obj [ ("type", s "string"); ("enum", arr [ s "NaN" ]) ] ]) ]);
  ts "any_sentinel_bad" (obj [ ("anyOf", arr [ typ "number"; obj [ ("type", s "string"); ("enum", arr [ s "NaN"; s "x" ]) ] ]) ]);
  ts "any_obj_arr" (obj [ ("anyOf", arr [ typ "object"; typ "array" ]) ]);
  ts "any_obj_props_arr" (obj [ ("anyOf", arr [ obj [ ("type", s "object"); ("properties", obj []) ]; typ "array" ]) ]);
  ts "any_with_rest" (obj [ ("anyOf", arr [ typ "string"; typ "number" ]); ("type", s "boolean") ]);
  ts "one_two" (obj [ ("oneOf", arr [ typ "string"; typ "null" ]) ]);
  ts "any_and_one" (obj [ ("anyOf", arr [ typ "string" ]); ("oneOf", arr [ typ "number" ]) ]);
  ts "any_notarr" (obj [ ("anyOf", s "x"); ("type", s "string") ]);
  ts "any_nested_union" (obj [ ("anyOf", arr [ obj [ ("anyOf", arr [ typ "string"; typ "number" ]) ]; typ "boolean" ]) ]);
  (* allOf *)
  ts "all_two" (obj [ ("allOf", arr [ obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]) ]; obj [ ("type", s "object"); ("properties", obj [ ("b", typ "number") ]) ] ]) ]);
  ts "all_with_rest" (obj [ ("allOf", arr [ typ "string" ]); ("type", s "number") ]);
  ts "all_unresolved" (obj [ ("allOf", arr [ obj [ ("$ref", s "#/$defs/Nope") ] ]) ]);
  ts "all_union_member" (obj [ ("allOf", arr [ obj [ ("anyOf", arr [ typ "string"; typ "number" ]) ]; typ "boolean" ]) ]);
  ts "all_empty" (obj [ ("allOf", arr []) ]);
  (* $ref / definitions *)
  ts "ref_defs" (obj [ ("$defs", obj [ ("A", typ "string") ]); ("$ref", s "#/$defs/A") ]);
  ts "ref_definitions" (obj [ ("definitions", obj [ ("A", typ "number") ]); ("$ref", s "#/definitions/A") ]);
  ts "ref_missing" (obj [ ("$ref", s "#/$defs/Nope") ]);
  ts "ref_badform" (obj [ ("$ref", s "http://x/y") ]);
  ts "ref_badform2" (obj [ ("$ref", s "#/foo/A") ]);
  ts "ref_extra_seg" (obj [ ("$defs", obj [ ("A", typ "string") ]); ("$ref", s "#/$defs/A/B") ]);
  ts "ref_unescape" (obj [ ("$defs", obj [ ("a/b", typ "string"); ("c~d", typ "number"); ("e~x", typ "boolean") ]); ("type", s "object"); ("properties", obj [ ("p", obj [ ("$ref", s "#/$defs/a~1b") ]); ("q", obj [ ("$ref", s "#/$defs/c~0d") ]); ("r", obj [ ("$ref", s "#/$defs/e~2x") ]) ]) ]);
  ts "ref_with_sibling" (obj [ ("$defs", obj [ ("A", obj [ ("type", s "object"); ("properties", obj [ ("x", typ "string") ]) ]) ]); ("$ref", s "#/$defs/A"); ("type", s "object"); ("properties", obj [ ("y", typ "number") ]) ]);
  ts "ref_cycle" (obj [ ("$defs", obj [ ("A", obj [ ("$ref", s "#/$defs/B") ]); ("B", obj [ ("$ref", s "#/$defs/A") ]) ]); ("$ref", s "#/$defs/A") ]);
  ts "ref_self" (obj [ ("$defs", obj [ ("A", obj [ ("type", s "object"); ("properties", obj [ ("next", obj [ ("$ref", s "#/$defs/A") ]); ("v", typ "string") ]) ]) ]); ("$ref", s "#/$defs/A") ]);
  ts "ref_nested_defs" (obj [ ("$defs", obj [ ("Outer", obj [ ("$defs", obj [ ("Inner", typ "boolean") ]); ("type", s "object"); ("properties", obj [ ("i", obj [ ("$ref", s "#/$defs/Inner") ]) ]) ]) ]); ("$ref", s "#/$defs/Outer") ]);
  ts "ref_defs_shadow" (obj [ ("definitions", obj [ ("A", typ "string") ]); ("$defs", obj [ ("A", typ "number") ]); ("$ref", s "#/$defs/A") ]);
  ts "ref_in_items" (obj [ ("$defs", obj [ ("A", typ "string") ]); ("type", s "array"); ("items", obj [ ("$ref", s "#/$defs/A") ]) ]);
  ts "all_ref_ok" (obj [ ("$defs", obj [ ("A", typ "string") ]); ("allOf", arr [ obj [ ("$ref", s "#/$defs/A") ] ]) ]);
  ts "all_ref_nested_unresolved" (obj [ ("allOf", arr [ obj [ ("type", s "object"); ("properties", obj [ ("p", obj [ ("$ref", s "#/$defs/Nope") ]) ]) ] ]) ]);
  ts "all_ref_cycle_seen" (obj [ ("$defs", obj [ ("A", obj [ ("type", s "object"); ("properties", obj [ ("p", obj [ ("$ref", s "#/$defs/A") ]) ]) ]) ]); ("allOf", arr [ obj [ ("$ref", s "#/$defs/A") ] ]) ]);
  (* depth *)
  ts "depth9" (deep_array 9);
  ts "depth12" (deep_array 12);
  (* pretty + jsdoc *)
  tsp "p_simple" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]); ("required", arr [ s "a" ]) ]);
  tsp "p_desc" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "the a field") ]) ]) ]);
  tsp "p_desc_period" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "already ends.") ]) ]) ]);
  tsp "p_desc_tags" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "with tags"); ("format", s "email"); ("deprecated", b true) ]) ]) ]);
  tsp "p_tags_only" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "integer"); ("minimum", i 0); ("maximum", i 100); ("multipleOf", i 5) ]) ]) ]);
  tsp "p_safe_skip" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "integer"); ("minimum", i (-9007199254740991)); ("maximum", i 9007199254740991) ]) ]) ]);
  tsp "p_safe_float" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "integer"); ("minimum", f (-9007199254740991.0)); ("maximum", f 9007199254740991.0) ]) ]) ]);
  tsp "p_safe_nonint" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "number"); ("minimum", i (-9007199254740991)) ]) ]) ]);
  tsp "p_num_tags" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "number"); ("minimum", f 0.5); ("exclusiveMinimum", f 0.0); ("exclusiveMaximum", i 10); ("multipleOf", f 0.25) ]) ]) ]);
  tsp "p_num_0f" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "number"); ("minimum", f 100.0); ("maximum", f 1e15); ("multipleOf", f (-0.0)) ]) ]) ]);
  tsp "p_str_tags" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("minLength", i 1); ("maxLength", i 9); ("pattern", s "^a+$"); ("default", s "x") ]) ]) ]);
  tsp "p_arr_tags" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "array"); ("items", typ "string"); ("minItems", i 1); ("maxItems", i 3); ("uniqueItems", b true) ]) ]) ]);
  tsp "p_default_obj" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "object"); ("default", obj [ ("x", i 1) ]) ]) ]) ]);
  tsp "p_desc_multiline" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "line one\nline two\n\nline four") ]) ]) ]);
  tsp "p_desc_blanks" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "\n\n  \nmid\n\n") ]) ]) ]);
  tsp "p_desc_trailing_ws" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "has trailing   \nnext\t") ]) ]) ]);
  tsp "p_desc_star" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "ends */ here") ]) ]) ]);
  tsp "p_desc_long" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s long_desc) ]) ]) ]);
  tsp "p_desc_mid" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s mid_desc); ("format", s "uuid") ]) ]) ]);
  tsp "p_each_item" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "array"); ("items", obj [ ("type", s "string"); ("description", s "each one") ]) ]) ]) ]);
  tsp "p_each_item_multi" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "array"); ("items", obj [ ("type", s "string"); ("description", s "first\nsecond") ]) ]) ]) ]);
  tsp "p_each_value" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "object"); ("additionalProperties", obj [ ("type", s "number"); ("description", s "vals") ]) ]) ]) ]);
  tsp "p_each_addl" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "object"); ("properties", obj [ ("x", typ "string") ]); ("additionalProperties", obj [ ("type", s "number"); ("description", s "rest") ]) ]) ]) ]);
  tsp "p_nested_pretty" (obj [ ("type", s "object"); ("properties", obj [ ("inner", obj [ ("type", s "object"); ("properties", obj [ ("x", obj [ ("type", s "string"); ("description", s "deep") ]) ]) ]) ]) ]);
  tsp "p_empty_obj" (typ "object");
  tsp "p_addl_only" (obj [ ("type", s "object"); ("additionalProperties", typ "string") ]);
  tsp "p_top_string" (obj [ ("type", s "string"); ("description", s "not printed at top") ]);
  tsp "p_type_array_doc" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", arr [ s "array"; s "null" ]); ("items", obj [ ("type", s "string"); ("description", s "item doc") ]) ]) ]) ]);
  (* input_properties *)
  props "ip_simple" (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "da") ]); ("b", typ "number") ]); ("required", arr [ s "b" ]) ]);
  props "ip_ref" (obj [ ("$defs", obj [ ("In", obj [ ("type", s "object"); ("properties", obj [ ("x", typ "string") ]); ("required", arr [ s "x" ]) ]) ]); ("$ref", s "#/$defs/In") ]);
  props "ip_ref_missing" (obj [ ("$ref", s "#/$defs/Nope") ]);
  props "ip_ref_bad" (obj [ ("$ref", s "nope") ]);
  props "ip_notobj" (typ "string");
  props "ip_props_notobj" (obj [ ("properties", i 3) ]);
  (* is_empty_input *)
  empty "ei_empty_obj" (typ "object");
  empty "ei_props" (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]) ]);
  empty "ei_string" (typ "string");
  empty "ei_any_obj_arr" (obj [ ("anyOf", arr [ typ "object"; typ "array" ]) ]);
  (* string_parameter *)
  sp "sp_basic" true (obj [ ("type", s "object"); ("properties", obj [ ("patchText", typ "string") ]); ("required", arr [ s "patchText" ]) ]);
  sp "sp_notfree" false (obj [ ("type", s "object"); ("properties", obj [ ("patchText", typ "string") ]); ("required", arr [ s "patchText" ]) ]);
  sp "sp_notreq" true (obj [ ("type", s "object"); ("properties", obj [ ("patchText", typ "string") ]) ]);
  sp "sp_nonstr" true (obj [ ("type", s "object"); ("properties", obj [ ("n", typ "number") ]); ("required", arr [ s "n" ]) ]);
  sp "sp_two" true (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string"); ("b", typ "string") ]); ("required", arr [ s "a"; s "b" ]) ]);
  sp "sp_badname" true (obj [ ("type", s "object"); ("properties", obj [ ("my text", typ "string") ]); ("required", arr [ s "my text" ]) ]);
  sp "sp_doc" true (obj [ ("type", s "object"); ("properties", obj [ ("patchText", obj [ ("type", s "string"); ("description", s "the patch") ]) ]); ("required", arr [ s "patchText" ]) ]);
  sp "sp_doc_multi" true (obj [ ("type", s "object"); ("properties", obj [ ("patchText", obj [ ("type", s "string"); ("description", s "one\ntwo") ]) ]); ("required", arr [ s "patchText" ]) ]);
  sp "sp_ref" true (obj [ ("$defs", obj [ ("In", obj [ ("type", s "object"); ("properties", obj [ ("q", typ "string") ]); ("required", arr [ s "q" ]) ]) ]); ("$ref", s "#/$defs/In") ]);
  sp "sp_enum_str" true (obj [ ("type", s "object"); ("properties", obj [ ("mode", obj [ ("type", s "string"); ("enum", arr [ s "a"; s "b" ]) ]) ]); ("required", arr [ s "mode" ]) ]);
  (* signature *)
  sig' "sig_empty" "ns.tool" false (typ "object") None;
  sig' "sig_in_out" "ns.tool" false (obj [ ("type", s "object"); ("properties", obj [ ("a", typ "string") ]); ("required", arr [ s "a" ]) ]) (Some (obj [ ("type", s "object"); ("properties", obj [ ("ok", typ "boolean") ]) ]));
  sig' "sig_freeform" "patch" true (obj [ ("type", s "object"); ("properties", obj [ ("patchText", typ "string") ]); ("required", arr [ s "patchText" ]) ]) (Some (typ "string"));
  sig' "sig_path_weird" "my ns.weird-name.x" false (typ "object") None;
  sig' "sig_path_empty_seg" "a..b" false (typ "object") None;
  sig' "sig_out_arr" "t" false (typ "object") (Some (obj [ ("type", s "array"); ("items", typ "number") ]));
  sig' "sig_in_desc" "t" false (obj [ ("type", s "object"); ("properties", obj [ ("a", obj [ ("type", s "string"); ("description", s "field a") ]) ]) ]) None
