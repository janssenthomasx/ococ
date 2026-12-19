(* Oracle for model_preference: lib/model_preference.ml.
   with_variant/toggle cases drive the real save_variant /
   toggle_favorite through temp files under FIXDIR. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let rec dump = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "num<" ^ esc raw ^ ">"
  | Json.String s -> "str<" ^ esc s ^ ">"
  | Json.Array items -> "arr[" ^ String.concat "," (List.map dump items) ^ "]"
  | Json.Object fields ->
      "obj{"
      ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ dump v) fields)
      ^ "}"

let models_canon models =
  "["
  ^ String.concat ";"
      (List.map
         (fun (m : Model_preference.model) ->
           "(" ^ esc m.Model_preference.provider_id ^ ","
           ^ esc m.Model_preference.model_id ^ ")")
         models)
  ^ "]"

let variant_canon variant =
  "["
  ^ String.concat ";"
      (List.map (fun (k, v) -> "(" ^ esc k ^ "," ^ esc v ^ ")") variant)
  ^ "]"

let pref_canon (p : Model_preference.t) =
  "recent:" ^ models_canon p.Model_preference.recent ^ ",favorite:"
  ^ models_canon p.Model_preference.favorite ^ ",variant:"
  ^ variant_canon p.Model_preference.variant

let opt_esc = function Some s -> esc s | None -> "-"
let fixdir = Sys.getenv "FIXDIR"

let model_obj p m =
  Json.Object [ ("providerID", Json.String p); ("modelID", Json.String m) ]

let full_json =
  Json.Object
    [
      ("recent", Json.Array [ model_obj "p1" "m1"; model_obj "p2" "m2" ]);
      ("favorite", Json.Array [ model_obj "p3" "m3" ]);
      ( "variant",
        Json.Object [ ("p1/m1", Json.String "fast"); ("p2/m2", Json.String "default") ] );
    ]

let messy_json =
  Json.Object
    [
      ( "recent",
        Json.Array
          [
            Json.Object [ ("providerID", Json.String "p1") ];
            model_obj "" "m1";
            Json.Object
              [ ("providerID", Json.Number "3"); ("modelID", Json.String "m") ];
            Json.String "notanobject";
            model_obj "p9" "m9";
          ] );
      ("favorite", Json.Object []);
      ( "variant",
        Json.Object
          [
            ("", Json.String "x");
            ("k", Json.String "");
            ("k2", Json.Number "3");
            ("k3", Json.String "v");
            ("k3", Json.String "v2");
          ] );
    ]

let decode_case json tag =
  Printf.printf "decode[%s]=%s\n" tag (pref_canon (Model_preference.decode json))

let pm p m : Model_preference.model = { provider_id = p; model_id = m }

let resolve_case pref model tag =
  Printf.printf "resolve_variant[%s]=%s\n" tag
    (opt_esc (Model_preference.resolve_variant pref model))

let recent_case model recent tag =
  Printf.printf "recent_models[%s]=%s\n" tag
    (models_canon (Model_preference.recent_models model recent))

let favorite_case model favorite enabled tag =
  Printf.printf "favorite_models[%s]=%s\n" tag
    (models_canon (Model_preference.favorite_models model favorite enabled))

let base_pref : Model_preference.t =
  {
    recent = [];
    favorite = [ pm "p1" "m1"; pm "p2" "m2" ];
    variant = [ ("a/b", "x"); ("c/d", "y") ];
  }

let with_variant_case model value tag =
  let path = Filename.concat fixdir ("pref-" ^ tag ^ ".json") in
  Model_preference.save ~path base_pref;
  Model_preference.save_variant ~path model value;
  Printf.printf "with_variant[%s]=%s\n" tag
    (pref_canon (Model_preference.load ~path ()))

let toggle_case model tag =
  let path = Filename.concat fixdir ("toggle-" ^ tag ^ ".json") in
  Model_preference.save ~path base_pref;
  let enabled = Model_preference.toggle_favorite ~path model in
  Printf.printf "toggle[%s]=enabled:%s,%s\n" tag
    (if enabled then "true" else "false")
    (pref_canon (Model_preference.load ~path ()))

let many_recent =
  List.map
    (fun p -> pm p "m")
    [ "p1"; "p2"; "p3"; "p4"; "p5"; "p6"; "p7"; "p8"; "p9"; "p10"; "p11"; "p12" ]

let () =
  decode_case full_json "full";
  decode_case messy_json "messy";
  decode_case (Json.Array []) "array";
  decode_case Json.Null "null";
  decode_case (Json.Object []) "empty-obj";
  Printf.printf "encode_full=%s\n"
    (dump (Model_preference.encode (Model_preference.decode full_json)));
  Printf.printf "encode_empty=%s\n"
    (dump (Model_preference.encode Model_preference.empty));
  let pref = Model_preference.decode full_json in
  resolve_case pref (pm "p1" "m1") "fast";
  resolve_case pref (pm "p2" "m2") "default";
  resolve_case pref (pm "p9" "m9") "missing";
  recent_case (pm "p0" "m0")
    [ pm "p1" "m1"; pm "p0" "m0"; pm "p1" "m1"; pm "p2" "m2" ]
    "dedup";
  recent_case (pm "p0" "m0") many_recent "cap10";
  recent_case (pm "p5" "m") many_recent "cap10-existing";
  favorite_case (pm "p3" "m3") base_pref.favorite true "add";
  favorite_case (pm "p1" "m1") base_pref.favorite false "remove";
  favorite_case (pm "p1" "m1") base_pref.favorite true "re-add-front";
  favorite_case (pm "p9" "m9") base_pref.favorite false "remove-missing";
  with_variant_case (pm "a" "b") (Some "z") "replace";
  with_variant_case (pm "a" "b") None "none-to-default";
  with_variant_case (pm "a" "b") (Some "default") "default-stays";
  with_variant_case (pm "e" "f") (Some "w") "new-front";
  toggle_case (pm "p1" "m1") "off";
  toggle_case (pm "p9" "m9") "on";
  Printf.printf "normalize_default=%s\n"
    (opt_esc (Model_preference.normalize_variant (Some "default")));
  Printf.printf "normalize_x=%s\n"
    (opt_esc (Model_preference.normalize_variant (Some "x")));
  Printf.printf "normalize_none=%s\n"
    (opt_esc (Model_preference.normalize_variant None));
  Printf.printf "key=%s\n" (esc (Model_preference.key (pm "prov" "mod")));
  Printf.printf "file_path_state=%s\n" (esc (Filename.concat "/state" "model.json"));
  Printf.printf "file_path_empty=%s\n" (esc (Filename.concat "" "model.json"));
  Printf.printf "file_path_slash=%s\n" (esc (Filename.concat "/state/" "model.json"))
