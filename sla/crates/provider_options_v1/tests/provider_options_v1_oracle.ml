(* Oracle for provider_options_v1: lib/provider_options_v1.ml
   over lib/json.ml Json.t. *)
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
  | Json.Object fields -> fields_canon fields

and fields_canon fields =
  "obj{"
  ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ dump v) fields)
  ^ "}"

let opt_fields_canon = function
  | Some fields -> fields_canon fields
  | None -> "-"

let opt_headers_canon = function
  | Some pairs ->
      "[" ^ String.concat ";" (List.map (fun (k, v) -> esc k ^ "=" ^ esc v) pairs) ^ "]"
  | None -> "-"

let provider_case options tag =
  let r = Provider_options_v1.provider options in
  Printf.printf "provider[%s]=settings:%s,headers:%s,body:%s\n" tag
    (fields_canon r.Provider_options_v1.settings)
    (opt_headers_canon r.Provider_options_v1.headers)
    (opt_fields_canon r.Provider_options_v1.body)

let compatible_case options tag =
  let r = Provider_options_v1.compatible_model options in
  Printf.printf "compatible[%s]=settings:%s,body:%s\n" tag
    (fields_canon r.Provider_options_v1.compatible_settings)
    (opt_fields_canon r.Provider_options_v1.compatible_body)

let is_record_case options tag =
  Printf.printf "is_record[%s]=%s\n" tag
    (if Provider_options_v1.is_record options then "true" else "false")

let full_options =
  Json.Object
    [
      ("apiKey", Json.String "k");
      ( "headers",
        Json.Object
          [
            ("Authorization", Json.String "Bearer x");
            ("X-Num", Json.Number "3");
            ("X-Bool", Json.Bool true);
          ] );
      ( "body",
        Json.Object
          [
            ("temp", Json.Number "0.7");
            ("nested", Json.Object [ ("a", Json.Number "1") ]);
          ] );
      ("baseURL", Json.String "u");
    ]

let dup_headers_options =
  Json.Object
    [
      ("headers", Json.Object [ ("a", Json.String "1") ]);
      ("headers", Json.Object [ ("b", Json.String "2") ]);
      ("x", Json.Number "1");
    ]

let dup_body_options =
  Json.Object
    [
      ("body", Json.Object [ ("a", Json.Number "1") ]);
      ("body", Json.Object [ ("b", Json.Number "2") ]);
    ]

let mixed_compatible =
  Json.Object
    [
      ("apiKey", Json.String "k");
      ("custom1", Json.Number "1");
      ("timeout", Json.Number "30");
      ("custom2", Json.String "z");
      ("headers", Json.Object []);
    ]

let () =
  provider_case full_options "full";
  provider_case (Json.Object [ ("headers", Json.String "nope") ]) "headers-string";
  provider_case (Json.Object [ ("apiKey", Json.String "k") ]) "no-headers";
  provider_case (Json.Object [ ("body", Json.Array []) ]) "body-array";
  provider_case dup_headers_options "dup-headers";
  provider_case dup_body_options "dup-body";
  provider_case (Json.Object [ ("headers", Json.Object []) ]) "headers-empty-obj";
  provider_case (Json.Object []) "empty-obj";
  provider_case (Json.Array []) "array";
  provider_case (Json.String "s") "string";
  provider_case Json.Null "null";
  provider_case (Json.Number "3") "number";
  is_record_case full_options "obj";
  is_record_case (Json.Array []) "arr";
  is_record_case (Json.String "s") "str";
  Printf.printf "model_identity=%s\n" (dump (Provider_options_v1.model full_options));
  compatible_case mixed_compatible "mixed";
  compatible_case (Json.Object [ ("apiKey", Json.String "k") ]) "all-compatible";
  compatible_case (Json.Object [ ("custom", Json.Number "1") ]) "none-compatible";
  compatible_case (Json.Object []) "empty";
  compatible_case (Json.String "s") "non-object";
  compatible_case full_options "full"
