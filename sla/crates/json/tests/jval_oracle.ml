(* Oracle for the json crate: lib/json.ml Json.find/as_string. *)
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
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ dump v) fields)
      ^ "}"

let opt_dump = function Some j -> dump j | None -> "-"
let opt_esc = function Some s -> esc s | None -> "-"

let find_case j key =
  Printf.printf "find(%s)=%s\n" (esc key) (opt_dump (Json.find key j))

let as_string_case j =
  Printf.printf "as_string=%s\n" (opt_esc (Json.as_string j))

let is_object_case j =
  Printf.printf "is_object=%s\n"
    (match j with Json.Object _ -> "true" | _ -> "false")

let sample_obj =
  Json.Object
    [
      ("a", Json.Number "1.50");
      ("b", Json.String "x");
      ("a", Json.Bool true);
      ("c", Json.Null);
    ]

let sample_nested =
  Json.Object
    [
      ( "arr",
        Json.Array
          [
            Json.Object [ ("k", Json.String "v") ];
            Json.Number "-0.25e2";
            Json.Bool false;
          ] );
      ("empty_obj", Json.Object []);
    ]

let () =
  Printf.printf "dump=%s\n" (dump sample_obj);
  find_case sample_obj "a";
  find_case sample_obj "b";
  find_case sample_obj "c";
  find_case sample_obj "missing";
  find_case sample_obj "";
  Printf.printf "dump=%s\n" (dump sample_nested);
  find_case sample_nested "arr";
  find_case sample_nested "empty_obj";
  find_case Json.Null "a";
  find_case (Json.String "s") "a";
  find_case (Json.Number "3") "a";
  as_string_case (Json.String "hello");
  as_string_case (Json.String "");
  as_string_case (Json.Number "3");
  as_string_case (Json.Bool true);
  as_string_case Json.Null;
  as_string_case sample_obj;
  is_object_case sample_obj;
  is_object_case Json.Null;
  is_object_case (Json.String "s");
  is_object_case (Json.Object [])
