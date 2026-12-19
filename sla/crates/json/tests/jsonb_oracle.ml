(* Differential oracle for the json stub crate: canonical lines
   from the OCaml original (lib/json.ml find + accessors). *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let rec canon = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "num(" ^ esc raw ^ ")"
  | Json.String s -> "str(" ^ esc s ^ ")"
  | Json.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ";"
          (List.map (fun (k, v) -> esc k ^ "=" ^ canon v) fields)
      ^ "}"

let opt_canon = function Some v -> canon v | None -> "none"

let vals =
  [
    Json.Null;
    Json.Bool true;
    Json.Bool false;
    Json.Number "42";
    Json.Number "-1.5e3";
    Json.String "hello";
    Json.String "";
    Json.Array [];
    Json.Object [];
  ]

let obj_dup =
  Json.Object
    [ ("a", Json.Number "1"); ("b", Json.String "x"); ("a", Json.Number "2") ]

let obj_nested =
  Json.Object
    [
      ( "opts",
        Json.Object
          [ ("textVerbosity", Json.Null); ("n", Json.Number "7") ] );
      ("list", Json.Array [ Json.Bool true; Json.String "y" ]);
    ]

let () =
  List.iteri
    (fun k j ->
      Printf.printf "V%d canon=%s as_string=%s as_bool=%s as_array=%s as_object=%s\n"
        k (canon j)
        (match Json.as_string j with Some s -> esc s | None -> "none")
        (match Json.as_bool j with
         | Some b -> if b then "true" else "false"
         | None -> "none")
        (match Json.as_array j with
         | Some items -> canon (Json.Array items)
         | None -> "none")
        (match Json.as_object j with
         | Some fields -> canon (Json.Object fields)
         | None -> "none"))
    vals;
  let run_find label key j =
    Printf.printf "F %s key=%s -> %s\n" label (esc key)
      (opt_canon (Json.find key j))
  in
  run_find "dup" "a" obj_dup;
  run_find "dup" "b" obj_dup;
  run_find "dup" "c" obj_dup;
  run_find "dup" "" obj_dup;
  run_find "nested" "opts" obj_nested;
  run_find "nested" "list" obj_nested;
  run_find "nested" "textVerbosity" obj_nested;
  run_find "arr" "a" (Json.Array [ Json.Number "1"; Json.Null ]);
  run_find "null" "a" Json.Null;
  run_find "text" "a" (Json.String "a");
  run_find "empty-obj" "a" (Json.Object [])
