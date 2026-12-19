<<<<<<< HEAD
<<<<<<< HEAD
(* Differential oracle for the json crate: prints the canonical
   lines from the OCaml original (lib/json.ml Json.t, find,
   as_string). *)
=======
(* Differential oracle for the json stub crate: canonical lines
   from the OCaml original (lib/json.ml find + accessors). *)
>>>>>>> f3f18a6 (sla: port Json value type + find/accessors stub (batch B))
=======
(* Differential oracle for the json crate (find/as_* face of
   lib/json.ml). *)
>>>>>>> 937cd96 (sla: port Json find/as_* face (json.ml) with differential harness; GAPS G10-G11)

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

<<<<<<< HEAD
<<<<<<< HEAD
let value_canon = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "bool:1" else "bool:0"
  | Json.Number s -> "num:" ^ esc s
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> Printf.sprintf "arr:%d" (List.length items)
  | Json.Object fields -> Printf.sprintf "obj:%d" (List.length fields)

let opt_value_canon = function Some v -> value_canon v | None -> "-"
let opt_str_canon = function Some s -> esc s | None -> "-"

let values =
=======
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
>>>>>>> f3f18a6 (sla: port Json value type + find/accessors stub (batch B))
  [
    Json.Null;
    Json.Bool true;
    Json.Bool false;
<<<<<<< HEAD
    Json.Number "0";
    Json.Number "-1.5e3";
    Json.Number "";
    Json.String "";
    Json.String "abc";
    Json.String "a\000b";
    Json.String "\xc3\xa9";
    Json.Array [];
    Json.Array [ Json.String "x" ];
    Json.Object [];
    Json.Object [ ("a", Json.String "one"); ("b", Json.Number "2") ];
    Json.Object [ ("a", Json.Number "9"); ("a", Json.String "two") ];
    Json.Object [ ("a", Json.String "one"); ("a", Json.String "two") ];
    Json.Object
      [
        ("", Json.String "empty-key");
        ("A", Json.String "upper");
        ("a ", Json.String "space");
      ];
    Json.Object [ ("o", Json.Object [ ("a", Json.String "inner") ]) ];
  ]

let keys = [ "a"; ""; "A"; "a "; "o"; "missing" ]

let () =
  List.iteri
    (fun i v ->
      Printf.printf "V%d %s as=%s" i (value_canon v)
        (opt_str_canon (Json.as_string v));
      List.iteri
        (fun k key ->
          Printf.printf " f%d=%s" k (opt_value_canon (Json.find key v)))
        keys;
      Printf.printf "\n")
    values
=======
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
>>>>>>> f3f18a6 (sla: port Json value type + find/accessors stub (batch B))
=======
let rec canon = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number raw -> "num:" ^ esc raw
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ canon v) fields)
      ^ "}"

let opt_canon = function Some v -> canon v | None -> "-"

let sample_obj =
  Json.Object
    [
      ("a", Json.Number "1");
      ("b", Json.String "x");
      ("a", Json.Number "2");
      ("c", Json.Bool true);
    ]

let find_line tag key v =
  Printf.printf "%s find %s -> %s\n" tag (esc key) (opt_canon (Json.find key v))

let int_line tag raw =
  Printf.printf "%s as_int %s -> %s\n" tag (esc raw)
    (match Json.as_int (Json.Number raw) with
     | Some i -> string_of_int i
     | None -> "-")

let () =
  find_line "F0" "a" sample_obj;
  find_line "F1" "b" sample_obj;
  find_line "F2" "c" sample_obj;
  find_line "F3" "missing" sample_obj;
  find_line "F4" "a" (Json.String "x");
  find_line "F5" "" sample_obj;
  Printf.printf "G0 as_string -> %s\n"
    (match Json.as_string (Json.String "hi") with Some s -> esc s | None -> "-");
  Printf.printf "G1 as_string -> %s\n"
    (match Json.as_string (Json.Number "1") with Some s -> esc s | None -> "-");
  Printf.printf "G2 as_bool -> %s\n"
    (match Json.as_bool (Json.Bool false) with
     | Some b -> if b then "true" else "false"
     | None -> "-");
  Printf.printf "G3 as_array len -> %s\n"
    (match Json.as_array (Json.Array [ Json.Null; Json.Number "3.5" ]) with
     | Some items -> string_of_int (List.length items)
     | None -> "-");
  Printf.printf "G4 as_object len -> %s\n"
    (match Json.as_object sample_obj with
     | Some fields -> string_of_int (List.length fields)
     | None -> "-");
  List.iteri
    (fun i raw -> int_line (Printf.sprintf "I%02d" i) raw)
    [
      "0"; "-0"; "42"; "-17"; "3.0"; "3.5"; "1e3"; "1E+3"; "2.5e-1";
      "9007199254740991"; "9007199254740992"; "9007199254740993";
      "-9007199254740992"; "1e20"; "0.1"; "123456789012345678"; "abc"; "";
      "1."; ".5"; "-.5"; "1e"; "007"; "5e-324"; "1e999"; "-"; "4.0e2";
      "9007199254740991.0"; "0.30000000000000004";
    ]
>>>>>>> 937cd96 (sla: port Json find/as_* face (json.ml) with differential harness; GAPS G10-G11)
