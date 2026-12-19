(* Differential oracle for the json crate (find/as_* face of
   lib/json.ml). *)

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
