(* Differential oracle for the json crate: prints the canonical
   lines from the OCaml original (lib/json.ml Json.t, find,
   as_string). *)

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
  [
    Json.Null;
    Json.Bool true;
    Json.Bool false;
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
