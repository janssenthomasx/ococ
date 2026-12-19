let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let rec canon = function
  | Json.Null -> "null"
  | Json.Bool true -> "true"
  | Json.Bool false -> "false"
  | Json.Number n -> "num:" ^ esc n
  | Json.String s -> "str:" ^ esc s
  | Json.Array items -> "[" ^ String.concat "," (List.map canon items) ^ "]"
  | Json.Object fields ->
      "{" ^ String.concat "," (List.map (fun (k, v) -> esc k ^ "=" ^ canon v) fields) ^ "}"

let print_find label key value =
  Printf.printf "%s %s find=%s\n" label (canon value)
    (match Json.find key value with Some v -> canon v | None -> "-")

let () =
  let dup =
    Json.Object
      [ ("idempotent", Json.Bool false); ("idempotent", Json.Bool true); ("name", Json.String "x") ]
  in
  print_find "J0" "idempotent" dup;
  print_find "J1" "missing" dup;
  print_find "J2" "x" (Json.Bool true);
  print_find "J3" "x" (Json.Array []);
  print_find "J4" "n" (Json.Number "1.50e3")
