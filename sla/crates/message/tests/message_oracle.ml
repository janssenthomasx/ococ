(* Differential oracle for the message crate (Message.json
   values). The runner extracts the json type verbatim from
   lib/message.ml into a Message module. *)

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

(* NaN sign/payload is unobservable in SLA (GAPS.md G6): both
   sides canonicalize NaN to 0x7ff8000000000000. Every non-NaN
   value is compared by exact bits. *)
let hexbits f =
  if f <> f then "7ff8000000000000"
  else Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let rec json_canon (j : Message.json) =
  match j with
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int v -> string_of_int v
  | Message.Float f -> "F" ^ hexbits f
  | Message.String s -> "S" ^ esc s
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_canon items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ json_canon v) fields)
      ^ "}"

let () =
  let vals : Message.json list =
    [
      Message.Null;
      Message.Bool true;
      Message.Bool false;
      Message.Int 0;
      Message.Int (-1);
      Message.Int max_int;
      Message.Int min_int;
      Message.Float 2.25;
      Message.Float (-0.0);
      Message.Float infinity;
      Message.Float (0.0 /. 0.0);
      Message.String "";
      Message.String "a\"b\\c";
      Message.String "\xc3\xa9";
      Message.String "a\000b";
      Message.Array [];
      Message.Array
        [ Message.Int 1; Message.String "x"; Message.Array [ Message.Bool true ] ];
      Message.Object [];
      Message.Object
        [ ("b", Message.Int 2); ("a", Message.Int 1); ("c", Message.Null) ];
      Message.Object
        [
          ( "nested",
            Message.Object [ ("x", Message.Array [ Message.Float 0.5 ]) ] );
        ];
      Message.String "a\nb\tc";
    ]
  in
  List.iteri (fun i v -> Printf.printf "V%d %s\n" i (json_canon v)) vals;
  List.iteri
    (fun k f -> Printf.printf "W%d bits=%s\n" k (hexbits f))
    [ 2.25; -61.0; 0.1 ]
