(* Differential oracle for the tool_wire crate. The runner
   compiles the Message json type stub, the verbatim
   lib/tool_wire.ml and this file; prints the current year
   (the year embedded in the websearch description) followed
   by one canonical line per override. *)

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
  let year = (Unix.localtime (Unix.time ())).Unix.tm_year + 1900 in
  Printf.printf "YEAR %d\n" year;
  List.iteri
    (fun i (name, desc, schema) ->
      Printf.printf "T%d %s|%s|%s\n" i (esc name) (esc desc)
        (json_canon schema))
    Tool_wire.overrides
