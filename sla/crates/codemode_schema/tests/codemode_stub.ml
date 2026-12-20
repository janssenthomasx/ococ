(* Verbatim extract of the Codemode functions that
   lib/codemode_schema.ml uses (identifier_segment,
   tool_expression, trim, json_compact), copied from
   lib/codemode.ml so the oracle does not need the whole
   Codemode dependency cone. *)

let identifier_segment s =
  let ok_first c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_' || c = '$'
  in
  let ok c = ok_first c || (c >= '0' && c <= '9') in
  String.length s > 0 && ok_first s.[0]
  && String.for_all ok s

let tool_expression path =
  "tools"
  ^ String.concat ""
      (List.map
         (fun segment ->
           if identifier_segment segment then "." ^ segment
           else "[\"" ^ String.escaped segment ^ "\"]")
         (String.split_on_char '.' path))

let trim s =
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let n = String.length s in
  let i = ref 0 and j = ref (n - 1) in
  while !i < n && is_space s.[!i] do
    incr i
  done;
  while !j >= !i && is_space s.[!j] do
    decr j
  done;
  if !j < !i then "" else String.sub s !i (!j - !i + 1)

let json_compact value =
  let rec go = function
    | Message.Null -> "null"
    | Message.Bool b -> if b then "true" else "false"
    | Message.Int i -> string_of_int i
    | Message.Float f -> Printf.sprintf "%g" f
    | Message.String s -> "\"" ^ String.escaped s ^ "\""
    | Message.Array items -> "[" ^ String.concat "," (List.map go items) ^ "]"
    | Message.Object fields ->
        "{"
        ^ String.concat ","
            (List.map (fun (k, v) -> "\"" ^ String.escaped k ^ "\":" ^ go v) fields)
        ^ "}"
  in
  go value
