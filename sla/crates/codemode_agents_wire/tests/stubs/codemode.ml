(* Mirror stub: Codemode.trim / json_compact (copied semantics). *)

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
