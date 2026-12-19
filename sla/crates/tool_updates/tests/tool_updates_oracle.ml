(* Differential oracle for tool_updates: canonical printing of
   entries/definitions for the same case table as the harness. *)

open Tool_updates

let esc s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if code >= 32 && code <= 126 && c <> '\\' then Buffer.add_char b c
      else if c = '\\' then Buffer.add_string b "\\\\"
      else Buffer.add_string b (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents b

let rec canon_json = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number n -> "num:" ^ n
  | Json.String s -> "str:\"" ^ esc s ^ "\""
  | Json.Array items -> "[" ^ String.concat "," (List.map canon_json items) ^ "]"
  | Json.Object fields ->
      "{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ ":" ^ canon_json v) fields)
      ^ "}"

let canon_def (d : definition) =
  Printf.sprintf "def(%s|%s|%s|%s)" (esc d.name) (esc d.description)
    (canon_json d.input_schema)
    (match d.output_schema with None -> "-" | Some j -> canon_json j)

let rec canon_entry = function
  | Definition d -> canon_def d
  | Namespace { name; tools } ->
      "ns(" ^ esc name ^ ",[" ^ String.concat "," (List.map canon_entry tools) ^ "])"

let canon_entries es = "[" ^ String.concat "," (List.map canon_entry es) ^ "]"
let canon_defs ds = "[" ^ String.concat "," (List.map canon_def ds) ^ "]"
let canon_names ns = "[" ^ String.concat "," (List.map esc ns) ^ "]"

let schema n = Json.Object [ ("type", Json.String "object"); ("n", Json.Number n) ]

let d name desc = define name desc (schema "1")
let d2 name desc = define ~output_schema:(schema "2") name desc (schema "3")

let () =
  let base =
    [
      d "read" "Read a file";
      d "write" "Write a file";
      namespace "fs" [ d "list" "List dir"; d "stat" "Stat path" ];
      d "bash" "Run shell";
    ]
  in
  let nested =
    [
      namespace "a"
        [ namespace "b" [ d "x" "X tool"; d "y" "Y tool" ]; d "z" "Z tool" ];
      d "a_b_x" "Shadow";
      d "top" "Top";
    ]
  in
  let dupes =
    [ d "same" "First"; namespace "n" [ d "same" "Nested" ]; d "same" "Last" ]
  in
  let empty_ns = [ namespace "empty" []; d "solo" "Solo" ] in
  let cases = [ ("base", base); ("nested", nested); ("dupes", dupes); ("empty_ns", empty_ns); ("none", []) ] in
  List.iter
    (fun (label, tools) ->
      Printf.printf "entries %s %s\n" label (canon_entries tools);
      Printf.printf "flatten %s %s\n" label (canon_defs (flatten_tools tools));
      Printf.printf "names %s %s\n" label (canon_names (tool_names tools)))
    cases;
  let fold_cases =
    [
      ("replace", base, [ d2 "write" "Write v2" ], []);
      ("append", base, [ d "grep" "Search" ], []);
      ("remove", base, [], [ "write"; "fs" ]);
      ("remove-readd", base, [ d "write" "Write again" ], [ "write" ]);
      ("later-wins", base, [ d "grep" "G1"; d "grep" "G2"; d "read" "Read v2" ], []);
      ("ns-replace", base, [ namespace "fs" [ d "list" "List v2" ] ], []);
      ("remove-all", base, [], [ "read"; "write"; "fs"; "bash" ]);
      ("from-empty", [], [ d "a" "A"; namespace "n" [ d "b" "B" ] ], [ "zz" ]);
    ]
  in
  List.iter
    (fun (label, tools, add, remove) ->
      let folded = fold_tools tools add remove in
      Printf.printf "fold %s %s\n" label (canon_entries folded);
      Printf.printf "foldflat %s %s\n" label (canon_defs (flatten_tools folded)))
    fold_cases;
  let withdrawn_cases =
    [
      ("drop-ns", base, [ d "read" "R"; d "bash" "B" ]);
      ("ns-shrink", base, [ namespace "fs" [ d "list" "L" ] ]);
      ("same", base, base);
      ("grow", base, base @ [ d "new" "N" ]);
      ("nested-drop", nested, [ d "top" "T" ]);
    ]
  in
  List.iter
    (fun (label, before, after) ->
      Printf.printf "withdrawn %s %s\n" label
        (canon_names (withdrawn_tools before after)))
    withdrawn_cases
