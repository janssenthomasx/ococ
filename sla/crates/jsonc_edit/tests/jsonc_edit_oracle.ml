(* Differential oracle for the jsonc_edit crate. The runner
   compiles the verbatim lib/json.ml and lib/jsonc_edit.ml
   with this file; prints canonical lines identical in format
   to jsonc_edit_harness.sla. *)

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

let value_of_idx = function
  | 0 -> Json.String "v"
  | 1 -> Json.Array [ Json.String "p1"; Json.String "p2" ]
  | 2 -> Json.Array []
  | 3 -> Json.Object [ ("k", Json.Number "1.50") ]
  | 4 -> Json.Object []
  | 5 -> Json.Number "-0.5e2"
  | 6 -> Json.Bool true
  | 7 -> Json.Null
  | 8 -> Json.String "a\"b\\c\nd\te\001f"
  | 9 -> Json.Object [ ("x", Json.Array [ Json.Object [ ("y", Json.Bool false) ] ]) ]
  | 10 -> Json.Object [ ("a\"b", Json.Number "1") ]
  | 11 -> Json.String "\xc3\xa9"
  | 12 -> Json.Array [ Json.Number "1"; Json.Number "2" ]
  | _ -> Json.Object [ ("a", Json.Number "1"); ("b", Json.Array [ Json.String "s" ]) ]

let docs =
  [
    "{}";
    "{ }";
    "{ /* c */ }";
    "{\"a\": 1}";
    "{\n  \"a\": 1\n}";
    "{\n  \"a\": 1,\n}";
    "{\n  \"a\": 1, \"b\": 2\n}";
    "{\"plugins\": [\"x\"]}";
    "{\n  // comment\n  \"plugins\": [\n    \"a\",\n    \"b\"\n  ]\n}";
    "{\"a\": {\"b\": 1}}";
    "{\"a\": 5}";
    "{\"a\": [1,2]}";
    "[]";
    "not json";
    "";
    "{\"a\":1,\"a\":2}";
    "{\"a\" : \"x,y\"}";
    "{\"a\": \"{not}\"}";
    "{'a': 1}";
    "{\"a\": 1 /* tail */}";
    "{\"a\": [{\"b\": [1, {\"c\": 2}]}]}";
    "{\"a\":1} trailing";
    "  {\"a\":1}  ";
    "{\"a\": true, \"b\": null}";
    "{\"a\": 1,}";
    "{\n\"a\": 1,\n\"b\": 2,\n}";
    "{\"a\": \"unterminated}";
    "{\"a\": }";
    "{\"a\" 1}";
    "{a: 1}";
    "{\n  \"a\": {\n    \"b\": 1\n  }\n}";
    "{\"a\":/*x*/1}";
    "{\"a\": \"x\" /* mid */, \"b\": 2}";
  ]

let modify_cases =
  [
    (0, [ "a" ], 0); (1, [ "a" ], 1); (2, [ "a" ], 3); (3, [ "a" ], 0);
    (3, [ "b" ], 5); (4, [ "b" ], 1); (5, [ "b" ], 0); (6, [ "c" ], 6);
    (6, [ "a" ], 7); (7, [ "plugins" ], 1); (8, [ "plugins" ], 1);
    (8, [ "other" ], 2); (9, [ "a"; "b" ], 5); (9, [ "a"; "c" ], 0);
    (9, [ "a" ], 3); (10, [ "a"; "b" ], 0); (11, [ "a"; "b" ], 0);
    (12, [ "a" ], 0); (13, [ "a" ], 0); (14, [ "a" ], 0); (15, [ "a" ], 5);
    (16, [ "a" ], 0); (17, [ "b" ], 0); (18, [ "a" ], 0); (19, [ "b" ], 0);
    (20, [ "a" ], 2); (21, [ "a" ], 0); (22, [ "b" ], 0); (23, [ "b" ], 9);
    (24, [ "b" ], 0); (25, [ "c" ], 0); (26, [ "a" ], 0); (27, [ "a" ], 0);
    (28, [ "a" ], 0); (29, [ "a" ], 0); (30, [ "a"; "b" ], 12);
    (30, [ "a"; "c"; "d" ], 0); (31, [ "a" ], 5); (32, [ "b" ], 0);
    (3, [ "x"; "y"; "z" ], 10); (0, [ "x"; "y" ], 8); (4, [ "a" ], 11);
    (0, [], 0); (9, [ "a"; "b"; "c" ], 0); (7, [ "plugins" ], 13);
  ]

let remove_cases =
  [
    (3, [ "a" ]); (3, [ "b" ]); (4, [ "a" ]); (6, [ "a" ]); (6, [ "b" ]);
    (23, [ "a" ]); (23, [ "b" ]); (25, [ "a" ]); (25, [ "b" ]); (5, [ "a" ]);
    (24, [ "a" ]); (8, [ "plugins" ]); (9, [ "a"; "b" ]); (9, [ "a"; "c" ]);
    (10, [ "a"; "b" ]); (15, [ "a" ]); (19, [ "a" ]); (32, [ "a" ]);
    (32, [ "b" ]); (0, [ "a" ]); (12, [ "a" ]); (13, [ "a" ]);
    (30, [ "a"; "b" ]); (20, [ "a" ]); (3, []); (16, [ "a" ]); (21, [ "a" ]);
  ]

let path_str path = String.concat "/" path

let () =
  List.iter
    (fun (doc_idx, path, vidx) ->
      let doc = List.nth docs doc_idx in
      match Jsonc_edit.modify doc path (value_of_idx vidx) with
      | None -> Printf.printf "M %d %s %d -> none\n" doc_idx (path_str path) vidx
      | Some r ->
          Printf.printf "M %d %s %d -> %s\n" doc_idx (path_str path) vidx (esc r))
    modify_cases;
  List.iter
    (fun (doc_idx, path) ->
      let doc = List.nth docs doc_idx in
      match Jsonc_edit.remove doc path with
      | None -> Printf.printf "R %d %s -> none\n" doc_idx (path_str path)
      | Some r -> Printf.printf "R %d %s -> %s\n" doc_idx (path_str path) (esc r))
    remove_cases;
  for depth = 1 to 3 do
    for vidx = 0 to 13 do
      Printf.printf "FMT %d %d -> %s\n" depth vidx
        (esc (Jsonc_edit.format_value depth (value_of_idx vidx)))
    done
  done;
  let scan_string_cases =
    [ ("  /*x*/ {", 0); ("//c\nx", 0); ("/* unclosed", 0);
      ("\"a\\\"b\" rest", 0); ("\"abc", 0); ("x\"a\"", 0) ]
  in
  List.iteri
    (fun i (text, at) ->
      match Jsonc_edit.scan_string text at with
      | None -> Printf.printf "SS %d -> none\n" i
      | Some (v, next) -> Printf.printf "SS %d -> %s@%d\n" i (esc v) next)
    scan_string_cases;
  let skip_cases =
    [ ("  /*x*/ {", 0); ("//c\nx", 0); ("/* unclosed", 0); (" /*a*/ /*b*/ x", 0) ]
  in
  List.iteri
    (fun i (text, at) ->
      Printf.printf "SK %d -> %d\n" i (Jsonc_edit.skip_ws_comments text at))
    skip_cases;
  let scan_value_cases =
    [
      "[1, {\"a\": [2]}] tail"; "{\"a\":1} x"; "123, "; "true}"; "\"s\" ";
      "[1,2"; "  [1]  "; "{\"a\": [1, 2}"; "-1.5e3]"; "null,";
    ]
  in
  List.iteri
    (fun i text -> Printf.printf "SV %d -> %d\n" i (Jsonc_edit.scan_value text 0))
    scan_value_cases;
  let span_cases = [ (3, "a"); (15, "a"); (9, "a"); (12, "a"); (26, "a"); (3, "zz") ] in
  List.iter
    (fun (doc_idx, key) ->
      match Jsonc_edit.find_property_span (List.nth docs doc_idx) 0 key with
      | None -> Printf.printf "SP %d %s -> none\n" doc_idx key
      | Some None -> Printf.printf "SP %d %s -> absent\n" doc_idx key
      | Some (Some (ks, vs, ve)) ->
          Printf.printf "SP %d %s -> %d,%d,%d\n" doc_idx key ks vs ve)
    span_cases
