(* Differential oracle for the ai_freeform crate: drives the
   real lib/ai_freeform.ml (with lib/json.ml and the
   Ai_tool_stream face over the verbatim Ai_core
   partial-JSON extract) through the same cases as
   ai_freeform_harness.sla, one observation per line. *)

open Ai_freeform

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code < 127 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let pj j = esc (Json.to_string j)

let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)

let p s = Json.parse_exn s

let foj_line i json =
  match format_of_json json with
  | None -> Printf.printf "foj %d => none\n" i
  | Some f ->
      Printf.printf "foj %d => %s field=%s text=%s\n" i (format_type f)
        (match format_field f with Some s -> esc s | None -> "-")
        (match f with
        | Text _ -> "-"
        | Lark { grammar; _ } -> esc grammar
        | Regex { pattern; _ } -> esc pattern)

let foj_cases =
  [
    p "{\"type\":\"text\"}";
    p "{\"type\":\"text\",\"field\":\"cmd\"}";
    p "{\"type\":\"lark\",\"grammar\":\"start: x\"}";
    p "{\"type\":\"lark\"}";
    p "{\"type\":\"lark\",\"grammar\":5}";
    p "{\"type\":\"regex\",\"pattern\":\"a/b\",\"field\":\"f\"}";
    p "{\"type\":\"regex\"}";
    p "{\"type\":\"bogus\"}";
    p "{\"field\":\"x\"}";
    p "{}";
    p "{\"type\":\"text\",\"field\":7}";
    p "{\"type\":3}";
    p "\"text\"";
    p "42";
    p "null";
    p "[1]";
    p "{\"type\":\"lark\",\"grammar\":\"\",\"field\":\"\"}";
    p "{\"type\":\"regex\",\"pattern\":\"\"}";
    p "{\"type\":\"text\",\"type\":\"lark\",\"grammar\":\"g\"}";
    p "{\"type\":\"text\",\"field\":\"a\",\"field\":\"b\"}";
    p "{\"type\":\"lark\",\"grammar\":\"g\",\"field\":\"cmd\",\"extra\":[1]}";
    p "{\"type\":\"TEXT\"}";
    p "{\"type\":\"lark\",\"grammar\":\"g\",\"field\":5}";
    p "{\"type\":\"regex\",\"pattern\":\"p\",\"field\":null}";
  ]

let ff_schemas =
  [
    p "{\"type\":\"object\",\"properties\":{\"cmd\":{\"type\":\"string\"}},\"required\":[\"cmd\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"timeout\":{\"type\":\"integer\"}},\"required\":[\"cmd\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\"}}}";
    p "{\"properties\":{\"cmd\":{\"type\":\"integer\"}},\"required\":[\"cmd\"]}";
    p "{\"properties\":{\"cmd\":\"string\"},\"required\":[\"cmd\"]}";
    p "{}";
    p "{\"properties\":[]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\"}},\"required\":[\"other\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\"}},\"required\":[\"cmd\",5,\"cmd\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":[\"string\"]}},\"required\":[\"cmd\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\",\"type\":\"integer\"}},\"required\":[\"cmd\"]}";
    p "{\"properties\":{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"string\"}},\"required\":[\"a\",\"b\"]}";
    p "{\"properties\":{\"cmd\":{\"type\":\"string\"}},\"required\":\"cmd\"}";
    p "{\"properties\":{\"cmd\":{}},\"required\":[\"cmd\"]}";
  ]

let ff_freeforms =
  [
    None;
    Some (Text None);
    Some (Text (Some "cmd"));
    Some (Text (Some "missing"));
    Some (Lark { grammar = "g"; field = Some "b" });
    Some (Regex { pattern = "p"; field = None });
    Some (Text (Some "a"));
  ]

let num_schema key raw =
  Json.Object [ ("type", Json.String "integer"); (key, Json.Number raw) ]

let num_schema_typed ty key raw =
  Json.Object [ ("type", Json.String ty); (key, Json.Number raw) ]

let sn_schemas =
  [
    p "{}";
    p "{\"type\":\"boolean\"}";
    p "{\"type\":\"number\"}";
    p "{\"type\":\"string\"}";
    p "{\"type\":\"integer\"}";
    p "{\"type\":\"integer\",\"minimum\":0}";
    p "{\"type\":\"integer\",\"minimum\":1}";
    p "{\"type\":\"integer\",\"minimum\":2}";
    p "{\"type\":\"integer\",\"minimum\":0.5}";
    p "{\"type\":\"integer\",\"minimum\":-3}";
    p "{\"type\":\"integer\",\"minimum\":0.9999999999999999}";
    p "{\"type\":\"integer\",\"exclusiveMinimum\":0}";
    p "{\"type\":\"integer\",\"exclusiveMinimum\":-1}";
    p "{\"type\":\"integer\",\"exclusiveMinimum\":0.5}";
    p "{\"type\":\"integer\",\"minimum\":5,\"exclusiveMinimum\":3}";
    p "{\"type\":\"integer\",\"minimum\":3,\"exclusiveMinimum\":5}";
    p "{\"type\":\"integer\",\"minimum\":\"5\"}";
    p "{\"type\":\"integer\",\"minimum\":true}";
    p "{\"type\":\"integer\",\"minimum\":null}";
    num_schema "minimum" "nan";
    num_schema "exclusiveMinimum" "nan";
    num_schema "minimum" "inf";
    num_schema "minimum" "1e999";
    num_schema "minimum" "1_0";
    num_schema "minimum" "0x1p4";
    num_schema "minimum" " 2.5";
    num_schema "minimum" "2.5 ";
    num_schema "minimum" "";
    num_schema "minimum" "abc";
    num_schema "minimum" "-0";
    num_schema "minimum" "9007199254740993";
    num_schema "minimum" "4611686018427387904";
    num_schema "minimum" "4611686018427388928";
    num_schema "minimum" "1e20";
    num_schema "minimum" "0.1";
    num_schema "minimum" "2.5";
    num_schema "minimum" "123456789.123";
    num_schema "minimum" "5e-324";
    num_schema "minimum" "1e-5";
    num_schema "minimum" "999999.5";
    num_schema "minimum" "1000000";
    num_schema "minimum" "0.000012345678";
    num_schema "minimum" "-5";
    num_schema "minimum" "100000.5";
    num_schema "minimum" "123.456";
    num_schema "minimum" "9999999";
    num_schema "minimum" "0.30000000000000004";
    num_schema_typed "number" "minimum" "2.5";
    num_schema_typed "string" "minimum" "2.5";
    num_schema_typed "boolean" "minimum" "2.5";
    p "{\"enum\":[]}";
    p "{\"enum\":[\"a\",\"b\"]}";
    p "{\"enum\":[1,\"x\",true,null,{\"k\":1},[1,2]]}";
    p "{\"enum\":\"nope\",\"type\":\"boolean\"}";
    p "{\"enum\":5}";
    p "{\"enum\":[\"a\\\"b\",\"c\\\\d\",\"e\\nf\",\"\\u00e9\"]}";
    p "{\"type\":\"object\"}";
    p "{\"type\":\"array\"}";
    p "{\"type\":\"null\"}";
    p "{\"type\":5}";
    p "{\"type\":[\"string\"]}";
    p "{\"enum\":[null]}";
    p "{\"enum\":[[]]}";
    p "{\"type\":\"integer\",\"minimum\":1.5}";
    p "{\"type\":\"integer\",\"exclusiveMinimum\":-0.5}";
    p "{\"type\":\"integer\",\"minimum\":-0.5}";
    p "{\"enum\":[\"a\"],\"type\":\"integer\",\"minimum\":5}";
    p "{\"type\":\"integer\",\"minimum\":-9223372036854775808}";
    p "{\"type\":\"integer\",\"minimum\":9223372036854775807}";
    p "{\"enum\":5,\"type\":\"integer\",\"minimum\":0}";
    p "{\"enum\":[5],\"type\":\"boolean\"}";
    num_schema "exclusiveMinimum" "1e999";
    num_schema "minimum" "-1e999";
    num_schema "minimum" "4503599627370496.5";
    num_schema "minimum" "0.49999999999999994";
  ]

let sn_line i schema =
  let opt_bits = function Some f -> bits f | None -> "none" in
  Printf.printf "sn %d min=%s excl=%s minimum=%s rule=%s sample=%s\n" i
    (opt_bits (schema_number schema "minimum"))
    (opt_bits (schema_number schema "exclusiveMinimum"))
    (bits (minimum schema))
    (match value_rule schema with Some r -> esc r | None -> "none")
    (pj (sample schema))

let desc_cases : (string * option_field list) list =
  let f name schema required = { name; schema; required } in
  [
    ("cmd", [ f "timeout" (p "{\"type\":\"integer\",\"minimum\":1}") false ]);
    ( "cmd",
      [
        f "timeout" (p "{\"type\":\"integer\"}") true;
        f "verbose" (p "{\"type\":\"boolean\",\"description\":\"loud\"}") false;
      ] );
    ( "cmd",
      [
        f "mode" (p "{\"enum\":[\"a\",\"b\",3]}") false;
        f "n" (p "{\"type\":\"number\"}") false;
      ] );
    ("cmd", [ f "mode" (p "{\"enum\":[]}") false ]);
    ("cmd", [ f "x" (p "{\"type\":5}") true ]);
    ("cmd", [ f "x" (p "{}") false ]);
    ("cmd", [ f "x" (p "{\"enum\":\"s\",\"type\":\"string\"}") false ]);
    ( "cmd",
      [
        f "a" (p "{\"type\":\"string\",\"description\":\"\"}") false;
        f "b" (p "{\"type\":\"boolean\"}") false;
      ] );
    ("cmd", [ f "a" (p "{\"type\":\"integer\",\"minimum\":2.5,\"description\":\"n\\nl\"}") true ]);
    ("cmd", []);
    ( "cmd",
      [
        f "x" (p "{\"type\":\"boolean\"}") true;
        f "y" (p "{\"enum\":[true,false]}") true;
      ] );
    ("f`x", [ f "a b`c" (p "{\"type\":\"string\"}") false ]);
    ( "cmd",
      [
        f "s" (p "{\"type\":\"string\"}") false;
        f "i" (p "{\"type\":\"integer\",\"exclusiveMinimum\":0}") false;
        f "n" (p "{\"type\":\"number\"}") false;
        f "e" (p "{\"enum\":[1.5,\"x\"]}") true;
      ] );
    ("cmd", [ f "x" (p "{\"type\":[\"a\"],\"description\":5}") false ]);
    ("cmd", [ f "x" (p "{\"enum\":[{\"a\":1},[1,2]],\"description\":\"d\"}") false ]);
  ]

let desc_line i (field, fields) =
  match (try Some (describe field fields) with _ -> None) with
  | Some text -> Printf.printf "desc %d => %s\n" i (esc text)
  | None -> Printf.printf "desc %d => EXC\n" i

let nsw_cases =
  [
    "a"; "ab"; "// @options:"; "a/b"; "x]y"; "^$-"; "aaa"; "\\"; "/"; "a.c";
    ""; "0123456789"; "a|b(c)[d]{e}*+?"; "aa"; "//"; "\xc3\xa9x";
  ]

let nsw_line i text =
  match (try Some (not_starting_with text) with _ -> None) with
  | Some r -> Printf.printf "nsw %d => %s\n" i (esc r)
  | None -> Printf.printf "nsw %d => EXC\n" i

let lg_fields1 =
  [ { name = "timeout"; schema = p "{\"type\":\"integer\"}"; required = false } ]

let lg_fields2 =
  [
    { name = "a"; schema = p "{\"type\":\"boolean\"}"; required = true };
    { name = "b"; schema = p "{\"type\":\"string\"}"; required = false };
  ]

let lg_cases : (option_field list * string list * format) list =
  let rules1 = [ "/[1-9][0-9]*/" ] in
  let rules2 = [ "(\"true\" | \"false\")"; "/\"x\"/" ] in
  [
    (lg_fields1, rules1, Text None);
    (lg_fields1, rules1, Text (Some "cmd"));
    (lg_fields2, rules2, Text None);
    (lg_fields1, rules1, Regex { pattern = "a/b"; field = None });
    (lg_fields1, rules1, Regex { pattern = "a\\/b"; field = None });
    (lg_fields1, rules1, Regex { pattern = "\\\\/x"; field = None });
    (lg_fields1, rules1, Regex { pattern = "/"; field = None });
    (lg_fields1, rules1, Regex { pattern = ""; field = None });
    (lg_fields1, rules1, Regex { pattern = "a\\\\"; field = None });
    (lg_fields1, rules1, Regex { pattern = "\\\\\\//"; field = Some "f" });
    (lg_fields1, rules1, Lark { grammar = "start: x\nx: \"a\""; field = None });
    (lg_fields1, rules1, Lark { grammar = "  start : x"; field = None });
    (lg_fields2, rules2, Lark { grammar = "\tstart:x\ny: z\n"; field = None });
    (lg_fields1, rules1, Lark { grammar = "startx: a\nstart: b"; field = None });
    (lg_fields1, rules1, Lark { grammar = "no start here"; field = None });
    (lg_fields1, rules1, Lark { grammar = ""; field = None });
    (lg_fields1, rules1, Lark { grammar = "start: a\nstart: b"; field = None });
    (lg_fields1, rules1, Lark { grammar = "x: y\n\nstart: z\n"; field = None });
    (lg_fields1, rules1, Lark { grammar = "start"; field = None });
    (lg_fields1, rules1, Lark { grammar = "start :"; field = None });
    (lg_fields1, rules1, Lark { grammar = "\nstart: q"; field = None });
    (lg_fields1, rules1, Lark { grammar = "sta rt: q\nstart: q"; field = None });
    ([], [], Text None);
    ([], [], Regex { pattern = "p"; field = None });
    ([], [], Lark { grammar = "start: q"; field = None });
    (lg_fields1, rules2, Text None);
    (lg_fields2, rules1, Text None);
    (lg_fields2, rules2, Regex { pattern = "[a-z]+"; field = Some "b" });
  ]

let lg_line i (fields, rules, format) =
  match (try Some (line_grammar fields rules format) with _ -> None) with
  | Some g -> Printf.printf "lg %d => %s\n" i (esc g)
  | None -> Printf.printf "lg %d => EXC\n" i

let schema_cmd_timeout =
  p
    "{\"type\":\"object\",\"properties\":{\"cmd\":{\"type\":\"string\"},\"timeout\":{\"type\":\"integer\",\"minimum\":1}},\"required\":[\"cmd\"]}"

let schema_cmd_only =
  p "{\"properties\":{\"cmd\":{\"type\":\"string\"}},\"required\":[\"cmd\"]}"

let mk_tool name description input_schema freeform native =
  { name; description; input_schema; freeform; native }

let res_tools =
  [
    mk_tool "run" "Run it" schema_cmd_timeout (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it" schema_cmd_timeout (Some (Text None)) false;
    mk_tool "run" "Run it" schema_cmd_only (Some (Text None)) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"verbose\":{\"type\":\"boolean\"}},\"required\":[\"cmd\"]}")
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"mode\":{\"enum\":[\"a\",\"b\"]}},\"required\":[\"cmd\",\"mode\"]}")
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"opts\":{\"type\":\"object\"}},\"required\":[\"cmd\"]}")
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it" schema_cmd_timeout None false;
    mk_tool "run" "Run it" schema_cmd_timeout (Some (Text None)) true;
    mk_tool "run" "Run it" schema_cmd_only
      (Some (Lark { grammar = "start: x"; field = None })) false;
    mk_tool "run" "Run it" schema_cmd_timeout
      (Some (Regex { pattern = "a/b"; field = Some "cmd" })) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"timeout\":{\"type\":\"integer\"}},\"required\":[\"cmd\",\"timeout\"]}")
      (Some (Lark { grammar = "start: x"; field = Some "cmd" })) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"timeout\":{\"type\":\"integer\"}}}")
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"cmd\":{\"type\":\"string\"},\"opts\":\"x\"},\"required\":[\"cmd\"]}")
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it"
      (Json.Object
         [
           ( "properties",
             Json.Object
               [
                 ("cmd", Json.Object [ ("type", Json.String "string") ]);
                 ( "timeout",
                   Json.Object
                     [
                       ("type", Json.String "integer");
                       ("minimum", Json.Number "nan");
                     ] );
               ] );
           ("required", Json.Array [ Json.String "cmd" ]);
         ])
      (Some (Text (Some "cmd"))) false;
    mk_tool "run" "Run it"
      (p "{\"properties\":{\"a\":{\"type\":\"string\"},\"b\":{\"type\":\"string\"}},\"required\":[\"a\",\"b\"]}")
      (Some (Text (Some "b"))) false;
    mk_tool "run" "Run it" schema_cmd_timeout (Some (Text (Some "missing"))) false;
    mk_tool "run" "" schema_cmd_only (Some (Regex { pattern = "[0-9]+"; field = Some "cmd" })) false;
    mk_tool "run" "Multi\nline\ndesc" schema_cmd_timeout (Some (Text (Some "cmd"))) false;
  ]

let res_formats =
  [
    [];
    [ "text" ];
    [ "lark" ];
    [ "regex" ];
    [ "text"; "lark" ];
    [ "lark"; "regex"; "text" ];
    [ "bogus" ];
    [ "regex"; "lark" ];
  ]

let print_custom tag tool custom =
  (match grammar custom with
  | Some (kind, definition) ->
      Printf.printf "%s grm => %s:%s\n" tag kind (esc definition)
  | None -> Printf.printf "%s grm => none\n" tag);
  Printf.printf "%s dsc => %s\n" tag (esc (description tool custom))

let res_line ti fi tool formats =
  match resolve tool formats with
  | None -> Printf.printf "res %d %d => none\n" ti fi
  | Some custom ->
      Printf.printf "res %d %d => field=%s fmt=%s" ti fi (esc custom.field)
        (format_type custom.format);
      (match custom.options with
      | None -> Printf.printf " opts=none\n"
      | Some options ->
          Printf.printf " opts fields=[%s] grammar=%s desc=%s\n"
            (String.concat ","
               (List.map
                  (fun (f : option_field) ->
                    esc f.name ^ (if f.required then ":req" else ":opt"))
                  options.fields))
            (match options.grammar with Some g -> esc g | None -> "none")
            (esc options.description));
      print_custom (Printf.sprintf "res %d %d" ti fi) tool custom

let hand_customs : (tool * custom) list =
  let t = mk_tool "run" "Run it" schema_cmd_only (Some (Text None)) false in
  [
    ( t,
      {
        field = "cmd";
        format = Lark { grammar = "start: x"; field = None };
        options =
          Some
            {
              fields = lg_fields1;
              description = "D";
              grammar = Some "G";
            };
      } );
    ( t,
      {
        field = "cmd";
        format = Regex { pattern = "p"; field = None };
        options =
          Some
            { fields = lg_fields1; description = "D"; grammar = None };
      } );
    (t, { field = "cmd"; format = Text None; options = None });
    ( t,
      {
        field = "input";
        format = Text (Some "input");
        options =
          Some
            {
              fields =
                [
                  { name = "a"; schema = p "{\"type\":\"integer\"}"; required = false };
                  { name = "b"; schema = p "{\"type\":\"string\"}"; required = true };
                ];
              description = "DD";
              grammar = None;
            };
      } );
    ( t,
      {
        field = "cmd";
        format = Text None;
        options =
          Some
            {
              fields =
                [
                  { name = "a"; schema = p "{\"type\":\"integer\"}"; required = false };
                  { name = "a"; schema = p "{\"type\":\"string\"}"; required = false };
                ];
              description = "DUP";
              grammar = None;
            };
      } );
  ]

let pick_fields =
  [
    { name = "timeout"; schema = p "{}"; required = false };
    { name = "verbose"; schema = p "{}"; required = true };
  ]

let pick_inputs =
  [
    p "{\"timeout\":5,\"verbose\":true,\"x\":1}";
    p "{}";
    p "{\"verbose\":false}";
    p "5";
    p "\"s\"";
    p "null";
    p "[1]";
    p "{\"timeout\":null,\"timeout\":7}";
  ]

let dec_cases =
  [
    "// @options: {\"a\":1}";
    "// @options:{}";
    "// @options: [1]";
    "// @options: x";
    "// @options:";
    "// @options: ";
    "// @options: {\"a\":1} trailing";
    "// @options: {\"a\":1,}";
    "// @options: {/*c*/\"a\":1}";
    "// @options: {\"a\":1,\"a\":2}";
    "xxxxxxxxxxxx{\"a\":1}";
    "// @options:{\"a\":{\"b\":[1,2]}}";
    "// @opt";
    "";
    "// @options";
    "// @options: \"str\"";
    "// @options: null";
    "// @options: {bad}";
    "// @options: \xef\xbb\xbf{}";
    "// @options:\xef\xbb\xbf{}";
    "// @options: 42";
    "// @options: {\"a\":1} ";
    "// @options: {\"a\":1}x";
    "012345678901";
    "0123456789012";
  ]

let dec_line i header =
  match (try `Ok (decode_line header) with _ -> `Exc) with
  | `Exc -> Printf.printf "dec %d => EXC\n" i
  | `Ok None -> Printf.printf "dec %d => none\n" i
  | `Ok (Some v) -> Printf.printf "dec %d => %s\n" i (pj v)

let resolved ti fi =
  match resolve (List.nth res_tools ti) (List.nth res_formats fi) with
  | Some c -> c
  | None -> failwith "expected resolve"

let raw_customs =
  [
    resolved 0 5;
    resolved 2 5;
    resolved 4 5;
    (List.nth hand_customs 3 |> snd);
    (List.nth hand_customs 4 |> snd);
  ]

let raw_inputs =
  [
    p "{\"cmd\":\"ls -la\",\"timeout\":5000}";
    p "{\"cmd\":\"ls\"}";
    p "{\"cmd\":\"ls\",\"timeout\":0,\"extra\":1}";
    p "{\"cmd\":5,\"timeout\":1}";
    p "{\"timeout\":1}";
    p "null";
    p "\"str\"";
    p "42";
    p "{\"cmd\":\"multi\\nline\",\"timeout\":3}";
    p "{\"cmd\":\"\",\"timeout\":2}";
    p "{\"input\":\"hello\",\"a\":1,\"b\":\"x\"}";
    p "{\"input\":\"hello\",\"a\":1}";
    p "{\"cmd\":\"ls\",\"mode\":\"a\"}";
    p "{\"cmd\":\"ls\",\"mode\":\"b\",\"timeout\":9}";
    p "[1,2]";
    p "{\"cmd\":null}";
  ]

let raw_headers : Json.t option list =
  [
    None;
    Some (Json.String "// @options: {\"timeout\":5000}");
    Some (Json.String "// @options: {\"timeout\": 5000}");
    Some (Json.String "// @options: {\"timeout\":9999}");
    Some (Json.String "// @options: {}");
    Some (Json.String "garbage header text");
    Some (Json.String "short");
    Some (Json.Number "5");
    Some (Json.String "// @options: {\"timeout\":5000,\"zzz\":1}");
    Some (Json.String "// @options: {\"a\":1,\"b\":\"x\"}");
    Some (Json.String "// @options: {\"mode\":\"a\"}");
    Some Json.Null;
  ]

let raw_line ci ii hi custom input header =
  match (try `Ok (to_raw custom input header) with _ -> `Exc) with
  | `Exc -> Printf.printf "raw %d %d %d => EXC\n" ci ii hi
  | `Ok text -> Printf.printf "raw %d %d %d => %s\n" ci ii hi (esc text)

let parse_customs : custom option list =
  [ Some (resolved 0 5); Some (resolved 2 5); None; Some (resolved 4 5) ]

let parse_raws =
  [
    "// @options: {\"timeout\":5}\nls -la";
    "// @options: {\"timeout\":5}\n";
    "// @options: bad\nbody";
    "// @options: [1]\nbody";
    "// @options: {\"cmd\":\"x\",\"timeout\":5}\nbody";
    "plain text";
    "plain\nmultiline";
    "// @options: {\"timeout\":5}";
    "// @options:{\"timeout\":5}\nbody";
    "// @options: {\"timeout\":5,}\nbody";
    "// @options: {\"timeout\":5} \nbody";
    "// @options: {\"timeout\":5}x\nbody";
    "";
    "\nbody";
    "// @options:\nbody";
    "// @options: {}\nbody";
    "// @options: {\"a\":1,\"a\":2}\nbody";
    "// @options: {\"timeout\":5}\nline1\nline2";
    "// @options: {\"mode\":\"b\"}\nls";
    "// @options: {\"timeout\":5}\r\nbody";
    "//@options: {\"timeout\":5}\nbody";
    " // @options: {\"timeout\":5}\nbody";
    "// @options: {\"cmd\":\"x\",\"cmd\":\"y\",\"timeout\":1}\nbody";
    "// @options: {\"timeout\":5}\n// @options: {\"timeout\":6}\nbody";
  ]

let parse_line ci ri custom raw =
  let parsed = parse custom raw in
  Printf.printf "prs %d %d => input=%s header=%s\n" ci ri (esc parsed.input)
    (match parsed.header with Some h -> esc h | None -> "none")

let rt_line i custom input =
  match (try `Ok (to_raw custom input None) with _ -> `Exc) with
  | `Exc -> Printf.printf "rt %d => EXC\n" i
  | `Ok raw ->
      let parsed = parse (Some custom) raw in
      Printf.printf "rt %d => raw=%s input=%s header=%s\n" i (esc raw)
        (esc parsed.input)
        (match parsed.header with Some h -> esc h | None -> "none")

let stream_raws =
  [
    ""; "abc"; "a\"b"; "a\\b"; "a\nb"; "\xc3\xa9"; "\x01\x1f"; "tab\there"; "x";
    "\x00\x7f"; "a/b";
  ]

let settle_pendings : pending list =
  [
    { id = "i1"; name = "run"; input = ""; native = None };
    {
      id = "i2";
      name = "run";
      input = "old";
      native = Some (p "{\"meta\":{\"header\":\"old\",\"x\":1},\"other\":2}");
    };
    { id = "i3"; name = "run"; input = "old"; native = Some (p "5") };
    {
      id = "i4";
      name = "run";
      input = "old";
      native = Some (p "{\"meta\":\"str\"}");
    };
    {
      id = "i5";
      name = "run";
      input = "old";
      native = Some (p "{\"meta\":{\"header\":\"h\"}}");
    };
  ]

let settle_customs : custom option list = [ Some (resolved 0 5); None ]

let settle_raws =
  [ "// @options: {\"timeout\":5}\nls"; "ls"; "// @options: bad\nls" ]

let print_pending tag (pend : pending) =
  Printf.printf "%s id=%s name=%s input=%s native=%s\n" tag (esc pend.id)
    (esc pend.name) (esc pend.input)
    (match pend.native with Some v -> pj v | None -> "none")

let close_customs : (string * custom) list = [ ("run", resolved 0 5) ]

let mk_pending id name input native = { id; name; input; native }

let close_cases :
    ((string * pending) list * string list * string option) list =
  let c1 = resolved 0 5 in
  [
    ( [
        ("k1", mk_pending "i1" "run" "{\"cmd\":\"ls" None);
        ("k2", mk_pending "i2" "other" "{\"input\":\"hi" None);
      ],
      [ "k1"; "k2"; "missing" ],
      None );
    ( [ ("k1", mk_pending "i1" "run" "{\"cmd\":\"ls" None) ], [ "k1" ], Some "ls" );
    ( [ ("k1", mk_pending "i1" "run" "{\"cmd\":\"ls" None) ], [ "k1" ], Some "different" );
    ( [ ("k1", mk_pending "i1" "run" "{\"cmd\":\"ls" None) ], [ "k1" ], Some "" );
    ( [
        ( "k1",
          mk_pending "i1" "run"
            (stream_start (Some c1) "// @options: {\"timeout\":5}\nls")
            None );
      ],
      [ "k1" ],
      None );
    ([ ("k1", mk_pending "i1" "run" "garbage" None) ], [ "k1" ], None);
    ([ ("k1", mk_pending "i1" "run" "{\"cmd\":5" None) ], [ "k1" ], None);
    ( [
        ("k", mk_pending "ia" "run" "{\"cmd\":\"a" None);
        ("k", mk_pending "ib" "run" "{\"cmd\":\"b" None);
      ],
      [ "k" ],
      None );
    ([ ("k1", mk_pending "i1" "zzz" "{\"input\":\"x" None) ], [ "k1" ], Some "y" );
    ( [
        ( "k1",
          mk_pending "i1" "run"
            (stream_start (Some c1) "// @options: {\"timeout\":7}\nls")
            (Some (p "{\"meta\":{\"header\":\"old\",\"keep\":1}}")) );
      ],
      [ "k1" ],
      None );
    ( [
        ( "k1",
          mk_pending "i1" "run" "{\"cmd\":\"ls"
            (Some (p "{\"meta\":{\"header\":\"old\"}}")) );
      ],
      [ "k1" ],
      Some "// @options: {\"timeout\":3}\nls" );
    ([], [ "k1" ], None);
    ( [ ("k1", mk_pending "i1" "run" "" None) ], [ "k1" ], None );
    ( [ ("k1", mk_pending "i1" "run" "{\"cmd\":\"a\\\"b" None) ], [ "k1"; "k1" ], None );
    ( [
        ( "k1",
          mk_pending "i1" "run"
            (stream_start (Some c1) "// @options: {\"timeout\":5}\nls")
            None );
      ],
      [ "k1" ],
      Some "// @options: {\"timeout\":5}\nls" );
  ]

let close_line i (state, keys, final) =
  let state', events = close state keys close_customs "meta" final in
  List.iteri
    (fun j (key, pend) ->
      print_pending (Printf.sprintf "close %d state %d %s" i j (esc key)) pend)
    state';
  List.iteri
    (fun j ev ->
      match ev with
      | Ai_tool_stream.Input_delta { id; name; text; input } ->
          Printf.printf "close %d ev %d delta id=%s name=%s text=%s input=%s\n" i
            j (esc id) (esc name) (esc text) (pj input)
      | _ -> Printf.printf "close %d ev %d other\n" i j)
    events;
  Printf.printf "close %d done state=%d events=%d\n" i (List.length state')
    (List.length events)

let keeps_cases : Json.t option list =
  [
    None;
    Some (p "{\"m\":{\"custom\":true}}");
    Some (p "{\"m\":{\"custom\":false}}");
    Some (p "{\"m\":{}}");
    Some (p "{\"m\":{\"custom\":1}}");
    Some (p "{\"x\":{\"custom\":true}}");
    Some (p "5");
    Some (p "{\"m\":{\"custom\":true,\"custom\":false}}");
  ]

let () =
  List.iteri foj_line foj_cases;
  List.iteri
    (fun si schema ->
      Printf.printf "props %d => %s\n" si
        (String.concat "," (List.map (fun (k, _) -> esc k) (properties schema)));
      Printf.printf "req %d => %s\n" si
        (String.concat "," (List.map esc (required_names schema)));
      List.iteri
        (fun fi ff ->
          Printf.printf "ff %d %d => %s\n" si fi
            (match freeform_field schema ff with
            | Some name -> esc name
            | None -> "none"))
        ff_freeforms)
    ff_schemas;
  List.iteri sn_line sn_schemas;
  List.iteri desc_line desc_cases;
  for b = 0 to 255 do
    Printf.printf "er %d => %s\n" b (esc (escape_regex (Char.chr b)));
    Printf.printf "ec %d => %s\n" b (esc (escape_class (Char.chr b)))
  done;
  List.iteri nsw_line nsw_cases;
  List.iteri lg_line lg_cases;
  List.iteri
    (fun ti tool -> List.iteri (fun fi formats -> res_line ti fi tool formats) res_formats)
    res_tools;
  List.iteri
    (fun i (tool, custom) -> print_custom (Printf.sprintf "hand %d" i) tool custom)
    hand_customs;
  List.iteri
    (fun i input -> Printf.printf "pick %d => %s\n" i (pj (pick pick_fields input)))
    pick_inputs;
  List.iteri dec_line dec_cases;
  List.iteri
    (fun ci custom ->
      List.iteri
        (fun ii input ->
          List.iteri (fun hi header -> raw_line ci ii hi custom input header) raw_headers)
        raw_inputs)
    raw_customs;
  List.iteri
    (fun ci custom -> List.iteri (fun ri raw -> parse_line ci ri custom raw) parse_raws)
    parse_customs;
  List.iteri
    (fun i input -> rt_line i (List.nth raw_customs (i mod 5)) input)
    raw_inputs;
  List.iteri
    (fun i raw -> Printf.printf "sd %d => %s\n" i (esc (stream_delta raw)))
    stream_raws;
  List.iteri
    (fun ci custom ->
      List.iteri
        (fun i raw ->
          Printf.printf "ss %d %d => %s\n" ci i (esc (stream_start custom raw)))
        stream_raws)
    parse_customs;
  Printf.printf "se => %s\n" (esc stream_end);
  List.iteri
    (fun pi pend ->
      List.iteri
        (fun ci custom ->
          List.iteri
            (fun ri raw ->
              print_pending
                (Printf.sprintf "set %d %d %d" pi ci ri)
                (settle pend custom "meta" raw))
            settle_raws)
        settle_customs)
    settle_pendings;
  List.iteri close_line close_cases;
  List.iteri
    (fun i (item_id, custom) ->
      Printf.printf "meta %d => %s\n" i (pj (metadata item_id custom)))
    [ ("item1", true); ("item1", false); ("", true) ];
  List.iteri
    (fun i native ->
      List.iter
        (fun custom ->
          Printf.printf "keep %d %b => %b\n" i custom
            (keeps_item_id native "m" custom))
        [ true; false ])
    keeps_cases
