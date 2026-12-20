(* Differential oracle for js_subset: compiles the real
   lib/js_subset.ml with lib/message.ml and lib/json.ml
   verbatim (oracle_src/) and dumps eval_program / lex /
   parse / helper results case for case with the SLA harness
   (both generated from one case table). *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf
            (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label value

let rec render (v : Message.json) =
  match v with
  | Message.Null -> "null"
  | Message.Bool b -> "bool:" ^ string_of_bool b
  | Message.Int i -> "int:" ^ string_of_int i
  | Message.Float f ->
      Printf.sprintf "float:%016Lx" (Int64.bits_of_float f)
  | Message.String s -> "str:" ^ esc s
  | Message.Array items ->
      "arr:[" ^ String.concat "," (List.map render items) ^ "]"
  | Message.Object fields ->
      "obj:{"
      ^ String.concat ","
          (List.map (fun (k, v) -> esc k ^ "=" ^ render v) fields)
      ^ "}"

let rec render_json (j : Json.t) =
  match j with
  | Json.Null -> "jnull"
  | Json.Bool b -> "jbool:" ^ string_of_bool b
  | Json.Number text -> "jnum:" ^ esc text
  | Json.String s -> "jstr:" ^ esc s
  | Json.Array items ->
      "jarr:[" ^ String.concat "," (List.map render_json items)
      ^ "]"
  | Json.Object fields ->
      "jobj:{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> esc k ^ "=" ^ render_json v)
             fields)
      ^ "}"

let rep s n = String.concat "" (List.init n (fun _ -> s))

let input_of_id = function
  | 0 -> Message.Null
  | 1 -> Message.Bool true
  | 2 -> Message.Bool false
  | 3 -> Message.Int (0)
  | 4 -> Message.Int (-7)
  | 5 -> Message.Int (9007199254740991)
  | 6 -> Message.Int (4611686018427387903)
  | 7 -> Message.Int (-4611686018427387904)
  | 8 -> Message.Float (Int64.float_of_bits 0x3ff8000000000000L)
  | 9 -> Message.Float (Int64.float_of_bits 0x8000000000000000L)
  | 10 -> Message.Float (Int64.float_of_bits 0x7ff0000000000000L)
  | 11 -> Message.Float (Int64.float_of_bits 0xfff0000000000000L)
  | 12 -> Message.Float (Int64.float_of_bits 0x7ff8000000000000L)
  | 13 -> Message.Float (Int64.float_of_bits 0x7ff0000000000001L)
  | 14 -> Message.Float (Int64.float_of_bits 0xfff8000000001234L)
  | 15 -> Message.Float (Int64.float_of_bits 0x444b1ae4d6e2ef50L)
  | 16 -> Message.Float (Int64.float_of_bits 0x0000000000000001L)
  | 17 -> Message.String ""
  | 18 -> Message.String "hello"
  | 19 -> Message.String " 12.5 "
  | 20 -> Message.String "0x10"
  | 21 -> Message.Array []
  | 22 -> Message.Array [Message.Int (1); Message.String "two"; Message.Null; Message.Bool true; Message.Float (Int64.float_of_bits 0x4004000000000000L); Message.Array [Message.Int (3)]; Message.Object [("x", Message.Int (1))]]
  | 23 -> Message.Object [("name", Message.String "Ada"); ("age", Message.Int (36)); ("tags", Message.Array [Message.String "a"; Message.String "b"]); ("nested", Message.Object [("deep", Message.Array [Message.Int (1); Message.Int (2); Message.Object [("z", Message.Null)]])]); ("weird key", Message.Bool true); ("", Message.Int (7)); ("length", Message.Int (99))]
  | 24 -> Message.Object [("a", Message.Int (1)); ("a", Message.Int (2)); ("b", Message.Int (3))]
  | 25 -> Message.String "a\nb\t\"q\" \\ \xc3\xa9 \x01\x7f"
  | 26 -> Message.Array [Message.Null; Message.Null]
  | 27 -> Message.Float (Int64.float_of_bits 0x3fb999999999999aL)
  | 28 -> Message.String "1_000"
  | 29 -> Message.Object [("state", Message.Object [("count", Message.Int (3))]); ("items", Message.Array [Message.Object [("id", Message.Int (1))]; Message.Object [("id", Message.Int (2))]])]
  | 30 -> Message.String "false"
  | 31 -> Message.Int (42)
  | 32 -> Message.Float (Int64.float_of_bits 0xc004000000000000L)
  | 33 -> Message.Array [Message.Int (10); Message.Int (20); Message.Int (30)]
  | _ -> Message.Null

let case_fn label input_id code =
  let result =
    try
      match
        Js_subset.eval_program ~input:(input_of_id input_id) code
      with
      | Ok v -> "ok " ^ render v
      | Error e -> "err " ^ esc e
    with e -> "exc " ^ esc (Printexc.to_string e)
  in
  line label result

let render_tok = function
  | Js_subset.TNum f ->
      Printf.sprintf "Num(%016Lx)" (Int64.bits_of_float f)
  | Js_subset.TStr s -> "Str(" ^ esc s ^ ")"
  | Js_subset.TIdent s -> "Ident(" ^ esc s ^ ")"
  | Js_subset.TPunct s -> "Punct(" ^ esc s ^ ")"
  | Js_subset.TTemplate parts ->
      "Template(["
      ^ String.concat ","
          (List.map
             (fun (lit, src) -> "(" ^ esc lit ^ "," ^ esc src ^ ")")
             parts)
      ^ "])"
  | Js_subset.TEof -> "Eof"

let lex_case label code =
  let result =
    try
      String.concat " "
        (List.map render_tok (Array.to_list (Js_subset.lex code)))
    with
    | Js_subset.Js_error e -> "err " ^ esc e
    | e -> "exc " ^ esc (Printexc.to_string e)
  in
  line label result

let rec render_expr = function
  | Js_subset.Lit v -> "Lit(" ^ render v ^ ")"
  | Js_subset.Var name -> "Var(" ^ esc name ^ ")"
  | Js_subset.Member (e, name, opt) ->
      "Member(" ^ render_expr e ^ "," ^ esc name ^ ","
      ^ (if opt then "1" else "0") ^ ")"
  | Js_subset.Index (e, i, opt) ->
      "Index(" ^ render_expr e ^ "," ^ render_expr i ^ ","
      ^ (if opt then "1" else "0") ^ ")"
  | Js_subset.Call (callee, args) ->
      "Call(" ^ render_expr callee ^ ",["
      ^ String.concat "," (List.map render_expr args) ^ "])"
  | Js_subset.Unary (op, e) ->
      "Unary(" ^ esc op ^ "," ^ render_expr e ^ ")"
  | Js_subset.Binary (op, a, b) ->
      "Binary(" ^ esc op ^ "," ^ render_expr a ^ ","
      ^ render_expr b ^ ")"
  | Js_subset.Ternary (c, y, n) ->
      "Ternary(" ^ render_expr c ^ "," ^ render_expr y ^ ","
      ^ render_expr n ^ ")"
  | Js_subset.Object fields ->
      "Object({"
      ^ String.concat ","
          (List.map
             (fun (k, e) -> esc k ^ "=" ^ render_expr e)
             fields)
      ^ "})"
  | Js_subset.Array items ->
      "Array(["
      ^ String.concat "," (List.map render_expr items) ^ "])"
  | Js_subset.Template parts ->
      "Template(["
      ^ String.concat ","
          (List.map
             (fun (lit, e) ->
               "(" ^ esc lit ^ ","
               ^ (match e with
                  | None -> "none"
                  | Some e -> render_expr e)
               ^ ")")
             parts)
      ^ "])"

let rec render_stmt = function
  | Js_subset.Decl (name, e) ->
      "Decl(" ^ esc name ^ "," ^ render_expr e ^ ")"
  | Js_subset.Assign (name, op, e) ->
      "Assign(" ^ esc name ^ "," ^ esc op ^ "," ^ render_expr e
      ^ ")"
  | Js_subset.Return None -> "Return(none)"
  | Js_subset.Return (Some e) -> "Return(" ^ render_expr e ^ ")"
  | Js_subset.If (c, yes, no) ->
      "If(" ^ render_expr c ^ ",["
      ^ String.concat ";" (List.map render_stmt yes) ^ "],["
      ^ String.concat ";" (List.map render_stmt no) ^ "])"
  | Js_subset.Expr_stmt e -> "Expr(" ^ render_expr e ^ ")"
  | Js_subset.Block body ->
      "Block(["
      ^ String.concat ";" (List.map render_stmt body) ^ "])"

let parse_case label code =
  let result =
    try
      let parser = { Js_subset.toks = Js_subset.lex code; i = 0 } in
      let stmts = Js_subset.parse_stmts parser ~top:true in
      "[" ^ String.concat ";" (List.map render_stmt stmts) ^ "]"
    with
    | Js_subset.Js_error e -> "err " ^ esc e
    | e -> "exc " ^ esc (Printexc.to_string e)
  in
  line label result

let helper_case id =
  let v = input_of_id id in
  line
    (Printf.sprintf "helper_%d" id)
    (String.concat "|"
       [ (if Js_subset.truthy v then "1" else "0");
         Printf.sprintf "%016Lx"
           (Int64.bits_of_float (Js_subset.to_number v));
         esc (Js_subset.to_string v);
         render (Js_subset.num_result (Js_subset.to_number v));
         render_json (Js_subset.json_of_value v) ])

let vj_case label j = line label (render (Js_subset.value_of_json j))

let section_0 () =
  case_fn "basic_000" 0 "";
  case_fn "basic_001" 0 " ";
  case_fn "basic_002" 0 ";";
  case_fn "basic_003" 0 ";;";
  case_fn "basic_004" 0 "// comment";
  case_fn "basic_005" 0 "/* c */";
  case_fn "basic_006" 0 "/* unterminated";
  case_fn "basic_007" 0 "/*";
  case_fn "basic_008" 0 "/**/";
  case_fn "basic_009" 0 "return;";
  case_fn "basic_010" 0 "return";
  case_fn "basic_011" 0 "return }";
  case_fn "basic_012" 0 "}";
  case_fn "basic_013" 0 "return 1";
  case_fn "basic_014" 0 "return 1;";
  case_fn "basic_015" 0 "1";
  case_fn "basic_016" 0 "1;2;3";
  case_fn "basic_017" 0 "return true";
  case_fn "basic_018" 0 "return false";
  case_fn "basic_019" 0 "return null";
  case_fn "basic_020" 0 "return undefined";
  case_fn "basic_021" 0 "return TRUE";
  case_fn "basic_022" 0 "return True";
  case_fn "basic_023" 0 "return $";
  case_fn "basic_024" 0 "return _x";
  case_fn "basic_025" 0 "let _ = 3; return _";
  case_fn "basic_026" 0 "let $a = 4; return $a";
  case_fn "basic_027" 0 "return input";
  case_fn "basic_028" 0 "return 1 // trailing";
  case_fn "basic_029" 0 "//only\nreturn 2";
  case_fn "basic_030" 0 "/* multi\nline */ return 3";
  case_fn "basic_031" 0 "return/**/1";
  case_fn "basic_032" 0 "return//x\n1";
  case_fn "numbers_000" 0 "return 0";
  case_fn "numbers_001" 0 "return -0";
  case_fn "numbers_002" 0 "return 007";
  case_fn "numbers_003" 0 "return 0.5";
  case_fn "numbers_004" 0 "return .5";
  case_fn "numbers_005" 0 "return 5.";
  case_fn "numbers_006" 0 "return 1.e5";
  ()
let section_1 () =
  case_fn "numbers_007" 0 "return 1e5";
  case_fn "numbers_008" 0 "return 1E5";
  case_fn "numbers_009" 0 "return 1e+5";
  case_fn "numbers_010" 0 "return 1e-5";
  case_fn "numbers_011" 0 "return 1e";
  case_fn "numbers_012" 0 "return 1e+";
  case_fn "numbers_013" 0 "return 1.2.3";
  case_fn "numbers_014" 0 "return 1..2";
  case_fn "numbers_015" 0 "return .e5";
  case_fn "numbers_016" 0 "return 0x10";
  case_fn "numbers_017" 0 "return 1_000";
  case_fn "numbers_018" 0 "return 9007199254740991";
  case_fn "numbers_019" 0 "return 9007199254740992";
  case_fn "numbers_020" 0 "return 9007199254740993";
  case_fn "numbers_021" 0 "return -9007199254740992";
  case_fn "numbers_022" 0 "return 1e21";
  case_fn "numbers_023" 0 "return 1e999";
  case_fn "numbers_024" 0 "return -1e999";
  case_fn "numbers_025" 0 "return 5e-324";
  case_fn "numbers_026" 0 "return 2.5e-324";
  case_fn "numbers_027" 0 "return 1e-999";
  case_fn "numbers_028" 0 "return 0.1";
  case_fn "numbers_029" 0 "return 0.30000000000000004";
  case_fn "numbers_030" 0 "return 123456789.123456789";
  case_fn "numbers_031" 0 "return 1000000";
  case_fn "numbers_032" 0 "return 1e15";
  case_fn "numbers_033" 0 "return 1e16";
  case_fn "numbers_034" 0 "return 123.456e15";
  case_fn "numbers_035" 0 "return 2.5";
  case_fn "numbers_036" 0 "return -2.5";
  case_fn "numbers_037" 0 "return 1.5e-7";
  case_fn "numbers_038" 0 "return 0.000001";
  case_fn "numbers_039" 0 "return 0.0000001";
  case_fn "numbers_040" 0 "return 12345678901234567890";
  case_fn "numbers_041" 0 "return 4611686018427387903";
  case_fn "numbers_042" 0 "return 4611686018427387904";
  case_fn "numbers_043" 0 "return 1 .x";
  case_fn "numbers_044" 0 "return 1.x";
  case_fn "numbers_045" 0 "return 1..x";
  case_fn "numbers_046" 0 "return .5.toString";
  ()
let section_2 () =
  case_fn "numbers_047" 0 "return 5 . length";
  case_fn "numbers_048" 0 "return 0.5e1";
  case_fn "numbers_049" 0 "return 5.e-2";
  case_fn "numbers_050" 0 "return 1e100";
  case_fn "numbers_051" 0 "return 2e-308";
  case_fn "strings_000" 0 "return 'abc'";
  case_fn "strings_001" 0 "return \"abc\"";
  case_fn "strings_002" 0 "return ''";
  case_fn "strings_003" 0 "return \"\"";
  case_fn "strings_004" 0 "return 'a\\nb\\tc\\rd\\be\\ff\\0g'";
  case_fn "strings_005" 0 "return '\\v\\x41\\/\\a\\$\\`'";
  case_fn "strings_006" 0 "return '\\\\'";
  case_fn "strings_007" 0 "return '\\''";
  case_fn "strings_008" 0 "return \"\\\"\"";
  case_fn "strings_009" 0 "return '\\u0041'";
  case_fn "strings_010" 0 "return '\\u00e9'";
  case_fn "strings_011" 0 "return '\\u20ac'";
  case_fn "strings_012" 0 "return '\\u0000'";
  case_fn "strings_013" 0 "return '\\uffff'";
  case_fn "strings_014" 0 "return '\\ud800'";
  case_fn "strings_015" 0 "return '\\udfff'";
  case_fn "strings_016" 0 "return '\\uD83D'";
  case_fn "strings_017" 0 "return '\\u+123'";
  case_fn "strings_018" 0 "return '\\u1_23'";
  case_fn "strings_019" 0 "return '\\u_123'";
  case_fn "strings_020" 0 "return '\\u123'";
  case_fn "strings_021" 0 "return '\\u12'";
  case_fn "strings_022" 0 "return '\\u1'";
  case_fn "strings_023" 0 "return '\\u'";
  case_fn "strings_024" 0 "return '\\u1__2'";
  case_fn "strings_025" 0 "return '\\ud8_0'";
  case_fn "strings_026" 0 "return 'unterminated";
  case_fn "strings_027" 0 "return \"unterminated";
  case_fn "strings_028" 0 "return 'abc\\";
  case_fn "strings_029" 0 "return 'a\nb'";
  case_fn "strings_030" 0 "return 'a\tb'";
  case_fn "strings_031" 0 "return '\xc3\xa9'";
  case_fn "strings_032" 0 "return '\xf0\x9f\x98\x80'";
  case_fn "strings_033" 0 "return '\xc3\xa9'.length";
  case_fn "strings_034" 0 "return '\xf0\x9f\x98\x80'.length";
  ()
let section_3 () =
  case_fn "strings_035" 0 "return '\xc3\xa9'[0]";
  case_fn "strings_036" 0 "return '\xc3\xa9'[1]";
  case_fn "strings_037" 0 "return 'a\x00b'";
  case_fn "strings_038" 0 "return 'a\xffb'";
  case_fn "strings_039" 0 "return '\xc3('";
  case_fn "strings_040" 0 "return 'a' + 'b'";
  case_fn "strings_041" 0 "return 'a' + 1 + 'b'";
  case_fn "templates_000" 0 "return ``";
  case_fn "templates_001" 0 "return `abc`";
  case_fn "templates_002" 0 "return `a${1}b`";
  case_fn "templates_003" 0 "return `${1+2}`";
  case_fn "templates_004" 0 "return `${}`";
  case_fn "templates_005" 0 "return `${ }`";
  case_fn "templates_006" 0 "return `${1 2}`";
  case_fn "templates_007" 0 "return `${1;}`";
  case_fn "templates_008" 0 "return `${'x'}`";
  case_fn "templates_009" 0 "return `${null}`";
  case_fn "templates_010" 0 "return `${undefined}`";
  case_fn "templates_011" 0 "return `${[1,null,2]}`";
  case_fn "templates_012" 0 "return `${{a:1}}`";
  case_fn "templates_013" 0 "return `${true}`";
  case_fn "templates_014" 0 "return `a${`b${1}c`}d`";
  case_fn "templates_015" 0 "return `\\n`";
  case_fn "templates_016" 0 "return `\\${1}`";
  case_fn "templates_017" 0 "return \\`x\\`";
  case_fn "templates_018" 0 "return `\\\\`";
  case_fn "templates_019" 0 "return `${ {a:1}.a }`";
  case_fn "templates_020" 0 "return `unterminated";
  case_fn "templates_021" 0 "return `${1`";
  case_fn "templates_022" 0 "return `${1}`";
  case_fn "templates_023" 0 "return `${ {a:1} }`";
  case_fn "templates_024" 0 "return `${`}`";
  case_fn "templates_025" 0 "return `${\"}\"}`";
  case_fn "templates_026" 0 "return `${1} ${2}`";
  case_fn "templates_027" 0 "return `a\nb`";
  case_fn "templates_028" 0 "return `a$b`";
  case_fn "templates_029" 0 "return `$$`";
  case_fn "templates_030" 0 "return `${1}${2}${3}`";
  case_fn "templates_031" 0 "return `x${nope}y`";
  case_fn "templates_032" 0 "return `${'a'}${'b'}`";
  ()
let section_4 () =
  case_fn "templates_033" 0 "let x = 5; return `x=${x}`";
  case_fn "templates_034" 0 "return `${[1,[2,null]]}`";
  case_fn "arith_000" 0 "return 1+2";
  case_fn "arith_001" 0 "return 1-2";
  case_fn "arith_002" 0 "return 2*3";
  case_fn "arith_003" 0 "return 7/2";
  case_fn "arith_004" 0 "return 7%3";
  case_fn "arith_005" 0 "return -7%3";
  case_fn "arith_006" 0 "return 7%-3";
  case_fn "arith_007" 0 "return 5.5%2";
  case_fn "arith_008" 0 "return 5%0";
  case_fn "arith_009" 0 "return 0/0";
  case_fn "arith_010" 0 "return 1/0";
  case_fn "arith_011" 0 "return -1/0";
  case_fn "arith_012" 0 "return 0/-1";
  case_fn "arith_013" 0 "return 1+2*3";
  case_fn "arith_014" 0 "return (1+2)*3";
  case_fn "arith_015" 0 "return 10-4-3";
  case_fn "arith_016" 0 "return 100/10/2";
  case_fn "arith_017" 0 "return 2*3%4";
  case_fn "arith_018" 0 "return 1+2<4";
  case_fn "arith_019" 0 "return 'a'+1";
  case_fn "arith_020" 0 "return 1+'a'";
  case_fn "arith_021" 0 "return 'a'+'b'";
  case_fn "arith_022" 0 "return true+1";
  case_fn "arith_023" 0 "return null+1";
  case_fn "arith_024" 0 "return []+1";
  case_fn "arith_025" 0 "return [1,2]+3";
  case_fn "arith_026" 0 "return {}+1";
  case_fn "arith_027" 0 "return '5'-2";
  case_fn "arith_028" 0 "return '5'*2";
  case_fn "arith_029" 0 "return '5'/2";
  case_fn "arith_030" 0 "return ''*1";
  case_fn "arith_031" 0 "return ' '*1";
  case_fn "arith_032" 0 "return '0x10'*1";
  case_fn "arith_033" 0 "return '1_000'*1";
  case_fn "arith_034" 0 "return 'inf'*1";
  case_fn "arith_035" 0 "return '-inf'*1";
  case_fn "arith_036" 0 "return 'Infinity'*1";
  case_fn "arith_037" 0 "return 'nan'*1";
  ()
let section_5 () =
  case_fn "arith_038" 0 "return '-nan'*1";
  case_fn "arith_039" 0 "return ' 12 '*1";
  case_fn "arith_040" 0 "return '12a'*1";
  case_fn "arith_041" 0 "return 'a12'*1";
  case_fn "arith_042" 0 "return '.5'*1";
  case_fn "arith_043" 0 "return '5.'*1";
  case_fn "arith_044" 0 "return '+5'*1";
  case_fn "arith_045" 0 "return '0b101'*1";
  case_fn "arith_046" 0 "return '0o17'*1";
  case_fn "arith_047" 0 "return true*5";
  case_fn "arith_048" 0 "return false+false";
  case_fn "arith_049" 0 "return null*5";
  case_fn "arith_050" 0 "return [5]*2";
  case_fn "arith_051" 0 "return [[5]]*1";
  case_fn "arith_052" 0 "return '1e3'*1";
  case_fn "arith_053" 0 "return '1e999'*1";
  case_fn "arith_054" 0 "return 9007199254740991+1";
  case_fn "arith_055" 0 "return 9007199254740991+2";
  case_fn "arith_056" 0 "return 0.1+0.2";
  case_fn "arith_057" 0 "return 1e100*10";
  case_fn "arith_058" 0 "return 1e308*10";
  case_fn "arith_059" 0 "return 5e-324/2";
  case_fn "arith_060" 0 "return -5e-324";
  case_fn "arith_061" 0 "return 2**3";
  case_fn "arith_062" 0 "return 5//2";
  case_fn "arith_063" 0 "return 5/*c*/+2";
  case_fn "arith_064" 0 "return 1 + //c\n2";
  case_fn "arith_065" 0 "return '3' + 4 + 5";
  case_fn "arith_066" 0 "return 3 + 4 + '5'";
  case_fn "arith_067" 0 "return [1] + [2]";
  case_fn "arith_068" 0 "return {} + {}";
  case_fn "arith_069" 0 "return 'x' - 1";
  case_fn "arith_070" 0 "return 1 - 'x'";
  case_fn "arith_071" 0 "return 'x' * 'y'";
  case_fn "arith_072" 0 "return null + null";
  case_fn "arith_073" 0 "return undefined + 1";
  case_fn "arith_074" 0 "return true + 'x'";
  case_fn "arith_075" 0 "return 10 % 3 % 2";
  case_fn "arith_076" 0 "return 2 * 3 / 4";
  case_fn "arith_077" 0 "return 1 / 3";
  ()
let section_6 () =
  case_fn "unary_000" 0 "return !true";
  case_fn "unary_001" 0 "return !0";
  case_fn "unary_002" 0 "return !1";
  case_fn "unary_003" 0 "return !''";
  case_fn "unary_004" 0 "return !'a'";
  case_fn "unary_005" 0 "return !null";
  case_fn "unary_006" 0 "return ![]";
  case_fn "unary_007" 0 "return !{}";
  case_fn "unary_008" 0 "return !!5";
  case_fn "unary_009" 0 "return -5";
  case_fn "unary_010" 0 "return -'5'";
  case_fn "unary_011" 0 "return -true";
  case_fn "unary_012" 0 "return -null";
  case_fn "unary_013" 0 "return -[]";
  case_fn "unary_014" 0 "return -'x'";
  case_fn "unary_015" 0 "return +5";
  case_fn "unary_016" 0 "return +'5'";
  case_fn "unary_017" 0 "return +true";
  case_fn "unary_018" 0 "return +null";
  case_fn "unary_019" 0 "return +[]";
  case_fn "unary_020" 0 "return +''";
  case_fn "unary_021" 0 "return typeof 1";
  case_fn "unary_022" 0 "return typeof 1.5";
  case_fn "unary_023" 0 "return typeof 's'";
  case_fn "unary_024" 0 "return typeof true";
  case_fn "unary_025" 0 "return typeof null";
  case_fn "unary_026" 0 "return typeof undefined";
  case_fn "unary_027" 0 "return typeof []";
  case_fn "unary_028" 0 "return typeof {}";
  case_fn "unary_029" 0 "return typeof typeof 1";
  case_fn "unary_030" 0 "return typeof nope";
  case_fn "unary_031" 0 "return - -5";
  case_fn "unary_032" 0 "return !-1";
  case_fn "unary_033" 0 "return typeof -1";
  case_fn "unary_034" 0 "return -typeof 1";
  case_fn "unary_035" 0 "return + + '3'";
  case_fn "unary_036" 0 "return typeof input";
  case_fn "unary_037" 0 "return !input";
  case_fn "unary_038" 0 "return -input";
  case_fn "compare_000" 0 "return 1<2";
  ()
let section_7 () =
  case_fn "compare_001" 0 "return 2<1";
  case_fn "compare_002" 0 "return 1<=1";
  case_fn "compare_003" 0 "return 1>=2";
  case_fn "compare_004" 0 "return '10'<'9'";
  case_fn "compare_005" 0 "return 'a'<'b'";
  case_fn "compare_006" 0 "return null<1";
  case_fn "compare_007" 0 "return true>false";
  case_fn "compare_008" 0 "return []<1";
  case_fn "compare_009" 0 "return 1===1";
  case_fn "compare_010" 0 "return 1===1.0";
  case_fn "compare_011" 0 "return 1=='1'";
  case_fn "compare_012" 0 "return 1!=2";
  case_fn "compare_013" 0 "return 1!==1";
  case_fn "compare_014" 0 "return null===null";
  case_fn "compare_015" 0 "return undefined===null";
  case_fn "compare_016" 0 "return undefined===undefined";
  case_fn "compare_017" 0 "return [1,2]===[1,2]";
  case_fn "compare_018" 0 "return {a:1}==={a:1}";
  case_fn "compare_019" 0 "return {a:1,b:2}==={b:2,a:1}";
  case_fn "compare_020" 0 "return 0/0===0/0";
  case_fn "compare_021" 0 "return 0===-0";
  case_fn "compare_022" 0 "return JSON.parse('-0.0')===0";
  case_fn "compare_023" 0 "return JSON.parse('-0.0')===JSON.parse('0.0')";
  case_fn "compare_024" 0 "return JSON.parse('1.0')===1";
  case_fn "compare_025" 0 "return 'a'==='a'";
  case_fn "compare_026" 0 "return true===1";
  case_fn "compare_027" 0 "return null===false";
  case_fn "compare_028" 0 "return [null]===[null]";
  case_fn "compare_029" 0 "return [[1]]===[[1]]";
  case_fn "compare_030" 0 "return {a:[1]}==={a:[1]}";
  case_fn "compare_031" 0 "return 1<2<3";
  case_fn "compare_032" 0 "return 3>2>1";
  case_fn "compare_033" 0 "return 1===1===true";
  case_fn "compare_034" 0 "return 2>=2";
  case_fn "compare_035" 0 "return '2'>1";
  case_fn "compare_036" 0 "return null<=null";
  case_fn "compare_037" 0 "return [1]===[1,2]";
  case_fn "compare_038" 0 "return {a:1,a:2}==={a:1,a:2}";
  case_fn "compare_039" 0 "return {a:1,a:2}==={a:2,a:1}";
  case_fn "compare_040" 0 "return ''===false";
  ()
let section_8 () =
  case_fn "logic_000" 0 "return true&&1";
  case_fn "logic_001" 0 "return false&&nope";
  case_fn "logic_002" 0 "return true||nope";
  case_fn "logic_003" 0 "return false||2";
  case_fn "logic_004" 0 "return 0||'x'";
  case_fn "logic_005" 0 "return ''||'x'";
  case_fn "logic_006" 0 "return 'a'&&'b'";
  case_fn "logic_007" 0 "return null&&1";
  case_fn "logic_008" 0 "return null||1";
  case_fn "logic_009" 0 "return 1&&2&&3";
  case_fn "logic_010" 0 "return 0||0||3";
  case_fn "logic_011" 0 "return null??1";
  case_fn "logic_012" 0 "return false??1";
  case_fn "logic_013" 0 "return 0??1";
  case_fn "logic_014" 0 "return ''??1";
  case_fn "logic_015" 0 "return undefined??1";
  case_fn "logic_016" 0 "return null??null??3";
  case_fn "logic_017" 0 "return 1??nope";
  case_fn "logic_018" 0 "return null??nope";
  case_fn "logic_019" 0 "return null ?? 1 || 2";
  case_fn "logic_020" 0 "return 0 || null ?? 2";
  case_fn "logic_021" 0 "return false || 0 ?? 2";
  case_fn "logic_022" 0 "return 1 || 2 ?? 3";
  case_fn "logic_023" 0 "return 0 ?? 1 || 2";
  case_fn "logic_024" 0 "return null ?? false || 3";
  case_fn "logic_025" 0 "return true||false&&false";
  case_fn "logic_026" 0 "return false&&true||true";
  case_fn "logic_027" 0 "return 1+2===3&&4>3";
  case_fn "logic_028" 0 "return []&&1";
  case_fn "logic_029" 0 "return {}||1";
  case_fn "logic_030" 0 "return 0/0||1";
  case_fn "logic_031" 0 "return 0/0??1";
  case_fn "logic_032" 0 "return 0/0&&1";
  case_fn "ternary_000" 0 "return true?1:2";
  case_fn "ternary_001" 0 "return false?1:2";
  case_fn "ternary_002" 0 "return 0?1:2";
  case_fn "ternary_003" 0 "return 'x'?1:2";
  case_fn "ternary_004" 0 "return null?1:nope";
  case_fn "ternary_005" 0 "return true?nope:2";
  case_fn "ternary_006" 0 "return true?1:false?2:3";
  ()
let section_9 () =
  case_fn "ternary_007" 0 "return false?1:false?2:3";
  case_fn "ternary_008" 0 "return true?false?1:2:3";
  case_fn "ternary_009" 0 "return 1<2?'a':'b'";
  case_fn "ternary_010" 0 "return (true?1:2)+10";
  case_fn "ternary_011" 0 "return true?1:2+3";
  case_fn "ternary_012" 0 "return null??true?1:2";
  case_fn "ternary_013" 0 "return false?1:2?3:4";
  case_fn "ternary_014" 0 "return 1?2:3?4:5";
  case_fn "access_000" 0 "return {a:1}.a";
  case_fn "access_001" 0 "return {a:1}.b";
  case_fn "access_002" 0 "return {}.length";
  case_fn "access_003" 0 "return [1,2,3].length";
  case_fn "access_004" 0 "return [].length";
  case_fn "access_005" 0 "return 'hello'.length";
  case_fn "access_006" 0 "return ''.length";
  case_fn "access_007" 0 "return (5).length";
  case_fn "access_008" 0 "return true.length";
  case_fn "access_009" 0 "return null.length";
  case_fn "access_010" 0 "return null?.length";
  case_fn "access_011" 0 "return undefined?.x";
  case_fn "access_012" 0 "return {a:{b:2}}.a.b";
  case_fn "access_013" 0 "return {a:null}.a.b";
  case_fn "access_014" 0 "return {a:null}.a?.b";
  case_fn "access_015" 0 "return {a:null}?.a.b";
  case_fn "access_016" 0 "return {a:null}?.a?.b";
  case_fn "access_017" 0 "return [10,20][0]";
  case_fn "access_018" 0 "return [10,20][1]";
  case_fn "access_019" 0 "return [10,20][2]";
  case_fn "access_020" 0 "return [10,20][-1]";
  case_fn "access_021" 0 "return [10,20,30][1.9]";
  case_fn "access_022" 0 "return [10,20]['1']";
  case_fn "access_023" 0 "return [10,20][' 1 ']";
  case_fn "access_024" 0 "return [10,20][true]";
  case_fn "access_025" 0 "return [10,20][null]";
  case_fn "access_026" 0 "return [10,20][[]]";
  case_fn "access_027" 0 "return [10,20][{}]";
  case_fn "access_028" 0 "return [10,20]['x']";
  case_fn "access_029" 0 "return [10,20][1e30]";
  case_fn "access_030" 0 "return [10,20][-1e30]";
  case_fn "access_031" 0 "return 'abc'[0]";
  ()
let section_10 () =
  case_fn "access_032" 0 "return 'abc'[2]";
  case_fn "access_033" 0 "return 'abc'[3]";
  case_fn "access_034" 0 "return 'abc'[-1]";
  case_fn "access_035" 0 "return 'abc'['1']";
  case_fn "access_036" 0 "return 'abc'[[]]";
  case_fn "access_037" 0 "return {a:1}['a']";
  case_fn "access_038" 0 "return {a:1}[1]";
  case_fn "access_039" 0 "return {'1':9}[1]";
  case_fn "access_040" 0 "return {'1':9}['1']";
  case_fn "access_041" 0 "return (5)[0]";
  case_fn "access_042" 0 "return true[0]";
  case_fn "access_043" 0 "return null[0]";
  case_fn "access_044" 0 "return null?.[0]";
  case_fn "access_045" 0 "return null[nope]";
  case_fn "access_046" 0 "return null?.[nope]";
  case_fn "access_047" 0 "return [1][nope]";
  case_fn "access_048" 0 "return nope.x";
  case_fn "access_049" 0 "return nope[0]";
  case_fn "access_050" 0 "return {a:1}.a()";
  case_fn "access_051" 0 "return [1,2].length()";
  case_fn "access_052" 0 "return 'abc'.length()";
  case_fn "access_053" 0 "return {length:5}.length";
  case_fn "access_054" 0 "return [1,2].foo";
  case_fn "access_055" 0 "return 'abc'.foo";
  case_fn "access_056" 0 "return {a:1}?.a";
  case_fn "access_057" 0 "return [[1,2],[3]][0][1]";
  case_fn "access_058" 0 "return {a:[{b:7}]}.a[0].b";
  case_fn "access_059" 0 "return {a:1}['a'+'']";
  case_fn "access_060" 0 "return [1,2][0+1]";
  case_fn "access_061" 0 "return 'abc'?.length";
  case_fn "access_062" 0 "return null?.x.y";
  case_fn "access_063" 0 "return null?.x?.y";
  case_fn "access_064" 0 "return {a:undefined}.a";
  case_fn "literals_000" 0 "return []";
  case_fn "literals_001" 0 "return [1,2,3]";
  case_fn "literals_002" 0 "return [1,]";
  case_fn "literals_003" 0 "return [1,,2]";
  case_fn "literals_004" 0 "return [,]";
  case_fn "literals_005" 0 "return {}";
  case_fn "literals_006" 0 "return {a:1}";
  ()
let section_11 () =
  case_fn "literals_007" 0 "return {a:1,}";
  case_fn "literals_008" 0 "return {'a':1}";
  case_fn "literals_009" 0 "return {\"a\":1}";
  case_fn "literals_010" 0 "return {a:1,b:2}";
  case_fn "literals_011" 0 "return {a:1,a:2}";
  case_fn "literals_012" 0 "return {a:1,a:2}.a";
  case_fn "literals_013" 0 "let x = 5; return {x}";
  case_fn "literals_014" 0 "return {x}";
  case_fn "literals_015" 0 "return {true:1}";
  case_fn "literals_016" 0 "return {true}";
  case_fn "literals_017" 0 "return {null:1}.null";
  case_fn "literals_018" 0 "return {const:1}.const";
  case_fn "literals_019" 0 "return {1:'a'}";
  case_fn "literals_020" 0 "return {1.5:'a'}";
  case_fn "literals_021" 0 "return {1e21:'a'}";
  case_fn "literals_022" 0 "return {0:'z'}";
  case_fn "literals_023" 0 "return {'':1}['']";
  case_fn "literals_024" 0 "return {a:{b:{c:1}}}";
  case_fn "literals_025" 0 "return [1,[2,[3]]]";
  case_fn "literals_026" 0 "return {a:1 b:2}";
  case_fn "literals_027" 0 "let a = 9; return {a}";
  case_fn "literals_028" 0 "return {[1]:2}";
  case_fn "literals_029" 0 "return {...{a:1}}";
  case_fn "literals_030" 0 "return [...[1]]";
  case_fn "literals_031" 0 "return [1 2]";
  case_fn "literals_032" 0 "return {a:}";
  case_fn "literals_033" 0 "return {:1}";
  case_fn "literals_034" 0 "return {a:1,,b:2}";
  case_fn "literals_035" 0 "return {undefined:1}.undefined";
  case_fn "literals_036" 0 "return [true,false,null,undefined]";
  case_fn "math_000" 0 "return Math.max(1,2,3)";
  case_fn "math_001" 0 "return Math.max()";
  case_fn "math_002" 0 "return Math.max(5)";
  case_fn "math_003" 0 "return Math.max(1,0/0)";
  case_fn "math_004" 0 "return Math.max(0/0,1)";
  case_fn "math_005" 0 "return Math.min(1,0/0)";
  case_fn "math_006" 0 "return Math.min(0/0,1)";
  case_fn "math_007" 0 "return Math.min()";
  case_fn "math_008" 0 "return Math.min(3,1,2)";
  case_fn "math_009" 0 "return Math.floor(1.9)";
  ()
let section_12 () =
  case_fn "math_010" 0 "return Math.floor(-1.1)";
  case_fn "math_011" 0 "return Math.ceil(1.1)";
  case_fn "math_012" 0 "return Math.ceil(-1.9)";
  case_fn "math_013" 0 "return Math.round(2.5)";
  case_fn "math_014" 0 "return Math.round(-2.5)";
  case_fn "math_015" 0 "return Math.round(2.4)";
  case_fn "math_016" 0 "return Math.round(-0.5)";
  case_fn "math_017" 0 "return Math.round(0.5)";
  case_fn "math_018" 0 "return Math.round(-0.4)";
  case_fn "math_019" 0 "return Math.abs(-5)";
  case_fn "math_020" 0 "return Math.abs(5)";
  case_fn "math_021" 0 "return Math.abs(0/0)";
  case_fn "math_022" 0 "return Math.abs()";
  case_fn "math_023" 0 "return Math.floor()";
  case_fn "math_024" 0 "return Math.floor('2.7')";
  case_fn "math_025" 0 "return Math.max('3',2)";
  case_fn "math_026" 0 "return Math.max(null,1)";
  case_fn "math_027" 0 "return Math.max(true,false)";
  case_fn "math_028" 0 "return Math.floor(1e21)";
  case_fn "math_029" 0 "return Math.round(123.456)";
  case_fn "math_030" 0 "return Math.sqrt(4)";
  case_fn "math_031" 0 "return Math.PI";
  case_fn "math_032" 0 "return Math.max";
  case_fn "math_033" 0 "return Math?.max(1,2)";
  case_fn "math_034" 0 "return Math?.sqrt(4)";
  case_fn "math_035" 0 "let Math = {max:5}; return Math.max(1,2)";
  case_fn "math_036" 0 "let Math = {}; return Math.max";
  case_fn "math_037" 0 "return Math.max(1,nope)";
  case_fn "math_038" 0 "return Math.floor(1.5,2)";
  case_fn "math_039" 0 "return math.max(1)";
  case_fn "math_040" 0 "return MATH.max(1)";
  case_fn "math_041" 0 "return Math.ceil(-0.5)";
  case_fn "math_042" 0 "return Math.floor(-0.5)";
  case_fn "math_043" 0 "return Math.round(4503599627370496.5)";
  case_fn "math_044" 0 "return Math.abs(-0)";
  case_fn "math_045" 0 "return Math.max(-1,-2)";
  case_fn "math_046" 0 "return Math.min(1e999,1)";
  case_fn "math_047" 0 "return Math.max(1e999,1)";
  case_fn "json_000" 0 "return JSON.stringify(1)";
  case_fn "json_001" 0 "return JSON.stringify('a')";
  ()
let section_13 () =
  case_fn "json_002" 0 "return JSON.stringify(true)";
  case_fn "json_003" 0 "return JSON.stringify(null)";
  case_fn "json_004" 0 "return JSON.stringify(undefined)";
  case_fn "json_005" 0 "return JSON.stringify([1,'a',null])";
  case_fn "json_006" 0 "return JSON.stringify({a:1,b:[2]})";
  case_fn "json_007" 0 "return JSON.stringify({})";
  case_fn "json_008" 0 "return JSON.stringify([])";
  case_fn "json_009" 0 "return JSON.stringify(1.5)";
  case_fn "json_010" 0 "return JSON.stringify(1e21)";
  case_fn "json_011" 0 "return JSON.stringify(0/0)";
  case_fn "json_012" 0 "return JSON.stringify(1/0)";
  case_fn "json_013" 0 "return JSON.stringify(-1/0)";
  case_fn "json_014" 0 "return JSON.stringify()";
  case_fn "json_015" 0 "return JSON.stringify(1,2)";
  case_fn "json_016" 0 "return JSON.stringify('a\"b\\\\c\\nd')";
  case_fn "json_017" 0 "return JSON.stringify('\\u0001\\u001f\\u007f')";
  case_fn "json_018" 0 "return JSON.stringify({a:1,a:2})";
  case_fn "json_019" 0 "return JSON.stringify({a:{b:[1,{c:null}]}})";
  case_fn "json_020" 0 "return JSON.stringify(nope)";
  case_fn "json_021" 0 "return JSON?.stringify(1)";
  case_fn "json_022" 0 "return JSON.foo(1)";
  case_fn "json_023" 0 "return JSON.parse('1')";
  case_fn "json_024" 0 "return JSON.parse('\"a\"')";
  case_fn "json_025" 0 "return JSON.parse('true')";
  case_fn "json_026" 0 "return JSON.parse('null')";
  case_fn "json_027" 0 "return JSON.parse('[1,2]')";
  case_fn "json_028" 0 "return JSON.parse('{\"a\":1}')";
  case_fn "json_029" 0 "return JSON.parse(' 1 ')";
  case_fn "json_030" 0 "return JSON.parse('')";
  case_fn "json_031" 0 "return JSON.parse(' ')";
  case_fn "json_032" 0 "return JSON.parse('{')";
  case_fn "json_033" 0 "return JSON.parse('[1,]')";
  case_fn "json_034" 0 "return JSON.parse('{\"a\":1,}')";
  case_fn "json_035" 0 "return JSON.parse('//c\\n1')";
  case_fn "json_036" 0 "return JSON.parse('/*c*/1')";
  case_fn "json_037" 0 "return JSON.parse('/* unterminated')";
  case_fn "json_038" 0 "return JSON.parse(\"'a'\")";
  case_fn "json_039" 0 "return JSON.parse('{a:1}')";
  case_fn "json_040" 0 "return JSON.parse('01')";
  case_fn "json_041" 0 "return JSON.parse('1.')";
  ()
let section_14 () =
  case_fn "json_042" 0 "return JSON.parse('.5')";
  case_fn "json_043" 0 "return JSON.parse('+1')";
  case_fn "json_044" 0 "return JSON.parse('1e')";
  case_fn "json_045" 0 "return JSON.parse('1e+')";
  case_fn "json_046" 0 "return JSON.parse('-')";
  case_fn "json_047" 0 "return JSON.parse('tru')";
  case_fn "json_048" 0 "return JSON.parse('truex')";
  case_fn "json_049" 0 "return JSON.parse('null null')";
  case_fn "json_050" 0 "return JSON.parse('[1 2]')";
  case_fn "json_051" 0 "return JSON.parse('{\"a\" 1}')";
  case_fn "json_052" 0 "return JSON.parse('{\"a\":}')";
  case_fn "json_053" 0 "return JSON.parse('\"unterminated')";
  case_fn "json_054" 0 "return JSON.parse('\"bad\\x\"')";
  case_fn "json_055" 0 "return JSON.parse('\"\\u0041\"')";
  case_fn "json_056" 0 "return JSON.parse('\"\\ud83d\\ude00\"')";
  case_fn "json_057" 0 "return JSON.parse('\"\\ud800\"')";
  case_fn "json_058" 0 "return JSON.parse('\"\\udc00\"')";
  case_fn "json_059" 0 "return JSON.parse('\"\\ud800A\"')";
  case_fn "json_060" 0 "return JSON.parse('\"a\rb\"')";
  case_fn "json_061" 0 "return JSON.parse('\xef\xbb\xbf1')";
  case_fn "json_062" 0 "return JSON.parse('{\"a\":1,\"a\":2}')";
  case_fn "json_063" 0 "return JSON.parse(1)";
  case_fn "json_064" 0 "return JSON.parse()";
  case_fn "json_065" 0 "return JSON.parse(null)";
  case_fn "json_066" 0 "return JSON.parse(true)";
  case_fn "json_067" 0 "return JSON.parse('1', nope)";
  case_fn "json_068" 0 "return JSON.parse('1.0')";
  case_fn "json_069" 0 "return JSON.parse('-0')";
  case_fn "json_070" 0 "return JSON.parse('-0.0')";
  case_fn "json_071" 0 "return JSON.parse('1e2')";
  case_fn "json_072" 0 "return JSON.parse('4611686018427387903')";
  case_fn "json_073" 0 "return JSON.parse('4611686018427387904')";
  case_fn "json_074" 0 "return JSON.parse('-4611686018427387904')";
  case_fn "json_075" 0 "return JSON.parse('99999999999999999999')";
  case_fn "json_076" 0 "return JSON.parse('5e-324')";
  case_fn "json_077" 0 "return JSON.parse('1e999')";
  case_fn "json_078" 0 "return JSON.parse('[}')";
  case_fn "json_079" 0 "return JSON.parse('{]')";
  case_fn "json_080" 0 "return JSON.parse('\"\\u12\"')";
  case_fn "json_081" 0 "return JSON.parse('\"\\uZZZZ\"')";
  ()
let section_15 () =
  case_fn "json_082" 0 "return JSON.parse('[1,')";
  case_fn "json_083" 0 "return JSON.parse('{\"a\":1')";
  case_fn "json_084" 0 "return JSON.parse('nul')";
  case_fn "json_085" 0 "return JSON.parse('fals')";
  case_fn "json_086" 0 "return JSON.parse('nan')";
  case_fn "json_087" 0 "return JSON.parse('Infinity')";
  case_fn "json_088" 0 "return JSON.parse('0x10')";
  case_fn "json_089" 0 "return JSON.parse('[1]]')";
  case_fn "json_090" 0 "return JSON.parse('}')";
  case_fn "json_091" 0 "return JSON.parse(']')";
  case_fn "json_092" 0 "return JSON.parse(':')";
  case_fn "json_093" 0 "return JSON.parse(',')";
  case_fn "json_094" 0 "return JSON.parse('[1,2,]')";
  case_fn "json_095" 0 "return JSON.parse('{\"a\":[1,{\"b\":2}],\"c\":null}')";
  case_fn "json_096" 0 "return JSON.parse('[[[[1]]]]')";
  case_fn "json_097" 0 "return JSON.stringify(JSON.parse('[1,2.0,\"x\"]'))";
  case_fn "builtins_000" 0 "return String(1)";
  case_fn "builtins_001" 0 "return String(1.5)";
  case_fn "builtins_002" 0 "return String(null)";
  case_fn "builtins_003" 0 "return String(undefined)";
  case_fn "builtins_004" 0 "return String(true)";
  case_fn "builtins_005" 0 "return String([1,null,2])";
  case_fn "builtins_006" 0 "return String({})";
  case_fn "builtins_007" 0 "return String()";
  case_fn "builtins_008" 0 "return String(1e21)";
  case_fn "builtins_009" 0 "return String(0/0)";
  case_fn "builtins_010" 0 "return String(1/0)";
  case_fn "builtins_011" 0 "return String(JSON.parse('-0.0'))";
  case_fn "builtins_012" 0 "return String(123456789.123456789)";
  case_fn "builtins_013" 0 "return Number('42')";
  case_fn "builtins_014" 0 "return Number(' 42 ')";
  case_fn "builtins_015" 0 "return Number('')";
  case_fn "builtins_016" 0 "return Number('x')";
  case_fn "builtins_017" 0 "return Number(true)";
  case_fn "builtins_018" 0 "return Number(null)";
  case_fn "builtins_019" 0 "return Number([])";
  case_fn "builtins_020" 0 "return Number([5])";
  case_fn "builtins_021" 0 "return Number()";
  case_fn "builtins_022" 0 "return Number('0x10')";
  case_fn "builtins_023" 0 "return Boolean(1)";
  ()
let section_16 () =
  case_fn "builtins_024" 0 "return Boolean(0)";
  case_fn "builtins_025" 0 "return Boolean('')";
  case_fn "builtins_026" 0 "return Boolean('false')";
  case_fn "builtins_027" 0 "return Boolean([])";
  case_fn "builtins_028" 0 "return Boolean(null)";
  case_fn "builtins_029" 0 "return Boolean()";
  case_fn "builtins_030" 0 "return String(1,2)";
  case_fn "builtins_031" 0 "let String = 5; return String(1)";
  case_fn "builtins_032" 0 "let String = 5; return String";
  case_fn "builtins_033" 0 "return String?.(1)";
  case_fn "builtins_034" 0 "return Number('1_000')";
  case_fn "builtins_035" 0 "return Number('inf')";
  case_fn "builtins_036" 0 "return String([null,null])";
  case_fn "builtins_037" 0 "return String([[null]])";
  case_fn "builtins_038" 0 "return String([1,[2,[3]]])";
  case_fn "builtins_039" 0 "return Number('0b101')";
  case_fn "builtins_040" 0 "return Boolean('0')";
  case_fn "builtins_041" 0 "return foo(1)";
  case_fn "builtins_042" 0 "return foo(nope)";
  case_fn "builtins_043" 0 "return (1)()";
  case_fn "builtins_044" 0 "return 'x'()";
  case_fn "builtins_045" 0 "let f = 1; return f()";
  case_fn "stmts_000" 0 "let a = 1; return a";
  case_fn "stmts_001" 0 "const a = 1; return a";
  case_fn "stmts_002" 0 "var a = 1; return a";
  case_fn "stmts_003" 0 "let a = 1; let a = 2; return a";
  case_fn "stmts_004" 0 "a = 5; return a";
  case_fn "stmts_005" 0 "let a = 1; a = 2; return a";
  case_fn "stmts_006" 0 "let a = 10; a += 5; a -= 3; a *= 2; a /= 4; return a";
  case_fn "stmts_007" 0 "let a = 'x'; a += 1; return a";
  case_fn "stmts_008" 0 "let a = 1; a += 'x'; return a";
  case_fn "stmts_009" 0 "x += 1; return x";
  case_fn "stmts_010" 0 "x -= 1; return x";
  case_fn "stmts_011" 0 "x *= 2; return x";
  case_fn "stmts_012" 0 "x /= 0; return x";
  case_fn "stmts_013" 0 "x += 'a'; return x";
  case_fn "stmts_014" 0 "let a = 1; a %= 2; return a";
  case_fn "stmts_015" 0 "let a = 1; a++; return a";
  case_fn "stmts_016" 0 "let a = 1; ++a; return a";
  case_fn "stmts_017" 0 "let a;";
  ()
let section_17 () =
  case_fn "stmts_018" 0 "let = 1";
  case_fn "stmts_019" 0 "let 1 = 2";
  case_fn "stmts_020" 0 "const a = 1, b = 2; return a";
  case_fn "stmts_021" 0 "let a = 1 let b = 2 return a + b";
  case_fn "stmts_022" 0 "return 1 2";
  case_fn "stmts_023" 0 "1; return 2";
  case_fn "stmts_024" 0 "nope; return 2";
  case_fn "stmts_025" 0 "return 1; nope";
  case_fn "stmts_026" 0 "return 1; }";
  case_fn "stmts_027" 0 "let a = 1; a = a + 1; return a";
  case_fn "stmts_028" 0 "let a = {x:1}; a.x = 2; return a";
  case_fn "stmts_029" 0 "let a = [1]; a[0] = 2; return a";
  case_fn "stmts_030" 0 "let input = 5; return input";
  case_fn "stmts_031" 0 "input = 5; return input";
  case_fn "stmts_032" 0 "let true = 5; return true";
  case_fn "stmts_033" 0 "let true = 5; return {true}";
  case_fn "stmts_034" 0 "true = 5; return {true}";
  case_fn "stmts_035" 0 "let null = 5; return {null}";
  case_fn "stmts_036" 0 "let const = 5; return {const}";
  case_fn "stmts_037" 0 "let if = 5; return {if}";
  case_fn "stmts_038" 0 "typeof = 5; return typeof 1";
  case_fn "stmts_039" 0 "typeof = 5; return {typeof}";
  case_fn "stmts_040" 0 "else = 5; return else";
  case_fn "stmts_041" 0 "return = 5";
  case_fn "stmts_042" 0 "let f = x => x; return f";
  case_fn "stmts_043" 0 "return function(){}";
  case_fn "stmts_044" 0 "class Foo {}";
  case_fn "stmts_045" 0 "for (let i = 0;;) {}";
  case_fn "stmts_046" 0 "while (true) {}";
  case_fn "stmts_047" 0 "return new Foo()";
  case_fn "stmts_048" 0 "let a = 1; { let a = 2; } return a";
  case_fn "stmts_049" 0 "{ let a = 5; } return a";
  case_fn "stmts_050" 0 "let a = 1; { a = 2; } return a";
  case_fn "ifblock_000" 0 "if (true) return 1; return 2";
  case_fn "ifblock_001" 0 "if (false) return 1; return 2";
  case_fn "ifblock_002" 0 "if (false) return 1; else return 2";
  case_fn "ifblock_003" 0 "if (0) return 1; else return 2";
  case_fn "ifblock_004" 0 "if ('x') return 1; else return 2";
  case_fn "ifblock_005" 0 "if (true) { let a = 5; } return a";
  case_fn "ifblock_006" 0 "{ let a = 5; return a; }";
  ()
let section_18 () =
  case_fn "ifblock_007" 0 "{ return 1; } return 2";
  case_fn "ifblock_008" 0 "if (true) if (false) return 1; else return 2";
  case_fn "ifblock_009" 0 "if (false) if (true) return 1; else return 2; return 3";
  case_fn "ifblock_010" 0 "else return 1";
  case_fn "ifblock_011" 0 "if true return 1";
  case_fn "ifblock_012" 0 "if (true) else return 1";
  case_fn "ifblock_013" 0 "if (true) {} return 3";
  case_fn "ifblock_014" 0 "if (true) { return 1; } else { return 2; }";
  case_fn "ifblock_015" 0 "{ { { return 7; } } }";
  case_fn "ifblock_016" 0 "{ return 1;";
  case_fn "ifblock_017" 0 "if (true) { return 1;";
  case_fn "ifblock_018" 0 "if (nope) return 1";
  case_fn "ifblock_019" 0 "if (true) return 1; else if (true) return 2; else return 3";
  case_fn "ifblock_020" 0 "if (false) return 1; else if (true) return 2; else return 3";
  case_fn "ifblock_021" 0 "let a = 0; if (true) a = 1; else a = 2; return a";
  case_fn "ifblock_022" 0 "if (true) { if (false) { return 1; } return 2; }";
  case_fn "ifblock_023" 0 ";;;if (true);;;return 1";
  case_fn "ifblock_024" 0 "if (true) ; return 1";
  case_fn "ifblock_025" 0 "if (false) ; else return 2";
  case_fn "ifblock_026" 0 "{;}";
  case_fn "ifblock_027" 0 "{{}} return 1";
  case_fn "errors_000" 0 "@";
  case_fn "errors_001" 0 "#";
  case_fn "errors_002" 0 "\\";
  case_fn "errors_003" 0 "return @";
  case_fn "errors_004" 0 "return 1 +";
  case_fn "errors_005" 0 "return (1";
  case_fn "errors_006" 0 "return 1)";
  case_fn "errors_007" 0 "return [1";
  case_fn "errors_008" 0 "return {a:1";
  case_fn "errors_009" 0 "return a.";
  case_fn "errors_010" 0 "return a?.";
  case_fn "errors_011" 0 "return a?.()";
  case_fn "errors_012" 0 "return a[";
  case_fn "errors_013" 0 "return a[1";
  case_fn "errors_014" 0 "return f(";
  case_fn "errors_015" 0 "return f(1,";
  case_fn "errors_016" 0 "return f(,)";
  case_fn "errors_017" 0 "return ? 1";
  case_fn "errors_018" 0 "return 1 ? 2";
  ()
let section_19 () =
  case_fn "errors_019" 0 "return 1 ? 2 :";
  case_fn "errors_020" 0 "return :";
  case_fn "errors_021" 0 "return ,";
  case_fn "errors_022" 0 "return ...";
  case_fn "errors_023" 0 "return =>";
  case_fn "errors_024" 0 "let a = ;";
  case_fn "errors_025" 0 "if () return 1";
  case_fn "errors_026" 0 "return 'unterminated";
  case_fn "errors_027" 0 "return `unterminated";
  case_fn "errors_028" 0 "return `${1`";
  case_fn "errors_029" 0 "return 1e+";
  case_fn "errors_030" 0 "return '\\ud800'";
  case_fn "errors_031" 0 "return '\\udc00'";
  case_fn "errors_032" 0 "return '\\uD83D\\uDE00'";
  case_fn "errors_033" 0 "return nope1 + nope2";
  case_fn "errors_034" 0 "return nope1 < nope2";
  case_fn "errors_035" 0 "return [nope1, nope2]";
  case_fn "errors_036" 0 "return {a: nope1, b: nope2}";
  case_fn "errors_037" 0 "return nope.x";
  case_fn "errors_038" 0 "let a = nope; return a";
  case_fn "errors_039" 0 "a = nope; return a";
  case_fn "errors_040" 0 "a += nope; return a";
  case_fn "errors_041" 0 "return Math.max(nope)";
  case_fn "errors_042" 0 "return JSON.stringify(nope)";
  case_fn "errors_043" 0 "return `${nope}`";
  case_fn "errors_044" 0 "if (nope) return 1; return 2";
  case_fn "errors_045" 0 "return 1; return nope";
  case_fn "errors_046" 0 "nope";
  case_fn "errors_047" 0 "return -nope";
  case_fn "errors_048" 0 "return !nope";
  case_fn "errors_049" 0 "return nope ? 1 : 2";
  case_fn "errors_050" 0 "return true ? nope : 2";
  case_fn "errors_051" 0 "return [1, nope, 3]";
  case_fn "misc_000" 0 "return '\\v5\\v' * 1";
  case_fn "misc_001" 0 "return '5\\v' * 1";
  case_fn "misc_002" 0 "return '\\f5\\f' * 1";
  case_fn "misc_003" 0 "return '5\\n' * 1";
  case_fn "misc_004" 0 "return '\xc2\xa05' * 1";
  case_fn "misc_005" 0 "return Number('  0x1p4 ')";
  case_fn "misc_006" 0 "return '0x1.8p1' * 1";
  ()
let section_20 () =
  case_fn "misc_007" 0 "return '1e5_0' * 1";
  case_fn "misc_008" 0 "return '_1' * 1";
  case_fn "misc_009" 0 "return '1_' * 1";
  case_fn "misc_010" 0 "return JSON.stringify({2:'b',1:'a'})";
  case_fn "misc_011" 0 "return `${ {a:{b:1}}.a.b }`";
  case_fn "misc_012" 0 "return true ? .5 : 2";
  case_fn "misc_013" 0 "return (1).toString";
  case_fn "misc_014" 0 "return 1 .toString";
  case_fn "misc_015" 0 "return 'abc'[1.5]";
  case_fn "misc_016" 0 "return {a:1}[true]";
  case_fn "misc_017" 0 "a += nope; return a";
  case_fn "misc_018" 0 "return JSON.parse('\\\"\\\\ud800\\\\ud800\\\"')";
  case_fn "misc_019" 0 "return JSON.parse('\\\"\\\\u0000\\\\u001f\\\"')";
  case_fn "misc_020" 0 "return [3,1,2].length + 'abc'.length";
  case_fn "misc_021" 0 "let o = {a:1}; return o.a + o['a']";
  case_fn "misc_022" 0 "return typeof Math";
  case_fn "misc_023" 0 "return typeof JSON";
  case_fn "misc_024" 0 "return Math";
  case_fn "misc_025" 0 "return JSON";
  case_fn "misc_026" 0 "return String";
  case_fn "misc_027" 0 "return Number";
  case_fn "misc_028" 0 "return Boolean";
  case_fn "misc_029" 29 "return input.state.count + input.items[1].id";
  case_fn "inputs_000" 0 "return input";
  case_fn "inputs_001" 0 "return typeof input";
  case_fn "inputs_002" 0 "return String(input)";
  case_fn "inputs_003" 0 "return JSON.stringify(input)";
  case_fn "inputs_004" 0 "return input + 1";
  case_fn "inputs_005" 0 "return input * 2";
  case_fn "inputs_006" 0 "return !input";
  case_fn "inputs_007" 0 "return input === input";
  case_fn "inputs_008" 0 "return input?.length";
  case_fn "inputs_009" 0 "return input[0]";
  case_fn "inputs_010" 0 "return input?.[0]";
  case_fn "inputs_011" 0 "return input ?? 'dflt'";
  case_fn "inputs_012" 0 "return Boolean(input)";
  case_fn "inputs_013" 0 "return Number(input)";
  case_fn "inputs_014" 1 "return input";
  case_fn "inputs_015" 1 "return typeof input";
  case_fn "inputs_016" 1 "return String(input)";
  ()
let section_21 () =
  case_fn "inputs_017" 1 "return JSON.stringify(input)";
  case_fn "inputs_018" 1 "return input + 1";
  case_fn "inputs_019" 1 "return input * 2";
  case_fn "inputs_020" 1 "return !input";
  case_fn "inputs_021" 1 "return input === input";
  case_fn "inputs_022" 1 "return input?.length";
  case_fn "inputs_023" 1 "return input[0]";
  case_fn "inputs_024" 1 "return input?.[0]";
  case_fn "inputs_025" 1 "return input ?? 'dflt'";
  case_fn "inputs_026" 1 "return Boolean(input)";
  case_fn "inputs_027" 1 "return Number(input)";
  case_fn "inputs_028" 2 "return input";
  case_fn "inputs_029" 2 "return typeof input";
  case_fn "inputs_030" 2 "return String(input)";
  case_fn "inputs_031" 2 "return JSON.stringify(input)";
  case_fn "inputs_032" 2 "return input + 1";
  case_fn "inputs_033" 2 "return input * 2";
  case_fn "inputs_034" 2 "return !input";
  case_fn "inputs_035" 2 "return input === input";
  case_fn "inputs_036" 2 "return input?.length";
  case_fn "inputs_037" 2 "return input[0]";
  case_fn "inputs_038" 2 "return input?.[0]";
  case_fn "inputs_039" 2 "return input ?? 'dflt'";
  case_fn "inputs_040" 2 "return Boolean(input)";
  case_fn "inputs_041" 2 "return Number(input)";
  case_fn "inputs_042" 3 "return input";
  case_fn "inputs_043" 3 "return typeof input";
  case_fn "inputs_044" 3 "return String(input)";
  case_fn "inputs_045" 3 "return JSON.stringify(input)";
  case_fn "inputs_046" 3 "return input + 1";
  case_fn "inputs_047" 3 "return input * 2";
  case_fn "inputs_048" 3 "return !input";
  case_fn "inputs_049" 3 "return input === input";
  case_fn "inputs_050" 3 "return input?.length";
  case_fn "inputs_051" 3 "return input[0]";
  case_fn "inputs_052" 3 "return input?.[0]";
  case_fn "inputs_053" 3 "return input ?? 'dflt'";
  case_fn "inputs_054" 3 "return Boolean(input)";
  case_fn "inputs_055" 3 "return Number(input)";
  case_fn "inputs_056" 4 "return input";
  ()
let section_22 () =
  case_fn "inputs_057" 4 "return typeof input";
  case_fn "inputs_058" 4 "return String(input)";
  case_fn "inputs_059" 4 "return JSON.stringify(input)";
  case_fn "inputs_060" 4 "return input + 1";
  case_fn "inputs_061" 4 "return input * 2";
  case_fn "inputs_062" 4 "return !input";
  case_fn "inputs_063" 4 "return input === input";
  case_fn "inputs_064" 4 "return input?.length";
  case_fn "inputs_065" 4 "return input[0]";
  case_fn "inputs_066" 4 "return input?.[0]";
  case_fn "inputs_067" 4 "return input ?? 'dflt'";
  case_fn "inputs_068" 4 "return Boolean(input)";
  case_fn "inputs_069" 4 "return Number(input)";
  case_fn "inputs_070" 5 "return input";
  case_fn "inputs_071" 5 "return typeof input";
  case_fn "inputs_072" 5 "return String(input)";
  case_fn "inputs_073" 5 "return JSON.stringify(input)";
  case_fn "inputs_074" 5 "return input + 1";
  case_fn "inputs_075" 5 "return input * 2";
  case_fn "inputs_076" 5 "return !input";
  case_fn "inputs_077" 5 "return input === input";
  case_fn "inputs_078" 5 "return input?.length";
  case_fn "inputs_079" 5 "return input[0]";
  case_fn "inputs_080" 5 "return input?.[0]";
  case_fn "inputs_081" 5 "return input ?? 'dflt'";
  case_fn "inputs_082" 5 "return Boolean(input)";
  case_fn "inputs_083" 5 "return Number(input)";
  case_fn "inputs_084" 6 "return input";
  case_fn "inputs_085" 6 "return typeof input";
  case_fn "inputs_086" 6 "return String(input)";
  case_fn "inputs_087" 6 "return JSON.stringify(input)";
  case_fn "inputs_088" 6 "return input + 1";
  case_fn "inputs_089" 6 "return input * 2";
  case_fn "inputs_090" 6 "return !input";
  case_fn "inputs_091" 6 "return input === input";
  case_fn "inputs_092" 6 "return input?.length";
  case_fn "inputs_093" 6 "return input[0]";
  case_fn "inputs_094" 6 "return input?.[0]";
  case_fn "inputs_095" 6 "return input ?? 'dflt'";
  case_fn "inputs_096" 6 "return Boolean(input)";
  ()
let section_23 () =
  case_fn "inputs_097" 6 "return Number(input)";
  case_fn "inputs_098" 7 "return input";
  case_fn "inputs_099" 7 "return typeof input";
  case_fn "inputs_100" 7 "return String(input)";
  case_fn "inputs_101" 7 "return JSON.stringify(input)";
  case_fn "inputs_102" 7 "return input + 1";
  case_fn "inputs_103" 7 "return input * 2";
  case_fn "inputs_104" 7 "return !input";
  case_fn "inputs_105" 7 "return input === input";
  case_fn "inputs_106" 7 "return input?.length";
  case_fn "inputs_107" 7 "return input[0]";
  case_fn "inputs_108" 7 "return input?.[0]";
  case_fn "inputs_109" 7 "return input ?? 'dflt'";
  case_fn "inputs_110" 7 "return Boolean(input)";
  case_fn "inputs_111" 7 "return Number(input)";
  case_fn "inputs_112" 8 "return input";
  case_fn "inputs_113" 8 "return typeof input";
  case_fn "inputs_114" 8 "return String(input)";
  case_fn "inputs_115" 8 "return JSON.stringify(input)";
  case_fn "inputs_116" 8 "return input + 1";
  case_fn "inputs_117" 8 "return input * 2";
  case_fn "inputs_118" 8 "return !input";
  case_fn "inputs_119" 8 "return input === input";
  case_fn "inputs_120" 8 "return input?.length";
  case_fn "inputs_121" 8 "return input[0]";
  case_fn "inputs_122" 8 "return input?.[0]";
  case_fn "inputs_123" 8 "return input ?? 'dflt'";
  case_fn "inputs_124" 8 "return Boolean(input)";
  case_fn "inputs_125" 8 "return Number(input)";
  case_fn "inputs_126" 9 "return input";
  case_fn "inputs_127" 9 "return typeof input";
  case_fn "inputs_128" 9 "return String(input)";
  case_fn "inputs_129" 9 "return JSON.stringify(input)";
  case_fn "inputs_130" 9 "return input + 1";
  case_fn "inputs_131" 9 "return input * 2";
  case_fn "inputs_132" 9 "return !input";
  case_fn "inputs_133" 9 "return input === input";
  case_fn "inputs_134" 9 "return input?.length";
  case_fn "inputs_135" 9 "return input[0]";
  case_fn "inputs_136" 9 "return input?.[0]";
  ()
let section_24 () =
  case_fn "inputs_137" 9 "return input ?? 'dflt'";
  case_fn "inputs_138" 9 "return Boolean(input)";
  case_fn "inputs_139" 9 "return Number(input)";
  case_fn "inputs_140" 10 "return input";
  case_fn "inputs_141" 10 "return typeof input";
  case_fn "inputs_142" 10 "return String(input)";
  case_fn "inputs_143" 10 "return JSON.stringify(input)";
  case_fn "inputs_144" 10 "return input + 1";
  case_fn "inputs_145" 10 "return input * 2";
  case_fn "inputs_146" 10 "return !input";
  case_fn "inputs_147" 10 "return input === input";
  case_fn "inputs_148" 10 "return input?.length";
  case_fn "inputs_149" 10 "return input[0]";
  case_fn "inputs_150" 10 "return input?.[0]";
  case_fn "inputs_151" 10 "return input ?? 'dflt'";
  case_fn "inputs_152" 10 "return Boolean(input)";
  case_fn "inputs_153" 10 "return Number(input)";
  case_fn "inputs_154" 11 "return input";
  case_fn "inputs_155" 11 "return typeof input";
  case_fn "inputs_156" 11 "return String(input)";
  case_fn "inputs_157" 11 "return JSON.stringify(input)";
  case_fn "inputs_158" 11 "return input + 1";
  case_fn "inputs_159" 11 "return input * 2";
  case_fn "inputs_160" 11 "return !input";
  case_fn "inputs_161" 11 "return input === input";
  case_fn "inputs_162" 11 "return input?.length";
  case_fn "inputs_163" 11 "return input[0]";
  case_fn "inputs_164" 11 "return input?.[0]";
  case_fn "inputs_165" 11 "return input ?? 'dflt'";
  case_fn "inputs_166" 11 "return Boolean(input)";
  case_fn "inputs_167" 11 "return Number(input)";
  case_fn "inputs_168" 12 "return input";
  case_fn "inputs_169" 12 "return typeof input";
  case_fn "inputs_170" 12 "return String(input)";
  case_fn "inputs_171" 12 "return JSON.stringify(input)";
  case_fn "inputs_172" 12 "return input + 1";
  case_fn "inputs_173" 12 "return input * 2";
  case_fn "inputs_174" 12 "return !input";
  case_fn "inputs_175" 12 "return input === input";
  case_fn "inputs_176" 12 "return input?.length";
  ()
let section_25 () =
  case_fn "inputs_177" 12 "return input[0]";
  case_fn "inputs_178" 12 "return input?.[0]";
  case_fn "inputs_179" 12 "return input ?? 'dflt'";
  case_fn "inputs_180" 12 "return Boolean(input)";
  case_fn "inputs_181" 12 "return Number(input)";
  case_fn "inputs_182" 13 "return input";
  case_fn "inputs_183" 13 "return typeof input";
  case_fn "inputs_184" 13 "return String(input)";
  case_fn "inputs_185" 13 "return JSON.stringify(input)";
  case_fn "inputs_186" 13 "return input + 1";
  case_fn "inputs_187" 13 "return input * 2";
  case_fn "inputs_188" 13 "return !input";
  case_fn "inputs_189" 13 "return input === input";
  case_fn "inputs_190" 13 "return input?.length";
  case_fn "inputs_191" 13 "return input[0]";
  case_fn "inputs_192" 13 "return input?.[0]";
  case_fn "inputs_193" 13 "return input ?? 'dflt'";
  case_fn "inputs_194" 13 "return Boolean(input)";
  case_fn "inputs_195" 13 "return Number(input)";
  case_fn "inputs_196" 14 "return input";
  case_fn "inputs_197" 14 "return typeof input";
  case_fn "inputs_198" 14 "return String(input)";
  case_fn "inputs_199" 14 "return JSON.stringify(input)";
  case_fn "inputs_200" 14 "return input + 1";
  case_fn "inputs_201" 14 "return input * 2";
  case_fn "inputs_202" 14 "return !input";
  case_fn "inputs_203" 14 "return input === input";
  case_fn "inputs_204" 14 "return input?.length";
  case_fn "inputs_205" 14 "return input[0]";
  case_fn "inputs_206" 14 "return input?.[0]";
  case_fn "inputs_207" 14 "return input ?? 'dflt'";
  case_fn "inputs_208" 14 "return Boolean(input)";
  case_fn "inputs_209" 14 "return Number(input)";
  case_fn "inputs_210" 15 "return input";
  case_fn "inputs_211" 15 "return typeof input";
  case_fn "inputs_212" 15 "return String(input)";
  case_fn "inputs_213" 15 "return JSON.stringify(input)";
  case_fn "inputs_214" 15 "return input + 1";
  case_fn "inputs_215" 15 "return input * 2";
  case_fn "inputs_216" 15 "return !input";
  ()
let section_26 () =
  case_fn "inputs_217" 15 "return input === input";
  case_fn "inputs_218" 15 "return input?.length";
  case_fn "inputs_219" 15 "return input[0]";
  case_fn "inputs_220" 15 "return input?.[0]";
  case_fn "inputs_221" 15 "return input ?? 'dflt'";
  case_fn "inputs_222" 15 "return Boolean(input)";
  case_fn "inputs_223" 15 "return Number(input)";
  case_fn "inputs_224" 16 "return input";
  case_fn "inputs_225" 16 "return typeof input";
  case_fn "inputs_226" 16 "return String(input)";
  case_fn "inputs_227" 16 "return JSON.stringify(input)";
  case_fn "inputs_228" 16 "return input + 1";
  case_fn "inputs_229" 16 "return input * 2";
  case_fn "inputs_230" 16 "return !input";
  case_fn "inputs_231" 16 "return input === input";
  case_fn "inputs_232" 16 "return input?.length";
  case_fn "inputs_233" 16 "return input[0]";
  case_fn "inputs_234" 16 "return input?.[0]";
  case_fn "inputs_235" 16 "return input ?? 'dflt'";
  case_fn "inputs_236" 16 "return Boolean(input)";
  case_fn "inputs_237" 16 "return Number(input)";
  case_fn "inputs_238" 17 "return input";
  case_fn "inputs_239" 17 "return typeof input";
  case_fn "inputs_240" 17 "return String(input)";
  case_fn "inputs_241" 17 "return JSON.stringify(input)";
  case_fn "inputs_242" 17 "return input + 1";
  case_fn "inputs_243" 17 "return input * 2";
  case_fn "inputs_244" 17 "return !input";
  case_fn "inputs_245" 17 "return input === input";
  case_fn "inputs_246" 17 "return input?.length";
  case_fn "inputs_247" 17 "return input[0]";
  case_fn "inputs_248" 17 "return input?.[0]";
  case_fn "inputs_249" 17 "return input ?? 'dflt'";
  case_fn "inputs_250" 17 "return Boolean(input)";
  case_fn "inputs_251" 17 "return Number(input)";
  case_fn "inputs_252" 18 "return input";
  case_fn "inputs_253" 18 "return typeof input";
  case_fn "inputs_254" 18 "return String(input)";
  case_fn "inputs_255" 18 "return JSON.stringify(input)";
  case_fn "inputs_256" 18 "return input + 1";
  ()
let section_27 () =
  case_fn "inputs_257" 18 "return input * 2";
  case_fn "inputs_258" 18 "return !input";
  case_fn "inputs_259" 18 "return input === input";
  case_fn "inputs_260" 18 "return input?.length";
  case_fn "inputs_261" 18 "return input[0]";
  case_fn "inputs_262" 18 "return input?.[0]";
  case_fn "inputs_263" 18 "return input ?? 'dflt'";
  case_fn "inputs_264" 18 "return Boolean(input)";
  case_fn "inputs_265" 18 "return Number(input)";
  case_fn "inputs_266" 19 "return input";
  case_fn "inputs_267" 19 "return typeof input";
  case_fn "inputs_268" 19 "return String(input)";
  case_fn "inputs_269" 19 "return JSON.stringify(input)";
  case_fn "inputs_270" 19 "return input + 1";
  case_fn "inputs_271" 19 "return input * 2";
  case_fn "inputs_272" 19 "return !input";
  case_fn "inputs_273" 19 "return input === input";
  case_fn "inputs_274" 19 "return input?.length";
  case_fn "inputs_275" 19 "return input[0]";
  case_fn "inputs_276" 19 "return input?.[0]";
  case_fn "inputs_277" 19 "return input ?? 'dflt'";
  case_fn "inputs_278" 19 "return Boolean(input)";
  case_fn "inputs_279" 19 "return Number(input)";
  case_fn "inputs_280" 20 "return input";
  case_fn "inputs_281" 20 "return typeof input";
  case_fn "inputs_282" 20 "return String(input)";
  case_fn "inputs_283" 20 "return JSON.stringify(input)";
  case_fn "inputs_284" 20 "return input + 1";
  case_fn "inputs_285" 20 "return input * 2";
  case_fn "inputs_286" 20 "return !input";
  case_fn "inputs_287" 20 "return input === input";
  case_fn "inputs_288" 20 "return input?.length";
  case_fn "inputs_289" 20 "return input[0]";
  case_fn "inputs_290" 20 "return input?.[0]";
  case_fn "inputs_291" 20 "return input ?? 'dflt'";
  case_fn "inputs_292" 20 "return Boolean(input)";
  case_fn "inputs_293" 20 "return Number(input)";
  case_fn "inputs_294" 21 "return input";
  case_fn "inputs_295" 21 "return typeof input";
  case_fn "inputs_296" 21 "return String(input)";
  ()
let section_28 () =
  case_fn "inputs_297" 21 "return JSON.stringify(input)";
  case_fn "inputs_298" 21 "return input + 1";
  case_fn "inputs_299" 21 "return input * 2";
  case_fn "inputs_300" 21 "return !input";
  case_fn "inputs_301" 21 "return input === input";
  case_fn "inputs_302" 21 "return input?.length";
  case_fn "inputs_303" 21 "return input[0]";
  case_fn "inputs_304" 21 "return input?.[0]";
  case_fn "inputs_305" 21 "return input ?? 'dflt'";
  case_fn "inputs_306" 21 "return Boolean(input)";
  case_fn "inputs_307" 21 "return Number(input)";
  case_fn "inputs_308" 22 "return input";
  case_fn "inputs_309" 22 "return typeof input";
  case_fn "inputs_310" 22 "return String(input)";
  case_fn "inputs_311" 22 "return JSON.stringify(input)";
  case_fn "inputs_312" 22 "return input + 1";
  case_fn "inputs_313" 22 "return input * 2";
  case_fn "inputs_314" 22 "return !input";
  case_fn "inputs_315" 22 "return input === input";
  case_fn "inputs_316" 22 "return input?.length";
  case_fn "inputs_317" 22 "return input[0]";
  case_fn "inputs_318" 22 "return input?.[0]";
  case_fn "inputs_319" 22 "return input ?? 'dflt'";
  case_fn "inputs_320" 22 "return Boolean(input)";
  case_fn "inputs_321" 22 "return Number(input)";
  case_fn "inputs_322" 23 "return input";
  case_fn "inputs_323" 23 "return typeof input";
  case_fn "inputs_324" 23 "return String(input)";
  case_fn "inputs_325" 23 "return JSON.stringify(input)";
  case_fn "inputs_326" 23 "return input + 1";
  case_fn "inputs_327" 23 "return input * 2";
  case_fn "inputs_328" 23 "return !input";
  case_fn "inputs_329" 23 "return input === input";
  case_fn "inputs_330" 23 "return input?.length";
  case_fn "inputs_331" 23 "return input[0]";
  case_fn "inputs_332" 23 "return input?.[0]";
  case_fn "inputs_333" 23 "return input ?? 'dflt'";
  case_fn "inputs_334" 23 "return Boolean(input)";
  case_fn "inputs_335" 23 "return Number(input)";
  case_fn "inputs_336" 24 "return input";
  ()
let section_29 () =
  case_fn "inputs_337" 24 "return typeof input";
  case_fn "inputs_338" 24 "return String(input)";
  case_fn "inputs_339" 24 "return JSON.stringify(input)";
  case_fn "inputs_340" 24 "return input + 1";
  case_fn "inputs_341" 24 "return input * 2";
  case_fn "inputs_342" 24 "return !input";
  case_fn "inputs_343" 24 "return input === input";
  case_fn "inputs_344" 24 "return input?.length";
  case_fn "inputs_345" 24 "return input[0]";
  case_fn "inputs_346" 24 "return input?.[0]";
  case_fn "inputs_347" 24 "return input ?? 'dflt'";
  case_fn "inputs_348" 24 "return Boolean(input)";
  case_fn "inputs_349" 24 "return Number(input)";
  case_fn "inputs_350" 25 "return input";
  case_fn "inputs_351" 25 "return typeof input";
  case_fn "inputs_352" 25 "return String(input)";
  case_fn "inputs_353" 25 "return JSON.stringify(input)";
  case_fn "inputs_354" 25 "return input + 1";
  case_fn "inputs_355" 25 "return input * 2";
  case_fn "inputs_356" 25 "return !input";
  case_fn "inputs_357" 25 "return input === input";
  case_fn "inputs_358" 25 "return input?.length";
  case_fn "inputs_359" 25 "return input[0]";
  case_fn "inputs_360" 25 "return input?.[0]";
  case_fn "inputs_361" 25 "return input ?? 'dflt'";
  case_fn "inputs_362" 25 "return Boolean(input)";
  case_fn "inputs_363" 25 "return Number(input)";
  case_fn "inputs_364" 26 "return input";
  case_fn "inputs_365" 26 "return typeof input";
  case_fn "inputs_366" 26 "return String(input)";
  case_fn "inputs_367" 26 "return JSON.stringify(input)";
  case_fn "inputs_368" 26 "return input + 1";
  case_fn "inputs_369" 26 "return input * 2";
  case_fn "inputs_370" 26 "return !input";
  case_fn "inputs_371" 26 "return input === input";
  case_fn "inputs_372" 26 "return input?.length";
  case_fn "inputs_373" 26 "return input[0]";
  case_fn "inputs_374" 26 "return input?.[0]";
  case_fn "inputs_375" 26 "return input ?? 'dflt'";
  case_fn "inputs_376" 26 "return Boolean(input)";
  ()
let section_30 () =
  case_fn "inputs_377" 26 "return Number(input)";
  case_fn "inputs_378" 27 "return input";
  case_fn "inputs_379" 27 "return typeof input";
  case_fn "inputs_380" 27 "return String(input)";
  case_fn "inputs_381" 27 "return JSON.stringify(input)";
  case_fn "inputs_382" 27 "return input + 1";
  case_fn "inputs_383" 27 "return input * 2";
  case_fn "inputs_384" 27 "return !input";
  case_fn "inputs_385" 27 "return input === input";
  case_fn "inputs_386" 27 "return input?.length";
  case_fn "inputs_387" 27 "return input[0]";
  case_fn "inputs_388" 27 "return input?.[0]";
  case_fn "inputs_389" 27 "return input ?? 'dflt'";
  case_fn "inputs_390" 27 "return Boolean(input)";
  case_fn "inputs_391" 27 "return Number(input)";
  case_fn "inputs_392" 28 "return input";
  case_fn "inputs_393" 28 "return typeof input";
  case_fn "inputs_394" 28 "return String(input)";
  case_fn "inputs_395" 28 "return JSON.stringify(input)";
  case_fn "inputs_396" 28 "return input + 1";
  case_fn "inputs_397" 28 "return input * 2";
  case_fn "inputs_398" 28 "return !input";
  case_fn "inputs_399" 28 "return input === input";
  case_fn "inputs_400" 28 "return input?.length";
  case_fn "inputs_401" 28 "return input[0]";
  case_fn "inputs_402" 28 "return input?.[0]";
  case_fn "inputs_403" 28 "return input ?? 'dflt'";
  case_fn "inputs_404" 28 "return Boolean(input)";
  case_fn "inputs_405" 28 "return Number(input)";
  case_fn "inputs_406" 29 "return input";
  case_fn "inputs_407" 29 "return typeof input";
  case_fn "inputs_408" 29 "return String(input)";
  case_fn "inputs_409" 29 "return JSON.stringify(input)";
  case_fn "inputs_410" 29 "return input + 1";
  case_fn "inputs_411" 29 "return input * 2";
  case_fn "inputs_412" 29 "return !input";
  case_fn "inputs_413" 29 "return input === input";
  case_fn "inputs_414" 29 "return input?.length";
  case_fn "inputs_415" 29 "return input[0]";
  case_fn "inputs_416" 29 "return input?.[0]";
  ()
let section_31 () =
  case_fn "inputs_417" 29 "return input ?? 'dflt'";
  case_fn "inputs_418" 29 "return Boolean(input)";
  case_fn "inputs_419" 29 "return Number(input)";
  case_fn "inputs_420" 30 "return input";
  case_fn "inputs_421" 30 "return typeof input";
  case_fn "inputs_422" 30 "return String(input)";
  case_fn "inputs_423" 30 "return JSON.stringify(input)";
  case_fn "inputs_424" 30 "return input + 1";
  case_fn "inputs_425" 30 "return input * 2";
  case_fn "inputs_426" 30 "return !input";
  case_fn "inputs_427" 30 "return input === input";
  case_fn "inputs_428" 30 "return input?.length";
  case_fn "inputs_429" 30 "return input[0]";
  case_fn "inputs_430" 30 "return input?.[0]";
  case_fn "inputs_431" 30 "return input ?? 'dflt'";
  case_fn "inputs_432" 30 "return Boolean(input)";
  case_fn "inputs_433" 30 "return Number(input)";
  case_fn "inputs_434" 31 "return input";
  case_fn "inputs_435" 31 "return typeof input";
  case_fn "inputs_436" 31 "return String(input)";
  case_fn "inputs_437" 31 "return JSON.stringify(input)";
  case_fn "inputs_438" 31 "return input + 1";
  case_fn "inputs_439" 31 "return input * 2";
  case_fn "inputs_440" 31 "return !input";
  case_fn "inputs_441" 31 "return input === input";
  case_fn "inputs_442" 31 "return input?.length";
  case_fn "inputs_443" 31 "return input[0]";
  case_fn "inputs_444" 31 "return input?.[0]";
  case_fn "inputs_445" 31 "return input ?? 'dflt'";
  case_fn "inputs_446" 31 "return Boolean(input)";
  case_fn "inputs_447" 31 "return Number(input)";
  case_fn "inputs_448" 32 "return input";
  case_fn "inputs_449" 32 "return typeof input";
  case_fn "inputs_450" 32 "return String(input)";
  case_fn "inputs_451" 32 "return JSON.stringify(input)";
  case_fn "inputs_452" 32 "return input + 1";
  case_fn "inputs_453" 32 "return input * 2";
  case_fn "inputs_454" 32 "return !input";
  case_fn "inputs_455" 32 "return input === input";
  case_fn "inputs_456" 32 "return input?.length";
  ()
let section_32 () =
  case_fn "inputs_457" 32 "return input[0]";
  case_fn "inputs_458" 32 "return input?.[0]";
  case_fn "inputs_459" 32 "return input ?? 'dflt'";
  case_fn "inputs_460" 32 "return Boolean(input)";
  case_fn "inputs_461" 32 "return Number(input)";
  case_fn "inputs_462" 33 "return input";
  case_fn "inputs_463" 33 "return typeof input";
  case_fn "inputs_464" 33 "return String(input)";
  case_fn "inputs_465" 33 "return JSON.stringify(input)";
  case_fn "inputs_466" 33 "return input + 1";
  case_fn "inputs_467" 33 "return input * 2";
  case_fn "inputs_468" 33 "return !input";
  case_fn "inputs_469" 33 "return input === input";
  case_fn "inputs_470" 33 "return input?.length";
  case_fn "inputs_471" 33 "return input[0]";
  case_fn "inputs_472" 33 "return input?.[0]";
  case_fn "inputs_473" 33 "return input ?? 'dflt'";
  case_fn "inputs_474" 33 "return Boolean(input)";
  case_fn "inputs_475" 33 "return Number(input)";
  case_fn "inputobj_000" 23 "return input.name";
  case_fn "inputobj_001" 23 "return input.age + 1";
  case_fn "inputobj_002" 23 "return input.tags[1]";
  case_fn "inputobj_003" 23 "return input.tags.length";
  case_fn "inputobj_004" 23 "return input.nested.deep[2].z";
  case_fn "inputobj_005" 23 "return input['weird key']";
  case_fn "inputobj_006" 23 "return input['']";
  case_fn "inputobj_007" 23 "return input.length";
  case_fn "inputobj_008" 23 "return input.missing";
  case_fn "inputobj_009" 23 "return input.missing?.x";
  case_fn "inputobj_010" 23 "return input.missing.x";
  case_fn "inputobj_011" 23 "return { state: input.state, name: input.name }";
  case_fn "inputobj_012" 23 "return `hi ${input.name}, ${input.age}`";
  case_fn "inputarr_000" 22 "return input[5].x";
  case_fn "inputarr_001" 22 "return input[6].x";
  case_fn "inputarr_002" 22 "return input.length";
  case_fn "inputarr_003" 22 "return input[100]";
  case_fn "inputarr_004" 22 "return input[1] + input[4]";
  case_fn "inputarr_005" 22 "return input.map";
  case_fn "inputarr_006" 22 "return input[6]?.x";
  case_fn "inputdup_000" 24 "return input.a";
  ()
let section_33 () =
  case_fn "inputdup_001" 24 "return JSON.stringify(input)";
  case_fn "inputdup_002" 24 "return input.b";
  case_fn "inputnan_000" 12 "return input + 1";
  case_fn "inputnan_001" 12 "return 1 + input";
  case_fn "inputnan_002" 12 "return input * 2";
  case_fn "inputnan_003" 12 "return String(input)";
  case_fn "inputnan_004" 12 "return Math.abs(input)";
  case_fn "inputnan_005" 12 "return Math.floor(input)";
  case_fn "inputnan_006" 12 "return Math.round(input)";
  case_fn "inputnan_007" 12 "return input % 2";
  case_fn "inputnan_008" 12 "return 2 % input";
  case_fn "inputnan_009" 12 "return input === input";
  case_fn "inputnan_010" 12 "return !input";
  case_fn "inputnan_011" 12 "return input ?? 5";
  case_fn "inputnan_012" 12 "return JSON.stringify(input)";
  case_fn "inputnan_013" 12 "return -input";
  case_fn "inputnan_014" 12 "return +input";
  case_fn "inputnan_015" 12 "return Math.max(input, 1)";
  case_fn "inputnan_016" 12 "return Math.max(1, input)";
  case_fn "inputnan_017" 12 "return Math.min(input, 1)";
  case_fn "inputnan_018" 12 "return Math.min(1, input)";
  case_fn "inputnan_019" 13 "return input + 1";
  case_fn "inputnan_020" 13 "return 1 + input";
  case_fn "inputnan_021" 13 "return input * 2";
  case_fn "inputnan_022" 13 "return String(input)";
  case_fn "inputnan_023" 13 "return Math.abs(input)";
  case_fn "inputnan_024" 13 "return Math.floor(input)";
  case_fn "inputnan_025" 13 "return Math.round(input)";
  case_fn "inputnan_026" 13 "return input % 2";
  case_fn "inputnan_027" 13 "return 2 % input";
  case_fn "inputnan_028" 13 "return input === input";
  case_fn "inputnan_029" 13 "return !input";
  case_fn "inputnan_030" 13 "return input ?? 5";
  case_fn "inputnan_031" 13 "return JSON.stringify(input)";
  case_fn "inputnan_032" 13 "return -input";
  case_fn "inputnan_033" 13 "return +input";
  case_fn "inputnan_034" 13 "return Math.max(input, 1)";
  case_fn "inputnan_035" 13 "return Math.max(1, input)";
  case_fn "inputnan_036" 13 "return Math.min(input, 1)";
  case_fn "inputnan_037" 13 "return Math.min(1, input)";
  ()
let section_34 () =
  case_fn "inputnan_038" 14 "return input + 1";
  case_fn "inputnan_039" 14 "return 1 + input";
  case_fn "inputnan_040" 14 "return input * 2";
  case_fn "inputnan_041" 14 "return String(input)";
  case_fn "inputnan_042" 14 "return Math.abs(input)";
  case_fn "inputnan_043" 14 "return Math.floor(input)";
  case_fn "inputnan_044" 14 "return Math.round(input)";
  case_fn "inputnan_045" 14 "return input % 2";
  case_fn "inputnan_046" 14 "return 2 % input";
  case_fn "inputnan_047" 14 "return input === input";
  case_fn "inputnan_048" 14 "return !input";
  case_fn "inputnan_049" 14 "return input ?? 5";
  case_fn "inputnan_050" 14 "return JSON.stringify(input)";
  case_fn "inputnan_051" 14 "return -input";
  case_fn "inputnan_052" 14 "return +input";
  case_fn "inputnan_053" 14 "return Math.max(input, 1)";
  case_fn "inputnan_054" 14 "return Math.max(1, input)";
  case_fn "inputnan_055" 14 "return Math.min(input, 1)";
  case_fn "inputnan_056" 14 "return Math.min(1, input)";
  case_fn "inputinf_000" 10 "return input - input";
  case_fn "inputinf_001" 10 "return input * 0";
  case_fn "inputinf_002" 10 "return input / input";
  case_fn "inputinf_003" 10 "return input % 2";
  case_fn "inputinf_004" 10 "return 2 % input";
  case_fn "inputinf_005" 10 "return String(input)";
  case_fn "inputinf_006" 10 "return input + 1";
  case_fn "inputinf_007" 10 "return -input";
  case_fn "inputinf_008" 11 "return input - input";
  case_fn "inputinf_009" 11 "return input * 0";
  case_fn "inputinf_010" 11 "return input / input";
  case_fn "inputinf_011" 11 "return input % 2";
  case_fn "inputinf_012" 11 "return 2 % input";
  case_fn "inputinf_013" 11 "return String(input)";
  case_fn "inputinf_014" 11 "return input + 1";
  case_fn "inputinf_015" 11 "return -input";
  case_fn "inputnegzero_000" 9 "return input === 0";
  case_fn "inputnegzero_001" 9 "return input === JSON.parse('0.0')";
  case_fn "inputnegzero_002" 9 "return String(input)";
  case_fn "inputnegzero_003" 9 "return JSON.stringify(input)";
  case_fn "inputnegzero_004" 9 "return 1 / input";
  ()
let section_35 () =
  case_fn "inputnegzero_005" 9 "return input + 0";
  case_fn "inputnegzero_006" 9 "return -input";
  case_fn "inputnegzero_007" 9 "return Math.abs(input)";
  case_fn "inputbigfloat_000" 15 "return String(input)";
  case_fn "inputbigfloat_001" 15 "return input + 1";
  case_fn "inputbigfloat_002" 15 "return JSON.stringify(input)";
  case_fn "inputbigfloat_003" 15 "return Math.floor(input)";
  case_fn "inputbigfloat_004" 15 "return input / input";
  case_fn "inputsubnormal_000" 16 "return input * 2";
  case_fn "inputsubnormal_001" 16 "return input / 2";
  case_fn "inputsubnormal_002" 16 "return String(input)";
  case_fn "inputsubnormal_003" 16 "return input + input";
  case_fn "inputsubnormal_004" 16 "return JSON.stringify(input)";
  case_fn "inputbigint_000" 5 "return input + 1";
  case_fn "inputbigint_001" 5 "return input * 2";
  case_fn "inputbigint_002" 5 "return String(input)";
  case_fn "inputbigint_003" 5 "return JSON.stringify(input)";
  case_fn "inputbigint_004" 5 "return input - input";
  case_fn "inputbigint_005" 6 "return input + 1";
  case_fn "inputbigint_006" 6 "return input * 2";
  case_fn "inputbigint_007" 6 "return String(input)";
  case_fn "inputbigint_008" 6 "return JSON.stringify(input)";
  case_fn "inputbigint_009" 6 "return input - input";
  case_fn "inputbigint_010" 7 "return input + 1";
  case_fn "inputbigint_011" 7 "return input * 2";
  case_fn "inputbigint_012" 7 "return String(input)";
  case_fn "inputbigint_013" 7 "return JSON.stringify(input)";
  case_fn "inputbigint_014" 7 "return input - input";
  case_fn "deep_000" 0 ("return " ^ rep "(" 300 ^ "1" ^ rep ")" 300);
  case_fn "deep_001" 0 ("return " ^ rep "1+" 1999 ^ "1");
  case_fn "deep_002" 0 ("return " ^ rep "!" 500 ^ "true");
  case_fn "deep_003" 0 ("return " ^ rep "[" 200 ^ "1" ^ rep "]" 200);
  case_fn "deep_004" 0 ("return " ^ rep "true ? 1 : " 200 ^ "2");
  case_fn "deep_005" 0 (rep "if (true) { " 100 ^ "return 1;" ^ rep " }" 100);
  case_fn "deep_006" 0 ("let a = {x:1}; return a" ^ rep ".x" 500);
  case_fn "deep_007" 0 ("return " ^ rep "'a' + " 499 ^ "'a'");
  case_fn "deep_008" 0 ("return `" ^ rep "${1}" 200 ^ "`");
  case_fn "deep_009" 0 ("return [" ^ rep "1," 999 ^ "1].length");
  case_fn "deep_010" 0 ("return JSON.parse('" ^ rep "[" 512 ^ "1" ^ rep "]" 512 ^ "')");
  case_fn "deep_011" 0 ("return JSON.parse('" ^ rep "[" 513 ^ "1" ^ rep "]" 513 ^ "')");
  ()
let section_36 () =
  case_fn "deep_012" 0 (rep "{ " 200 ^ "return 7;" ^ rep " }" 200);
  case_fn "deep_013" 0 ("return " ^ rep "1+(" 200 ^ "1" ^ rep ")" 200);
  case_fn "deep_014" 0 ("return Math.max(" ^ rep "1," 499 ^ "2)");
  case_fn "deep_015" 0 ("return {" ^ rep "a:1," 199 ^ "a:2}");
  ()
let lex_section_0 () =
  lex_case "lex_000" "";
  lex_case "lex_001" "1 2.5 'a' \"b\" ident $x _ ?. ?? === !== ... => ++ --";
  lex_case "lex_002" "+= -= *= /= == != <= >= && ||";
  lex_case "lex_003" "// comment\nx";
  lex_case "lex_004" "/* block */ y";
  lex_case "lex_005" "`a${x}b${y}c`";
  lex_case "lex_006" "`${}`";
  lex_case "lex_007" "`plain`";
  lex_case "lex_008" "'a\\nb'";
  lex_case "lex_009" "'\\u0041'";
  lex_case "lex_010" "'\\ud800'";
  lex_case "lex_011" "1e5 .5 5. 1.e5";
  lex_case "lex_012" "a?.b";
  lex_case "lex_013" "a ? . b";
  lex_case "lex_014" "a??b";
  lex_case "lex_015" "a??.b";
  lex_case "lex_016" "x=>y";
  lex_case "lex_017" "0x10";
  lex_case "lex_018" "1_000";
  lex_case "lex_019" "1.2.3";
  lex_case "lex_020" "'unterminated";
  lex_case "lex_021" "`unterminated";
  lex_case "lex_022" "`${unterminated";
  lex_case "lex_023" "@#%^&*()[]{}:;,.?<>+-/=";
  lex_case "lex_024" "\xc3\xa9";
  lex_case "lex_025" "a\x00b";
  lex_case "lex_026" "true false null undefined typeof";
  lex_case "lex_027" "const let var return if else";
  lex_case "lex_028" "1e+5 1e-5 .5e2";
  lex_case "lex_029" "'a\\'b'";
  lex_case "lex_030" "\"a\\\"b\"";
  lex_case "lex_031" "`a\\`b`";
  lex_case "lex_032" "a...b";
  lex_case "lex_033" "a....b";
  lex_case "lex_034" "?.";
  lex_case "lex_035" "??";
  lex_case "lex_036" "?";
  lex_case "lex_037" ".";
  lex_case "lex_038" "..";
  lex_case "lex_039" "...";
  ()
let lex_section_1 () =
  lex_case "lex_040" "....";
  lex_case "lex_041" "5//comment";
  lex_case "lex_042" "5/*c*/6";
  lex_case "lex_043" "/* unterminated";
  ()
let parse_section_0 () =
  parse_case "parse_000" "return 1 + 2 * 3";
  parse_case "parse_001" "return (1 + 2) * 3";
  parse_case "parse_002" "return a ?? b || c && d === e < f + g * h";
  parse_case "parse_003" "return -a.b[0](1, 2)?.c";
  parse_case "parse_004" "return typeof a + !b";
  parse_case "parse_005" "return a ? b : c ? d : e";
  parse_case "parse_006" "return {a:1, 'b':2, 3:4, x}";
  parse_case "parse_007" "return [1, [2], {a:3}]";
  parse_case "parse_008" "return `a${x + 1}b${}c`";
  parse_case "parse_009" "let a = 1; const b = 2; var c = 3; return a";
  parse_case "parse_010" "a = 1; a += 2; a -= 3; a *= 4; a /= 5";
  parse_case "parse_011" "if (a) return 1; else if (b) { return 2; } else return 3";
  parse_case "parse_012" "{ let a = 1; { return a; } }";
  parse_case "parse_013" "return; return 1";
  parse_case "parse_014" "a.b.c[0][1](2)(3)";
  parse_case "parse_015" "return a?.b?.[0]?.c";
  parse_case "parse_016" "return Math.max(1, 2)";
  parse_case "parse_017" "return JSON.parse('{}')";
  parse_case "parse_018" "return !-typeof a";
  parse_case "parse_019" "return a === b !== c == d != e";
  parse_case "parse_020" "return a < b <= c > d >= e";
  parse_case "parse_021" "return 1 +";
  parse_case "parse_022" "let = 1";
  parse_case "parse_023" "}";
  parse_case "parse_024" "{";
  parse_case "parse_025" "if true return 1";
  parse_case "parse_026" "return {a:}";
  parse_case "parse_027" "return [1,,2]";
  parse_case "parse_028" "return a.";
  parse_case "parse_029" "return a?.()";
  parse_case "parse_030" "return `${1 2}`";
  parse_case "parse_031" "x => x";
  parse_case "parse_032" "return a++";
  parse_case "parse_033" "let a = 1, b = 2";
  parse_case "parse_034" "return 1 ? 2";
  parse_case "parse_035" "else return 1";
  parse_case "parse_036" "return {true, null: 1}";
  parse_case "parse_037" "a = b = 1";
  parse_case "parse_038" "return a = 1";
  parse_case "parse_039" "if (a) {} else {}";
  ()
let helper_section () =
  helper_case 0;
  helper_case 1;
  helper_case 2;
  helper_case 3;
  helper_case 4;
  helper_case 5;
  helper_case 6;
  helper_case 7;
  helper_case 8;
  helper_case 9;
  helper_case 10;
  helper_case 11;
  helper_case 12;
  helper_case 13;
  helper_case 14;
  helper_case 15;
  helper_case 16;
  helper_case 17;
  helper_case 18;
  helper_case 19;
  helper_case 20;
  helper_case 21;
  helper_case 22;
  helper_case 23;
  helper_case 24;
  helper_case 25;
  helper_case 26;
  helper_case 27;
  helper_case 28;
  helper_case 29;
  helper_case 30;
  helper_case 31;
  helper_case 32;
  helper_case 33;
  vj_case "vj_000" (Json.Number "0");
  vj_case "vj_001" (Json.Number "-0");
  vj_case "vj_002" (Json.Number "1");
  vj_case "vj_003" (Json.Number "-1");
  vj_case "vj_004" (Json.Number "1.0");
  vj_case "vj_005" (Json.Number "1e2");
  vj_case "vj_006" (Json.Number "1E+2");
  vj_case "vj_007" (Json.Number "0.5");
  vj_case "vj_008" (Json.Number "-0.0");
  vj_case "vj_009" (Json.Number "4611686018427387903");
  vj_case "vj_010" (Json.Number "4611686018427387904");
  vj_case "vj_011" (Json.Number "-4611686018427387904");
  vj_case "vj_012" (Json.Number "-4611686018427387905");
  vj_case "vj_013" (Json.Number "99999999999999999999999999");
  vj_case "vj_014" (Json.Number "5e-324");
  vj_case "vj_015" (Json.Number "1e999");
  vj_case "vj_016" (Json.Number "-1e999");
  vj_case "vj_017" (Json.Number "2.5e-324");
  vj_case "vj_018" (Json.Number "0.30000000000000004");
  vj_case "vj_019" (Json.Number "12345678901234567890");
  vj_case "vj_020" (Json.Number "1e-999");
  vj_case "vj_021" (Json.Number "9007199254740993");
  vj_case "vj_022" (Json.Null);
  vj_case "vj_023" (Json.Bool true);
  vj_case "vj_024" (Json.Bool false);
  vj_case "vj_025" (Json.String "hi");
  vj_case "vj_026" (Json.Array [Json.Number "1"; Json.String "x"]);
  vj_case "vj_027" (Json.Object [("a", Json.Number "1"); ("a", Json.Number "2")]);
  vj_case "vj_028" (Json.Array [Json.Array [Json.Bool false]]);
  ()
let () =
  section_0 ();
  section_1 ();
  section_2 ();
  section_3 ();
  section_4 ();
  section_5 ();
  section_6 ();
  section_7 ();
  section_8 ();
  section_9 ();
  section_10 ();
  section_11 ();
  section_12 ();
  section_13 ();
  section_14 ();
  section_15 ();
  section_16 ();
  section_17 ();
  section_18 ();
  section_19 ();
  section_20 ();
  section_21 ();
  section_22 ();
  section_23 ();
  section_24 ();
  section_25 ();
  section_26 ();
  section_27 ();
  section_28 ();
  section_29 ();
  section_30 ();
  section_31 ();
  section_32 ();
  section_33 ();
  section_34 ();
  section_35 ();
  section_36 ();
  lex_section_0 ();
  lex_section_1 ();
  parse_section_0 ();
  helper_section ();
  line "done" "1"
