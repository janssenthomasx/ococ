(* Differential oracle for the JsonM parse/print face: prints
   the canonical lines jsonm_harness.sla prints, computed from
   lib/json.ml Json.parse / Json.to_string. Compiled with
   unix.cma + threads.cma (json.ml references Thread.yield). *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let case_parse tag input =
  match Json.parse input with
  | Ok v -> Printf.printf "%s Ok(%s)\n" tag (esc (Json.to_string v))
  | Error _ -> Printf.printf "%s Err\n" tag

let nest n =
  String.make n '[' ^ String.make n ']'

let () =
  case_parse "P0" "null";
  case_parse "P1" "true";
  case_parse "P2" "false";
  case_parse "P3" "42";
  case_parse "P4" "-0.5e+10";
  case_parse "P5" "\"hello\"";
  case_parse "P6" "[1,2,3]";
  case_parse "P7" "{\"a\":1,\"b\":[true,null]}";
  case_parse "P8" "  {  \"a\" : 1 }  ";
  case_parse "P9" "";
  case_parse "P10" "   ";
  case_parse "P11" "01";
  case_parse "P12" "1.";
  case_parse "P13" ".5";
  case_parse "P14" "+1";
  case_parse "P15" "1e";
  case_parse "P16" "-";
  case_parse "P17" "1e-";
  case_parse "P18" "-0";
  case_parse "P19" "0.0e0";
  case_parse "P20" "tru";
  case_parse "P21" "truex";
  case_parse "P22" "nulL";
  case_parse "P23" "[1,2,]";
  case_parse "P24" "{\"a\":1,}";
  case_parse "P25" "// comment\n{\"a\":1}";
  case_parse "P26" "/* block */ [1, /* mid */ 2]";
  case_parse "P27" "/* unterminated [1]";
  case_parse "P28" "[1 // tail\n,2]";
  case_parse "P29" "{\"a\":1,\"b\":2,\"a\":3}";
  case_parse "P30" "{\"a\":1,\"a\":2,\"a\":3}";
  case_parse "P31" "\"a\\nb\\t\\\\\\\"\"";
  case_parse "P32" "\"\\u0041\\u00e9\\u4e2d\"";
  case_parse "P33" "\"\\ud83d\\ude00\"";
  case_parse "P34" "\"\\ud83dx\"";
  case_parse "P35" "\"\\ude00\"";
  case_parse "P36" "\"\\ud83d\\u0041\"";
  case_parse "P37" "\"bad\\xescape\"";
  case_parse "P38" "\"unterminated";
  case_parse "P39" "\"\\u00zz\"";
  case_parse "P40" "\"\\u041\"";
  case_parse "P41" "[1 2]";
  case_parse "P42" "{\"a\" 1}";
  case_parse "P43" "{a:1}";
  case_parse "P44" "[1,2";
  case_parse "P45" "{\"a\":1";
  case_parse "P46" "[]";
  case_parse "P47" "{}";
  case_parse "P48" "[[]]";
  case_parse "P49" "{\"\":{}}";
  case_parse "P50" "1 2";
  case_parse "P51" "[1]]";
  case_parse "P52" "\"\\b\\f\\r\\/\"";
  case_parse "P53" "\"\\u0001\\u001f\"";
  case_parse "P54" "[0.1,1e100,-123.456E-7]";
  case_parse "P55" "{\"x\":[{\"y\":[1,{\"z\":null}]}]}";
  case_parse "P56" "\xef\xbb\xbf{\"a\":1}";
  case_parse "P57" "[1,2] trailing";
  case_parse "P58" "/*a*/ /*b*/ true";
  case_parse "P59" "[,1]";
  case_parse "P60" "{,}";
  case_parse "P61" "\"tab\there\"";
  case_parse "P62" (nest 10);
  case_parse "P63" (nest 100);
  case_parse "P64" (nest 512);
  case_parse "P65" (nest 513);
  case_parse "P66" "{\"a\":[1,2,3],\"b\":{\"c\":[]},\"d\":[[[[]]]]}";
  case_parse "P67" "9007199254740993";
  case_parse "P68" "\"\\ud800\\udc00\"";
  case_parse "P69" "[true,false,null,\"s\",1.5,{},[]]";
  case_parse "P70" "{\"a\":1}/*tail*/"
