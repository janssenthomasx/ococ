(* Differential oracle for tool_schema_projection: runs the
   real lib/tool_schema_projection.ml (+ lib/json.ml) over a
   fixed schema input set covering the Gemini and Moonshot
   projection branches, object-root normalization, sanitizer
   selection, empty-input normalization and the Standard
   Schema wordings. Inputs are JSON text parsed with
   Json.parse_exn on both sides (the SLA harness uses
   jsonm_parse on the same text); duplicate-key cases are
   built as Json.Object literals on both sides so the
   first-match find semantics are probed past the parsers'
   dedup. String results print via Printf %S, matching the
   harness's tsp_quote_s. *)

let line label value = Printf.printf "%s=%s\n%!" label value
let j s = Json.parse_exn s
let js v = Json.to_string v
let opt_js = function None -> "none" | Some v -> Json.to_string v
let q s = Printf.sprintf "%S" s
let b2s b = if b then "true" else "false"

module P = Tool_schema_projection

let gj label text = line label (js (P.gemini (j text)))
let mj label text = line label (js (P.moonshot (j text)))
let rj label text = line label (js (P.object_root (j text)))
let ej label text = line label (opt_js (P.empty_input_json_schema (j text)))
let xj label text = line label (js (P.strip_schema_key (j text)))

let mcj label ?sanitizer ?protocol_sanitizer model_id text =
  line label
    (js (P.model_compatibility ?sanitizer ?protocol_sanitizer ~model_id (j text)))

let s_schema =
  {|{"properties":{"mode":{"enum":["fast"]}},"required":["mode","missing"]}|}

let () =
  (* --- gemini --- *)
  gj "g01" {|{"type":"number","minimum":5,"exclusiveMinimum":true}|};
  gj "g02" {|{"exclusiveMinimum":true,"minimum":5}|};
  gj "g03" {|{"type":"number","minimum":5,"exclusiveMinimum":false}|};
  gj "g04" {|{"exclusiveMinimum":true}|};
  gj "g05" {|{"minimum":"5","exclusiveMinimum":true}|};
  gj "g06" {|{"exclusiveMinimum":5,"minimum":3}|};
  gj "g07" {|{"maximum":10,"exclusiveMaximum":true}|};
  gj "g08" {|{"maximum":10,"exclusiveMaximum":false}|};
  gj "g09" {|{"exclusiveMaximum":true,"maximum":"x"}|};
  gj "g10"
    {|{"type":"array","items":[{"type":"string"}],"additionalItems":{"type":"number"}}|};
  gj "g11" {|{"items":{"type":"string"},"additionalItems":{"type":"number"}}|};
  gj "g12" {|{"additionalItems":{"type":"number"}}|};
  gj "g13"
    {|{"properties":{"a":{},"b":{}},"required":["a",1,"missing","b",true,null]}|};
  gj "g14" {|{"required":["a","missing"]}|};
  gj "g15" {|{"properties":{"a":{}},"required":"a"}|};
  gj "g16" {|{"properties":[],"required":["a"]}|};
  gj "g17"
    {|{"patternProperties":{"^x":{"exclusiveMinimum":true,"minimum":1}},"$defs":{"D":{"items":[{"type":"string"}]}},"dependentSchemas":{"a":{"minimum":2,"exclusiveMinimum":true}},"dependencies":{"b":{"type":"object"}}}|};
  gj "g18"
    {|{"default":{"items":[1,2],"exclusiveMinimum":true},"const":{"required":["x"]},"enum":[{"items":[]}],"examples":[{"minimum":1}],"dependentRequired":{"a":["b"]}}|};
  gj "g19" {|{"allOf":[{"exclusiveMinimum":true,"minimum":1},[{"items":[{}]}]]}|};
  gj "g20" {|{"type":"object","properties":{"child":{"$ref":"#"}},"required":["child"]}|};
  gj "g21" {|{"type":"object","properties":{"child":{"$ref":"#"}}}|};
  gj "g22" {|{"type":"array","items":{"$ref":"#"}}|};
  gj "g23" {|{"type":"array","minItems":1,"items":{"$ref":"#"}}|};
  gj "g24" {|{"type":"array","minItems":0.5,"items":{"$ref":"#"}}|};
  gj "g25" {|{"type":"array","minItems":"x","items":{"$ref":"#"}}|};
  gj "g26" {|{"type":"array","minItems":-2,"items":{"$ref":"#"}}|};
  gj "g27" {|{"type":"array","minItems":0,"items":{"$ref":"#"}}|};
  gj "g28" {|{"type":"array","minItems":1e2,"items":{"$ref":"#"}}|};
  gj "g29"
    {|{"type":"object","properties":{"child":{"type":"object","properties":{"gc":{"$ref":"#"}},"required":["gc"]}},"required":["child"]}|};
  gj "g30"
    {|{"type":"object","properties":{"child":{"type":"object","properties":{"gc":{"$ref":"#"}}}},"required":["child"]}|};
  gj "g31"
    {|{"$defs":{"Node":{"type":"object","properties":{"next":{"$ref":"#/$defs/Node"}},"required":["next"]}},"type":"object"}|};
  gj "g32"
    {|{"$defs":{"Node":{"type":"object","properties":{"next":{"$ref":"#/$defs/Node"}}}}}|};
  gj "g33"
    {|{"definitions":{"A":{"type":"object","properties":{"next":{"$ref":"#/definitions/A"}},"required":["next"]},"B":{"$ref":"#/definitions/A"}}}|};
  gj "g34" {|{"$ref":"#"}|};
  gj "g35" {|{"$ref":"#/$defs/X","description":"d","$defs":{"X":{"type":"string"}}}|};
  gj "g36" {|"x"|};
  gj "g37" {|[{"exclusiveMinimum":true,"minimum":1}]|};
  gj "g38" {|5|};
  gj "g39" {|null|};
  gj "g40" {|true|};
  gj "g41" {|{"properties":"nope","$defs":[1]}|};
  gj "g42" {|{"properties":{},"required":["a"]}|};
  gj "g43" {|{"items":{"exclusiveMinimum":true,"minimum":1}}|};
  gj "g44"
    {|{"dependencies":{"a":{"$ref":"#"}},"properties":{"a":{}},"required":["a"]}|};
  gj "g45"
    {|{"dependentRequired":{"a":["b"]},"properties":{"a":{"$ref":"#"}},"required":["a"]}|};
  gj "g46" {|{"$defs":{"N":{"type":"array","minItems":2,"items":{"$ref":"#/$defs/N"}}}}|};
  gj "g47" {|{"$defs":{"N":{"type":"array","items":{"$ref":"#/$defs/N"}}}}|};
  gj "g48"
    {|{"properties":{"child":{"type":"array","items":{"$ref":"#"}}},"required":["child"]}|};
  gj "g49"
    {|{"properties":{"child":{"type":"array","minItems":1,"items":{"$ref":"#"}}},"required":["child"]}|};
  gj "g50"
    {|{"default":{"$ref":"#"},"properties":{"child":{"$ref":"#"}},"required":["child"]}|};
  line "g51"
    (js
       (P.gemini
          (Json.Object
             [
               ("minimum", Json.Number "5");
               ("minimum", Json.Number "9");
               ("exclusiveMinimum", Json.Bool true);
             ])));
  line "g52"
    (js
       (P.gemini
          (Json.Object
             [
               ("properties", Json.Object [ ("a", Json.Object []) ]);
               ("properties", Json.Object [ ("b", Json.Object []) ]);
               ("required", Json.Array [ Json.String "a"; Json.String "b" ]);
             ])));
  gj "g53"
    {|{"type":"object","properties":{"a":{"type":"object","properties":{"b":{"type":"object","properties":{"c":{"exclusiveMinimum":true,"minimum":1}}}}}}}|};
  gj "g54" {|{"items":[[[{"exclusiveMinimum":true,"minimum":1}]]]}|};
  gj "g55"
    {|{"exclusiveMinimum":true,"minimum":5,"exclusiveMaximum":true,"maximum":9}|};
  gj "g56"
    {|{"minimum":5,"maximum":9,"exclusiveMinimum":false,"exclusiveMaximum":false}|};
  gj "g57" {|{"required":[["a"],{"x":1}],"properties":{"a":{}}}|};
  gj "g58" {|{"$defs":{"A":{"$ref":"#/$defs/B"},"B":{"$ref":"#/$defs/A"}}}|};
  gj "g59"
    {|{"properties":{"a":{"$ref":"#/$defs/A"}},"$defs":{"A":{"type":"object","properties":{"self":{"$ref":"#/$defs/A"}},"required":["self"]}}}|};
  gj "g60"
    {|{"minItems":2,"items":{"type":"object","properties":{"x":{"$ref":"#"}},"required":["x"]}}|};
  gj "g61" {|{"items":{"$ref":"#"},"minItems":0.0}|};
  gj "g62" {|{"items":{"$ref":"#"},"minItems":-0}|}

let () =
  (* --- moonshot --- *)
  mj "m01" {|{"$ref":"#/$defs/L","description":"drop","type":"object"}|};
  mj "m02" {|{"$ref":5,"type":"string"}|};
  mj "m03" {|{"items":[{"type":"string"},{"type":"number"}]}|};
  mj "m04" {|{"items":[{"type":"string"}]}|};
  mj "m05" {|{"items":[]}|};
  mj "m06" {|{"prefixItems":[{"type":"boolean"},{"type":"string"}]}|};
  mj "m07" {|{"prefixItems":[{"type":"string"}],"items":{"type":"number"}}|};
  mj "m08"
    {|{"prefixItems":[{"type":"string"}],"items":[{"type":"number"},{"type":"boolean"}]}|};
  mj "m09" {|{"prefixItems":[{"type":"string"},{"type":"number"}],"items":false}|};
  mj "m10" {|{"prefixItems":[]}|};
  mj "m11" {|{"prefixItems":{"type":"string"},"items":{"type":"number"}}|};
  mj "m12" {|{"prefixItems":{"type":"string"}}|};
  mj "m13" {|{"items":[{"type":"string"}],"prefixItems":[{"type":"boolean"}]}|};
  mj "m14" {|{"unevaluatedItems":{"type":"boolean"},"items":{"type":"string"}}|};
  mj "m15" {|{"enum":["a","b"]}|};
  mj "m16" {|{"enum":[1,2.5]}|};
  mj "m17" {|{"enum":[null,"a"]}|};
  mj "m18" {|{"enum":["a",null]}|};
  mj "m19" {|{"enum":[null]}|};
  mj "m20" {|{"enum":[true,false]}|};
  mj "m21" {|{"enum":[[1],{"a":1}]}|};
  mj "m22" {|{"enum":["a",1]}|};
  mj "m23" {|{"enum":[]}|};
  mj "m24" {|{"enum":[null,null]}|};
  mj "m25" {|{"enum":[1,"a",null]}|};
  mj "m26" {|{"enum":[null,true]}|};
  mj "m27" {|{"type":"string","enum":["a",null]}|};
  mj "m28" {|{"enum":"x"}|};
  mj "m29" {|{"type":["string","null"],"enum":["a"]}|};
  mj "m30" {|{"description":"d","enum":["a"]}|};
  mj "m31"
    {|{"$defs":{"Mode":{"enum":["fast"]}},"default":{"enum":[1]},"properties":{"x":{"$ref":"#/y","description":"d"}}}|};
  mj "m32" {|"x"|};
  mj "m33" {|[{"enum":["a"]}]|};
  mj "m34" {|{"anyOf":[{"enum":[true]}]}|};
  mj "m35" {|{"items":{"enum":["x"]}}|};
  mj "m36" {|{"additionalProperties":{"enum":["y"]}}|};
  line "m37"
    (js
       (P.moonshot
          (Json.Object
             [
               ("enum", Json.Array [ Json.String "a" ]);
               ("type", Json.String "number");
             ])));
  line "m38"
    (js
       (P.moonshot
          (Json.Object
             [
               ("type", Json.String "number");
               ("type", Json.String "string");
               ("enum", Json.Array [ Json.Number "1" ]);
             ])));
  mj "m39" {|{"items":[{"$ref":"#/a","x":1},{"enum":["e"]}]}|};
  mj "m40" {|{"prefixItems":[{"enum":["a"]}],"items":[{"enum":[1]}]}|};
  mj "m41" {|{"properties":{"a":{"items":[{"enum":[null]}]}}}|};
  mj "m42"
    {|{"type":"object","properties":{"linked":{"$ref":"#/$defs/Linked","description":"drop me"},"tuple":{"type":"array","items":[{"type":"string"},{"type":"number"}]},"prefixTuple":{"type":"array","prefixItems":[{"type":"boolean"},{"type":"string"}]},"closedTuple":{"type":"array","prefixItems":[{"type":"string"},{"type":"number"}],"items":false},"restTuple":{"type":"array","prefixItems":[{"type":"string"}],"items":{"type":"number"}},"prefixItems":{"type":"string"},"unevaluatedItems":{"type":"boolean"},"items":{"type":"array","items":{"type":"string"}},"cart":{"type":"object","default":{"items":["a","b"],"$ref":"#/literal","count":1},"const":{"enum":["literal"]},"examples":[{"items":["x","y"]}]},"dependentRequired":{"items":["cart"]},"dependencies":{"items":["cart"],"prefixItems":{"required":["items"]}}}}|};
  mj "m43" {|{"enum":[{},[]]}|};
  mj "m44" {|{"enum":[[],[]]}|};
  mj "m45" {|{"items":{"prefixItems":[{"type":"string"}],"items":{"type":"number"}}}|};
  mj "m46" {|{"prefixItems":[{"type":"string"}],"items":"x"}|};
  mj "m47" {|{"items":5,"prefixItems":[{"type":"string"}]}|};
  mj "m48" {|{"enum":["a"],"type":null}|}

let () =
  (* --- object_root --- *)
  rj "r01" {|{}|};
  rj "r02" {|{"type":"object","properties":{}}|};
  rj "r03" {|{"type":"string"}|};
  rj "r04" {|{"type":5}|};
  rj "r05" {|{"not":{"type":"null"},"description":"d"}|};
  rj "r06" {|{"type":"object","not":{"type":"null"},"title":"t"}|};
  rj "r07" {|{"type":"string","not":{"type":"null"}}|};
  rj "r08" {|{"not":{"type":"null","extra":1}}|};
  rj "r09" {|{"not":{"type":"string"}}|};
  rj "r10" {|{"not":"null"}|};
  rj "r11" {|{"anyOf":[{"type":"object"}]}|};
  rj "r12" {|{"anyOf":[{"type":"object","properties":{}}]}|};
  rj "r13" {|{"anyOf":[{"type":"string"},{"type":"object"}]}|};
  rj "r14" {|{"anyOf":"x"}|};
  rj "r15" {|{"anyOf":[{"type":"object"}],"description":"d"}|};
  rj "r16" {|"x"|};
  rj "r17" {|[1,2]|};
  rj "r18" {|{"type":"object","anyOf":[{"type":"object"}]}|};
  line "r19"
    (js
       (P.object_root
          (Json.Object
             [ ("type", Json.String "string"); ("type", Json.String "object") ])));
  line "r20"
    (js
       (P.object_root
          (Json.Object
             [
               ("not", Json.Object [ ("type", Json.String "null") ]);
               ("not", Json.Object [ ("type", Json.String "string") ]);
             ])));
  rj "r21" {|{"not":{"type":"null"},"type":"object","description":"d"}|};
  rj "r22" {|{"anyOf":[{"type":"object"}],"not":{"type":"null"}}|};
  rj "r23" {|{"oneOf":[{"type":"object"}]}|};
  rj "r24" {|{"type":null,"not":{"type":"null"}}|}

let () =
  (* --- model_compatibility selection --- *)
  mcj "c01" "google/Gemini-3.8-Flash" s_schema;
  mcj "c02" "moonshotai/Kimi-K3" s_schema;
  mcj "c03" ~sanitizer:"moonshot" "google/gemini-3.8-flash" s_schema;
  mcj "c04" ~sanitizer:"none" "google/gemini-3.8-flash" s_schema;
  mcj "c05" ~protocol_sanitizer:"gemini" "kimi-k3" s_schema;
  mcj "c06" ~protocol_sanitizer:"none" "google/gemini" s_schema;
  mcj "c07" ~sanitizer:"bogus" "google/gemini" s_schema;
  mcj "c08" ~protocol_sanitizer:"bogus" "google/gemini" s_schema;
  mcj "c09" "GEMINI" s_schema;
  mcj "c10" "gemini-kimi" s_schema;
  mcj "c11" "kimi-gemini" s_schema;
  mcj "c12" "" s_schema;
  mcj "c13" ~sanitizer:"" "gemini" s_schema;
  mcj "c14" "xgeminix" s_schema;
  mcj "c15" "gemin" s_schema;
  mcj "c16" "KIMI" s_schema;
  mcj "c17" ~sanitizer:"gemini" ~protocol_sanitizer:"moonshot" "kimi" s_schema;
  mcj "c18" "gpt-6-luna" {|{"not":{"type":"null"},"description":"No input."}|};
  mcj "c19" "gemini" {|{"not":{"type":"null"},"description":"No input."}|};
  mcj "c20" "kimi" {|"x"|};
  mcj "c21" ~protocol_sanitizer:"moonshot" "gemini"
    {|{"items":[{"type":"string"},{"type":"number"}]}|};
  mcj "c22" ~sanitizer:"none" "gemini" {|{}|}

let san_s = function
  | Some P.Gemini -> "gemini"
  | Some P.Moonshot -> "moonshot"
  | Some P.No_sanitizer -> "no_sanitizer"
  | None -> "none"

let () =
  line "n01" (san_s (P.sanitizer_of_name "gemini"));
  line "n02" (san_s (P.sanitizer_of_name "moonshot"));
  line "n03" (san_s (P.sanitizer_of_name "none"));
  line "n04" (san_s (P.sanitizer_of_name "Gemini"));
  line "n05" (san_s (P.sanitizer_of_name ""));
  line "n06" (san_s (P.sanitizer_of_name " gemini"));
  line "n07" (san_s (P.sanitizer_of_name "gemini "));
  line "n08" (san_s (P.sanitizer_of_name "NONE"));
  line "k01" (b2s (P.contains_ci "Gemini" "gemini"));
  line "k02" (b2s (P.contains_ci "abc" ""));
  line "k03" (b2s (P.contains_ci "" "x"));
  line "k04" (b2s (P.contains_ci "" ""));
  line "k05" (b2s (P.contains_ci "aBc" "Ab"));
  line "k06" (b2s (P.contains_ci "abc" "abcd"));
  line "k07" (b2s (P.contains_ci "aaaa" "aa"));
  line "k08" (b2s (P.contains_ci "xyz" "y"));
  line "k09" (b2s (P.contains_ci "xyz" "w"));
  line "k10" (b2s (P.contains_ci "Kimi" "KIMI"));
  line "k11" (b2s (P.contains_ci "a\195\169b" "\195\169"));
  line "k12" (b2s (P.contains_ci "gemini" "GEMINI"));
  line "k13" (b2s (P.contains_ci "abc" "ABC"));
  line "k14" (b2s (P.contains_ci "a" "A"));
  line "k15" (b2s (P.contains_ci "Z" "["));
  line "k16" (b2s (P.contains_ci "[" "{"))

let rec entry_s = function
  | P.Tool t -> "tool:" ^ t.name ^ "=" ^ Json.to_string t.input_schema
  | P.Namespace ns ->
      "ns:" ^ ns.name ^ ":[" ^ String.concat ";" (List.map entry_s ns.tools) ^ "]"

let entries_s es = String.concat ";" (List.map entry_s es)

let tool name schema : P.entry = P.Tool { name; input_schema = j schema }

let () =
  (* --- tools --- *)
  line "t01"
    (entries_s (P.tools ~model_id:"kimi-k3" [ tool "lookup" s_schema ]));
  line "t02"
    (entries_s
       (P.tools ~model_id:"kimi-k3"
          [ P.Namespace { name = "ns"; tools = [ tool "lookup" s_schema ] } ]));
  line "t03" (entries_s (P.tools ~model_id:"kimi-k3" []));
  line "t04"
    (entries_s
       (P.tools ~model_id:"gemini"
          [ P.Namespace { name = "empty"; tools = [] } ]));
  line "t05"
    (entries_s
       (P.tools ~sanitizer:"moonshot" ~model_id:"x"
          [
            P.Namespace
              {
                name = "outer";
                tools =
                  [
                    P.Namespace
                      {
                        name = "inner";
                        tools =
                          [
                            tool "a"
                              {|{"items":[{"type":"string"},{"type":"number"}]}|};
                          ];
                      };
                    tool "b" {|{}|};
                  ];
              };
          ]));
  line "t06"
    (entries_s (P.tools ~model_id:"kimi" [ tool "a" {|"x"|} ]));
  line "t07"
    (entries_s
       (P.tools ~protocol_sanitizer:"gemini" ~model_id:"kimi"
          [ tool "a" s_schema; tool "b" {|{"type":"string"}|} ]));
  line "t08"
    (entries_s
       (P.tools ~sanitizer:"none" ~model_id:"gemini"
          [
            P.Namespace { name = "ns"; tools = [ tool "a" s_schema ] };
            tool "b" s_schema;
          ]))

let () =
  (* --- empty_input_json_schema --- *)
  ej "e01" {|{"not":{"type":"null"}}|};
  ej "e02" {|{"not":{"type":"null"},"description":"No arguments"}|};
  ej "e03"
    {|{"not":{"type":"null"},"title":"T","description":"D","default":1,"examples":[1],"readOnly":true,"writeOnly":false}|};
  ej "e04" {|{"not":{"type":"null"},"minProperties":1}|};
  ej "e05" {|{"not":{"type":"null"},"type":"object"}|};
  ej "e06" {|{"not":{"type":"string"}}|};
  ej "e07" {|{}|};
  ej "e08" {|"x"|};
  ej "e09" {|{"not":{"type":"null","x":1}}|};
  ej "e10" {|{"not":{"type":"null"},"properties":{}}|};
  line "e11"
    (opt_js
       (P.empty_input_json_schema
          (Json.Object
             [
               ("not", Json.Object [ ("type", Json.String "null") ]);
               ("not", Json.Object [ ("type", Json.String "string") ]);
               ("title", Json.String "t");
             ])));
  ej "e12" {|{"description":"d","not":{"type":"null"},"readOnly":true}|};
  ej "e13" {|{"not":null}|};
  ej "e14" {|{"not":{"type":"null"},"additionalProperties":false}|};
  ej "e15" {|[1]|}

let issue message path : P.issue = { P.message; path }

let val_s = function
  | Ok v -> "ok:" ^ Json.to_string v
  | Error e -> "err:" ^ q e

let () =
  (* --- standard schema --- *)
  line "s01" (q (P.issue_to_string (issue "Expected string" [])));
  line "s02" (q (P.issue_to_string (issue "Expected string" [ "city" ])));
  line "s03" (q (P.issue_to_string (issue "M" [ "a"; "b"; "c" ])));
  line "s04"
    (q
       (P.issue_to_string
          (issue "M"
             [ "a\"b"; "c\\d"; "e\nf"; "g\th"; "\001\127\195\169" ])));
  line "s05" (q (P.issues_to_string []));
  line "s06"
    (q (P.issues_to_string [ issue "m1" [ "x" ]; issue "m2" [] ]));
  line "s07" (q (P.issue_to_string (issue "" [ "x" ])));
  line "s08" (q (P.issue_to_string (issue "line1\nline2" [ "p" ])));
  line "s09"
    (val_s (P.validate_standard ~validate:(fun v -> Ok v) (j {|{"city":"Paris"}|})));
  line "s10"
    (val_s
       (P.validate_standard ~validate:(fun _ -> Ok (j {|{"n":1}|})) (j {|5|})));
  line "s11"
    (val_s
       (P.validate_standard
          ~validate:(fun _ -> Error [ issue "Unknown user" [ "id" ] ])
          (j {|{"id":"1"}|})));
  line "s12"
    (val_s (P.validate_standard ~validate:(fun _ -> Error []) (j {|null|})));
  line "s13" (q (P.invalid_tool_input "lookup unavailable"));
  line "s14"
    (q
       (P.output_schema_mismatch ~name:"broken"
          (P.issues_to_string
             [
               issue "Invalid type: Expected number but received \"hot\""
                 [ "temperature" ];
             ])));
  line "s15"
    (q
       (P.standard_json_schema_error ~name:"weather" ~vendor:"valibot"
          ~direction:"input"));
  line "s16"
    (q
       (P.standard_json_schema_error ~name:"clock" ~vendor:"zod"
          ~direction:"output"));
  line "s17"
    (q
       (P.standard_convert_error ~name:"clock" ~vendor:"zod" ~direction:"output"
          "boom"));
  line "s18"
    (q
       (P.standard_convert_error ~name:"a%b`c" ~vendor:"v" ~direction:"input"
          "x\ny"));
  line "s19"
    (q
       (P.invalid_tool_input
          (P.issues_to_string
             [
               issue "Invalid input: expected string, received number"
                 [ "city" ];
             ])));
  line "s20" (q (P.issue_to_string (issue "M" [ "" ])))

let () =
  (* --- strip_schema_key --- *)
  xj "x01"
    {|{"$schema":"https://json-schema.org/draft/2020-12/schema","type":"object"}|};
  xj "x02" {|{"type":"object","$schema":"x","properties":{}}|};
  xj "x03" {|{"type":"object"}|};
  xj "x04" {|"x"|};
  xj "x05" {|[1]|};
  line "x06"
    (js
       (P.strip_schema_key
          (Json.Object
             [
               ("$schema", Json.String "a");
               ("type", Json.String "object");
               ("$schema", Json.String "b");
             ])))

let deep_gemini =
  let rec go n =
    if n = 0 then j {|{"exclusiveMinimum":true,"minimum":1}|}
    else Json.Object [ ("properties", Json.Object [ ("a", go (n - 1)) ]) ]
  in
  go 40

let deep_moonshot =
  let rec go n =
    if n = 0 then j {|{"enum":["x"]}|}
    else Json.Object [ ("properties", Json.Object [ ("a", go (n - 1)) ]) ]
  in
  go 40

let wide =
  let props =
    List.init 60 (fun i ->
        ("p" ^ string_of_int i, Json.Object [ ("enum", Json.Array [ Json.String "v" ]) ]))
  in
  let required =
    Json.Array
      (List.init 60 (fun i -> Json.String ("p" ^ string_of_int i))
      @ [ Json.String "missing" ])
  in
  Json.Object [ ("properties", Json.Object props); ("required", required) ]

let deep_array =
  let rec go n =
    if n = 0 then j {|{"items":[{"type":"string"}]}|} else Json.Array [ go (n - 1) ]
  in
  Json.Object [ ("items", go 30) ]

let deep_entries =
  let rec go n : P.entry =
    if n = 0 then tool "leaf" s_schema
    else P.Namespace { name = "n" ^ string_of_int n; tools = [ go (n - 1) ] }
  in
  [ go 10 ]

let () =
  (* --- deep / wide --- *)
  line "d01" (js (P.gemini deep_gemini));
  line "d02" (js (P.moonshot deep_moonshot));
  line "d03" (js (P.gemini wide));
  line "d04" (js (P.moonshot wide));
  line "d05" (js (P.gemini deep_array));
  line "d06" (entries_s (P.tools ~model_id:"kimi" deep_entries))
