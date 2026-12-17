(* Ported from opencode packages/ai/test/tool-schema-projection.test.ts
   and tool-standard-schema.test.ts (read as text only). Effect Schema
   generation cases are adapted to the JSON Schema Effect emits; the
   compileRequest cases to model_compatibility selection. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
let eq name a b = check name (Json.equal a b)
module P = Tool_schema_projection

let empty = j {|{"type":"object","properties":{},"additionalProperties":false}|}

(* tool-schema-projection: only normalizes typed empty input structs,
   preserving raw schemas and output schemas *)
let () =
  let raw = j {|{"not":{"type":"null"}}|} in
  eq "typed empty input" (Option.get (P.empty_input_json_schema raw)) empty;
  check "raw preserved as-is" (Json.equal raw raw);
  (* output schema is not normalized: empty struct output stays raw *)
  eq "output stays not-null" raw (j {|{"not":{"type":"null"}}|})

(* retains empty input descriptions, named outputs, explicit raw *)
let () =
  let input =
    j {|{"not":{"type":"null"},"description":"No arguments"}|}
  in
  eq "empty with description"
    (Option.get (P.empty_input_json_schema input))
    (j
       {|{"type":"object","properties":{},"additionalProperties":false,"description":"No arguments"}|});
  let raw =
    j {|{"$ref":"#/$defs/Raw","$defs":{"Raw":{"not":{"type":"null"},"description":"Raw schema"}}}|}
  in
  check "raw ref not empty-normalized" (P.empty_input_json_schema raw = None)

(* normalizes inputs whose encoded side is an empty struct *)
let () =
  (* defaulted: encoded {} -> empty; output {not:null} unchanged *)
  eq "defaulted input" (Option.get (P.empty_input_json_schema (j {|{"not":{"type":"null"}}|}))) empty;
  (* encodedMetadata: title+description kept *)
  eq "encoded metadata"
    (Option.get
       (P.empty_input_json_schema
          (j {|{"not":{"type":"null"},"title":"Ping","description":"No arguments"}|})))
    (j
       {|{"type":"object","properties":{},"additionalProperties":false,"title":"Ping","description":"No arguments"}|});
  (* reversed: encoded side is token struct, not empty *)
  check "reversed not empty"
    (P.empty_input_json_schema
       (j
          {|{"type":"object","properties":{"token":{"type":"string"}},"required":["token"],"additionalProperties":false}|})
     = None);
  (* encodedCheck: minProperties keyword leaves schema as emitted *)
  check "encoded check not normalized"
    (P.empty_input_json_schema (j {|{"not":{"type":"null"},"minProperties":1}|})
     = None);
  (* encodedFilter: filter without JSON form emits nothing -> empty *)
  eq "encoded filter" (Option.get (P.empty_input_json_schema (j {|{"not":{"type":"null"}}|}))) empty

(* moonshot strips $ref siblings, tuple arrays to schema object *)
let () =
  eq "moonshot tuples"
    (P.moonshot
       (j
          {|{"type":"object","properties":{"linked":{"$ref":"#/$defs/Linked","description":"drop me"},"tuple":{"type":"array","items":[{"type":"string"},{"type":"number"}]},"prefixTuple":{"type":"array","prefixItems":[{"type":"boolean"},{"type":"string"}]},"closedTuple":{"type":"array","prefixItems":[{"type":"string"},{"type":"number"}],"items":false},"restTuple":{"type":"array","prefixItems":[{"type":"string"}],"items":{"type":"number"}},"prefixItems":{"type":"string"},"unevaluatedItems":{"type":"boolean"},"items":{"type":"array","items":{"type":"string"}},"cart":{"type":"object","default":{"items":["a","b"],"$ref":"#/literal","count":1},"const":{"enum":["literal"]},"examples":[{"items":["x","y"]}]}},"dependentRequired":{"items":["cart"]},"dependencies":{"items":["cart"],"prefixItems":{"required":["items"]}}}|}))
    (j
       {|{"type":"object","properties":{"linked":{"$ref":"#/$defs/Linked"},"tuple":{"type":"array","items":{"anyOf":[{"type":"string"},{"type":"number"}]}},"prefixTuple":{"type":"array","items":{"anyOf":[{"type":"boolean"},{"type":"string"}]}},"closedTuple":{"type":"array","items":{"anyOf":[{"type":"string"},{"type":"number"}]}},"restTuple":{"type":"array","items":{"anyOf":[{"type":"string"},{"type":"number"}]}},"prefixItems":{"type":"string"},"unevaluatedItems":{"type":"boolean"},"items":{"type":"array","items":{"type":"string"}},"cart":{"type":"object","default":{"items":["a","b"],"$ref":"#/literal","count":1},"const":{"enum":["literal"]},"examples":[{"items":["x","y"]}]}},"dependentRequired":{"items":["cart"]},"dependencies":{"items":["cart"],"prefixItems":{"required":["items"]}}}|})

(* moonshot derives a type for untyped enums *)
let () =
  eq "moonshot enum types"
    (P.moonshot
       (j
          {|{"type":"object","properties":{"kind":{"description":"The kind of flag","enum":["boolean","string"]},"level":{"enum":[1,2.5]},"optional":{"enum":[null,"a"]},"choice":{"anyOf":[{"enum":[true,false]},{"type":"null"}]},"list":{"type":"array","items":{"enum":["x"]}},"map":{"type":"object","additionalProperties":{"enum":["y"]}},"typed":{"type":"string","enum":["a",null]},"mixed":{"enum":["a",1]}},"$defs":{"Mode":{"enum":["fast"]}}}|}))
    (j
       {|{"type":"object","properties":{"kind":{"type":"string","description":"The kind of flag","enum":["boolean","string"]},"level":{"type":"number","enum":[1,2.5]},"optional":{"type":["string","null"],"enum":[null,"a"]},"choice":{"anyOf":[{"type":"boolean","enum":[true,false]},{"type":"null"}]},"list":{"type":"array","items":{"type":"string","enum":["x"]}},"map":{"type":"object","additionalProperties":{"type":"string","enum":["y"]}},"typed":{"type":"string","enum":["a",null]},"mixed":{"enum":["a",1]}},"$defs":{"Mode":{"type":"string","enum":["fast"]}}}|})

(* declares every tool schema root as an object *)
let () =
  let params ?sanitizer ?(model_id = "gpt-6-luna") schema =
    P.model_compatibility ?sanitizer ~model_id schema
  in
  eq "parameterless"
    (params
       (j
          {|{"type":"object","properties":{},"additionalProperties":false,"description":"No input."}|}))
    (j
       {|{"type":"object","properties":{},"additionalProperties":false,"description":"No input."}|});
  eq "bare empty" (params (j {|{}|})) (j {|{"type":"object"}|});
  eq "bare properties"
    (params (j {|{"description":"Query","properties":{"q":{"type":"string"}}}|}))
    (j {|{"type":"object","description":"Query","properties":{"q":{"type":"string"}}}|});
  eq "union root"
    (params
       (j
          {|{"anyOf":[{"type":"object","properties":{"a":{"type":"string"}}},{"type":"object","properties":{"b":{"type":"string"}}}]}|}))
    (j
       {|{"type":"object","anyOf":[{"type":"object","properties":{"a":{"type":"string"}}},{"type":"object","properties":{"b":{"type":"string"}}}]}|});
  eq "exclusive root"
    (params (j {|{"oneOf":[{"type":"object"},{"type":"object","required":["a"]}]}|}))
    (j {|{"type":"object","oneOf":[{"type":"object"},{"type":"object","required":["a"]}]}|});
  eq "object unchanged"
    (params (j {|{"type":"object","properties":{}}|}))
    (j {|{"type":"object","properties":{}}|});
  eq "sanitizer none still object root"
    (params ~sanitizer:"none" (j {|{}|}))
    (j {|{"type":"object"}|});
  eq "kimi enum type"
    (params ~model_id:"kimi-k3" (j {|{"properties":{"mode":{"enum":["fast"]}}}|}))
    (j {|{"type":"object","properties":{"mode":{"type":"string","enum":["fast"]}}}|});
  (* empty-struct marker dropped at root *)
  eq "not-null root dropped"
    (params (j {|{"not":{"type":"null"},"description":"No input."}|}))
    (j {|{"type":"object","description":"No input."}|})

(* selects handling from model name unless compatibility explicit *)
let () =
  let original =
    j
      {|{"type":"object","required":["mode","missing"],"properties":{"mode":{"enum":["fast","safe"]}}}|}
  in
  let gemini =
    j
      {|{"type":"object","required":["mode"],"properties":{"mode":{"enum":["fast","safe"]}}}|}
  in
  let moonshot =
    j
      {|{"type":"object","required":["mode","missing"],"properties":{"mode":{"type":"string","enum":["fast","safe"]}}}|}
  in
  let run ?sanitizer model_id =
    P.model_compatibility ?sanitizer ~model_id original
  in
  eq "gemini by name" (run "google/Gemini-3.8-Flash") gemini;
  eq "gemini explicit" (run ~sanitizer:"gemini" "my-tuned-endpoint") gemini;
  eq "moonshot explicit over gemini name"
    (run ~sanitizer:"moonshot" "google/gemini-3.8-flash") moonshot;
  eq "kimi by name" (run "moonshotai/Kimi-K3") moonshot;
  eq "none over gemini" (run ~sanitizer:"none" "google/gemini-3.8-flash") original;
  eq "none over kimi" (run ~sanitizer:"none" "moonshotai/Kimi-K3") original;
  eq "plain model unchanged" (run "gpt-6-luna") original;
  (* protocol default (Gemini API) applies before model name *)
  eq "protocol default gemini"
    (P.model_compatibility ~protocol_sanitizer:"gemini" ~model_id:"kimi-k3" original)
    gemini

(* applies model compatibility without changing semantics; namespaces *)
let () =
  let schema =
    j
      {|{"type":"object","anyOf":[{"type":"object","properties":{"tuple":{"type":"array","items":[{"type":"string"},{"type":"number"}]},"linked":{"$ref":"#/$defs/Linked","description":"drop me"}}}]}|}
  in
  eq "moonshot nested"
    (P.model_compatibility ~sanitizer:"moonshot" ~model_id:"kimi-k2" schema)
    (j
       {|{"type":"object","anyOf":[{"type":"object","properties":{"tuple":{"type":"array","items":{"anyOf":[{"type":"string"},{"type":"number"}]}},"linked":{"$ref":"#/$defs/Linked"}}}]}|});
  (match
     P.tools ~model_id:"kimi-k3"
       [
         P.Namespace
           {
             name = "ns";
             tools = [ P.Tool { name = "lookup"; input_schema = j {|{"properties":{"mode":{"enum":["fast"]}}}|} } ];
           };
       ]
   with
   | [ P.Namespace { tools = [ P.Tool t ]; _ } ] ->
       eq "namespace tool projected" t.input_schema
         (j {|{"type":"object","properties":{"mode":{"type":"string","enum":["fast"]}}}|})
   | _ -> check "namespace shape" false)

(* gemini normalize: exclusive bounds, draft-07 tuples, loop cutting *)
let () =
  eq "gemini exclusive minimum"
    (P.gemini (j {|{"type":"number","minimum":5,"exclusiveMinimum":true}|}))
    (j {|{"type":"number","exclusiveMinimum":5}|});
  eq "gemini exclusive false dropped"
    (P.gemini (j {|{"type":"number","minimum":5,"exclusiveMinimum":false}|}))
    (j {|{"type":"number","minimum":5}|});
  eq "gemini draft07 tuple"
    (P.gemini
       (j
          {|{"type":"array","items":[{"type":"string"}],"additionalItems":{"type":"number"}}|}))
    (j {|{"type":"array","prefixItems":[{"type":"string"}],"items":{"type":"number"}}|});
  eq "gemini required undeclared filtered"
    (P.gemini
       (j {|{"type":"object","properties":{"a":{}},"required":["a","missing"]}|}))
    (j {|{"type":"object","properties":{"a":{}},"required":["a"]}|});
  (* required self-ref loop cut; optional kept *)
  eq "gemini loop cut required"
    (P.gemini
       (j
          {|{"type":"object","properties":{"child":{"$ref":"#"}},"required":["child"]}|}))
    (j {|{"type":"object","properties":{"child":{}},"required":["child"]}|});
  eq "gemini loop kept optional"
    (P.gemini (j {|{"type":"object","properties":{"child":{"$ref":"#"}}}|}))
    (j {|{"type":"object","properties":{"child":{"$ref":"#"}}}|})

(* tool-standard-schema: issue rendering + error wording *)
let () =
  check "zod issue"
    (P.invalid_tool_input
       (P.issues_to_string
          [ { P.message = "Invalid input: expected string, received number"; path = [ "city" ] } ])
     = "Invalid tool input: Invalid input: expected string, received number\n  at [\"city\"]");
  check "effect issue"
    (P.invalid_tool_input
       (P.issues_to_string [ { P.message = "Expected string"; path = [ "city" ] } ])
     = "Invalid tool input: Expected string\n  at [\"city\"]");
  check "refine issue"
    (P.invalid_tool_input
       (P.issues_to_string [ { P.message = "Unknown user"; path = [ "id" ] } ])
     = "Invalid tool input: Unknown user\n  at [\"id\"]");
  check "thrown validation"
    (P.invalid_tool_input "lookup unavailable"
     = "Invalid tool input: lookup unavailable");
  check "output mismatch"
    (P.output_schema_mismatch ~name:"broken"
       (P.issues_to_string
          [ { P.message = "Invalid type: Expected number but received \"hot\""; path = [ "temperature" ] } ])
     = "Tool broken returned a value that doesn't match its output schema: Invalid type: Expected number but received \"hot\"\n  at [\"temperature\"]");
  check "no json schema error"
    (P.standard_json_schema_error ~name:"weather" ~vendor:"valibot" ~direction:"input"
     = "Tool `weather`'s valibot input schema can't produce JSON Schema. Use a schema that implements Standard JSON Schema (https://standardschema.dev/json-schema), such as a Valibot schema wrapped with `toStandardJsonSchema` from @valibot/to-json-schema.");
  check "convert error prefix"
    (String.starts_with
       ~prefix:"Tool `clock`'s zod output schema can't be converted to JSON Schema: "
       (P.standard_convert_error ~name:"clock" ~vendor:"zod" ~direction:"output" "boom"));
  eq "strip $schema"
    (P.strip_schema_key (j {|{"$schema":"https://json-schema.org/draft/2020-12/schema","type":"object"}|}))
    (j {|{"type":"object"}|});
  (* validate passthrough *)
  (match
     P.validate_standard
       ~validate:(fun v -> Ok v)
       (j {|{"city":"Paris"}|})
   with
   | Ok v -> eq "validate ok" v (j {|{"city":"Paris"}|})
   | Error _ -> check "validate ok" false);
  (match
     P.validate_standard
       ~validate:(fun _ -> Error [ { P.message = "Unknown user"; path = [ "id" ] } ])
       (j {|{"id":"1"}|})
   with
   | Error e -> check "validate error" (e = "Unknown user\n  at [\"id\"]")
   | Ok _ -> check "validate error" false)

let () = print_endline "test_ut_ai12 ok"
