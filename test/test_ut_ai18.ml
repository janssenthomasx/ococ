(* Ported from opencode packages/ai/test/openai-freeform.test.ts
   (read as text only): resolve/format gating, raw<->JSON conversion,
   streamed fragments, close/final/header metadata, item-id keeping,
   and the // @options: line grammar/description/parse/toRaw for
   tools with other parameters. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s
module F = Ai_freeform

let input_schema =
  j
    {|{"type":"object","properties":{"code":{"type":"string"}},"required":["code"],"additionalProperties":false}|}

let tool ?(schema = input_schema) ?(freeform = Some (F.Text None)) ?(native = false) () :
    F.tool =
  {
    name = "run";
    description = "Run code";
    input_schema = schema;
    freeform;
    native;
  }

let resolve ?(formats = [ "text"; "lark"; "regex" ]) definition =
  F.resolve definition formats

let custom : F.custom = { field = "code"; format = F.Text None; options = None }
let customs = [ ("run", custom) ]

let raw_cases = [ "say \"hi\"\n\tdone\\"; "na\xc3\xafve \xf0\x9f\x98\x80 \xe2\x80\xa8"; "\x00 }{ ]" ]

let () =
  (* resolves a freeform tool to its string field *)
  check "resolve custom" (resolve (tool ()) = Some custom);
  check "no freeform" (resolve (tool ~freeform:None ()) = None);
  check "native stays json" (resolve (tool ~native:true ()) = None);
  check "number field"
    (resolve
       (tool
          ~schema:
            (j
               {|{"type":"object","properties":{"code":{"type":"number"}},"required":["code"]}|})
          ())
    = None);
  check "not required"
    (resolve
       (tool
          ~schema:
            (j
               {|{"type":"object","properties":{"code":{"type":"string"}},"required":[]}|})
          ())
    = None);
  check "named field"
    (resolve (tool ~freeform:(Some (F.Text (Some "code"))) ())
    = Some { custom with format = F.Text (Some "code") });
  (* only sends a format the model accepts *)
  check "text+lark" (resolve ~formats:[ "text"; "lark" ] (tool ()) = Some custom);
  check "no formats" (F.resolve (tool ()) [] = None);
  check "empty formats" (resolve ~formats:[] (tool ()) = None);
  check "regex only" (resolve ~formats:[ "regex" ] (tool ()) = None);
  (* converts between raw text and the JSON input *)
  List.iter
    (fun raw ->
      let parsed = F.parse (Some custom) raw in
      check "parse raw"
        (Json.equal (j parsed.input) (Json.Object [ ("code", Json.String raw) ]));
      check "to_raw" (F.to_raw custom (Json.Object [ ("code", Json.String raw) ]) None = raw))
    raw_cases;
  check "undeclared fills input" ((F.parse None "x").input = {|{"input":"x"}|});
  check "non-string field json"
    (F.to_raw custom (j {|{"code":1}|}) None = {|{"code":1}|});
  (* streams raw chunks as JSON fragments that add up *)
  List.iter
    (fun raw ->
      let chunks =
        List.init (String.length raw) (fun i -> String.sub raw i 1)
      in
      let fragments =
        F.stream_start (Some custom) "" :: List.map F.stream_delta chunks
      in
      let pending : F.pending =
        {
          id = "call_1";
          name = "run";
          input = String.concat "" fragments;
          native = None;
        }
      in
      let state, events =
        F.close [ ("ctc_1", pending) ] [ "ctc_1" ] customs "openai" None
      in
      check "close delta"
        (match events with
        | [ Ai_tool_stream.Input_delta { text; _ } ] -> text = "\"}"
        | _ -> false);
      let closed = List.assoc "ctc_1" state in
      check "streamed input"
        (Json.equal (j closed.input) (Json.Object [ ("code", Json.String raw) ])))
    raw_cases;
  (* final input wins over streamed *)
  let pending : F.pending =
    {
      id = "call_1";
      name = "run";
      input = F.stream_start (Some custom) "partial";
      native = None;
    }
  in
  let state, events =
    F.close [ ("ctc_1", pending) ] [ "ctc_1"; "missing" ] customs "openai"
      (Some "different")
  in
  check "final no events" (events = []);
  check "final input"
    (Json.equal
       (j (List.assoc "ctc_1" state).input)
       (j {|{"code":"different"}|}));
  let _, events =
    F.close [ ("ctc_1", pending) ] [ "ctc_1" ] customs "openai" None
  in
  check "no final one delta" (List.length events = 1);
  (* keeps an item id only while the call type is unchanged *)
  let custom_call = Json.Object [ ("openai", F.metadata "ctc_1" true) ] in
  let function_call = Json.Object [ ("openai", F.metadata "fc_1" false) ] in
  check "keeps custom" (F.keeps_item_id (Some custom_call) "openai" true);
  check "drops custom->function" (not (F.keeps_item_id (Some custom_call) "openai" false));
  check "keeps function" (F.keeps_item_id (Some function_call) "openai" false);
  check "drops function->custom"
    (not (F.keeps_item_id (Some function_call) "openai" true));
  check "no native function" (F.keeps_item_id None "openai" false);

  (* --- other parameters --- *)
  let schema properties required =
    Json.Object
      [
        ("type", Json.String "object");
        ( "properties",
          Json.Object (("code", j {|{"type":"string"}|}) :: properties) );
        ("required", Json.Array (List.map (fun name -> Json.String name) required));
      ]
  in
  let execute_schema =
    schema
      [
        ( "timeout",
          j {|{"type":"integer","exclusiveMinimum":0,"description":"How long to wait."}|} );
        ("background", j {|{"type":"boolean"}|});
      ]
      [ "code" ]
  in
  let format = F.Text (Some "code") in
  let options =
    Option.get (resolve (tool ~schema:execute_schema ~freeform:(Some format) ()))
  in
  let parsed raw definition =
    let result = F.parse (Some definition) raw in
    (j result.input, result.header)
  in
  (* order-free grammar and description *)
  let grammar_text =
    match options.options with
    | Some { grammar = Some text; _ } -> text
    | _ -> failwith "grammar"
  in
  let expected_grammar =
    String.concat "\n"
      [
        "start: ff_line ff_body | ff_plain";
        {|ff_line: "// @options:" " "* "{" " "* ff_pair (" "* "," " "* ff_pair)* " "* "}" "\n"|};
        {|ff_pair: "\"timeout\"" " "* ":" " "* /[1-9][0-9]*/ | "\"background\"" " "* ":" " "* ("true" | "false")|};
        {|ff_body: /[\s\S]+/|};
        {|ff_plain: /(?:[^\/]|\/[^\/]|\/\/[^ ]|\/\/ [^@]|\/\/ @[^o]|\/\/ @o[^p]|\/\/ @op[^t]|\/\/ @opt[^i]|\/\/ @opti[^o]|\/\/ @optio[^n]|\/\/ @option[^s]|\/\/ @options[^:])[\s\S]*|\/|\/\/|\/\/ |\/\/ @|\/\/ @o|\/\/ @op|\/\/ @opt|\/\/ @opti|\/\/ @optio|\/\/ @option|\/\/ @options/|};
      ]
  in
  if grammar_text <> expected_grammar then
    failwith ("grammar mismatch:\n" ^ grammar_text);
  check "description"
    (F.description (tool ()) options
    = String.concat "\n"
        [
          "Run code";
          "";
          "To set the parameters below, start with a `// @options:` line holding a JSON object of them, then write `code` from the next line. Leave the line out to use the defaults.";
          "- `timeout` (integer): How long to wait.";
          "- `background` (boolean)";
          "For example:";
          {|// @options: {"background": true}|};
          "<code>";
        ]);
  (* keys in any order, spaces, replay as written *)
  let cases =
    [
      ("// @options: {\"timeout\":5000}\nawait build()", {|{"code":"await build()","timeout":5000}|});
      ("// @options: { \"timeout\": 1, \"background\": true }\nx", {|{"code":"x","timeout":1,"background":true}|});
      ("// @options:{\"background\" :false,\"timeout\":2}\r\nx", {|{"code":"x","timeout":2,"background":false}|});
      ("await build()", {|{"code":"await build()"}|});
    ]
  in
  List.iter
    (fun (raw, expected) ->
      let input, header = parsed raw options in
      check "options input" (Json.equal input (j expected));
      let expected_header =
        if String.length raw >= 2 && String.sub raw 0 2 = "//" then
          Some (String.sub raw 0 (String.index raw '\n'))
        else None
      in
      check "options header" (header = expected_header);
      check "options replay"
        (F.to_raw options input (Option.map (fun h -> Json.String h) header) = raw))
    cases;
  (* fresh line when input no longer matches *)
  let header = Json.String {|// @options: { "background": true }|} in
  check "fresh line"
    (F.to_raw options (j {|{"code":"x","background":true,"timeout":9}|}) (Some header)
    = "// @options: {\"timeout\":9,\"background\":true}\nx");
  check "fresh no header"
    (F.to_raw options (j {|{"code":"x","background":true}|}) None
    = "// @options: {\"background\":true}\nx");
  check "no options plain"
    (F.to_raw options (j {|{"code":"x"}|}) (Some header) = "x");
  (* non-JSON-object line stays raw *)
  check "malformed line raw"
    ((F.parse (Some options) "// @options: {timeout: 1}\nx").input
    = "// @options: {timeout: 1}\nx");
  let input, header = parsed "// @options: {\"timeout\":\"5\"}\nx" options in
  check "schema checks values"
    (Json.equal input (j {|{"code":"x","timeout":"5"}|})
    && header = Some {|// @options: {"timeout":"5"}|});
  let input, header = parsed {|// @options: {"background":true}|} options in
  check "line alone plain"
    (Json.equal input (j {|{"code":"// @options: {\"background\":true}"}|})
    && header = None);
  (* number, string and enum values *)
  let definition =
    Option.get
      (resolve
         (tool
            ~schema:
              (schema
                 [
                   ("ratio", j {|{"type":"number"}|});
                   ("cwd", j {|{"type":"string"}|});
                   ("mode", j {|{"type":"string","enum":["fast","safe"]}|});
                 ]
                 [ "code" ])
            ~freeform:(Some format) ()))
  in
  let grammar_text =
    match definition.options with
    | Some { grammar = Some text; _ } -> text
    | _ -> failwith "grammar2"
  in
  let contains needle =
    let n = String.length needle and m = String.length grammar_text in
    let rec go i = i + n <= m && (String.sub grammar_text i n = needle || go (i + 1)) in
    go 0
  in
  check "ratio rule"
    (contains {|"\"ratio\"" " "* ":" " "* /-?(?:0|[1-9][0-9]*)(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?/|});
  check "cwd rule"
    (contains
       {|"\"cwd\"" " "* ":" " "* /"(?:[^"\\\x00-\x1f]|\\["\\\/bfnrt]|\\u[0-9a-fA-F]{4})*"/|});
  check "mode rule"
    (contains {|"\"mode\"" " "* ":" " "* ("\"fast\"" | "\"safe\"")|});
  let input, _ =
    parsed "// @options: {\"mode\": \"safe\", \"ratio\": 1.5e2, \"cwd\": \"C:\\\\src\"}\nls"
      definition
  in
  check "typed values"
    (Json.equal input (j {|{"code":"ls","mode":"safe","ratio":150,"cwd":"C:\\src"}|}));
  (* required parameter requires the line *)
  let definition =
    Option.get
      (resolve
         (tool
            ~schema:(schema [ ("path", j {|{"type":"string"}|}) ] [ "code"; "path" ])
            ~freeform:(Some format) ()))
  in
  check "required grammar head"
    (match definition.options with
    | Some { grammar = Some text; _ } ->
        List.hd (String.split_on_char '\n' text) = "start: ff_line ff_body"
    | _ -> false);
  let input, _ = parsed "// @options: {\"path\": \"a.ts\"}\nx" definition in
  check "required parse" (Json.equal input (j {|{"code":"x","path":"a.ts"}|}));
  (* composes a tool's own grammar as the body *)
  let own_grammar = "start: patch LF\npatch: \"*** \" /(.+)/\n%import common.LF" in
  let definition =
    Option.get
      (resolve
         (tool ~schema:execute_schema
            ~freeform:(Some (F.Lark { grammar = own_grammar; field = Some "code" }))
            ()))
  in
  (match definition.options with
  | Some { grammar = Some text; _ } ->
      let lines = String.split_on_char '\n' text in
      check "lark head" (List.hd lines = "start: ff_line fb_start | fb_start");
      let tail = List.filteri (fun i _ -> i >= List.length lines - 3) lines in
      check "lark tail"
        (tail = [ "fb_start: patch LF"; {|patch: "*** " /(.+)/|}; "%import common.LF" ])
  | _ -> failwith "lark grammar");
  (* text-only model: no grammar, line still parsed *)
  let definition =
    Option.get
      (resolve ~formats:[ "text" ]
         (tool ~schema:execute_schema ~freeform:(Some format) ()))
  in
  check "text no grammar" (F.grammar definition = None);
  check "text description kept"
    (match (definition.options, options.options) with
    | Some a, Some b -> a.description = b.description
    | _ -> false);
  let input, _ = parsed "// @options: {\"background\": true}\nx" definition in
  check "text parse" (Json.equal input (j {|{"code":"x","background":true}|}));
  check "regex body needs lark"
    (resolve ~formats:[ "text"; "regex" ]
       (tool ~schema:execute_schema
          ~freeform:(Some (F.Regex { pattern = "x"; field = Some "code" }))
          ())
    = None);
  (* parameter that can't go on the line stays JSON *)
  List.iter
    (fun property ->
      check "unlineable"
        (resolve
           (tool
              ~schema:(schema [ ("env", property) ] [ "code" ])
              ~freeform:(Some format) ())
        = None))
    [ j {|{"type":"object"}|}; j {|{"type":["string","null"]}|}; j {|{"enum":[]}|} ];
  check "wrong field"
    (resolve
       (tool ~schema:execute_schema ~freeform:(Some (F.Text (Some "script"))) ())
    = None);
  (* close with header metadata *)
  let raw = "// @options: {\"background\": true}\nx" in
  let pending : F.pending =
    {
      id = "call_1";
      name = "run";
      input = F.stream_start (Some options) raw;
      native =
        Some
          (j {|{"openai":{"itemId":"ctc_1","custom":true}}|});
    }
  in
  let state, events =
    F.close [ ("0", pending) ] [ "0" ] [ ("run", options) ] "openai" None
  in
  check "close options delta"
    (match events with
    | [ Ai_tool_stream.Input_delta { text; _ } ] -> text = "\"}"
    | _ -> false);
  let closed = List.assoc "0" state in
  check "close options input"
    (Json.equal (j closed.input) (j {|{"code":"x","background":true}|}));
  check "close header native"
    (match closed.native with
    | Some native ->
        Json.equal native
          (j
             {|{"openai":{"itemId":"ctc_1","custom":true,"header":"// @options: {\"background\": true}"}}|})
    | None -> false);
  print_endline "test_ut_ai18 ok"
