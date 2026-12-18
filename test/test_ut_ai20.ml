(* Ported from opencode packages/ai/test/provider/freeform-tools.test.ts
   (Chat Completions cases; Responses cases landed with ut_ai19)
   and packages/ai/test/partial-json.test.ts (read as text only),
   plus plugin/MCP freeform declaration read-in. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let grammar = {|start: "ZZ" /[0-9]{3}/|}

let schema fields required =
  Message.Object
    [
      ("type", Message.String "object");
      ("properties", Message.Object fields);
      ( "required",
        Message.Array (List.map (fun name -> Message.String name) required) );
    ]

let string_schema = Message.Object [ ("type", Message.String "string") ]

let run_tool ?freeform () : Provider_openai.tool =
  {
    name = "run";
    description = "Run code";
    input_schema = schema [ ("code", string_schema) ] [ "code" ];
    async_ = None;
    native = None;
    freeform;
  }

let chat_body tools =
  Provider_openai.body
    {
      (Provider_openai.default_request ~provider:"openai" ~model:"gpt-5.4"
         [ Provider_openai.User "Run it." ])
      with
      tools;
      tool_choice = Some (Provider_openai.Function "run");
      freeform_formats = [ "text"; "lark"; "regex" ];
    }

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let tools_of body =
  match field "tools" body with
  | Some (Message.Array tools) -> tools
  | _ -> []

(* freeform-tools: encodes each format as a Chat custom tool *)
let () =
  let lark =
    chat_body [ run_tool ~freeform:(Ai_freeform.Lark { grammar; field = None }) () ]
  in
  check "chat lark tool"
    (tools_of lark
    = [
        Message.Object
          [
            ("type", Message.String "custom");
            ( "custom",
              Message.Object
                [
                  ("name", Message.String "run");
                  ("description", Message.String "Run code");
                  ( "format",
                    Message.Object
                      [
                        ("type", Message.String "grammar");
                        ( "grammar",
                          Message.Object
                            [
                              ("syntax", Message.String "lark");
                              ("definition", Message.String grammar);
                            ] );
                      ] );
                ] );
          ];
      ]);
  check "chat lark tool_choice"
    (field "tool_choice" lark
    = Some
        (Message.Object
           [
             ("type", Message.String "custom");
             ("custom", Message.Object [ ("name", Message.String "run") ]);
           ]));
  let text = chat_body [ run_tool ~freeform:(Ai_freeform.Text None) () ] in
  check "chat text format"
    (contains (Provider_openai.json_to_string text)
       {|"format":{"type":"text"}|});
  let regex =
    chat_body
      [ run_tool ~freeform:(Ai_freeform.Regex { pattern = "ZZ[0-9]{3}"; field = None }) () ]
  in
  check "chat regex format"
    (contains (Provider_openai.json_to_string regex)
       {|"grammar":{"syntax":"regex","definition":"ZZ[0-9]{3}"}|});
  (* plain tool stays a JSON function tool *)
  let plain = chat_body [ run_tool () ] in
  check "chat plain tool"
    (contains (Provider_openai.json_to_string plain)
       {|"type":"function","function":{"name":"run"|});
  check "chat plain tool_choice"
    (contains (Provider_openai.json_to_string plain)
       {|"tool_choice":{"type":"function","function":{"name":"run"}}|});
  (* no capability: freeform tool goes out as JSON *)
  let no_cap =
    Provider_openai.body
      {
        (Provider_openai.default_request ~provider:"openai" ~model:"gpt-5.4"
           [ Provider_openai.User "Run it." ])
        with
        tools =
          [ run_tool ~freeform:(Ai_freeform.Lark { grammar; field = None }) () ];
      }
  in
  check "chat no capability JSON"
    (contains (Provider_openai.json_to_string no_cap) {|"type":"function"|})

(* freeform-tools: streams Chat custom calls as JSON argument deltas *)
let chat_events chunks tools =
  let custom_tools =
    Provider_openai.custom_tools tools [ "text"; "lark"; "regex" ]
  in
  let body =
    String.concat ""
      (List.map (fun chunk -> "data: " ^ chunk ^ "\n\n") chunks)
    ^ "data: [DONE]\n\n"
  in
  match Provider_openai.parse_sse ~custom_tools body with
  | Ok events -> events
  | Error error -> failwith ("parse_sse: " ^ error.message)

let deltas events =
  List.filter_map
    (function
      | Turn.Tool_input_delta { text; _ } -> Some text | _ -> None)
    events

let calls events =
  List.filter_map
    (function
      | Turn.Tool_call { id; name; input; native; _ } ->
          Some (id, name, input, native)
      | _ -> None)
    events

let () =
  let tools =
    [ run_tool ~freeform:(Ai_freeform.Lark { grammar; field = None }) () ]
  in
  let chunk call =
    Printf.sprintf
      {|{"id":"chatcmpl_1","choices":[{"index":0,"delta":{"tool_calls":[{"index":0,%s}]},"finish_reason":null}]}|}
      call
  in
  let events =
    chat_events
      [
        chunk {|"id":"call_1","type":"custom","custom":{"name":"run","input":""}|};
        chunk {|"custom":{"input":"ZZ"}|};
        chunk {|"custom":{"input":"\"1\n"}|};
        {|{"id":"chatcmpl_1","choices":[{"index":0,"delta":{},"finish_reason":"tool_calls"}]}|};
      ]
      tools
  in
  check "chat custom deltas"
    (deltas events = [ {|{"code":"|}; "ZZ"; {|\"1\n|}; {|"}|} ]);
  check "chat custom call"
    (calls events
    = [
        ( "call_1",
          "run",
          Message.Object [ ("code", Message.String "ZZ\"1\n") ],
          None );
      ])

(* freeform-tools: options line on Chat, replayed exactly *)
let () =
  let options_tool : Provider_openai.tool =
    {
      name = "run";
      description = "Run code";
      input_schema =
        schema
          [
            ("code", string_schema);
            ("timeout", Message.Object [ ("type", Message.String "integer") ]);
            ("background", Message.Object [ ("type", Message.String "boolean") ]);
          ]
          [ "code" ];
      async_ = None;
      native = None;
      freeform = Some (Ai_freeform.Text (Some "code"));
    }
  in
  let body = chat_body [ options_tool ] in
  let rendered = Provider_openai.json_to_string body in
  check "chat options grammar"
    (contains rendered {|"format":{"type":"grammar","grammar":{"syntax":"lark"|});
  check "chat options description"
    (contains rendered "To set the parameters below, start with a `// @options:`");
  let line = {|// @options: { "background": true, "timeout": 5 }|} in
  let chunk call =
    Printf.sprintf
      {|{"id":"chatcmpl_1","choices":[{"index":0,"delta":{"tool_calls":[{"index":0,%s}]},"finish_reason":null}]}|}
      call
  in
  let events =
    chat_events
      [
        chunk
          (Printf.sprintf
             {|"id":"call_1","type":"custom","custom":{"name":"run","input":%s}|}
             (Json.to_string (Json.String (line ^ "\n"))));
        chunk {|"custom":{"input":"await build()"}|};
        {|{"id":"chatcmpl_1","choices":[{"index":0,"delta":{},"finish_reason":"tool_calls"}]}|};
      ]
      [ options_tool ]
  in
  (match calls events with
   | [ ("call_1", "run", input, native) ] ->
       check "chat options input"
         (input
         = Message.Object
             [
               ("background", Message.Bool true);
               ("timeout", Message.Int 5);
               ("code", Message.String "await build()");
             ]);
       check "chat options header native"
         (native
         = Some
             [
               ( "openai",
                 Message.Object [ ("header", Message.String line) ] );
             ])
   | _ -> failwith "FAIL: chat options call shape");
  (* history replays as declared now: custom raw with a fresh line,
     plain as function arguments *)
  let history =
    Provider_openai.Assistant
      {
        text = "";
        reasoning = None;
        reasoning_parts = [];
        tool_calls =
          [
            {
              Provider_openai.id = "call_1";
              name = "run";
              input =
                Message.Object
                  [
                    ("code", Message.String "await build()");
                    ("background", Message.Bool true);
                    ("timeout", Message.Int 5);
                  ];
              native = None;
            };
          ];
      }
  in
  let replay tools =
    Provider_openai.body
      {
        (Provider_openai.default_request ~provider:"openai" ~model:"gpt-5.4"
           [ history ])
        with
        tools;
        freeform_formats = [ "text"; "lark"; "regex" ];
      }
    |> Provider_openai.json_to_string
  in
  check "chat replay custom"
    (contains (replay [ options_tool ])
       {|"type":"custom","custom":{"name":"run","input":"// @options: {\"timeout\":5,\"background\":true}\nawait build()"}|});
  check "chat replay plain"
    (contains
       (replay [ { options_tool with freeform = None } ])
       {|"type":"function","function":{"name":"run","arguments":"{\"code\":\"await build()\"|});
  (* malformed options line fails as malformed input *)
  let raw = "// @options: {background: true}\nawait build()" in
  let events =
    chat_events
      [
        chunk
          (Printf.sprintf
             {|"id":"call_1","type":"custom","custom":{"name":"run","input":%s}|}
             (Json.to_string (Json.String raw)));
        {|{"id":"chatcmpl_1","choices":[{"index":0,"delta":{},"finish_reason":"tool_calls"}]}|};
      ]
      [ options_tool ]
  in
  check "chat malformed line no call" (calls events = []);
  check "chat malformed line error"
    (List.exists
       (function
         | Turn.Tool_input_error { id = "call_1"; raw = got; _ } -> got = raw
         | _ -> false)
       events)

(* plugin/MCP freeform declaration read-in *)
let () =
  let decode text =
    match Json.parse text with
    | Ok json -> Ai_freeform.format_of_json json
    | Error _ -> None
  in
  check "declare text"
    (decode {|{"type":"text"}|} = Some (Ai_freeform.Text None));
  check "declare text field"
    (decode {|{"type":"text","field":"code"}|}
    = Some (Ai_freeform.Text (Some "code")));
  check "declare lark"
    (decode {|{"type":"lark","grammar":"start: \"x\""}|}
    = Some (Ai_freeform.Lark { grammar = "start: \"x\""; field = None }));
  check "declare regex"
    (decode {|{"type":"regex","pattern":"x+","field":"code"}|}
    = Some (Ai_freeform.Regex { pattern = "x+"; field = Some "code" }));
  check "declare unknown" (decode {|{"type":"yaml"}|} = None);
  check "declare lark no grammar" (decode {|{"type":"lark"}|} = None);
  check "declare non-object" (decode {|"text"|} = None);
  (* MCP _meta.freeform through definitions/provider_tools *)
  let tool : Mcp.tool =
    {
      server = "srv";
      name = "run";
      title = None;
      description = Some "Run code";
      input_schema =
        Json.Object
          [
            ("type", Json.String "object");
            ( "properties",
              Json.Object
                [ ("code", Json.Object [ ("type", Json.String "string") ]) ] );
            ("required", Json.Array [ Json.String "code" ]);
          ];
      meta =
        Some
          (Json.Object
             [ ("freeform", Json.Object [ ("type", Json.String "text") ]) ]);
      annotations = None;
      output_schema = None;
      codemode = false;
    }
  in
  check "mcp meta freeform"
    (Mcp_wiring.meta_freeform tool = Some (Ai_freeform.Text None))

(* partial-json.test.ts *)
let () =
  let open Ai_core in
  let parse ?allow text = parse_partial ?allow text in
  check "partial complete"
    (parse {|{"key":"value","items":[1,true,null]}|}
    = Json.Object
        [
          ("key", Json.String "value");
          ( "items",
            Json.Array [ Json.Number "1"; Json.Bool true; Json.Null ] );
        ]);
  check "partial proto key"
    (parse {|{"__proto__":{"safe":true}}|}
    = Json.Object
        [ ("__proto__", Json.Object [ ("safe", Json.Bool true) ]) ]);
  check "partial string" (parse {|"hello|} = Json.String "hello");
  check "partial string unicode cut"
    (parse {|"hello \u12|} = Json.String "hello ");
  check "partial string disallowed"
    (try
       ignore (parse ~allow:(lnot Allow.str) {|"hello|});
       false
     with Partial_json _ -> true);
  check "partial repairs escapes"
    (parse "{\"path\":\"A\\H\",\"text\":\"first\tsecond\"}"
    = Json.Object
        [
          ("path", Json.String "A\\H");
          ("text", Json.String "first\tsecond");
        ]);
  check "partial proto partial"
    (parse {|{"__proto__":{"safe":true}|}
    = Json.Object
        [ ("__proto__", Json.Object [ ("safe", Json.Bool true) ]) ]);
  check "partial arr only" (parse ~allow:Allow.arr {|["|} = Json.Array []);
  check "partial arr+str"
    (parse ~allow:(Allow.arr lor Allow.str) {|["|}
    = Json.Array [ Json.String "" ]);
  check "partial obj only"
    (parse ~allow:Allow.obj {|{"key":"|} = Json.Object []);
  check "partial obj+str"
    (parse ~allow:(Allow.obj lor Allow.str) {|{"key":"|}
    = Json.Object [ ("key", Json.String "") ]);
  check "partial null" (parse ~allow:Allow.null "nu" = Json.Null);
  check "partial true" (parse ~allow:Allow.bool "tr" = Json.Bool true);
  check "partial false" (parse ~allow:Allow.bool "fa" = Json.Bool false);
  check "partial number" (parse ~allow:Allow.num "1e" = Json.Number "1");
  check "partial disallowed collection"
    (try
       ignore (parse ~allow:Allow.str "[");
       false
     with Partial_json _ -> true);
  check "partial malformed literal"
    (try
       ignore (parse ~allow:(lnot Allow.null) "n");
       false
     with Malformed_json _ -> true);
  check "partial empty"
    (try
       ignore (parse "  ");
       false
     with Failure message -> contains message "is empty")

let () = print_endline "test_ut_ai20 ok"
