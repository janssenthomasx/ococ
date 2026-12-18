open Ocaml_opencode_lib

(* Batch23 provider10: Mistral/Cohere/Alibaba/Meta/xAI custom_tools
   and native header replay. Original: mistral-chat.ts/cohere-chat.ts
   lower freeform tools as plain function tools (no custom type);
   alibaba/meta/xai responses ride open-responses.ts custom tools;
   lowerToolCall replays the saved @options header and keeps the
   item id only when the call type is unchanged (keepsItemID). *)

let check name cond = if not cond then failwith ("provider10: " ^ name)
let field = Provider_openai.field
let sfield = Provider_openai.string_field

let schema =
  Message.Object
    [
      ("type", Message.String "object");
      ( "properties",
        Message.Object
          [
            ("code", Message.Object [ ("type", Message.String "string") ]);
            ( "background",
              Message.Object [ ("type", Message.String "boolean") ] );
            ("timeout", Message.Object [ ("type", Message.String "number") ]);
          ] );
      ("required", Message.Array [ Message.String "code" ]);
    ]

let exec_tool =
  Provider_openai.make_tool ~name:"execute" ~description:"run code"
    ~input_schema:schema
    ~freeform:(Ai_freeform.Text (Some "code"))
    ()

let native =
  Some
    [
      ( "openresponses",
        Message.Object
          [
            ("itemId", Message.String "ctc_9");
            ("custom", Message.Bool true);
            ( "header",
              Message.String {|// @options: { "background": true }|} );
          ] );
    ]

let history =
  [
    Provider_openai.Assistant
      {
        text = "";
        reasoning = None;
        reasoning_parts = [];
        tool_calls =
          [
            {
              Provider_openai.id = "call_9";
              name = "execute";
              input =
                Message.Object
                  [
                    ("code", Message.String "await build()");
                    ("background", Message.Bool true);
                  ];
              native;
            };
          ];
      };
    Provider_openai.Tool_result { id = "call_9"; content = "done" };
  ]

let () =
  (* Responses replay: saved header verbatim + item id kept *)
  let request =
    {
      (Provider_responses.default_request ~provider:"xai" ~model:"grok"
         history)
      with
      tools = [ exec_tool ];
      freeform_formats = [ "text"; "lark" ];
    }
  in
  let body = Provider_responses.body request in
  let input =
    match field "input" body with
    | Some (Message.Array items) -> items
    | _ -> failwith "input missing"
  in
  check "xai/responses replay header+itemId"
    (List.exists
       (fun item ->
         sfield "type" item = Some "custom_tool_call"
         && sfield "id" item = Some "ctc_9"
         && sfield "input" item
            = Some "// @options: { \"background\": true }\nawait build()")
       input);
  (* type changed (no formats): function_call, item id dropped *)
  let body =
    Provider_responses.body { request with freeform_formats = [] }
  in
  let input =
    match field "input" body with
    | Some (Message.Array items) -> items
    | _ -> failwith "input missing"
  in
  check "responses type-change drops itemId"
    (List.exists
       (fun item ->
         sfield "type" item = Some "function_call"
         && field "id" item = None)
       input);
  (* Chat replay: custom type with saved header *)
  let chat =
    {
      (Provider_openai.default_request ~provider:"openai" ~model:"m"
         history)
      with
      tools = [ exec_tool ];
      freeform_formats = [ "text"; "lark" ];
    }
  in
  let body = Provider_openai.body chat in
  let messages =
    match field "messages" body with
    | Some (Message.Array items) -> items
    | _ -> failwith "messages missing"
  in
  check "chat replay header"
    (List.exists
       (fun message ->
         match field "tool_calls" message with
         | Some (Message.Array [ call ]) -> (
             sfield "type" call = Some "custom"
             &&
             match field "custom" call with
             | Some custom ->
                 sfield "input" custom
                 = Some "// @options: { \"background\": true }\nawait build()"
             | None -> false)
         | _ -> false)
       messages)

let () =
  (* Alibaba responses parser fed custom_tools: @options header
     lands in native under alibaba key, input parsed *)
  let custom = Provider_responses.custom_tools [ exec_tool ] [ "text"; "lark" ] in
  let parser =
    Provider_alibaba.create_responses_parser ~custom_tools:custom ()
  in
  let raw = "// @options: {\"background\":true}\nawait build()" in
  let payload =
    Printf.sprintf
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"execute","input":%s}}|}
      (Json.to_string (Json.String raw))
  in
  (match Provider_alibaba.responses_step parser payload with
   | Ok events ->
       check "alibaba custom call header native"
         (List.exists
            (function
              | Turn.Tool_call { name; input; native; _ } ->
                  name = "execute"
                  && input
                     = Message.Object
                         [
                           ("background", Message.Bool true);
                           ("code", Message.String "await build()");
                         ]
                  &&
                  (match native with
                   | Some [ ("alibaba", Message.Object fields) ] ->
                       List.assoc_opt "header" fields
                       = Some
                           (Message.String
                              {|// @options: {"background":true}|})
                       && List.assoc_opt "custom" fields
                          = Some (Message.Bool true)
                   | _ -> false)
              | _ -> false)
            events)
   | Error e -> failwith ("alibaba step: " ^ e.Provider_openai.message));
  (* Meta responses body: custom tool + custom tool_choice *)
  let request =
    {
      (Provider_responses.default_request ~provider:"meta" ~model:"m"
         [ Provider_openai.User "hi" ])
      with
      freeform_formats = [ "text"; "lark" ];
      tool_choice = Some (Provider_openai.Function "execute");
    }
  in
  (match
     Provider_meta.responses_body request
       [ Provider_meta.function_tool exec_tool ]
   with
   | Ok body ->
       check "meta custom tool"
         (match field "tools" body with
          | Some (Message.Array [ tool ]) ->
              sfield "type" tool = Some "custom"
              && sfield "name" tool = Some "execute"
          | _ -> false);
       check "meta tool_choice custom"
         (match field "tool_choice" body with
          | Some choice -> sfield "type" choice = Some "custom"
          | None -> false)
   | Error e -> failwith ("meta body: " ^ e.Provider_openai.message));
  (* Meta parser fed custom_tools *)
  let custom = Provider_responses.custom_tools [ exec_tool ] [ "text"; "lark" ] in
  let sse =
    "data: {\"type\":\"response.output_item.done\",\"output_index\":0,\"item\":{\"type\":\"custom_tool_call\",\"id\":\"ctc_2\",\"call_id\":\"call_2\",\"name\":\"execute\",\"input\":\"await x()\"}}\n\n"
  in
  (match Provider_meta.parse_sse ~custom_tools:custom sse with
   | Ok events ->
       check "meta custom call parsed"
         (List.exists
            (function
              | Turn.Tool_call { name; input; _ } ->
                  name = "execute"
                  && input
                     = Message.Object
                         [ ("code", Message.String "await x()") ]
              | _ -> false)
            events)
   | Error e -> failwith ("meta sse: " ^ e.Provider_openai.message))

let () =
  (* Mistral/Cohere: freeform tool stays a function tool *)
  let mistral =
    {
      (Provider_mistral.default_request ~provider:"mistral" ~model:"m" [])
      with
      tools = [ exec_tool ];
    }
  in
  (match Provider_mistral.body mistral with
   | Ok body ->
       check "mistral function tool"
         (match field "tools" body with
          | Some (Message.Array [ tool ]) ->
              sfield "type" tool = Some "function"
          | _ -> false)
   | Error e -> failwith ("mistral body: " ^ e.Provider_openai.message));
  let cohere =
    {
      (Provider_cohere.default_request ~provider:"cohere" ~model:"m" [])
      with
      tools =
        [
          Provider_cohere.tool ~name:"execute" ~description:"run code"
            schema;
        ];
    }
  in
  (match Provider_cohere.body cohere with
   | Ok body ->
       check "cohere function tool"
         (match field "tools" body with
          | Some (Message.Array [ tool ]) ->
              sfield "type" tool = Some "function"
          | _ -> false)
   | Error e -> failwith ("cohere body: " ^ e.Provider_openai.message));
  print_endline "test_provider10 ok"
