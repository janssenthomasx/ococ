open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider4: " ^ name)

let obj fields = Message.Object fields
let str s = Message.String s
let field name json = Provider_openai.field name json

let () =
  (* Responses effort marker lowering + coalesce + default *)
  let request =
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"gpt-6"
         [
           Provider_openai.User "hi";
           Provider_openai.Effort_update (Some "low");
           Provider_openai.Effort_update None;
           Provider_openai.User "again";
         ])
      with
      Provider_responses.options =
        {
          Provider_responses.default_options with
          reasoning_effort = Some "high";
        };
    }
  in
  let body = Provider_responses.body request in
  let input =
    match field "input" body with
    | Some (Message.Array items) -> items
    | _ -> failwith "input"
  in
  let updates =
    List.filter
      (fun item -> field "type" item = Some (str "configuration_update"))
      input
  in
  check "coalesced one update" (List.length updates = 1);
  check "default medium"
    (match field "reasoning" (List.hd updates) with
     | Some reasoning -> field "effort" reasoning = Some (str "medium")
     | None -> false);
  check "frozen top effort"
    (match field "reasoning" body with
     | Some reasoning -> field "effort" reasoning = Some (str "high")
     | None -> false);
  (* effort_plan: gpt-6 default on, gpt-5 off, override flips both *)
  let model : Message.model_ref =
    { id = "gpt-6"; providerID = "openai"; variant = Some "high" }
  in
  let history =
    [
      Message.ModelSelected
        {
          base = Message.base ();
          model;
          previous = Some { model with variant = Some "low" };
        };
    ]
  in
  let plan ?updates_override model_id =
    Provider3_wire.effort_plan ~protocol:Effort_updates.Openai_responses
      ~model_id ?updates_override ~current:(Some "high") history model
  in
  check "gpt6 keeps" (plan "gpt-6" = (true, Some "low"));
  check "gpt5 strips" (plan "gpt-5" = (false, Some "high"));
  check "override off" (plan ~updates_override:false "gpt-6" = (false, Some "high"));
  check "override on" (plan ~updates_override:true "gpt-5" = (true, Some "low"));
  (* open-responses opt-in only *)
  let plan_open ?updates_override () =
    Provider3_wire.effort_plan ~protocol:Effort_updates.Open_responses
      ~model_id:"gpt-6" ?updates_override ~current:(Some "high") history model
  in
  check "open responses no opt-in" (plan_open () = (false, Some "high"));
  check "open responses opt-in"
    (plan_open ~updates_override:true () = (true, Some "low"));
  (* catalog effort_updates feeding *)
  let fixture =
    {|{"openai":{"id":"openai","name":"OpenAI","env":["OPENAI_API_KEY"],"models":{
      "gpt-5":{"id":"gpt-5","type":"chat","name":"GPT 5","release_date":"2026-01-01",
        "modalities":{"input":["text"],"output":["text"]},
        "capabilities":{"tools":{"supported":true},"reasoning":{"supported":true}},
        "api":{"responses":{"base_url":"https://api.openai.com/v1","capabilities":{"effort_updates":true},"sdk":{"aisdk":"@ai-sdk/openai"}}}},
      "gpt-6":{"id":"gpt-6","type":"chat","name":"GPT 6","release_date":"2026-01-01",
        "modalities":{"input":["text"],"output":["text"]},
        "capabilities":{"tools":{"supported":true},"reasoning":{"supported":true}},
        "api":{"responses":{"base_url":"https://api.openai.com/v1","capabilities":{"effort_updates":false},"sdk":{"aisdk":"@ai-sdk/openai"}}}}
    }}}|}
  in
  let catalog =
    match Models_catalog.decode_catalog_text fixture with
    | Ok catalog -> catalog
    | Error error -> failwith (Json.error_to_string error)
  in
  let gpt5 = Option.get (Models_catalog.find_model catalog "openai" "gpt-5") in
  let gpt6 = Option.get (Models_catalog.find_model catalog "openai" "gpt-6") in
  check "catalog true on" (gpt5.capabilities.reasoning_updates = Some true);
  check "catalog false unset" (gpt6.capabilities.reasoning_updates = None);
  check "override from catalog"
    (Provider3_wire.effort_override gpt5 None = Some true);
  (* config compatibility overlay turns it off / on *)
  let config =
    match
      Json.parse
        {|{"providers":{"openai":{"compatibility":{"supportsEffortUpdates":false},"models":{"gpt-6":{"compatibility":{"supportsEffortUpdates":true}}}}}}|}
    with
    | Ok json -> (match Config.decode json with Ok (config, _) -> config | Error _ -> failwith "config")
    | Error error -> failwith (Json.error_to_string error)
  in
  let catalog, _ = Models_catalog.apply_config catalog config in
  let gpt5 = Option.get (Models_catalog.find_model catalog "openai" "gpt-5") in
  let gpt6 = Option.get (Models_catalog.find_model catalog "openai" "gpt-6") in
  check "provider compatibility off"
    (gpt5.capabilities.reasoning_updates = Some false);
  check "model compatibility on"
    (gpt6.capabilities.reasoning_updates = Some true);
  (* model json round trip carries compatibility *)
  let json = Models_catalog.model_to_json gpt6 in
  (match Models_catalog.model_of_json json with
   | Some model ->
       check "json round trip"
         (model.capabilities.reasoning_updates = Some true)
   | None -> check "json round trip" false);
  (* namespace projection: nested flatten + schema object root +
     description fallback *)
  let namespace =
    obj
      [
        ("type", str "namespace");
        ("name", str "crm");
        ( "tools",
          Message.Array
            [
              obj
                [
                  ("type", str "function");
                  ("name", str "lookup");
                  ("parameters", obj [ ("properties", obj []) ]);
                ];
              obj
                [
                  ("type", str "namespace");
                  ("name", str "inner");
                  ( "tools",
                    Message.Array
                      [
                        obj
                          [
                            ("type", str "function");
                            ("name", str "deep");
                            ("input_schema", obj []);
                          ];
                      ] );
                ];
            ] );
      ]
  in
  let projected =
    Provider3_wire.validate_hosted ~kind:Provider3_wire.Hosted_responses
      ~model_id:"gpt-6" [ namespace ]
  in
  let namespace = List.hd projected in
  check "namespace description fallback"
    (field "description" namespace
     = Some (str "Tools in the crm namespace."));
  (match field "tools" namespace with
   | Some (Message.Array [ lookup; deep ]) ->
       check "flattened leaves"
         (field "name" lookup = Some (str "lookup")
          && field "name" deep = Some (str "deep"));
       check "nested schema projected"
         (match field "parameters" lookup with
          | Some schema -> field "type" schema = Some (str "object")
          | None -> false);
       check "deep schema projected"
         (match field "parameters" deep with
          | Some schema -> field "type" schema = Some (str "object")
          | None -> false)
   | _ -> check "namespace tools shape" false);
  (* hosted protocol validation *)
  let rejects name kind tool =
    check name
      (try
         ignore
           (Provider3_wire.validate_hosted ~kind ~model_id:"m" [ tool ]);
         false
       with Failure _ -> true)
  in
  let accepts name kind tool =
    check name
      (try
         ignore
           (Provider3_wire.validate_hosted ~kind ~model_id:"m" [ tool ]);
         true
       with Failure _ -> false)
  in
  rejects "cohere rejects" Provider3_wire.Hosted_cohere
    (obj [ ("type", str "web_search") ]);
  rejects "chat rejects" Provider3_wire.Hosted_chat
    (obj [ ("type", str "web_search"); ("name", str "web_search") ]);
  rejects "mistral rejects" Provider3_wire.Hosted_mistral
    (obj [ ("type", str "web_search") ]);
  accepts "anthropic server tool" Provider3_wire.Hosted_anthropic
    (obj
       [ ("type", str "web_search_20250305"); ("name", str "web_search") ]);
  rejects "anthropic plain type" Provider3_wire.Hosted_anthropic
    (obj [ ("type", str "web_search"); ("name", str "web_search") ]);
  accepts "gemini sibling" Provider3_wire.Hosted_gemini
    (obj [ ("googleSearch", obj []) ]);
  rejects "gemini type shape" Provider3_wire.Hosted_gemini
    (obj [ ("type", str "web_search") ]);
  accepts "bedrock systemTool" Provider3_wire.Hosted_bedrock
    (obj [ ("systemTool", obj [ ("name", str "nova_grounding") ]) ]);
  rejects "bedrock raw" Provider3_wire.Hosted_bedrock
    (obj [ ("type", str "web_search") ]);
  accepts "alibaba hosted" Provider3_wire.Hosted_alibaba_responses
    (obj [ ("type", str "web_search") ]);
  rejects "alibaba unknown" Provider3_wire.Hosted_alibaba_responses
    (obj [ ("type", str "image_generation") ]);
  rejects "responses typeless" Provider3_wire.Hosted_responses (obj []);
  print_endline "test_provider4 ok"
