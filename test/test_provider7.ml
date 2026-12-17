open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider7: " ^ name)

let obj fields = Message.Object fields
let str s = Message.String s

let tool ?async_ ?native name : Provider_openai.tool =
  {
    name;
    description = name;
    input_schema = obj [ ("type", str "object") ];
    async_;
    native;
    freeform = None;
  }

let () =
  (* tool.async declaration lowers async:true only when true *)
  let lowered = Provider_responses.lower_tool (tool ~async_:true "lookup") in
  check "async true lowered"
    (Provider_openai.field "async" lowered = Some (Message.Bool true));
  let plain = Provider_responses.lower_tool (tool "lookup") in
  check "async absent omitted" (Provider_openai.field "async" plain = None);
  let off =
    Provider_responses.lower_tool (tool ~async_:false "lookup")
  in
  check "async false omitted" (Provider_openai.field "async" off = None);
  (* registry definition carries async/native into direct tool *)
  let definition =
    Tool_loop.definition ~name:"lookup" ~id:"x.lookup"
      ~description:"lookup" ~permission_action:"lookup"
      ~codemode:Tool_loop.Direct ~async_:true ()
  in
  let direct = Runner_provider.direct_tool definition in
  check "direct tool async" (direct.async_ = Some true);
  (* mark body from declared tools, not only settings *)
  let body =
    obj
      [
        ( "tools",
          Message.Array
            [
              obj [ ("type", str "function"); ("name", str "lookup") ];
              obj [ ("type", str "function"); ("name", str "other") ];
            ] );
      ]
  in
  let marked =
    Runner_provider.mark_async_responses_body
      ~tools:[ tool ~async_:true "lookup" ]
      ~settings:None ~history:[] body
  in
  let tools =
    match Provider_openai.field "tools" marked with
    | Some (Message.Array items) -> items
    | _ -> []
  in
  check "declared async marked"
    (match tools with
    | first :: second :: _ ->
        Provider_openai.field "async" first = Some (Message.Bool true)
        && Provider_openai.field "async" second = None
    | _ -> false);
  (* hosted declaration: native.openai is the wire tool *)
  let hosted =
    Provider_responses.lower_tool
      (tool "image_generation"
         ~native:
           (obj
              [
                ( "openai",
                  obj
                    [
                      ("type", str "image_generation");
                      ("quality", str "high");
                    ] );
              ]))
  in
  check "native hosted declaration"
    (Provider_openai.field "type" hosted = Some (str "image_generation")
    && Provider_openai.field "quality" hosted = Some (str "high"));
  (* native without this family's key: invalid request wording *)
  let rejected =
    try
      ignore
        (Provider_responses.lower_tool
           (tool "search"
              ~native:(obj [ ("alibaba", obj [ ("type", str "web_search") ]) ])));
      false
    with Failure message ->
      message
      = "OpenAI Responses does not support provider-native tool search"
  in
  check "native foreign rejected" rejected;
  (* alibaba key selected by provider *)
  let alibaba =
    Provider_responses.lower_tool ~provider:"alibaba"
      (tool "search"
         ~native:(obj [ ("alibaba", obj [ ("type", str "web_search") ]) ]))
  in
  check "native alibaba declaration"
    (Provider_openai.field "type" alibaba = Some (str "web_search"));
  (* hosted_of_tools helper *)
  let hosted_tools =
    Provider3_wire.hosted_of_tools ~key:"meta" ~protocol_name:"Meta Responses"
      [
        tool "web_search"
          ~native:(obj [ ("meta", obj [ ("type", str "web_search") ]) ]);
        tool "plain";
      ]
  in
  check "hosted_of_tools" (List.length hosted_tools = 1);
  (* instruction epoch advance: baseline becomes current *)
  let store =
    match Sqlite_store.open_store ":memory:" with
    | Ok store -> store
    | Error _ -> failwith "provider7: open store"
  in
  ignore
    (Sqlite_store.exec store
       "INSERT INTO project (id, worktree, time_created, time_updated, sandboxes) VALUES ('p','/tmp',0,0,'[]'); INSERT INTO session_v2 (id, project_id, slug, directory, version, time_created, time_updated) VALUES ('ses_1','p','s','/tmp','2.5.1',0,0);");
  let values = [ ("core/codemode", Json.String "v1") ] in
  Sqlite_store.instruction_values_save store "ses_1" values;
  check "epoch initial 0"
    (Sqlite_store.instruction_epoch_start store "ses_1" = Some 0);
  let values2 = [ ("core/codemode", Json.String "v2") ] in
  Sqlite_store.instruction_values_save store "ses_1" values2;
  Sqlite_store.instruction_advance_epoch store "ses_1" 42;
  check "epoch advanced"
    (Sqlite_store.instruction_epoch_start store "ses_1" = Some 42);
  check "epoch current kept"
    (Sqlite_store.instruction_values_load store "ses_1" = values2);
  Sqlite_store.instruction_advance_epoch store "ses_missing" 7;
  check "epoch missing noop"
    (Sqlite_store.instruction_epoch_start store "ses_missing" = None);
  (* collect incomplete: modality wording, retryable *)
  (match
     Ai_media_outcomes.collect_response ~modality:"speech"
       [ "audio-delta"; "timestamps" ]
   with
  | Error error ->
      check "collect speech incomplete"
        (error.reason = "Provider" && error.retryable
        && error.problem
           = "The speech stream completed without a finish event")
  | Ok _ -> check "collect speech incomplete" false);
  check "collect finish ok"
    (Ai_media_outcomes.collect_response ~modality:"image"
       [ "image"; "finish" ]
     = Ok [ "image"; "finish" ]);
  print_endline "test_provider7 ok"
