open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider6: " ^ name)

let () =
  (* persistent timing items filtered unless persistent on *)
  let timing type_ =
    Message.Object
      [ ("type", Message.String type_); ("id", Message.String "x") ]
  in
  let request =
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"gpt-6"
         [ Provider_openai.User "hi" ])
      with
      hosted_items =
        [
          timing "reasoning_deadline";
          timing "current_time_reminder";
          timing "clock_call";
          timing "clock_call_output";
          timing "web_search_preview_call";
        ];
    }
  in
  let input_types body =
    match Provider_openai.field "input" body with
    | Some (Message.Array items) ->
        List.filter_map
          (fun item ->
            match Provider_openai.field "type" item with
            | Some (Message.String type_) -> Some type_
            | _ -> None)
          items
    | _ -> []
  in
  let off = input_types (Provider_responses.body request) in
  check "timing filtered off"
    (not (List.mem "clock_call" off)
    && not (List.mem "reasoning_deadline" off)
    && List.mem "web_search_preview_call" off);
  let on =
    input_types
      (Provider_responses.body
         { request with persistent_deadline = Some "24h" })
  in
  check "timing kept on"
    (List.mem "clock_call" on && List.mem "reasoning_deadline" on);
  (* async declaration: catalog capability + settings override *)
  check "catalog async on"
    (Ai_async_tools.async_enabled_for_catalog ~catalog_async:(Some true)
       ~protocol_async_tools:true ~provider:"acme" ~model_id:"m1"
       ~settings:None);
  check "catalog async off beats gpt-6"
    (not
       (Ai_async_tools.async_enabled_for_catalog ~catalog_async:(Some false)
          ~protocol_async_tools:true ~provider:"openai" ~model_id:"gpt-6"
          ~settings:None));
  check "settings override beats catalog"
    (Ai_async_tools.async_enabled_for_catalog ~catalog_async:(Some false)
       ~protocol_async_tools:true ~provider:"acme" ~model_id:"m1"
       ~settings:
         (Some
            (Json.Object
               [
                 ( "compatibility",
                   Json.Object [ ("supportsAsyncTools", Json.Bool true) ] );
               ])));
  (* google media outcomes *)
  let google finish =
    Json.Object
      [
        ( "candidates",
          Json.Array
            [
              Json.Object
                [
                  ("finishReason", Json.String finish);
                  ( "content",
                    Json.Object
                      [
                        ( "parts",
                          Json.Array
                            [
                              Json.Object
                                [
                                  ( "audioTranscription",
                                    Json.Object
                                      [ ("text", Json.String "Hello") ] );
                                ];
                            ] );
                      ] );
                ];
            ] );
      ]
  in
  (match
     Ai_media_outcomes.google_media_outcome ~modality:"transcription"
       (google "MAX_TOKENS")
   with
   | Error outcome ->
       check "incomplete partial"
         (outcome.reason = "Incomplete" && outcome.partial = Some "Hello")
   | Ok () -> check "incomplete partial" false);
  check "safety filter"
    (match
       Ai_media_outcomes.google_media_outcome ~modality:"speech"
         (google "SAFETY")
     with
     | Error outcome -> outcome.reason = "ContentFilter"
     | Ok () -> false);
  check "stop ok"
    (Ai_media_outcomes.google_media_outcome ~modality:"speech"
       (google "STOP")
     = Ok ());
  (* instruction state persistence round trip *)
  let store =
    match Sqlite_store.open_store ":memory:" with
    | Ok store -> store
    | Error _ -> failwith "provider6: open store"
  in
  ignore
    (Sqlite_store.exec store
       "INSERT INTO project (id, worktree, time_created, time_updated, sandboxes) VALUES ('p','/tmp',0,0,'[]'); INSERT INTO session_v2 (id, project_id, slug, directory, version, \
        time_created, time_updated) VALUES ('ses_1','p','s','/tmp','2.5.1',0,0);");
  check "empty load" (Sqlite_store.instruction_values_load store "ses_1" = []);
  let values =
    [ ("core/codemode", Json.Object [ ("a", Json.Number "1") ]) ]
  in
  Sqlite_store.instruction_values_save store "ses_1" values;
  check "round trip"
    (Sqlite_store.instruction_values_load store "ses_1" = values);
  let values2 =
    [ ("core/codemode", Json.Object [ ("a", Json.Number "2") ]) ]
  in
  Sqlite_store.instruction_values_save store "ses_1" values2;
  check "update"
    (Sqlite_store.instruction_values_load store "ses_1" = values2);
  check "other session empty"
    (Sqlite_store.instruction_values_load store "ses_2" = []);
  print_endline "test_provider6 ok"
