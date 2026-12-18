open Ocaml_opencode_lib

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let call handler method_ path ?(body = "") () =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler request

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let string_field name json =
  match Json.find name json with Some (Json.String s) -> s | _ -> ""

let () =
  (* --- cohere native /v2/embed body --- *)
  let body =
    match
      Provider_cohere.embed_body
        (Provider_cohere.embed_request ~model:"embed-v4.0"
           ~texts:[ "hello"; "world" ] ~input_type:"query"
           ~output_dimension:256 ())
    with
    | Ok body -> body
    | Error e -> failwith e.message
  in
  assert_eq "embed model" "embed-v4.0"
    (Option.value (Provider_cohere.string_field "model" body) ~default:"");
  assert_eq "embed input_type" "search_query"
    (Option.value (Provider_cohere.string_field "input_type" body)
       ~default:"");
  assert_true "embed path" (Provider_cohere.embed_path = "/embed");
  (match
     Provider_cohere.embed_body
       (Provider_cohere.embed_request ~model:"m" ())
   with
   | Error e ->
       assert_eq "embed empty" "Cohere Embed requires texts or images"
         e.message
   | Ok _ -> failwith "embed empty should fail");
  (* decode float embeddings + billed units *)
  let decoded =
    match
      Provider_cohere.decode_embed
        (Message.Object
           [
             ("id", Message.String "emb_1");
             ( "embeddings",
               Message.Object
                 [
                   ( "float",
                     Message.Array
                       [
                         Message.Array [ Message.Float 0.5; Message.Int 1 ];
                         Message.Array [ Message.Float (-0.25) ];
                       ] );
                 ] );
             ( "meta",
               Message.Object
                 [
                   ( "billed_units",
                     Message.Object [ ("input_tokens", Message.Int 7) ] );
                 ] );
           ])
    with
    | Ok result -> result
    | Error e -> failwith e.message
  in
  assert_true "embed vectors"
    (decoded.embeddings = [ [ 0.5; 1. ]; [ -0.25 ] ]);
  assert_true "embed tokens" (decoded.input_tokens = Some 7.);
  (* provider_media route + shared request lowering *)
  let route = Option.get (Provider_media.find_route "cohere-embed") in
  assert_eq "cohere route base" "https://api.cohere.com/v2"
    (Option.value route.base_url ~default:"");
  let media_body =
    Provider_media.cohere_embed_body
      (Provider_media.embedding_request ~model:"embed-v4.0"
         ~values:[ "hi" ] ~input_type:"document" ())
  in
  assert_eq "media embed input_type" "search_document"
    (string_field "input_type" media_body);
  (match
     Provider_media.decode_cohere_embeddings
       (Json.Object
          [
            ( "embeddings",
              Json.Object
                [
                  ( "float",
                    Json.Array
                      [ Json.Array [ Json.Number "0.5" ] ] );
                ] );
          ])
   with
   | Ok result -> assert_true "media decode" (result.embeddings = [ [ 0.5 ] ])
   | Error e -> failwith e.message);

  (* --- space store through the HTTP handler --- *)
  let state = Server_media.make_state () in
  let handler = Server_media.handler state in
  let write =
    call handler "POST" "/api/experimental/space/write"
      ~body:
        {|{"changes":[{"space":"s1","key":"a","value":"1"},{"space":"s1","key":"b","value":"2"},{"space":"s2","key":"x","value":null}]}|}
      ()
  in
  assert_eq ("space write status " ^ write.body) "200" (string_of_int write.status);
  let write_json = json_of write in
  let spaces =
    match Json.find "spaces" write_json with
    | Some (Json.Array items) -> items
    | _ -> failwith "spaces"
  in
  assert_eq "space heads" "2" (string_of_int (List.length spaces));
  let cursor =
    string_field "cursor" (List.hd spaces)
  in
  assert_true "space cursor epoch" (String.contains cursor '.');
  (* sync snapshot then delta *)
  let sync =
    call handler "POST" "/api/experimental/space/sync"
      ~body:{|{"spaces":[{"space":"s1"}]}|} ()
  in
  let pages =
    match Json.find "pages" (json_of sync) with
    | Some (Json.Array pages) -> pages
    | _ -> failwith "pages"
  in
  assert_eq "sync snapshot" "snapshot" (string_field "type" (List.hd pages));
  let _ =
    call handler "POST" "/api/experimental/space/write"
      ~body:
        {|{"changes":[{"space":"s1","key":"a","value":null},{"space":"s1","key":"c","value":"3"}]}|}
      ()
  in
  let delta =
    call handler "POST" "/api/experimental/space/sync"
      ~body:
        (Printf.sprintf {|{"spaces":[{"space":"s1","cursor":%S}]}|} cursor)
      ()
  in
  let delta_pages =
    match Json.find "pages" (json_of delta) with
    | Some (Json.Array pages) -> pages
    | _ -> failwith "delta pages"
  in
  assert_eq "sync delta" "delta" (string_field "type" (List.hd delta_pages));
  (match Json.find "deleted" (List.hd delta_pages) with
   | Some (Json.Array [ Json.String "a" ]) -> ()
   | _ -> failwith "delta deleted");
  (* repeated space + stream not found wording *)
  let repeated =
    call handler "POST" "/api/experimental/space/sync"
      ~body:{|{"spaces":[{"space":"s1"},{"space":"s1"}]}|} ()
  in
  assert_eq "repeated status" "400" (string_of_int repeated.status);
  assert_eq "repeated message" "Each space may appear only once"
    (string_field "message" (json_of repeated));
  let no_stream =
    call handler "POST" "/api/experimental/space/subscribe"
      ~body:
        (Printf.sprintf
           {|{"stream":"nope","spaces":[{"space":"s1","cursor":%S}]}|}
           cursor)
      ()
  in
  assert_eq "stream message" "No open event stream has this ID"
    (string_field "message" (json_of no_stream));
  (* attach + subscribe catch-up + live delivery *)
  let received = ref [] in
  Server_media.extension_open state "stream-1" (fun event ->
      received := event :: !received);
  let subscribe =
    call handler "POST" "/api/experimental/space/subscribe"
      ~body:
        (Printf.sprintf
           {|{"stream":"stream-1","spaces":[{"space":"s1","cursor":%S}]}|}
           cursor)
      ()
  in
  assert_eq "subscribe 204" "204" (string_of_int subscribe.status);
  assert_eq "catch-up events" "2" (string_of_int (List.length !received));
  let _ =
    call handler "POST" "/api/experimental/space/write"
      ~body:{|{"changes":[{"space":"s1","key":"d","value":"4"}]}|} ()
  in
  assert_eq "live event" "3" (string_of_int (List.length !received));
  let unsubscribe =
    call handler "POST" "/api/experimental/space/unsubscribe"
      ~body:{|{"stream":"stream-1","spaces":["s1"]}|} ()
  in
  assert_eq "unsubscribe 204" "204" (string_of_int unsubscribe.status);
  let reset =
    call handler "POST" "/api/experimental/space/reset" ()
  in
  assert_eq "reset 204" "204" (string_of_int reset.status);
  (* old cursor now snapshots *)
  let after_reset =
    call handler "POST" "/api/experimental/space/sync"
      ~body:
        (Printf.sprintf {|{"spaces":[{"space":"s1","cursor":%S}]}|} cursor)
      ()
  in
  let reset_pages =
    match Json.find "pages" (json_of after_reset) with
    | Some (Json.Array pages) -> pages
    | _ -> failwith "reset pages"
  in
  assert_eq "reset snapshot" "snapshot"
    (string_field "type" (List.hd reset_pages));

  (* --- generate routes with injected ops --- *)
  let gen_state = Server_media.make_state () in
  gen_state.generate_ops <-
    {
      Server_media.unavailable_ops with
      text =
        (fun ~prompt ~model:_ -> Ok ("echo:" ^ prompt));
      speech =
        (fun _ -> Ok (Server_media.speech_mime (Some "mp3"), "AUDIO"));
      video_get =
        (fun id ->
          Ok
            (Json.Object
               [
                 ("id", Json.String id);
                 ("status", Json.String "running");
               ]));
    };
  let gen = Server_media.handler gen_state in
  let text =
    call gen "POST" "/api/experimental/generate/text"
      ~body:{|{"prompt":"hi"}|} ()
  in
  assert_eq "generate text" "echo:hi"
    (match Json.find "data" (json_of text) with
     | Some data -> string_field "text" data
     | None -> "");
  let legacy =
    call gen "POST" "/api/experimental/generate" ~body:{|{"prompt":"hi"}|} ()
  in
  assert_eq "generate legacy" "200" (string_of_int legacy.status);
  let dup =
    call gen "POST" "/api/experimental/generate/decisions"
      ~body:
        {|{"model":{"providerID":"p","id":"m"},"input":[],"questions":[{"type":"predicate","name":"q","instructions":"i"},{"type":"predicate","name":"q","instructions":"i"}]}|}
      ()
  in
  assert_eq "decisions dup" "Decision question names must be unique"
    (string_field "message" (json_of dup));
  let speech =
    call gen "POST" "/api/experimental/generate/speech"
      ~body:
        {|{"model":{"providerID":"p","id":"m"},"text":"hello"}|} ()
  in
  (* v2.5.1 binary answers generate.speech 404 empty (cli9 probes) *)
  assert_eq "speech 404" "404" (string_of_int speech.status);
  assert_eq "speech empty" "" speech.body;
  let video =
    call gen "GET" "/api/experimental/generate/video/video_abc" ()
  in
  assert_eq "video get" "running"
    (match Json.find "data" (json_of video) with
     | Some data -> string_field "status" data
     | None -> "");
  (* default ops: unavailable wording, no invented result *)
  let default_state = Server_media.make_state () in
  let unavailable =
    call (Server_media.handler default_state) "POST"
      "/api/experimental/generate/text" ~body:{|{"prompt":"hi"}|} ()
  in
  assert_eq "generate unavailable" "503"
    (string_of_int unavailable.status);
  assert_eq "generate unavailable message"
    "No model specified and no supported model is available"
    (string_field "message" (json_of unavailable));

  (* --- voice routes --- *)
  let voice_state = Server_media.make_state () in
  let engine =
    List.find
      (fun e -> e.Server_media.engine_id = "openai-realtime")
      Server_media.voice_engines
  in
  voice_state.voice_ops <-
    {
      models =
        (fun () ->
          [
            {
              Server_media.model = "gpt-realtime";
              name = "GPT Realtime";
              engine;
              provider = "openai";
              transports = engine.transports;
              available = true;
            };
          ]);
      connect =
        (fun _ ~session:_ ~transport:_ ->
          Ok
            (Json.Object
               [
                 ("type", Json.String "websocket");
                 ("url", Json.String "wss://example.invalid/realtime");
                 ("token", Json.String "ephemeral");
                 ("expiresAt", Json.Number "123");
               ]));
    };
  let voice = Server_media.handler voice_state in
  let models = call voice "GET" "/api/experimental/voice/models" () in
  assert_eq "voice default" "gpt-realtime"
    (match Json.find "data" (json_of models) with
     | Some data -> string_field "default" data
     | None -> "");
  let session =
    call voice "POST" "/api/experimental/voice/session"
      ~body:
        {|{"model":"gpt-realtime","transport":{"type":"websocket"}}|} ()
  in
  assert_eq "voice session" "200" (string_of_int session.status);
  let unsupported =
    call voice "POST" "/api/experimental/voice/session"
      ~body:{|{"model":"nope","transport":{"type":"websocket"}}|} ()
  in
  assert_eq "voice unsupported"
    "Unsupported voice model: nope. This server lists gpt-realtime."
    (string_field "message" (json_of unsupported));
  print_endline "test_cohere_embed ok"
