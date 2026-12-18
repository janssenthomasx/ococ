(* Batch21 provider9: fork epoch at-boundary fold, collect
   incomplete for image/transcription streams, hosted native key
   strictness, media end-to-end over a mock transport. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("provider9: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

(* ---------- fork epoch at-boundary ---------- *)

let () =
  let dir = Filename.temp_file "provider9" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let store =
    match Sqlite_store.open_store (Filename.concat dir "opencode.db") with
    | Ok store -> store
    | Error _ -> failwith "open_store"
  in
  ignore (Sqlite_store.exec store "PRAGMA foreign_keys=OFF;");
  (* Parent: baseline at epoch 2 (catalog v1), notice at seq 4
     updates to v2, notice at seq 7 removes it; through_seq 7. *)
  Sqlite_store.instruction_values_save store "ses_parent"
    [ ("core/codemode", Json.String "catalog-v1") ];
  Sqlite_store.instruction_advance_epoch store "ses_parent" 2;
  let v2_hash = Instructions.instruction_hash (Json.String "catalog-v2") in
  let notice seq delta =
    let data =
      Json.to_string
        (Json.Object
           [
             ("text", Json.String "update");
             ( "metadata",
               Json.Object
                 [
                   ("notice", Json.String "instructions");
                   ("instructionDelta", delta);
                 ] );
           ])
    in
    ignore
      (Sqlite_store.exec store
         (Printf.sprintf
            "INSERT INTO session_message (id, session_id, type, seq, \
             time_created, time_updated, data) VALUES ('msg_%d', \
             'ses_parent', 'system', %d, 0, 0, '%s');"
            seq seq
            (String.concat "''" (String.split_on_char '\'' data))))
  in
  notice 4
    (Json.Object [ ("core/codemode", Json.String v2_hash) ]);
  notice 7
    (Json.Object [ ("core/codemode", Json.String "removed") ]);
  ignore
    (Sqlite_store.exec store
       "UPDATE instruction_state SET through_seq = 7, current_values = '{}' \
        WHERE session_id = 'ses_parent';");
  (* at(5): baseline + first delta only, through = notice seq. *)
  (match Sqlite_store.instruction_at store "ses_parent" 5 with
   | Some at ->
       check "at epoch" (at.at_epoch_start = 2);
       check "at through" (at.at_through_seq = 4);
       check "at current v2" (contains at.at_current v2_hash)
   | None -> check "at(5) present" false);
  (* at(1): before epoch start -> None. *)
  check "at before epoch"
    (Sqlite_store.instruction_at store "ses_parent" 1 = None);
  (* at(9): past through -> recorded current. *)
  (match Sqlite_store.instruction_at store "ses_parent" 9 with
   | Some at ->
       check "at past through" (at.at_through_seq = 7 && at.at_current = "{}")
   | None -> check "at(9) present" false);
  (* Fork at copied_seq 5: child keeps epoch, current folded to v2
     (not the parent's latest removed state). *)
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_parent"
    ~child_id:"ses_child" ~copied_seq:5;
  check "fork epoch kept"
    (Sqlite_store.instruction_epoch_start store "ses_child" = Some 2);
  (* v2 blob was never stored, so load drops it; check raw current
     through instruction_at on the child instead. *)
  (match Sqlite_store.instruction_at store "ses_child" 5 with
   | Some at ->
       check "fork through folded" (at.at_through_seq = 4);
       check "fork current folded" (contains at.at_current v2_hash)
   | None -> check "fork at present" false);
  (* Fork before epoch: fresh baseline at copied+1 with newest. *)
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_parent"
    ~child_id:"ses_early" ~copied_seq:1;
  check "fork early rebase"
    (Sqlite_store.instruction_epoch_start store "ses_early" = Some 2);
  (* Unrecorded notice delta: at() is None, fork rebases. *)
  ignore
    (Sqlite_store.exec store
       "INSERT INTO session_message (id, session_id, type, seq, \
        time_created, time_updated, data) VALUES ('msg_bad', 'ses_parent', \
        'system', 3, 0, 0, \
        '{\"metadata\":{\"notice\":\"instructions\"}}');");
  check "at unrecorded delta"
    (Sqlite_store.instruction_at store "ses_parent" 5 = None);
  Sqlite_store.instruction_fork_seed store ~parent_id:"ses_parent"
    ~child_id:"ses_rebased" ~copied_seq:5;
  check "fork unrecorded rebase"
    (Sqlite_store.instruction_epoch_start store "ses_rebased" = Some 6);
  (* message_seq lookup. *)
  check "message_seq"
    (Sqlite_store.message_seq store "ses_parent" "msg_4" = Some 4);
  check "message_seq missing"
    (Sqlite_store.message_seq store "ses_parent" "msg_nope" = None)

(* ---------- collect incomplete ---------- *)

let () =
  let events body = Ai_media_outcomes.sse_events body in
  check "sse detect"
    (Ai_media_outcomes.is_sse_body "data: {\"type\":\"x\"}\n\n");
  check "json not sse" (not (Ai_media_outcomes.is_sse_body "{\"data\":[]}"));
  (* Image: partials fold away, completed collects. *)
  (match
     Ai_media_outcomes.collect_image_events ~route_name:"OpenAI Images"
       (events
          "data: {\"type\":\"image_generation.partial_image\",\"b64_json\":\"cGFydA==\",\"partial_image_index\":0,\"output_format\":\"png\"}\n\n\
           data: {\"type\":\"future.event\"}\n\n\
           data: {\"type\":\"image_generation.completed\",\"b64_json\":\"aGVsbG8=\",\"output_format\":\"webp\",\"usage\":{\"input_tokens\":3,\"output_tokens\":4}}\n\n")
   with
   | Ok collected ->
       check "image collect" (collected.images = [ ("aGVsbG8=", "webp") ]);
       check "image usage" (collected.usage <> None)
   | Error _ -> check "image collect ok" false);
  (* Image: partial only -> incomplete-stream wording. *)
  (match
     Ai_media_outcomes.collect_image_events ~route_name:"OpenAI Images"
       (events
          "data: {\"type\":\"image_generation.partial_image\",\"b64_json\":\"cGFydA==\",\"partial_image_index\":0,\"output_format\":\"png\"}\n\n")
   with
   | Error error ->
       check "image incomplete"
         (error.problem
          = "The image stream completed without a finish event"
          && error.retryable)
   | Ok _ -> check "image incomplete expected" false);
  (* Image error event wording. *)
  (match
     Ai_media_outcomes.collect_image_events ~route_name:"OpenAI Images"
       (events "data: {\"type\":\"error\",\"error\":{\"message\":\"boom\"}}\n\n")
   with
   | Error error ->
       check "image error event"
         (error.problem = "OpenAI Images stream failed: boom")
   | Ok _ -> check "image error expected" false);
  (* Transcription: deltas fold, done collects. *)
  (match
     Ai_media_outcomes.collect_transcription_events
       ~route_name:"OpenAI Transcription"
       (events
          "data: {\"type\":\"transcript.text.delta\",\"delta\":\"hel\"}\n\n\
           data: {\"type\":\"transcript.text.done\",\"text\":\"hello\",\"language\":\"EN\",\"durationSeconds\":1.5}\n\n")
   with
   | Ok collected ->
       check "transcription collect"
         (collected.text = "hello" && collected.language = Some "en"
          && collected.duration = Some 1.5)
   | Error _ -> check "transcription collect ok" false);
  (match
     Ai_media_outcomes.collect_transcription_events
       ~route_name:"OpenAI Transcription"
       (events "data: {\"type\":\"transcript.text.delta\",\"delta\":\"hel\"}\n\n")
   with
   | Error error ->
       check "transcription incomplete"
         (error.problem
          = "The transcription stream completed without a finish event"
          && error.retryable)
   | Ok _ -> check "transcription incomplete expected" false)

(* ---------- hosted native strictness ---------- *)

let tool_with_native native : Provider_openai.tool =
  {
    name = "search";
    description = "Search";
    input_schema = Message.Object [];
    async_ = None;
    native = Some native;
    freeform = None;
  }

let native_obj pairs = Message.Object pairs

let () =
  let openai_native =
    native_obj
      [ ("openai", native_obj [ ("type", Message.String "web_search") ]) ]
  in
  (* OpenAI adapter reads native.openai. *)
  (match Provider_responses.lower_tool (tool_with_native openai_native) with
   | Message.Object fields ->
       check "openai native lowered"
         (List.assoc_opt "type" fields = Some (Message.String "web_search"))
   | _ -> check "openai native object" false);
  (* Alibaba adapter does not fall back to native.openai. *)
  (match
     Provider_responses.lower_tool ~provider:"alibaba"
       (tool_with_native openai_native)
   with
   | exception Failure message ->
       check "alibaba no openai fallback"
         (contains message "Alibaba Responses does not support")
   | _ -> check "alibaba fallback rejected" false);
  (* Alibaba native type validation. *)
  let alibaba_native type_ =
    native_obj [ ("alibaba", native_obj [ ("type", Message.String type_) ]) ]
  in
  (match
     Provider_responses.lower_tool ~provider:"alibaba"
       (tool_with_native (alibaba_native "web_extractor"))
   with
   | Message.Object fields ->
       check "alibaba native lowered"
         (List.assoc_opt "type" fields
          = Some (Message.String "web_extractor"))
   | _ -> check "alibaba native object" false);
  (match
     Provider_responses.lower_tool ~provider:"alibaba"
       (tool_with_native (alibaba_native "image_generation"))
   with
   | exception Failure message ->
       check "alibaba native type rejected"
         (contains message "Alibaba Responses native tool type")
   | _ -> check "alibaba type rejected" false);
  (* Meta native type validation. *)
  let meta_native type_ =
    native_obj [ ("meta", native_obj [ ("type", Message.String type_) ]) ]
  in
  (match
     Provider_responses.lower_tool ~provider:"meta"
       (tool_with_native (meta_native "image_generation"))
   with
   | Message.Object _ -> ()
   | _ -> check "meta native object" false);
  (match
     Provider_responses.lower_tool ~provider:"meta"
       (tool_with_native (meta_native "code_interpreter"))
   with
   | exception Failure message ->
       check "meta native type rejected"
         (contains message "Meta Responses native tool type")
   | _ -> check "meta type rejected" false);
  (* Generic Open Responses adapter rejects native tools. *)
  (match
     Provider_responses.lower_tool ~native_tool_key:None
       (tool_with_native openai_native)
   with
   | exception Failure message ->
       check "open responses rejects"
         (message
          = "Open Responses does not support provider-native tool search")
   | _ -> check "open responses rejected" false)

(* ---------- media end-to-end (mock transport) ---------- *)

let model ~provider ~id ~type_ () : Models_catalog.model_info =
  {
    id;
    model_id = id;
    provider_id = provider;
    canonical = None;
    type_;
    family = None;
    name = id;
    package = None;
    settings = None;
    headers = None;
    body = None;
    capabilities =
      {
        tools = true;
        input = [ "text"; "audio" ];
        output = [ "text"; "audio"; "image" ];
        temperature = None;
        reasoning_updates = None;
        tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants = [];
    released = 1_700_000_000_000.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 0;
    limit_input = None;
    limit_output = 0;
  }

let catalog =
  [
    {
      Models_catalog.provider =
        {
          (Models_catalog.empty_provider "openai") with
          name = "openai";
          package = "@opencode/ai/providers/openai";
        };
      models =
        [
          model ~provider:"openai" ~id:"img-1" ~type_:"image" ();
          model ~provider:"openai" ~id:"whisper-1" ~type_:"transcription" ();
          model ~provider:"openai" ~id:"tts-1" ~type_:"speech" ();
        ];
      environment = [ "OPENAI_API_KEY" ];
    };
    {
      Models_catalog.provider =
        {
          (Models_catalog.empty_provider "xai") with
          name = "xai";
          package = "@opencode/ai/providers/xai";
        };
      models = [ model ~provider:"xai" ~id:"vid-1" ~type_:"video" () ];
      environment = [ "XAI_API_KEY" ];
    };
  ]

let response_body = ref ""
let requests = ref []

let mock_http (request : Provider_transport.request) =
  requests := request :: !requests;
  Ok ({ Provider_transport.status = 200; headers = [] }, !response_body)

let payload text =
  match Json.parse text with Ok json -> json | Error _ -> assert false

let () =
  Random.init 42;
  let credentials = Credential.create_store () in
  let env =
    Generate_ops.make_env ~catalog ~credentials
      ~getenv:(function
        | "OPENAI_API_KEY" -> Some "sk-openai"
        | "XAI_API_KEY" -> Some "sk-xai"
        | _ -> None)
      ~http:mock_http
      ~text_generate:(fun ~prompt ~model:_ -> Ok prompt)
      ~now_ms:(fun () -> 1_800_000_000_000) ()
  in
  let ops = Generate_ops.generate_ops env in
  let image_payload =
    payload
      {|{"model":{"providerID":"openai","id":"img-1"},"prompt":"a cat"}|}
  in
  (* Image document end-to-end. *)
  response_body :=
    {|{"data":[{"b64_json":"aGVsbG8="}],"usage":{"input_tokens":3,"output_tokens":4}}|};
  (match ops.image image_payload with
   | Ok json ->
       check "e2e image document" (contains (Json.to_string json) "aGVsbG8=")
   | Error _ -> check "e2e image document ok" false);
  (* Image SSE end-to-end: partial + completed collects. *)
  response_body :=
    "data: {\"type\":\"image_generation.partial_image\",\"b64_json\":\"cGFydA==\",\"partial_image_index\":0,\"output_format\":\"png\"}\n\n\
     data: {\"type\":\"image_generation.completed\",\"b64_json\":\"aGVsbG8=\",\"output_format\":\"png\",\"usage\":{\"input_tokens\":3,\"output_tokens\":4}}\n\n";
  (match ops.image image_payload with
   | Ok json ->
       let text = Json.to_string json in
       check "e2e image sse" (contains text "aGVsbG8=" && not (contains text "cGFydA=="))
   | Error _ -> check "e2e image sse ok" false);
  (* Image SSE without completed: incomplete-stream error. *)
  response_body :=
    "data: {\"type\":\"image_generation.partial_image\",\"b64_json\":\"cGFydA==\",\"partial_image_index\":0,\"output_format\":\"png\"}\n\n";
  (match ops.image image_payload with
   | Error (Server_media.Provider_request { message; _ }) ->
       check "e2e image incomplete"
         (message = "The image stream completed without a finish event")
   | _ -> check "e2e image incomplete expected" false);
  let transcription_payload =
    payload
      {|{"model":{"providerID":"openai","id":"whisper-1"},"audio":{"data":"aGVsbG8=","mime":"audio/mpeg"}}|}
  in
  (* Transcription document end-to-end. *)
  response_body := {|{"text":"hello world","language":"en","duration":1.5}|};
  (match ops.transcription transcription_payload with
   | Ok json ->
       check "e2e transcription document"
         (contains (Json.to_string json) "hello world")
   | Error _ -> check "e2e transcription document ok" false);
  (* Transcription SSE end-to-end. *)
  response_body :=
    "data: {\"type\":\"transcript.text.delta\",\"delta\":\"hel\"}\n\n\
     data: {\"type\":\"transcript.text.done\",\"text\":\"hello\",\"language\":\"en\"}\n\n";
  (match ops.transcription transcription_payload with
   | Ok json ->
       check "e2e transcription sse" (contains (Json.to_string json) "hello")
   | Error _ -> check "e2e transcription sse ok" false);
  (* Transcription SSE without done: incomplete-stream error. *)
  response_body :=
    "data: {\"type\":\"transcript.text.delta\",\"delta\":\"hel\"}\n\n";
  (match ops.transcription transcription_payload with
   | Error (Server_media.Provider_request { message; _ }) ->
       check "e2e transcription incomplete"
         (message
          = "The transcription stream completed without a finish event")
   | _ -> check "e2e transcription incomplete expected" false);
  (* Speech end-to-end. *)
  response_body := "FAKEAUDIO";
  (match
     ops.speech
       (payload
          {|{"model":{"providerID":"openai","id":"tts-1"},"text":"hello","voice":"alloy"}|})
   with
   | Ok (mime, bytes) ->
       check "e2e speech" (mime = "audio/mpeg" && bytes = "FAKEAUDIO")
   | Error _ -> check "e2e speech ok" false);
  (* Video create + get end-to-end (switchable mock by URL). *)
  let video_id =
    response_body := {|{"request_id":"job-123"}|};
    match
      ops.video_create
        (payload
           {|{"model":{"providerID":"xai","id":"vid-1"},"prompt":"a wave","duration":5}|})
    with
    | Ok json -> (
        match Json.find "id" json with
        | Some (Json.String id) -> id
        | _ -> failwith "video id missing")
    | Error _ -> failwith "video create failed"
  in
  response_body :=
    {|{"status":"completed","video":{"url":"https://cdn.example/v.mp4"}}|};
  (match ops.video_get video_id with
   | Ok json ->
       check "e2e video get" (contains (Json.to_string json) "v.mp4")
   | Error _ -> check "e2e video get ok" false);
  print_endline "test_provider9 ok"
