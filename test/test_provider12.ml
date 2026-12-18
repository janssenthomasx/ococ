(* Batch25 provider12: Meta Messages hosted web_search parse +
   replay, media job start/status/result/cancel server ops,
   Files API upload/download/delete with origin-scoped credential. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("provider12: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let j text =
  match Json.parse text with Ok json -> json | Error _ -> failwith text

(* Meta messages hosted stream *)
let () =
  let body =
    String.concat "\n\n"
      [
        {|event: message_start
data: {"type":"message_start","message":{"usage":{"input_tokens":3}}}|};
        {|event: content_block_start
data: {"type":"content_block_start","index":0,"content_block":{"type":"server_tool_use","id":"srv_1","name":"web_search","input":{"query":"ocaml"}}}|};
        {|event: content_block_stop
data: {"type":"content_block_stop","index":0}|};
        {|event: content_block_start
data: {"type":"content_block_start","index":1,"content_block":{"type":"web_search_tool_result","tool_use_id":"srv_1","content":[{"type":"web_search_result","title":"OCaml","url":"https://ocaml.org"}]}}|};
        {|event: content_block_stop
data: {"type":"content_block_stop","index":1}|};
        {|event: message_delta
data: {"type":"message_delta","delta":{"stop_reason":"end_turn"}}|};
        {|event: message_stop
data: {"type":"message_stop"}|};
        "";
      ]
  in
  match Provider_meta.messages_parse_sse body with
  | Error e -> failwith e.message
  | Ok events ->
      check "hosted call"
        (List.exists
           (function
             | Turn.Tool_call
                 { id = "srv_1"; name = "web_search";
                   providerExecuted = Some true; _ } ->
                 true
             | _ -> false)
           events);
      check "hosted result native meta"
        (List.exists
           (function
             | Turn.Tool_result
                 { id = "srv_1"; providerExecuted = Some true;
                   native = Some fields; _ } ->
                 (match List.assoc_opt "meta" fields with
                  | Some (Message.Object meta) ->
                      List.assoc_opt "blockType" meta
                      = Some (Message.String "web_search_tool_result")
                  | _ -> false)
             | _ -> false)
           events)

(* Hosted replay in assistant message, not user tool_result *)
let () =
  let request : Session_runner.request =
    {
      session_id = "ses_p12";
      agent = Agent.default_info "build";
      model =
        { Message.id = "muse"; providerID = "meta"; variant = None };
      step = 1;
      attempt = 1;
      last_step = false;
      system = [];
      history =
        [
          Message.assistant ~agent:"build"
            ~model:
              { Message.id = "muse"; providerID = "meta"; variant = None }
            [
              Message.Tool
                {
                  id = "srv_1";
                  name = "web_search";
                  executed = Some true;
                  native =
                    Some
                      [
                        ( "meta",
                          Message.Object
                            [
                              ( "blockType",
                                Message.String "web_search_tool_result" );
                              ( "result",
                                Message.Array
                                  [
                                    Message.Object
                                      [
                                        ( "type",
                                          Message.String "web_search_result" );
                                        ( "url",
                                          Message.String "https://ocaml.org" );
                                      ];
                                  ] );
                            ] );
                      ];
                  state =
                    Message.Completed
                      {
                        input = [ ("query", Message.String "ocaml") ];
                        content = [ Message.ToolText { text = "[]" } ];
                        metadata = None;
                      };
                  time_created = 1L;
                  time_ran = None;
                  time_completed = Some 2L;
                };
            ];
        ];
    }
  in
  let messages =
    Runner_provider.anthropic_messages ~metadata_key:"meta" request
  in
  let body =
    Provider_anthropic.body
      {
        (Provider_anthropic.default_request ~provider:"meta" ~model:"muse"
           messages)
        with
        max_tokens = Some 1024;
      }
  in
  let text = Provider_openai.json_to_string body in
  check "server_tool_use replay" (contains text {|"server_tool_use"|});
  check "web_search_tool_result replay"
    (contains text {|"web_search_tool_result"|});
  check "payload verbatim" (contains text "https://ocaml.org");
  check "no user tool_result" (not (contains text {|"type":"tool_result"|}))

(* Media job + Files harness *)
let model ~provider ~id ~type_ ?package ?settings () :
    Models_catalog.model_info =
  {
    id;
    model_id = id;
    provider_id = provider;
    canonical = None;
    type_;
    family = None;
    name = id;
    package;
    settings;
    headers = None;
    body = None;
    capabilities =
      {
        tools = true;
        input = [ "text"; "image" ];
        output = [ "text"; "image" ];
        temperature = None;
        reasoning_updates = None;
        tools_async = None;
        reasoning_block_binding = None;
        tools_freeform = None; tools_updates = []; system_updates = None;
      };
    variants = [];
    released = 0.;
    cost = [];
    status = "active";
    enabled = true;
    speed = None;
    promotion = None;
    limit_context = 0;
    limit_input = None;
    limit_output = 0;
  }

let snapshot provider models : Models_catalog.snapshot =
  {
    provider =
      {
        (Models_catalog.empty_provider provider) with
        package = "@opencode/ai/providers/" ^ provider;
      };
    models;
    environment = [];
  }

let requests = ref []
let responder = ref (fun _ -> (200, [], "{}"))

let mock_http (request : Provider_transport.request) =
  requests := request :: !requests;
  let status, headers, body = !responder request in
  Ok ({ Provider_transport.status; headers }, body)

let env_of catalog =
  Generate_ops.make_env ~catalog
    ~credentials:(Credential.create_store ())
    ~getenv:(fun name ->
      match name with
      | "GOOGLE_API_KEY" -> Some "google-key"
      | "OPENAI_API_KEY" -> Some "openai-key"
      | _ -> None)
    ~http:mock_http
    ~text_generate:(fun ~prompt ~model:_ -> Ok prompt)
    ()

let payload provider id extra =
  j
    (Printf.sprintf {|{"model":{"providerID":"%s","id":"%s"}%s}|} provider id
       extra)

let () =
  (* inline image route: job ops unsupported before sending *)
  let catalog =
    [
      snapshot "openai"
        [
          model ~provider:"openai" ~id:"gpt-image-2" ~type_:"image"
            ~package:"@opencode/ai/providers/openai/images" ~settings:(j {|{"apiKey":"openai-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  requests := [];
  (match
     Generate_ops.image_job_start env
       (payload "openai" "gpt-image-2" {|,"prompt":"cat"|})
   with
   | Error _ -> check "inline unsupported no send" (!requests = [])
   | Ok _ -> check "inline unsupported" false);
  (* queued interactions: start/status/result/cancel *)
  let catalog =
    [
      snapshot "google"
        [
          model ~provider:"google" ~id:"gemini-image" ~type_:"image"
            ~package:"@opencode/ai/providers/google/interactions-images" ~settings:(j {|{"apiKey":"google-key"}|}) ();
        ];
    ]
  in
  let env = env_of catalog in
  responder :=
    (fun (request : Provider_transport.request) ->
      if contains request.url "/cancel" then (200, [], {|{}|})
      else if request.method_ = "POST" then
        (200, [], {|{"id":"job/1","status":"in_progress"}|})
      else
        ( 200,
          [],
          {|{"id":"job/1","status":"completed","steps":[{"type":"model_output","content":[{"type":"image","data":"aGk=","mime_type":"image/png"}]}]}|}
        ));
  (match
     Generate_ops.image_job_start env
       (payload "google" "gemini-image" {|,"prompt":"cat"|})
   with
   | Ok json ->
       check "job start id"
         (Json.find "id" json = Some (Json.String "job/1"))
   | Error _ -> check "job start" false);
  (match
     Generate_ops.image_job_status env
       (payload "google" "gemini-image" {|,"id":"job/1"|})
   with
   | Ok json ->
       check "job status completed"
         (Json.find "status" json = Some (Json.String "completed"));
       check "job path encoded"
         (contains (List.hd !requests).url "/interactions/job%2F1")
   | Error _ -> check "job status" false);
  (match
     Generate_ops.image_job_result env
       (payload "google" "gemini-image" {|,"id":"job/1"|})
   with
   | Ok json -> check "job result images" (Json.find "images" json <> None)
   | Error _ -> check "job result" false);
  (match
     Generate_ops.image_job_cancel env
       (payload "google" "gemini-image" {|,"id":"job/1"|})
   with
   | Ok _ ->
       check "job cancel path"
         (contains (List.hd !requests).url "/interactions/job%2F1/cancel")
   | Error _ -> check "job cancel" false)

let () =
  (* Files API upload/download/delete, credential origin-scoped *)
  let catalog =
    [
      snapshot "openai"
        [ model ~provider:"openai" ~id:"gpt-5" ~type_:"chat" ~settings:(j {|{"apiKey":"openai-key"}|}) () ];
    ]
  in
  let env = env_of catalog in
  let ref : Server_media.model_ref = { provider = "openai"; id = "gpt-5"; variant = None } in
  responder :=
    (fun (request : Provider_transport.request) ->
      if request.method_ = "DELETE" then
        (200, [], {|{"id":"file-1","deleted":true}|})
      else if contains request.url "/content" then
        (302, [ ("location", "https://cdn.example.test/file-1") ], "")
      else if contains request.url "cdn.example.test" then
        (200, [ ("content-type", "video/mp4") ], "bytes")
      else (200, [], {|{"id":"file-1","purpose":"vision"}|}));
  (match
     Generate_ops.files_upload env ref ~filename:"clip.mp4"
       ~mime:"video/mp4" ~purpose:"vision" "bytes"
   with
   | Ok json ->
       check "files upload id"
         (Json.find "id" json = Some (Json.String "file-1"));
       let request = List.hd !requests in
       check "files upload url"
         (request.url = "https://api.openai.com/v1/files");
       check "files upload multipart"
         (contains request.content_type "multipart/form-data"
         && contains request.body "purpose"
         && contains request.body "clip.mp4")
   | Error _ -> check "files upload" false);
  (match Generate_ops.files_download env ref "file-1" with
   | Ok (_info, bytes) ->
       check "files download bytes" (bytes = "bytes");
       let redirected = List.hd !requests in
       check "redirect strips auth" (redirected.auth = Provider_transport.No_auth)
   | Error _ -> check "files download" false);
  (match Generate_ops.files_delete env ref "file-1" with
   | Ok json ->
       check "files delete"
         (Json.find "deleted" json = Some (Json.Bool true))
   | Error _ -> check "files delete" false);
  print_endline "test_provider12 ok"
