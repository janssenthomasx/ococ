(* Ported from opencode packages/ai/test/{image-sizing,endpoint,
   media-input,auth}.test.ts (read as text only), plus freeform
   wiring: Ai_freeform into Provider_responses lowering/parser and
   the runner/catalog capability feed. Effect/HTTP harness cases
   reduce to the pure layers they assert (Provider_media.fit/
   nearest, Ai_core.endpoint_render, Ai_core.Media.make,
   Ai_core.Auth/Secret). *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

(* ---------- image-sizing.test.ts ---------- *)

let () =
  let open Provider_media in
  let shape ?aspect ?resolution () = { aspect; resolution } in
  let gpt_image_2 =
    limits ~max_edge:3840 ~min_pixels:655_360 ~max_pixels:8_294_400
      ~max_ratio:3. 16
  in
  let standard =
    [
      { width = 1024; height = 1024 };
      { width = 1536; height = 1024 };
      { width = 1024; height = 1536 };
    ]
  in
  check "sizing: fits default square"
    (fit (shape ()) (limits 16) = { width = 1024; height = 1024 });
  check "sizing: 16:9 tier"
    (fit (shape ~aspect:"16:9" ()) gpt_image_2
    = { width = 1360; height = 768 });
  check "sizing: 9:16 2K"
    (fit (shape ~aspect:"9:16" ~resolution:"2K" ()) gpt_image_2
    = { width = 1536; height = 2736 });
  check "sizing: 1:1 0.5K"
    (fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) (limits 16)
    = { width = 512; height = 512 });
  check "sizing: 16:9 4K max edge"
    (fit (shape ~aspect:"16:9" ~resolution:"4K" ()) gpt_image_2
    = { width = 3840; height = 2160 });
  check "sizing: 1:1 4K max pixels"
    (fit (shape ~aspect:"1:1" ~resolution:"4K" ()) gpt_image_2
    = { width = 2880; height = 2880 });
  check "sizing: 1:1 0.5K min pixels"
    (fit (shape ~aspect:"1:1" ~resolution:"0.5K" ()) gpt_image_2
    = { width = 816; height = 816 });
  check "sizing: 4:1 max ratio"
    (fit (shape ~aspect:"4:1" ()) gpt_image_2
    = { width = 1776; height = 592 });
  check "sizing: maxPixels cap"
    (fit
       (shape ~aspect:"16:9" ~resolution:"2K" ())
       (limits ~max_pixels:(2048 * 2048) 16)
    = { width = 2720; height = 1536 });
  check "sizing: min/max edge multiple 32"
    (fit (shape ~aspect:"16:9" ()) (limits ~min_edge:1024 ~max_edge:2048 32)
    = { width = 1824; height = 1024 });
  check "sizing: nearest 16:9"
    (nearest (shape ~aspect:"16:9" ()) standard
    = Some { width = 1536; height = 1024 });
  check "sizing: nearest 3:4"
    (nearest (shape ~aspect:"3:4" ()) standard
    = Some { width = 1024; height = 1536 });
  check "sizing: nearest 0.5K by pixel count"
    (nearest (shape ~resolution:"0.5K" ())
       (List.map (fun edge -> { width = edge; height = edge }) [ 256; 512; 1024 ])
    = Some { width = 512; height = 512 })

(* ---------- endpoint.test.ts ---------- *)

let () =
  check "endpoint: appends static path"
    (Ai_core.endpoint_render ~base_url:"https://api.example.test/v1/"
       ~path:"/chat" ()
    = Ok "https://api.example.test/v1/chat");
  check "endpoint: query params appended, existing replaced in place"
    (Ai_core.endpoint_render ~base_url:"https://custom.example.test/root/"
       ~path:"/chat?alt=sse"
       ~query:[ ("api-version", [ "2026-01-01" ]); ("alt", [ "json" ]) ]
       ()
    = Ok "https://custom.example.test/root/chat?alt=json&api-version=2026-01-01");
  check "endpoint: path function of body (encoded model id)"
    (Ai_core.endpoint_render
       ~base_url:"https://bedrock-runtime.us-east-1.amazonaws.com"
       ~path:
         ("/model/"
         ^ Ai_core.encode_uri_component "us.amazon.nova-micro-v1:0"
         ^ "/converse-stream")
       ()
    = Ok
        "https://bedrock-runtime.us-east-1.amazonaws.com/model/us.amazon.nova-micro-v1%3A0/converse-stream");
  check "endpoint: unparseable base URL is InvalidRequest"
    (match
       Ai_core.endpoint_render ~base_url:"api.example.test/v1" ~path:"/chat" ()
     with
     | Error message ->
         String.length message > 15
         && String.sub message 0 15 = "InvalidRequest:"
     | Ok _ -> false)

(* ---------- media-input.test.ts (Media.make) ---------- *)

let () =
  let module M = Ai_core.Media in
  let png = "\x89PNG\r\n\x1a\n\x00\x00\x00\x00" in
  let png_base64 = M.base64_encode png in
  let unknown = "\x01\x02\x03" in
  let asset = M.url "https://example.test/a.png" in
  check "media: passes assets through" (M.make (M.Asset asset) == asset);
  check "media: sniffs bytes"
    ((M.make (M.Bytes_input png)).source
    = M.Bytes { data = png; media_type = "image/png" });
  check "media: unknown bytes with declared type"
    ((M.make ~media_type:"application/x-thing" (M.Bytes_input unknown))
       .media_type
    = "application/x-thing");
  check "media: data URL type"
    ((M.make (M.String_input ("data:image/png;base64," ^ png_base64))).source
    = M.Base64 { data = png_base64; media_type = "image/png" });
  check "media: URL object data URL"
    ((M.make (M.Url_input ("data:image/webp;base64," ^ png_base64))).media_type
    = "image/webp");
  check "media: https string stays url"
    ((M.make ~media_type:"image/png"
        (M.String_input "https://example.test/a.png"))
       .source
    = M.Url
        {
          url = "https://example.test/a.png";
          media_type = Some "image/png";
          expires_at = None;
        });
  check "media: other scheme URL stays url"
    ((M.make (M.Url_input "gs://bucket/a.pdf")).source
    = M.Url { url = "gs://bucket/a.pdf"; media_type = None; expires_at = None });
  check "media: bare base64 sniffed"
    ((M.make (M.String_input png_base64)).source
    = M.Base64 { data = png_base64; media_type = "image/png" });
  check "media: bare base64 declared type"
    ((M.make ~media_type:"application/pdf" (M.String_input "AQID")).media_type
    = "application/pdf");
  let raises f = try ignore (f ()); false with M.Invalid _ -> true in
  check "media: undetectable bytes need mediaType"
    (raises (fun () -> M.make (M.Bytes_input unknown)));
  check "media: undetectable base64 needs mediaType"
    (raises (fun () -> M.make (M.String_input "AQID")));
  check "media: non-base64 data URL rejected"
    (raises (fun () -> M.make (M.String_input "data:text/plain,hello")));
  check "media: path string rejected naming ai.file"
    (try
       ignore
         (M.make ~media_type:"image/png" (M.String_input "./photo.png"));
       false
     with M.Invalid message ->
       let rec contains i =
         i + 7 <= String.length message
         && (String.sub message i 7 = "ai.file" || contains (i + 1))
       in
       contains 0);
  check "media: data URL scheme any case"
    ((M.make (M.String_input ("DATA:image/png;base64," ^ png_base64)))
       .media_type
    = "image/png")

(* ---------- auth.test.ts ---------- *)

let () =
  let module A = Ai_core.Auth in
  let secret = Ai_core.Secret.make "fixture-secret" in
  check "auth: secret prints redacted"
    (Ai_core.Secret.to_string secret = "<redacted>"
    && Ai_core.Secret.to_json secret = Json.String "<redacted>"
    && Ai_core.Secret.value secret = "fixture-secret");
  let input = [ ("x-existing", "yes") ] in
  let env_of pairs name = List.assoc_opt name pairs in
  let applied definition =
    match definition.A.apply input with
    | Ok headers -> headers
    | Error e -> failwith ("auth apply: " ^ e.A.message)
  in
  let headers =
    applied
      (A.credential_bearer
         (A.config ~env:(env_of [ ("OPENAI_API_KEY", "fixture-key") ])
            "OPENAI_API_KEY"))
  in
  check "auth: config credential bearer"
    (A.get_header headers "authorization" = Some "Bearer fixture-key"
    && A.get_header headers "x-existing" = Some "yes");
  let headers =
    applied
      (A.credential_header
         (A.credential_or_else
            (A.config ~env:(env_of []) "PRIMARY_KEY")
            (A.optional (Some "fallback-key")))
         "x-api-key")
  in
  check "auth: credential fallback before rendering"
    (A.get_header headers "x-api-key" = Some "fallback-key"
    && A.get_header headers "x-existing" = Some "yes");
  let headers =
    applied (A.and_then (A.header "x-tenant-id" "tenant-1") (A.bearer "gateway-token"))
  in
  check "auth: header auth composes in sequence"
    (A.get_header headers "x-tenant-id" = Some "tenant-1"
    && A.get_header headers "authorization" = Some "Bearer gateway-token");
  let headers = applied (A.header "api-key" "direct-key") in
  check "auth: direct secret custom header"
    (A.get_header headers "api-key" = Some "direct-key");
  let headers =
    applied
      (A.or_else
         (A.credential_bearer
            (A.config ~env:(env_of []) "OPENAI_API_KEY"))
         (A.bearer "supplied"))
  in
  check "auth: fallback between full auth values"
    (A.get_header headers "authorization" = Some "Bearer supplied"
    && A.get_header headers "x-existing" = Some "yes");
  (match
     (A.credential_bearer (A.config ~env:(env_of []) "OPENAI_API_KEY")).A.apply
       input
   with
   | Error e ->
       let tag, message = A.to_ai_error e in
       check "auth: missing config credential is Authentication naming variable"
         (tag = "Authentication"
         && message = "OPENAI_API_KEY is not set")
   | Ok _ -> check "auth: missing config credential" false);
  let headers = applied A.none in
  check "auth: none leaves headers untouched"
    (A.get_header headers "authorization" = None
    && A.get_header headers "x-existing" = Some "yes");
  let api_key = A.api_key ~header:"Authorization" [ "MY_KEY" ] in
  check "auth: Authorization prefix defaults Bearer regardless of casing"
    (api_key.A.prefix = "Bearer "
    && (A.api_key ~header:"Authorization" ~prefix:"" [ "MY_KEY" ]).A.prefix
       = "");
  let headers =
    applied
      (A.from_authentication ~env:(env_of []) api_key (Some (Some "fixture-key")))
  in
  check "auth: fromAuthentication bearer"
    (A.get_header headers "authorization" = Some "Bearer fixture-key")

(* ---------- freeform wiring (provider_responses + runner) ---------- *)

let patch_tool =
  {
    Provider_openai.name = "patch";
    description = Tool_patch.description;
    input_schema =
      Message.Object
        [
          ("type", Message.String "object");
          ( "properties",
            Message.Object
              [
                ( "patchText",
                  Message.Object
                    [
                      ("type", Message.String "string");
                      ( "description",
                        Message.String
                          "The full patch text describing add, update, and \
                           delete operations" );
                    ] );
              ] );
          ("required", Message.Array [ Message.String "patchText" ]);
        ];
    async_ = None;
    native = None;
    freeform =
      Some (Ai_freeform.Lark { grammar = Tool_patch.grammar; field = None });
  }

let body_of ?(formats = []) ?tool_choice messages =
  Provider_responses.body
    {
      (Provider_responses.default_request ~provider:"openai" ~model:"gpt-test"
         messages)
      with
      tools = [ patch_tool ];
      freeform_formats = formats;
      tool_choice;
    }

let field name json = Provider_openai.field name json

let () =
  (* registry: patch declares lark freeform, others none *)
  let patch_def =
    List.find (fun (d : Tool_loop.definition) -> d.name = "patch")
      Tool_loop.registry
  in
  check "freeform: patch definition declares lark grammar"
    (patch_def.freeform
    = Some (Ai_freeform.Lark { grammar = Tool_patch.grammar; field = None }));
  check "freeform: read definition declares none"
    ((List.find (fun (d : Tool_loop.definition) -> d.name = "read")
        Tool_loop.registry)
       .freeform
    = None);
  (* no formats: JSON tool *)
  let tools =
    match field "tools" (body_of []) with
    | Some (Message.Array tools) -> tools
    | _ -> failwith "tools missing"
  in
  check "freeform: unset formats keep JSON tool"
    (Provider_openai.string_field "type" (List.hd tools) = Some "function");
  (* lark format: custom tool with grammar *)
  let body = body_of ~formats:[ "lark" ] [] in
  let tool =
    match field "tools" body with
    | Some (Message.Array [ tool ]) -> tool
    | _ -> failwith "custom tool missing"
  in
  check "freeform: lark format lowers custom tool"
    (Provider_openai.string_field "type" tool = Some "custom"
    && Provider_openai.string_field "name" tool = Some "patch"
    &&
    match field "format" tool with
    | Some format ->
        Provider_openai.string_field "type" format = Some "grammar"
        && Provider_openai.string_field "syntax" format = Some "lark"
        && Provider_openai.string_field "definition" format
           = Some Tool_patch.grammar
    | None -> false);
  (* text-only format does not accept lark tool *)
  let tools =
    match field "tools" (body_of ~formats:[ "text" ] []) with
    | Some (Message.Array tools) -> tools
    | _ -> failwith "tools missing"
  in
  check "freeform: text format rejects lark tool to JSON"
    (Provider_openai.string_field "type" (List.hd tools) = Some "function");
  (* tool_choice names custom *)
  let body =
    body_of ~formats:[ "lark" ]
      ~tool_choice:(Provider_openai.Function "patch") []
  in
  check "freeform: tool_choice type custom"
    (match field "tool_choice" body with
     | Some choice ->
         Provider_openai.string_field "type" choice = Some "custom"
         && Provider_openai.string_field "name" choice = Some "patch"
     | None -> false);
  (* history replay: custom_tool_call raw + custom_tool_call_output *)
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
                Provider_openai.id = "call_1";
                name = "patch";
                input =
                  Message.Object
                    [ ("patchText", Message.String "*** Begin Patch\n") ];
                native = None;
              };
            ];
        };
      Provider_openai.Tool_result { id = "call_1"; content = "done" };
    ]
  in
  let input =
    match field "input" (body_of ~formats:[ "lark" ] history) with
    | Some (Message.Array items) -> items
    | _ -> failwith "input missing"
  in
  check "freeform: replay custom_tool_call raw input"
    (List.exists
       (fun item ->
         Provider_openai.string_field "type" item = Some "custom_tool_call"
         && Provider_openai.string_field "input" item
            = Some "*** Begin Patch\n"
         && Provider_openai.string_field "call_id" item = Some "call_1")
       input);
  check "freeform: replay custom_tool_call_output"
    (List.exists
       (fun item ->
         Provider_openai.string_field "type" item
         = Some "custom_tool_call_output"
         && Provider_openai.string_field "output" item = Some "done")
       input);
  let input =
    match field "input" (body_of history) with
    | Some (Message.Array items) -> items
    | _ -> failwith "input missing"
  in
  check "freeform: no formats replay function_call"
    (List.exists
       (fun item ->
         Provider_openai.string_field "type" item = Some "function_call")
       input)

(* stream parser: custom call fragments -> {patchText: raw} *)
let () =
  let custom = Provider_responses.custom_tools [ patch_tool ] [ "lark" ] in
  check "freeform: custom_tools resolves patch" (List.mem_assoc "patch" custom);
  let parser = Provider_responses.create_parser ~custom_tools:custom () in
  let step payload =
    match Provider_responses.step parser payload with
    | Ok events -> events
    | Error e -> failwith ("step: " ^ e.Provider_openai.message)
  in
  let raw = "*** Begin Patch\n*** Add File: a.txt\n+hi \"x\"\n*** End Patch\n" in
  let added =
    step
      {|{"type":"response.output_item.added","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"patch","input":""}}|}
  in
  let delta =
    step
      (Printf.sprintf
         {|{"type":"response.custom_tool_call_input.delta","item_id":"ctc_1","delta":%s}|}
         (Json.to_string (Json.String raw)))
  in
  let done_ =
    step
      (Printf.sprintf
         {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_1","call_id":"call_1","name":"patch","input":%s}}|}
         (Json.to_string (Json.String raw)))
  in
  let events = added @ delta @ done_ in
  let deltas =
    List.filter_map
      (function
        | Turn.Tool_input_delta { text; _ } -> Some text | _ -> None)
      events
  in
  check "freeform: streamed fragments form the JSON input"
    (String.concat "" deltas
    = "{\"patchText\":\""
      ^ Ai_freeform.stream_delta raw
      ^ Ai_freeform.stream_end);
  check "freeform: call input is {patchText: raw}"
    (List.exists
       (function
         | Turn.Tool_call { id; name; input; native; _ } ->
             id = "call_1" && name = "patch"
             && input
                = Message.Object [ ("patchText", Message.String raw) ]
             &&
             (match native with
              | Some [ ("openresponses", Message.Object fields) ] ->
                  List.assoc_opt "custom" fields = Some (Message.Bool true)
                  && List.assoc_opt "itemId" fields
                     = Some (Message.String "ctc_1")
              | _ -> false)
         | _ -> false)
       events);
  (* undeclared custom tool fills input *)
  let parser = Provider_responses.create_parser () in
  let step payload =
    match Provider_responses.step parser payload with
    | Ok events -> events
    | Error e -> failwith ("step: " ^ e.Provider_openai.message)
  in
  let events =
    step
      {|{"type":"response.output_item.done","output_index":0,"item":{"type":"custom_tool_call","id":"ctc_2","call_id":"call_2","name":"mystery","input":"raw text"}}|}
  in
  check "freeform: undeclared custom fills input field"
    (List.exists
       (function
         | Turn.Tool_call { input; _ } ->
             input = Message.Object [ ("input", Message.String "raw text") ]
         | _ -> false)
       events)

let () = print_endline "test_ut_ai19 ok"
