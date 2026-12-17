(* Media part lowering + unsupportedParts: core session runner
   to-llm-message.ts / model-request.ts / pdf.ts and the ai
   protocol lowerMedia shapes (openai-chat, anthropic-messages,
   open-responses, gemini, bedrock-media). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let lh = String.length haystack and ln = String.length needle in
  let rec go i =
    i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1))
  in
  ln = 0 || go 0

let body_string json = Provider_openai.json_to_string json

(* 1x1 transparent PNG *)
let png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8Xw8AAwMCAO+ip1sAAAAASUVORK5CYII="

let file_json ?name ?uri ~mime data =
  Message.Object
    ([ ("data", Message.String data); ("mime", Message.String mime) ]
    @ (match name with
       | Some name -> [ ("name", Message.String name) ]
       | None -> [])
    @ [
        ( "source",
          match uri with
          | Some uri ->
              Message.Object
                [
                  ("type", Message.String "uri");
                  ("uri", Message.String uri);
                ]
          | None -> Message.Object [ ("type", Message.String "inline") ] );
      ])

let user_with files =
  Message.User
    {
      base = Message.base ();
      text = "look";
      files = Some files;
      agents = None;
      skills = None;
    }

let () =
  (* userContent: text attachment inlines, media stays a part,
     non-media without a saved path contributes nothing *)
  let message =
    user_with
      [
        file_json ~name:"a.txt" ~mime:"text/plain"
          (Ai_core.Media.base64_encode "hello");
        file_json ~name:"pic.png" ~mime:"image/png" png_b64;
        file_json ~name:"x.zip" ~mime:"application/zip" "AAAA";
      ]
  in
  let parts = Media_lowering.user_content message in
  check "user parts count" (List.length parts = 3);
  (match parts with
   | [
       Ai_core.Content_part.Text "look";
       Ai_core.Content_part.Text attached;
       Ai_core.Content_part.Media { filename = Some "pic.png"; _ };
     ] ->
       check "text attachment"
         (attached = "\n\nAttached file: a.txt\n\nhello")
   | _ -> failwith "user parts shape");
  (* file:// media gets a location label *)
  let parts =
    Media_lowering.user_content
      (user_with
         [
           file_json ~name:"pic.png" ~uri:"file:///tmp/pic.png"
             ~mime:"image/png" png_b64;
         ])
  in
  (match parts with
   | [
       Ai_core.Content_part.Text "look";
       Ai_core.Content_part.Text "Attached file: /tmp/pic.png";
       Ai_core.Content_part.Media _;
     ] ->
       ()
   | _ -> failwith "file label shape");
  (* OpenAI Chat lowering *)
  let chat =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"openai" ~model:"m"
         [
           Provider_openai.User_content parts;
           Provider_openai.Tool_result_content
             {
               id = "call1";
               content =
                 Media_lowering.tool_content_parts
                   [
                     Message.ToolText { text = "shot" };
                     Message.ToolFile
                       {
                         uri = "data:image/png;base64," ^ png_b64;
                         mime = "image/png";
                         name = Some "shot.png";
                       };
                   ];
             };
         ])
    |> body_string
  in
  check "chat image_url" (contains chat "\"type\":\"image_url\"");
  check "chat data url" (contains chat "data:image/png;base64,");
  check "chat tool text" (contains chat "\"role\":\"tool\"");
  check "chat hoisted media after tool"
    (contains chat "\"content\":\"shot\"");
  (* chat audio/pdf/video shapes *)
  let media mime data =
    Ai_core.Content_part.Media
      { asset = Ai_core.Media.base64 data mime; filename = Some "f"; native = None }
  in
  let chat2 =
    Provider_openai.body
      (Provider_openai.default_request ~provider:"openai" ~model:"m"
         [
           Provider_openai.User_content
             [
               media "audio/mpeg" "AAAA";
               media "application/pdf" "JVBERi0=";
               media "video/mp4" "AAAA";
             ];
         ])
    |> body_string
  in
  check "chat input_audio mp3"
    (contains chat2 "\"input_audio\"" && contains chat2 "\"format\":\"mp3\"");
  check "chat pdf file" (contains chat2 "\"filename\":\"f\"");
  check "chat video_url" (contains chat2 "\"type\":\"video_url\"");
  (* unsupported chat media raises the original wording *)
  (match
     Provider_openai.body
       (Provider_openai.default_request ~provider:"openai" ~model:"m"
          [ Provider_openai.User_content [ media "application/zip" "AAAA" ] ])
   with
   | _ -> failwith "chat zip should fail"
   | exception Failure message ->
       check "chat zip wording"
         (message = "OpenAI Chat does not support media type application/zip"));
  (* Anthropic lowering *)
  let anthropic =
    Provider_anthropic.body
      (Provider_anthropic.default_request ~model:"m"
         [
           Provider_anthropic.User_content
             [ Ai_core.Content_part.Text "hi"; media "image/png" png_b64 ];
           Provider_anthropic.Tool_result_content
             {
               id = "t1";
               content =
                 Media_lowering.tool_content_parts
                   [
                     Message.ToolFile
                       {
                         uri = "data:application/pdf;base64,JVBERi0=";
                         mime = "application/pdf";
                         name = Some "doc.pdf";
                       };
                   ];
               is_error = false;
             };
         ])
    |> body_string
  in
  check "anthropic image base64"
    (contains anthropic "\"type\":\"image\""
     && contains anthropic "\"media_type\":\"image/png\"");
  check "anthropic document title"
    (contains anthropic "\"type\":\"document\""
     && contains anthropic "\"title\":\"doc.pdf\"");
  (* Responses lowering *)
  let responses =
    Provider_responses.body
      (Provider_responses.default_request ~provider:"openai" ~model:"m"
         [
           Provider_openai.User_content
             [ media "image/png" png_b64; media "application/pdf" "JVBERi0=" ];
         ])
    |> body_string
  in
  check "responses input_image"
    (contains responses "\"type\":\"input_image\""
     && contains responses "\"detail\":\"auto\"");
  check "responses input_file" (contains responses "\"type\":\"input_file\"");
  (* Gemini lowering: inline data; legacy 2.5 tool media pending *)
  let gemini =
    Provider_gemini.body
      (Provider_gemini.default_request ~provider:"google"
         ~model:"gemini-3-pro"
         [
           Provider_gemini.User_content [ media "image/png" png_b64 ];
           Provider_gemini.Tool_result_content
             {
               id = "c1";
               name = "shot";
               content =
                 Media_lowering.tool_content_parts
                   [
                     Message.ToolText { text = "done" };
                     Message.ToolFile
                       {
                         uri = "data:image/png;base64," ^ png_b64;
                         mime = "image/png";
                         name = None;
                       };
                   ];
             };
         ])
    |> body_string
  in
  check "gemini inlineData" (contains gemini "\"inlineData\"");
  check "gemini nested tool parts"
    (contains gemini "\"functionResponse\"" && contains gemini "\"parts\"");
  let gemini_legacy =
    Provider_gemini.body
      (Provider_gemini.default_request ~provider:"google"
         ~model:"gemini-2.5-pro"
         [
           Provider_gemini.Tool_result_content
             {
               id = "c1";
               name = "shot";
               content =
                 Media_lowering.tool_content_parts
                   [
                     Message.ToolFile
                       {
                         uri = "data:image/png;base64," ^ png_b64;
                         mime = "image/png";
                         name = None;
                       };
                   ];
             };
         ])
    |> body_string
  in
  check "gemini legacy pending"
    (contains gemini_legacy "Attached media from tool result:");
  (* Bedrock lowering: image block, document label, hoisted tool
     image for non-claude/nova *)
  let bedrock =
    Provider_bedrock.body
      {
        (Provider_bedrock.default_request ~model:"meta.llama" [])
        with
        messages =
          [
            Provider_bedrock.User_content
              [
                media "image/png" png_b64;
                Ai_core.Content_part.Media
                  {
                    asset =
                      Ai_core.Media.base64 "JVBERi0=" "application/pdf";
                    filename = Some "my report.pdf";
                    native = None;
                  };
              ];
            Provider_bedrock.Tool_result_content
              {
                id = "t1";
                content =
                  Media_lowering.tool_content_parts
                    [
                      Message.ToolFile
                        {
                          uri = "data:image/png;base64," ^ png_b64;
                          mime = "image/png";
                          name = None;
                        };
                    ];
                is_error = false;
              };
          ];
      }
    |> body_string
  in
  check "bedrock image format"
    (contains bedrock "\"image\"" && contains bedrock "\"format\":\"png\"");
  check "bedrock document label"
    (contains bedrock "has document label"
     && contains bedrock "\"name\":\"my report\"");
  check "bedrock hoist placeholder"
    (contains bedrock "See attached image.");
  (* unsupportedParts: modality gate *)
  let history =
    [
      user_with [ file_json ~name:"pic.png" ~mime:"image/png" png_b64 ];
    ]
  in
  let out =
    Media_lowering.unsupported_history ~capabilities_input:[ "text" ]
      ~provider:(Some "openai") ~api:(Some "chat-completions") history
  in
  (match out with
   | [ Message.User { text; files = None; _ } ] ->
       check "unsupported image text"
         (contains text
            "ERROR: Cannot read \"pic.png\" (this model does not support \
             image input). Inform the user.")
   | _ -> failwith "unsupported history shape");
  (* audio needs an audio-capable api even when the model lists it *)
  let audio_history =
    [ user_with [ file_json ~name:"a.mp3" ~mime:"audio/mpeg" "AAAA" ] ]
  in
  let out =
    Media_lowering.unsupported_history
      ~capabilities_input:[ "text"; "audio" ] ~provider:(Some "openai")
      ~api:(Some "chat-completions") audio_history
  in
  (match out with
   | [ Message.User { text; _ } ] ->
       check "audio api gate" (contains text "does not support audio input")
   | _ -> failwith "audio history shape");
  let out =
    Media_lowering.unsupported_history
      ~capabilities_input:[ "text"; "audio" ] ~provider:(Some "google")
      ~api:(Some "generate-content") audio_history
  in
  (match out with
   | [ Message.User { files = Some [ _ ]; _ } ] -> ()
   | _ -> failwith "audio kept shape");
  (* invalid base64 image + mime repair from magic bytes *)
  let out =
    Media_lowering.unsupported_history
      ~capabilities_input:[ "text"; "image" ] ~provider:(Some "openai")
      ~api:(Some "chat-completions")
      [ user_with [ file_json ~name:"bad.png" ~mime:"image/png" "!!!" ] ]
  in
  (match out with
   | [ Message.User { text; _ } ] ->
       check "invalid base64"
         (contains text "the image data is empty or not valid base64")
   | _ -> failwith "invalid base64 shape");
  let out =
    Media_lowering.unsupported_history
      ~capabilities_input:[ "text"; "image" ] ~provider:(Some "openai")
      ~api:(Some "chat-completions")
      [ user_with [ file_json ~name:"pic.jpg" ~mime:"image/jpeg" png_b64 ] ]
  in
  (match out with
   | [
       Message.User
         {
           files =
             Some
               [
                 Message.Object fields;
               ];
           _;
         };
     ] ->
       check "mime repaired"
         (List.assoc_opt "mime" fields = Some (Message.String "image/png"))
   | _ -> failwith "mime repair shape");
  (* xai image mime restriction *)
  let out =
    Media_lowering.unsupported_history
      ~capabilities_input:[ "text"; "image" ] ~provider:(Some "xai")
      ~api:(Some "responses")
      [
        user_with
          [
            file_json ~name:"a.gif" ~mime:"image/gif"
              (Ai_core.Media.base64_encode "GIF89a");
          ];
      ]
  in
  (match out with
   | [ Message.User { text; _ } ] ->
       check "xai gif" (contains text "does not support image/gif input")
   | _ -> failwith "xai shape");
  (* pdf password: unencrypted and non-standard filter *)
  check "plain pdf" (not (Media_lowering.Pdf.needs_password "%PDF-1.7\n%%EOF"));
  check "nonstandard filter"
    (Media_lowering.Pdf.needs_password
       "%PDF-1.7\ntrailer << /Encrypt << /Filter /PubSec /R 4 >> >>\n%%EOF");
  print_endline "test_media_lowering: ok"
