(* Ported from opencode packages/ai/test (read as text only):
   embedding.test.ts (all 16 cases) and the pure deep-merge case of
   compile.test.ts. The Effect/HTTP harness becomes Embedding.generate's
   injected send function, which asserts URL/headers/body exactly like
   the original handler and returns its canned JSON. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)
let j s = Json.parse_exn s

let contains haystack needle =
  let len = String.length needle in
  let rec go i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || go (i + 1))
  in
  go 0

let expect_ok name = function
  | Ok response -> response
  | Error e -> failwith ("FAIL: " ^ name ^ " errored: " ^ e.Embedding.message)

let expect_error name = function
  | Ok _ -> failwith ("FAIL: " ^ name ^ " unexpectedly succeeded")
  | Error e -> e

let offline _ _ _ = failwith "an invalid embedding request reached the network"

let header name headers = List.assoc_opt name headers

(* ---------- embedding.test.ts ---------- *)

let openai =
  Embedding.openai_model ~api_key:"openai-key" "text-embedding-3-small"

let () =
  (* sends text values to OpenAI and returns vectors in value order *)
  let response =
    expect_ok "openai order"
      (Embedding.generate
         ~send:(fun url headers body ->
           check "openai url" (url = "https://api.openai.com/v1/embeddings");
           check "openai auth"
             (header "authorization" headers = Some "Bearer openai-key");
           check "openai body"
             (Json.equal body
                (j
                   {|{"encoding_format":"float","user":"user-1","model":"text-embedding-3-small","input":["first","second"],"dimensions":2}|}));
           Ok
             (j
                {|{"object":"list","model":"text-embedding-3-small","data":[{"object":"embedding","index":1,"embedding":[0.3,0.4]},{"object":"embedding","index":0,"embedding":[0.1,0.2]}],"usage":{"prompt_tokens":4,"total_tokens":4}}|}))
         (Embedding.request ~model:openai
            ~values:[ Embedding.text "first"; Embedding.text "second" ]
            ~dimensions:2 ~input_type:"query"
            ~native:(j {|{"user":"user-1"}|}) ()))
  in
  check "openai embeddings"
    (response.Embedding.embeddings = [ [ 0.1; 0.2 ]; [ 0.3; 0.4 ] ]);
  check "openai usage"
    (response.Embedding.usage
    = Some { Embedding.input_tokens = Some 4.; total_tokens = Some 4. });
  check "openai native"
    (match response.Embedding.native with
     | Some native ->
         Json.equal native
           (j
              {|{"openai":{"model":"text-embedding-3-small","usage":{"prompt_tokens":4,"total_tokens":4}}}|})
     | None -> false)

let () =
  (* sends host fields through a custom OpenAI-compatible endpoint and
     decodes base64 vectors *)
  let model =
    Embedding.openai_model ~provider:"nvidia" ~api_key:"nvidia-key"
      ~base_url:"https://integrate.api.nvidia.test/v1/"
      ~body_defaults:(j {|{"truncate":"END"}|})
      "nvidia/nemotron-3.5-embed-1b"
  in
  let response =
    expect_ok "nvidia base64"
      (Embedding.generate
         ~send:(fun url headers body ->
           check "nvidia url"
             (url = "https://integrate.api.nvidia.test/v1/embeddings");
           check "nvidia auth"
             (header "authorization" headers = Some "Bearer nvidia-key");
           check "nvidia body"
             (Json.equal body
                (j
                   {|{"encoding_format":"base64","input_type":"passage","truncate":"END","model":"nvidia/nemotron-3.5-embed-1b","input":["a document"]}|}));
           (* Float32Array [1, -2] little-endian, base64 *)
           Ok (j {|{"data":[{"embedding":"AACAPwAAAMA="}]}|}))
         (Embedding.request ~model
            ~values:[ Embedding.text "a document" ]
            ~native:(j {|{"input_type":"passage","encoding_format":"base64"}|})
            ()))
  in
  check "nvidia embeddings" (response.Embedding.embeddings = [ [ 1.; -2. ] ]);
  check "nvidia usage" (response.Embedding.usage = None);
  check "nvidia native"
    (match response.Embedding.native with
     | Some native -> Json.equal native (j {|{"nvidia":{}}|})
     | None -> false)

let () =
  (* fails with InvalidOutput when a base64 embedding byte length is
     not a multiple of 4 *)
  let model = Embedding.openai_model ~api_key:"k" "text-embedding-3-small" in
  let error =
    expect_error "base64 length"
      (Embedding.generate
         ~send:(fun _ _ _ ->
           Ok (j {|{"data":[{"index":0,"embedding":"AAAA"}]}|}))
         (Embedding.request ~model ~values:[ Embedding.text "hi" ]
            ~native:(j {|{"encoding_format":"base64"}|}) ()))
  in
  check "base64 length tag" (error.Embedding.tag = "InvalidOutput");
  check "base64 length message" (contains error.Embedding.message "multiple of 4")

let () =
  (* rejects media values before sending them to OpenAI *)
  let error =
    expect_error "openai media"
      (Embedding.generate ~send:offline
         (Embedding.request ~model:openai
            ~values:
              [
                Embedding.text "caption";
                Embedding.media_bytes ~media_type:"image/png" "\001\002\003";
              ]
            ()))
  in
  check "openai media tag" (error.Embedding.tag = "Unsupported");
  check "openai media message"
    (contains error.Embedding.message "embeds text only")

let () =
  (* rejects an empty value list *)
  let error =
    expect_error "empty values"
      (Embedding.generate ~send:offline
         (Embedding.request ~model:openai ~values:[] ()))
  in
  check "empty tag" (error.Embedding.tag = "InvalidRequest");
  check "empty message"
    (contains error.Embedding.message "Embedding values must not be empty")

let () =
  (* fails when the host returns a different number of vectors *)
  let error =
    expect_error "count mismatch"
      (Embedding.generate
         ~send:(fun _ _ _ ->
           Ok (j {|{"data":[{"index":0,"embedding":[0.1]}]}|}))
         (Embedding.request ~model:openai
            ~values:[ Embedding.text "one"; Embedding.text "two" ] ()))
  in
  check "count tag" (error.Embedding.tag = "InvalidOutput");
  check "count message"
    (contains error.Embedding.message "Expected 2 embeddings, got 1")

let () =
  (* batches Google values as one content each and maps inputType to
     taskType *)
  let model =
    Embedding.google_model ~api_key:"google-key" "gemini-embedding-2"
  in
  let response =
    expect_ok "google batch"
      (Embedding.generate
         ~send:(fun url headers body ->
           check "google url"
             (url
             = "https://generativelanguage.googleapis.com/v1beta/models/gemini-embedding-2:batchEmbedContents");
           check "google auth"
             (header "x-goog-api-key" headers = Some "google-key");
           check "google body"
             (Json.equal body
                (j
                   {|{"requests":[{"model":"models/gemini-embedding-2","content":{"parts":[{"text":"a caption"}]},"taskType":"RETRIEVAL_DOCUMENT","outputDimensionality":256,"title":"Restroom"},{"model":"models/gemini-embedding-2","content":{"parts":[{"inlineData":{"mimeType":"image/png","data":"iVBORw0KGgo="}}]},"taskType":"RETRIEVAL_DOCUMENT","outputDimensionality":256,"title":"Restroom"}]}|}));
           Ok
             (j
                {|{"embeddings":[{"values":[0.1,0.2]},{"values":[0.3,0.4]}],"usageMetadata":{"promptTokenCount":260}}|}))
         (Embedding.request ~model
            ~values:
              [
                Embedding.text "a caption";
                Embedding.media_base64 ~media_type:"image/png" "iVBORw0KGgo=";
              ]
            ~dimensions:256 ~input_type:"document"
            ~native:(j {|{"title":"Restroom"}|}) ()))
  in
  check "google embeddings"
    (response.Embedding.embeddings = [ [ 0.1; 0.2 ]; [ 0.3; 0.4 ] ]);
  check "google usage"
    (response.Embedding.usage
    = Some { Embedding.input_tokens = Some 260.; total_tokens = None });
  check "google native"
    (match response.Embedding.native with
     | Some native ->
         Json.equal native
           (j {|{"google":{"usageMetadata":{"promptTokenCount":260}}}|})
     | None -> false)

let () =
  (* lets a Google taskType option replace the inputType mapping and
     sends settings *)
  let model =
    Embedding.google_model ~api_key:"google-key"
      ~headers:[ ("x-test", "yes") ]
      ~body_defaults:(j {|{"extra":true}|})
      "gemini-embedding-001"
  in
  let response =
    expect_ok "google taskType"
      (Embedding.generate
         ~send:(fun _ headers body ->
           check "google settings header"
             (header "x-test" headers = Some "yes");
           check "google settings body"
             (Json.equal body
                (j
                   {|{"requests":[{"model":"models/gemini-embedding-001","content":{"parts":[{"text":"query"}]},"taskType":"CODE_RETRIEVAL_QUERY"}],"extra":true}|}));
           Ok (j {|{"embeddings":[{"values":[1]}]}|}))
         (Embedding.request ~model ~values:[ Embedding.text "query" ]
            ~input_type:"query"
            ~native:(j {|{"taskType":"CODE_RETRIEVAL_QUERY"}|}) ()))
  in
  check "google taskType usage" (response.Embedding.usage = None);
  check "google taskType native"
    (match response.Embedding.native with
     | Some native -> Json.equal native (j {|{"google":{}}|})
     | None -> false)

let () =
  (* splits more than 100 Google values across batches and joins them
     in order *)
  let model =
    Embedding.google_model ~api_key:"google-key" "gemini-embedding-2"
  in
  let sizes = ref [] in
  let values = List.init 105 (fun i -> Embedding.text (string_of_int i)) in
  let response =
    expect_ok "google split"
      (Embedding.generate
         ~send:(fun _ _ body ->
           let requests =
             match Json.find "requests" body with
             | Some (Json.Array items) -> items
             | _ -> []
           in
           sizes := List.length requests :: !sizes;
           let embeddings =
             List.map
               (fun request ->
                 let text =
                   match Json.find "content" request with
                   | Some content -> (
                       match Json.find "parts" content with
                       | Some (Json.Array (part :: _)) -> (
                           match Json.find "text" part with
                           | Some (Json.String s) -> s
                           | _ -> "0")
                       | _ -> "0")
                   | None -> "0"
                 in
                 Printf.sprintf {|{"values":[%s]}|} text)
               requests
           in
           Ok
             (j
                (Printf.sprintf
                   {|{"embeddings":[%s],"usageMetadata":{"promptTokenCount":%d}}|}
                   (String.concat "," embeddings)
                   (List.length requests))))
         (Embedding.request ~model ~values ()))
  in
  check "google split sizes" (List.sort compare !sizes = [ 5; 100 ]);
  check "google split embeddings"
    (response.Embedding.embeddings
    = List.init 105 (fun i -> [ float_of_int i ]));
  check "google split usage"
    (response.Embedding.usage
    = Some { Embedding.input_tokens = Some 105.; total_tokens = None });
  check "google split native"
    (match response.Embedding.native with
     | Some native ->
         Json.equal native
           (j
              {|{"google":{"responses":[{"usageMetadata":{"promptTokenCount":100}},{"usageMetadata":{"promptTokenCount":5}}]}}|})
     | None -> false)

let vertex_model name result =
  match result with
  | Ok model -> model
  | Error e -> failwith ("FAIL: " ^ name ^ " model: " ^ e.Embedding.message)

let () =
  (* sends one Vertex embedContent request per value with
     embedContentConfig *)
  let model =
    vertex_model "vertex embedContent"
      (Embedding.vertex_model ~access_token:"vertex-token" ~project:"proj"
         ~location:"us" "gemini-embedding-2")
  in
  let bodies = ref [] in
  let response =
    expect_ok "vertex embedContent"
      (Embedding.generate
         ~send:(fun url headers body ->
           check "vertex url"
             (url
             = "https://aiplatform.us.rep.googleapis.com/v1beta1/projects/proj/locations/us/publishers/google/models/gemini-embedding-2:embedContent");
           check "vertex auth"
             (header "authorization" headers = Some "Bearer vertex-token");
           bodies := body :: !bodies;
           let is_text =
             match Json.find "content" body with
             | Some content -> (
                 match Json.find "parts" content with
                 | Some (Json.Array (part :: _)) ->
                     Json.find "text" part <> None
                 | _ -> false)
             | None -> false
           in
           Ok
             (j
                (Printf.sprintf
                   {|{"embedding":{"values":[%d]},"usageMetadata":{"promptTokenCount":3},"truncated":false}|}
                   (if is_text then 1 else 2))))
         (Embedding.request ~model
            ~values:
              [
                Embedding.text "first";
                Embedding.media_base64 ~media_type:"application/pdf" "JVBERi0=";
              ]
            ~dimensions:128 ~native:(j {|{"documentOcr":true}|}) ()))
  in
  check "vertex text body"
    (List.exists
       (fun body ->
         Json.equal body
           (j
              {|{"content":{"parts":[{"text":"first"}]},"embedContentConfig":{"outputDimensionality":128,"documentOcr":true}}|}))
       !bodies);
  check "vertex media body"
    (List.exists
       (fun body ->
         Json.equal body
           (j
              {|{"content":{"parts":[{"inlineData":{"mimeType":"application/pdf","data":"JVBERi0="}}]},"embedContentConfig":{"outputDimensionality":128,"documentOcr":true}}|}))
       !bodies);
  check "vertex embeddings" (response.Embedding.embeddings = [ [ 1. ]; [ 2. ] ]);
  check "vertex usage"
    (response.Embedding.usage
    = Some { Embedding.input_tokens = Some 6.; total_tokens = None });
  check "vertex native"
    (match response.Embedding.native with
     | Some native ->
         Json.equal native
           (j
              {|{"vertex":{"responses":[{"usageMetadata":{"promptTokenCount":3},"truncated":false},{"usageMetadata":{"promptTokenCount":3},"truncated":false}]}}|})
     | None -> false)

let () =
  (* rejects Vertex Express Mode keys for embedContent *)
  match Embedding.vertex_model ~api_key:"vertex-key" "gemini-embedding-2" with
  | Ok _ -> check "express embedContent rejected" false
  | Error e ->
      check "express embedContent message"
        (contains e.Embedding.message "does not support Express Mode API keys")

let () =
  (* sends Vertex text embedding models through :predict with instances
     and parameters *)
  let model =
    vertex_model "vertex predict"
      (Embedding.vertex_model ~api_key:"vertex-key" "text-embedding-005")
  in
  let response =
    expect_ok "vertex predict"
      (Embedding.generate
         ~send:(fun url headers body ->
           check "predict url"
             (url
             = "https://aiplatform.googleapis.com/v1/publishers/google/models/text-embedding-005:predict");
           check "predict auth"
             (header "x-goog-api-key" headers = Some "vertex-key");
           check "predict body"
             (Json.equal body
                (j
                   {|{"instances":[{"content":"first","task_type":"RETRIEVAL_QUERY","title":"Docs"},{"content":"second","task_type":"RETRIEVAL_QUERY","title":"Docs"}],"parameters":{"outputDimensionality":256,"autoTruncate":false}}|}));
           Ok
             (j
                {|{"predictions":[{"embeddings":{"values":[0.1],"statistics":{"token_count":2,"truncated":false}}},{"embeddings":{"values":[0.2],"statistics":{"token_count":3,"truncated":false}}}],"metadata":{"billableCharacterCount":11}}|}))
         (Embedding.request ~model
            ~values:[ Embedding.text "first"; Embedding.text "second" ]
            ~dimensions:256 ~input_type:"query"
            ~native:(j {|{"title":"Docs","autoTruncate":false}|}) ()))
  in
  check "predict embeddings"
    (response.Embedding.embeddings = [ [ 0.1 ]; [ 0.2 ] ]);
  check "predict usage"
    (response.Embedding.usage
    = Some { Embedding.input_tokens = Some 5.; total_tokens = None });
  check "predict native"
    (match response.Embedding.native with
     | Some native ->
         Json.equal native
           (j
              {|{"vertex":{"statistics":[{"token_count":2,"truncated":false},{"token_count":3,"truncated":false}],"metadata":{"billableCharacterCount":11}}}|})
     | None -> false)

let () =
  (* sends gemini-embedding-001 on Vertex one text per :predict request *)
  let model =
    vertex_model "vertex 001"
      (Embedding.vertex_model ~api_key:"vertex-key" "gemini-embedding-001")
  in
  let sent = ref [] in
  let response =
    expect_ok "vertex 001"
      (Embedding.generate
         ~send:(fun _ _ body ->
           let instances =
             match Json.find "instances" body with
             | Some (Json.Array items) -> items
             | _ -> []
           in
           check "001 one instance" (List.length instances = 1);
           let instance = List.hd instances in
           check "001 task_type"
             (Json.find "task_type" instance
             = Some (Json.String "CLUSTERING"));
           check "001 no parameters" (Json.find "parameters" body = None);
           let content =
             match Json.find "content" instance with
             | Some (Json.String s) -> s
             | _ -> "0"
           in
           sent := content :: !sent;
           Ok
             (j
                (Printf.sprintf
                   {|{"predictions":[{"embeddings":{"values":[%s]}}]}|}
                   content)))
         (Embedding.request ~model
            ~values:
              [ Embedding.text "0"; Embedding.text "1"; Embedding.text "2" ]
            ~native:(j {|{"taskType":"CLUSTERING"}|}) ()))
  in
  check "001 sent" (List.sort compare !sent = [ "0"; "1"; "2" ]);
  check "001 embeddings"
    (response.Embedding.embeddings = [ [ 0. ]; [ 1. ]; [ 2. ] ]);
  check "001 usage" (response.Embedding.usage = None)

let () =
  (* splits more than 250 Vertex :predict values *)
  let model =
    vertex_model "vertex split"
      (Embedding.vertex_model ~api_key:"vertex-key"
         "text-multilingual-embedding-002")
  in
  let sizes = ref [] in
  let values = List.init 251 (fun i -> Embedding.text (string_of_int i)) in
  let response =
    expect_ok "vertex split"
      (Embedding.generate
         ~send:(fun _ _ body ->
           let instances =
             match Json.find "instances" body with
             | Some (Json.Array items) -> items
             | _ -> []
           in
           sizes := List.length instances :: !sizes;
           let predictions =
             List.map
               (fun instance ->
                 let content =
                   match Json.find "content" instance with
                   | Some (Json.String s) -> s
                   | _ -> "0"
                 in
                 Printf.sprintf {|{"embeddings":{"values":[%s]}}|} content)
               instances
           in
           Ok
             (j
                (Printf.sprintf {|{"predictions":[%s]}|}
                   (String.concat "," predictions))))
         (Embedding.request ~model ~values ()))
  in
  check "vertex split sizes" (List.sort compare !sizes = [ 1; 250 ]);
  check "vertex split embeddings"
    (response.Embedding.embeddings
    = List.init 251 (fun i -> [ float_of_int i ]))

let () =
  (* rejects media values before sending them to Vertex :predict *)
  let model =
    vertex_model "vertex media"
      (Embedding.vertex_model ~api_key:"vertex-key" "text-embedding-005")
  in
  let error =
    expect_error "vertex media"
      (Embedding.generate ~send:offline
         (Embedding.request ~model
            ~values:
              [ Embedding.media_bytes ~media_type:"image/png" "\001\002\003" ]
            ()))
  in
  check "vertex media tag" (error.Embedding.tag = "Unsupported");
  check "vertex media message"
    (contains error.Embedding.message "embeds text only")

let () =
  (* sends tuned Vertex embedding endpoints through :predict *)
  let model =
    vertex_model "vertex tuned"
      (Embedding.vertex_model ~access_token:"vertex-token" ~project:"proj"
         ~location:"us-central1" "endpoints/123")
  in
  let _response =
    expect_ok "vertex tuned"
      (Embedding.generate
         ~send:(fun url _ _ ->
           check "tuned url"
             (url
             = "https://us-central1-aiplatform.googleapis.com/v1beta1/projects/proj/locations/us-central1/endpoints/123:predict");
           Ok (j {|{"predictions":[{"embeddings":{"values":[1]}}]}|}))
         (Embedding.request ~model ~values:[ Embedding.text "text" ] ()))
  in
  ()

(* ---------- compile.test.ts (pure case) ---------- *)

let () =
  (* deep-merges provider option records and replaces arrays,
     primitives, and null *)
  let merged =
    Embedding.merge_native_options
      [
        Some
          (j
             {|{"include":["route"],"metadata":{"route":true,"shared":"route"},"nullable":"route","primitive":"route"}|});
        Some
          (j
             {|{"include":["model"],"metadata":{"model":true,"shared":"model"},"nullable":null,"primitive":"model"}|});
        Some (j {|{"metadata":{"request":true},"primitive":false}|});
      ]
  in
  check "compile deep merge"
    (match merged with
     | Some value ->
         Json.equal value
           (j
              {|{"include":["model"],"metadata":{"route":true,"model":true,"request":true,"shared":"model"},"nullable":null,"primitive":false}|})
     | None -> false)

let () = print_endline "test_ut_ai6 ok"
