(* Provider_media differential oracle: mirrors
   provider_media_harness.sla case for case. *)

open Provider_media

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let case id = print_endline ("case " ^ id)
let line s = print_endline s
let opt_str = function Some s -> "+" ^ esc s | None -> "-"
let bool_s b = if b then "true" else "false"

let bits f =
  let b = Int64.bits_of_float f in
  Printf.sprintf "%Ld.%Ld" (Int64.shift_right_logical b 32)
    (Int64.logand b 0xffffffffL)

let optf = function Some f -> "+" ^ bits f | None -> "-"
let json v = Json.to_string v
let opt_json = function Some v -> "+" ^ json v | None -> "-"
let j s = Json.parse_exn s
let error_line (e : error) = "error op=" ^ esc e.operation ^ " msg=" ^ esc e.message

let json_result = function
  | Ok v -> "ok " ^ json v
  | Error e -> error_line e

let size_result = function
  | Error e -> error_line e
  | Ok None -> "ok -"
  | Ok (Some s) -> "ok " ^ size_string s

let route_line (r : route) =
  Printf.sprintf
    "route id=%s name=%s provider=%s kind=%s base=%s path=%s edit=%s \
     queued=%s streaming=%s"
    (esc r.id) (esc r.name) (esc r.provider) (kind_name r.kind)
    (opt_str r.base_url) (esc r.path) (opt_str r.edit_path) (bool_s r.queued)
    (bool_s r.streaming)

let media_item (kind, value, mime) =
  Printf.sprintf "image %s %s %s" (esc kind) (esc value) (opt_str mime)

let image_result = function
  | Error e -> line (error_line e)
  | Ok (r : image_result) ->
      line "ok";
      List.iter (fun m -> line (media_item m)) r.images;
      line ("revised " ^ opt_str r.revised_prompt);
      List.iter (fun w -> line ("warning " ^ esc w)) r.warnings;
      line (match r.native with Some v -> "native +" ^ json v | None -> "native -")

let interactions_result = function
  | Error e -> line (error_line e)
  | Ok (r : interactions_result) ->
      line "ok";
      List.iter (fun m -> line (media_item m)) r.images;
      line ("text " ^ opt_str r.text);
      line (match r.usage with Some v -> "usage +" ^ json v | None -> "usage -");
      line ("native " ^ json r.native)

let query_result = function
  | Error e -> line (error_line e)
  | Ok fields ->
      line "ok";
      List.iter
        (fun (key, values) ->
          line
            ("q " ^ esc key
            ^ String.concat "" (List.map (fun v -> " |" ^ esc v) values)))
        fields

let fields fs =
  List.iter (fun (k, v) -> line ("f " ^ esc k ^ " " ^ esc v)) fs

let embedding_result = function
  | Error e -> line (error_line e)
  | Ok (r : embedding_result) ->
      line "ok";
      List.iter
        (fun vec ->
          line ("vec" ^ String.concat "" (List.map (fun f -> " " ^ bits f) vec)))
        r.embeddings;
      line ("input " ^ optf r.input_tokens);
      line ("total " ^ optf r.total_tokens)

let answer_line = function
  | Predicate_answer a ->
      Printf.sprintf "answer %s predicate %s" (esc a.name) (bits a.probability)
  | Choice_answer a ->
      "answer " ^ esc a.name ^ " choice " ^ esc a.choice
      ^ String.concat ""
          (List.map (fun (v, p) -> " p:" ^ esc v ^ "=" ^ bits p) a.probabilities)
      ^ " conf=" ^ bits a.confidence
  | Score_answer a ->
      "answer " ^ esc a.name ^ " score " ^ bits a.score
      ^ String.concat ""
          (List.map
             (fun (v, l, p) -> Printf.sprintf " p:%d/%s=%s" v (esc l) (bits p))
             a.probabilities)
      ^ " conf=" ^ bits a.confidence
  | Refusal_answer a ->
      "answer " ^ esc a.name ^ " refusal " ^ opt_str a.message

let answers = function
  | Error e -> line (error_line e)
  | Ok ans ->
      line "ok";
      List.iter (fun a -> line (answer_line a)) ans

let route_get id = Option.get (find_route id)

let img model prompt = image_request ~model ~prompt ()

let case_routes () =
  case "routes-kinds";
  line (kind_name Image);
  line (kind_name Speech);
  line (kind_name Transcription);
  line (kind_name Embedding);
  line (kind_name Decision);
  case "routes-all";
  List.iter (fun r -> line (route_line r)) routes;
  case "routes-find";
  let find id =
    match find_route id with Some r -> route_line r | None -> "-"
  in
  line (find "openai-images");
  line (find "google-images");
  line (find "interactions-images");
  line (find "system-one");
  line (find "openai-embeddings");
  line (find "nope");
  line (find "");
  case "routes-of-kind";
  let of_kind k =
    let rs = routes_of_kind k in
    string_of_int (List.length rs)
    ^ String.concat ""
        (List.map (fun r -> " " ^ esc r.id ^ "/" ^ esc r.provider) rs)
  in
  line (of_kind Image);
  line (of_kind Speech);
  line (of_kind Transcription);
  line (of_kind Embedding);
  line (of_kind Decision)

let case_paths () =
  case "paths";
  line (esc (fill_path "/models/{model}:generateContent" ~model:"gemini-2.5" ~voice:""));
  line (esc (fill_path "/v1/text-to-speech/{voice}" ~model:"m" ~voice:"v1"));
  line (esc (fill_path "/{model}/{model}/{voice}" ~model:"a{voice}b" ~voice:"z"));
  line (esc (fill_path "/{voice}" ~model:"m" ~voice:"{model}"));
  line (esc (fill_path "" ~model:"m" ~voice:"v"));
  line (esc (fill_path "{mode}" ~model:"m" ~voice:"v"));
  let openai = route_get "openai-images" in
  line (esc (path_of openai ~model:"m" ~voice:"v" ~edit:false));
  line (esc (path_of openai ~model:"m" ~voice:"v" ~edit:true));
  let google = route_get "google-images" in
  line (esc (path_of google ~model:"g-1" ~voice:"v" ~edit:true));
  let cf = route_get "cloudflare-workers-ai-images" in
  line (esc (path_of cf ~model:"@cf/x" ~voice:"v" ~edit:false))

let emit_merge a b = line (json (merge a b))

let case_merge () =
  case "merge";
  emit_merge (j "{\"a\":1,\"b\":{\"x\":1,\"y\":2}}") (j "{\"b\":{\"y\":3,\"z\":4},\"c\":5}");
  emit_merge (j "{\"a\":{\"x\":1}}") (j "{\"a\":7}");
  emit_merge (j "{\"a\":7}") (j "{\"a\":{\"x\":1}}");
  emit_merge (j "[1,2]") (j "{\"a\":1}");
  emit_merge (j "{\"a\":1}") (j "[3]");
  emit_merge (j "{\"a\":1}") (j "null");
  emit_merge (j "{\"a\":{\"n\":{\"p\":1,\"q\":2}}}") (j "{\"a\":{\"n\":{\"q\":9}}}");
  emit_merge (j "{}") (j "{}");
  case "merge-dup";
  let base =
    Json.Object
      [
        ("a", Json.Number "1");
        ("b", Json.Number "2");
        ("a", Json.Object [ ("x", Json.Number "1") ]);
      ]
  in
  emit_merge base (j "{\"a\":{\"y\":5}}");
  emit_merge base (j "{\"a\":9}");
  let overlay =
    Json.Object [ ("a", Json.Number "1"); ("a", Json.Number "2") ]
  in
  emit_merge (j "{\"b\":0}") overlay

let shape ?aspect ?resolution () = { aspect; resolution }

let case_sizing_basics () =
  case "tier";
  List.iter
    (fun s -> line (optf (tier s)))
    [
      "1K"; "2k"; "0.5K"; "0.75K"; "1.5K"; "4K"; "10K"; "K"; "k"; "abc";
      "1KK"; " 1K"; "infK"; "-1K"; "1e1K"; "512"; "";
    ];
  case "aspect-ratio";
  List.iter
    (fun s -> line (bits (aspect_ratio (shape ~aspect:s ()))))
    [
      "16:9"; "1:1"; "0:9"; "9:0"; "a:b"; "1:2:3"; ":"; "-1:2"; "inf:1"; "nan:1";
      "1e2:1"; "3.5:2";
    ];
  case "target-pixels";
  line (bits (target_pixels (shape ())));
  line (bits (target_pixels (shape ~aspect:"16:9" ~resolution:"2K" ())));
  line (bits (target_pixels (shape ~resolution:"0.5K" ())));
  line (bits (target_pixels (shape ~resolution:"abc" ())));
  line (bits (target_pixels (shape ~resolution:"infK" ())))

let case_fit () =
  case "fit";
  let emit aspect resolution lim =
    line (size_string (fit (shape ?aspect ?resolution ()) lim))
  in
  let some s = Some s in
  let l16 = limits 16 in
  emit (some "1:1") None l16;
  emit (some "16:9") None l16;
  emit (some "16:9") (some "2K") l16;
  emit (some "9:16") (some "0.5K") l16;
  emit (some "3:2") (some "4K") l16;
  emit (some "21:9") (some "1K") l16;
  emit (some "nan:1") None l16;
  emit (some "-1:2") None l16;
  emit (some "100:1") None l16;
  emit (some "1:100") None l16;
  emit None (some "0.5K") l16;
  emit (some "4:3") (some "abc") l16;
  emit (some "16:9") (some "2K") (limits 8);
  let lmin = limits ~min_edge:512 ~max_edge:2048 16 in
  emit (some "16:9") (some "0.5K") lmin;
  emit (some "16:9") (some "4K") lmin;
  let lpix =
    limits ~min_pixels:655360 ~max_pixels:8294400 ~max_edge:3840
      ~max_ratio:3.0 16
  in
  emit (some "16:9") (some "1K") lpix;
  emit (some "10:1") (some "2K") lpix;
  emit (some "1:10") (some "0.5K") lpix;
  emit (some "3:1") (some "4K") lpix;
  let l32 = limits ~min_edge:1024 ~max_edge:2048 ~max_pixels:4194304 32 in
  emit (some "1:1") (some "1K") l32;
  emit (some "16:9") (some "2K") l32;
  emit (some "2:3") None l32

let case_nearest_describe () =
  case "nearest";
  let sizes =
    [
      { width = 1024; height = 1024 };
      { width = 1536; height = 1024 };
      { width = 1024; height = 1536 };
    ]
  in
  let emit aspect resolution szs =
    line
      (match nearest (shape ?aspect ?resolution ()) szs with
      | Some s -> size_string s
      | None -> "-")
  in
  let some s = Some s in
  emit (some "3:2") None sizes;
  emit (some "2:3") None sizes;
  emit (some "1:1") (some "2K") sizes;
  emit (some "16:9") None sizes;
  emit None None sizes;
  emit (some "1:1") None [];
  let tie = [ { width = 1000; height = 1000 }; { width = 2000; height = 2000 } ] in
  emit (some "1:1") (some "1K") tie;
  case "describe";
  List.iter
    (fun (w, h) -> line (esc (describe_size { width = w; height = h })))
    [
      (1024, 768); (100, 3); (3, 100); (0, 5); (5, 0); (2736, 1536); (32, 32);
      (33, 32); (12345, 678); (1000000, 3);
    ]

let case_exact () =
  case "exact";
  let route = route_get "zai-images" in
  let l16 = limits 16 in
  let ltight =
    limits ~min_edge:512 ~max_edge:2048 ~max_pixels:2097152 16
  in
  let emit aspect resolution lim =
    line (size_result (exact route (shape ?aspect ?resolution ()) lim))
  in
  let some s = Some s in
  emit None None l16;
  emit (some "1:1") None l16;
  emit (some "16:9") (some "2K") l16;
  emit (some "21:9") (some "4K") ltight;
  emit (some "21:9") None ltight;
  emit None (some "abc") l16;
  emit (some "16:9") (some "abc") l16;
  emit None (some "0.5K") ltight;
  emit (some "1:100") None ltight

let case_openai_images () =
  case "openai-images-basic";
  line (json_result (openai_images_body (img "gpt-image-1" "a cat")));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"a cat" ~aspect:"3:2"
             ~n:2 ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"dall-e-3" ~prompt:"x" ~aspect:"9:16" ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"dall-e-2" ~prompt:"x" ~resolution:"0.5K" ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-2" ~prompt:"x" ~aspect:"16:9"
             ~resolution:"2K" ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"chatgpt-image-latest" ~prompt:"x"
             ~aspect:"2:3" ())));
  line
    (json_result
       (openai_images_body ~provider:"openai-compatible"
          (image_request ~model:"acme/gpt-image-1" ~prompt:"x" ~aspect:"3:2"
             ())));
  line
    (json_result
       (openai_images_body ~provider:"azure"
          (image_request ~model:"some-model" ~prompt:"x" ~aspect:"4:3" ())))

let case_openai_images_refs () =
  case "openai-images-refs";
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:
               [ "file_abc"; "https://x/y.png"; "data:image/png;base64,AAAA" ]
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "file_abc" ] ~mask:"file_mask" ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~mask:"file_mask" ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "https://x/y.png" ]
             ~native:(j "{\"mask\":{\"data\":\"QUJD\",\"mime\":\"image/webp\"}}")
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "https://x/y.png" ]
             ~native:(j "{\"mask\":{\"uri\":\"file_m2\"}}") ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "https://x/y.png" ]
             ~native:(j "{\"mask\":\"https://m/1.png\"}") ())));
  case "openai-images-hosts";
  line
    (json_result
       (openai_images_body ~base_url:"https://chatgpt.com/backend"
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "file_abc" ] ())));
  line
    (json_result
       (openai_images_body ~provider:"deepinfra"
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "file_abc"; "file_def" ] ())));
  line
    (json_result
       (openai_images_body ~provider:"deepinfra"
          (image_request ~model:"gpt-image-1" ~prompt:"edit"
             ~images:[ "file_abc" ] ())))

let case_openai_images_sizing () =
  case "openai-images-openrouter";
  line
    (json_result
       (openai_images_body ~provider:"openrouter"
          (image_request ~model:"google/gemini-image" ~prompt:"x"
             ~aspect:"16:9" ~resolution:"0.5K" ~images:[ "https://x/y.png" ]
             ())));
  line
    (json_result
       (openai_images_body ~provider:"openrouter"
          (image_request ~model:"m" ~prompt:"x" ~resolution:"0.75K" ())));
  line
    (json_result
       (openai_images_body ~provider:"openrouter"
          (image_request ~model:"m" ~prompt:"x" ~resolution:"3K" ())));
  line
    (json_result
       (openai_images_body ~provider:"openrouter"
          (image_request ~model:"m" ~prompt:"x" ~resolution:"1.5k" ())));
  line
    (json_result
       (openai_images_body ~provider:"openrouter"
          (image_request ~model:"m" ~prompt:"x" ~images:[ "https://x/y.png" ]
             ~mask:"file_m" ())));
  case "openai-images-vercel";
  line
    (json_result
       (openai_images_body ~provider:"vercel-ai-gateway"
          (image_request ~model:"spacexai/grok-2-image" ~prompt:"x"
             ~aspect:"16:9" ~resolution:"2K" ())));
  line
    (json_result
       (openai_images_body ~provider:"vercel-ai-gateway"
          (image_request ~model:"xai/grok" ~prompt:"x" ~resolution:"1K" ())));
  line
    (json_result
       (openai_images_body ~provider:"vercel-ai-gateway"
          (image_request ~model:"openai/gpt-image-1" ~prompt:"x"
             ~aspect:"3:2" ())));
  line
    (json_result
       (openai_images_body ~provider:"vercel-ai-gateway"
          (image_request ~model:"xai/grok" ~prompt:"x" ())))

let case_openai_images_native () =
  case "openai-images-native";
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:
               (j
                  "{\"outputFormat\":\"webp\",\"outputCompression\":80,\"quality\":\"high\"}")
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"outputFormat\":\"webp\",\"output_format\":\"png\"}")
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"partialImages\":2,\"background\":\"transparent\"}")
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x" ~aspect:"1:1"
             ~native:(j "{\"size\":\"1024x1024\"}") ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"size\":\"512x512\"}") ())));
  case "openai-images-response-format";
  line
    (json_result
       (openai_images_body ~provider:"openai-compatible"
          ~default_response_format:"b64_json" (img "gpt-image-1" "x")));
  line
    (json_result
       (openai_images_body ~provider:"openai-compatible"
          ~default_response_format:"b64_json"
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"response_format\":null}") ())));
  line
    (json_result
       (openai_images_body ~provider:"openai-compatible"
          ~default_response_format:"b64_json"
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"response_format\":\"url\"}") ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x" ~native:(j "[1,2]")
             ())));
  line
    (json_result
       (openai_images_body
          (image_request ~model:"gpt-image-1" ~prompt:"x"
             ~native:(j "{\"style\":{\"nested\":1},\"model\":\"override\"}") ())))

let case_xai_zai () =
  case "xai-images";
  line (json (xai_images_body (img "grok-2-image" "x")));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~images:[ "https://x/y.png" ] ~aspect:"16:9" ~resolution:"2K"
             ())));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~images:[ "file_a"; "https://x/y.png" ] ~n:3 ())));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~native:(j "{\"responseFormat\":\"url\"}") ())));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~native:
               (j "{\"responseFormat\":\"url\",\"response_format\":\"b64_json\"}")
             ())));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~native:(j "[\"x\"]") ())));
  line
    (json
       (xai_images_body
          (image_request ~model:"grok-2-image" ~prompt:"x"
             ~resolution:"abc" ())));
  case "zai-images";
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x" ~aspect:"16:9" ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"cogview-4" ~prompt:"x" ~aspect:"1:1"
             ~resolution:"2K" ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x"
             ~images:[ "https://x/y.png" ] ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x" ~n:0 ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x" ~n:2 ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x" ~aspect:"21:9"
             ~resolution:"4K" ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x"
             ~native:(j "{\"userID\":\"u1\",\"quality\":\"hd\"}") ())));
  line
    (json_result
       (zai_images_body
          (image_request ~model:"glm-image" ~prompt:"x"
             ~native:(j "{\"userID\":\"u1\",\"user_id\":\"u2\"}") ())))

let case_google_images () =
  case "google-images";
  line (json_result (google_images_body (img "gemini-2.5-flash-image" "a cat")));
  line
    (json_result
       (google_images_body
          (image_request ~model:"gemini-2.5-flash-image" ~prompt:"edit"
             ~images:
               [ "data:image/jpeg;base64,/9j/AAAA"; "data:;base64,AAAA" ]
             ~aspect:"16:9" ~resolution:"0.5K" ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~images:[ "data:image/png;base64" ] ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~images:[ "https://x/y.png" ] ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x" ~images:[ "file_abc" ] ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x" ~n:2 ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x" ~n:0 ())));
  case "google-images-native";
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~native:
               (j
                  "{\"thinkingLevel\":\"high\",\"includeThoughts\":true,\"temperature\":0.7}")
             ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x" ~resolution:"2k"
             ~native:
               (j
                  "{\"imageConfig\":{\"imageSize\":\"4K\"},\"responseModalities\":[\"TEXT\"]}")
             ())));
  line
    (json_result
       (google_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~images:[ "data:image/webp;charset=x;base64,AAAA" ] ())))

let case_minimax () =
  case "minimax-images";
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~aspect:"16:9" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~resolution:"1K" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~aspect:"21:9" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-02" ~prompt:"x" ~aspect:"21:9" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~aspect:"16:9"
             ~resolution:"2K" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-02" ~prompt:"x" ~aspect:"16:9"
             ~resolution:"2K" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x"
             ~images:[ "https://x/1.png"; "https://x/2.png" ] ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x"
             ~images:[ "https://x/1.png" ] ~n:2 ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~aspect:"1:1"
             ~native:(j "{\"width\":1024}") ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x"
             ~native:(j "{\"responseFormat\":\"url\",\"promptOptimizer\":true}")
             ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-01" ~prompt:"x" ~aspect:"5:4" ())));
  line
    (json_result
       (minimax_images_body
          (image_request ~model:"image-02" ~prompt:"x" ~aspect:"5:4" ())))

let case_meta_alibaba_cloudflare () =
  case "meta-images";
  line
    (json_result
       (meta_images_body
          (image_request ~model:"meta-image-1" ~prompt:"x" ~aspect:"16:9"
             ~images:[ "https://x/y.png" ] ())));
  line
    (json_result
       (meta_images_body
          (image_request ~model:"m" ~prompt:"x" ~aspect:"1:1"
             ~native:(j "{\"size\":\"1024x1024\"}") ())));
  line
    (json_result
       (meta_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~native:
               (j
                  "{\"outputFormat\":\"png\",\"reasoningStrength\":\"low\",\"toolEnablement\":[\"a\"]}")
             ())));
  case "alibaba-images";
  line
    (json_result
       (alibaba_images_body
          (image_request ~model:"qwen-image" ~prompt:"x" ~aspect:"16:9" ~n:2
             ~images:[ "https://x/y.png" ] ())));
  line (json_result (alibaba_images_body (img "qwen-image" "x")));
  line
    (json_result
       (alibaba_images_body
          (image_request ~model:"qwen-image" ~prompt:"x"
             ~native:
               (j
                  "{\"negativePrompt\":\"blurry\",\"promptExtend\":false,\"seed\":7}")
             ())));
  line
    (json_result
       (alibaba_images_body
          (image_request ~model:"qwen-image" ~prompt:"x" ~aspect:"21:9"
             ~resolution:"4K" ())));
  line
    (json_result
       (alibaba_images_body
          (image_request ~model:"qwen-image" ~prompt:"x"
             ~native:(j "{\"n\":5}") ())));
  case "cloudflare-images";
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-1-schnell"
             ~prompt:"x" ~aspect:"16:9" ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-1-schnell"
             ~prompt:"x" ~images:[ "data:image/png;base64,AAAA" ] ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-1-schnell"
             ~prompt:"x" ~images:[ "https://x/y.png" ] ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-1-schnell"
             ~prompt:"x"
             ~images:
               [ "data:image/png;base64,AAAA"; "data:image/png;base64,BBBB" ]
             ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-2-dev" ~prompt:"x"
             ~images:
               [ "data:image/png;base64,AAAA"; "data:image/png;base64,BBBB" ]
             ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"@cf/black-forest-labs/flux-2-dev" ~prompt:"x"
             ~images:[ "file_abc" ] ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"m" ~prompt:"x" ~n:2 ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"m" ~prompt:"x" ~aspect:"16:9"
             ~resolution:"4K" ())));
  line
    (json_result
       (cloudflare_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~native:(j "{\"steps\":4}") ())))

let case_interactions_body () =
  case "interactions-body";
  line (json_result (interactions_images_body (img "gemini-image" "a cat")));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"gemini-image" ~prompt:""
             ~images:
               [
                 "data:image/jpeg;base64,/9j/AAAA";
                 "https://x/pic.webp";
                 "gs://bucket/pic.jpg";
                 "file_ref";
               ]
             ~aspect:"3:2" ~resolution:"0.5K" ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~images:[ "data:image/png;base64" ] ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"x" ~n:2 ())));
  case "interactions-body-mask";
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/base.png" ]
             ~native:(j "{\"mask\":\"https://x/mask.png\"}") ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/base.png"; "https://x/second.png" ]
             ~native:
               (j "{\"mask\":{\"data\":\"QUJD\",\"mediaType\":\"image/jpeg\"}}")
             ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~native:(j "{\"mask\":\"https://x/mask.png\"}") ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/base.png" ] ~native:(j "{\"mask\":42}") ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/base.png" ]
             ~native:
               (j
                  "{\"mask\":{},\"imageAnnotations\":[[{\"type\":\"image_metadata\",\"reference_type\":\"base_image\"}]]}")
             ())));
  case "interactions-body-annotations";
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/a.png"; "https://x/b.png" ]
             ~native:
               (j
                  "{\"imageAnnotations\":[[{\"type\":\"note\",\"text\":\"first\"}],\"bad\",[{\"type\":\"note\",\"text\":\"third\"}]]}")
             ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"edit"
             ~images:[ "https://x/a.png" ]
             ~native:
               (j
                  "{\"mask\":\"https://x/m.png\",\"imageAnnotations\":[[{\"type\":\"image_metadata\",\"reference_type\":\"other\"}]]}")
             ())));
  case "interactions-body-format";
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"x" ~aspect:"1:1"
             ~native:
               (j
                  "{\"response_format\":{\"image_size\":\"4K\",\"extra\":1},\"temperature\":0.5}")
             ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~native:
               (j
                  "{\"response_format\":[{\"type\":\"text\"},{\"type\":\"image\",\"aspect_ratio\":\"16:9\"}]}")
             ())));
  line
    (json_result
       (interactions_images_body
          (image_request ~model:"m" ~prompt:"x"
             ~native:(j "{\"response_format\":\"b64\"}") ())))

let case_interactions_decode () =
  case "interactions-status";
  List.iter
    (fun s -> line (esc (interactions_status (j s))))
    [
      "{\"status\":\"queued\"}";
      "{\"status\":\"in_progress\"}";
      "{\"status\":\"requires_continuation\"}";
      "{\"status\":\"requires_action\"}";
      "{\"status\":\"completed\"}";
      "{\"status\":\"incomplete\"}";
      "{\"status\":\"idle\"}";
      "{\"status\":\"budget_exceeded\"}";
      "{\"status\":\"failed\"}";
      "{\"status\":\"cancelled\"}";
      "{\"status\":\"weird\"}";
      "{}";
      "{\"status\":3}";
    ];
  case "interactions-errors";
  let errors_line body =
    let errors = interactions_errors (j body) in
    string_of_int (List.length errors)
    ^ String.concat ""
        (List.map (fun (c, m) -> " " ^ esc c ^ "=" ^ esc m) errors)
  in
  line
    (errors_line
       "{\"errors\":[{\"code\":\"google/image-safety\",\"message\":\" blocked \"},{\"code\":\"RECITATION\"},{\"message\":\"no code\"},{\"code\":\"a/b/c-d\",\"message\":\"m\"}]}");
  line (errors_line "{\"errors\":\"nope\"}");
  line (errors_line "{}");
  line (errors_line "{\"errors\":[{\"code\":\"\",\"message\":\"\"}]}")

let case_interactions_decode2 () =
  case "interactions-decode";
  let route = route_get "interactions-images" in
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j
          "{\"id\":\"int_1\",\"model\":\"m\",\"status\":\"completed\",\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"image\",\"data\":\"QUJD\",\"mime_type\":\"image/png\"},{\"type\":\"text\",\"text\":\" hello \"},{\"type\":\"image\",\"uri\":\"https://x/y.png\"},{\"type\":\"image\",\"uri\":\"gs://b/z.png\",\"mime_type\":\"image/webp\"}]},{\"type\":\"user_input\",\"content\":[{\"type\":\"image\",\"data\":\"XXXX\"}]}]}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j
          "{\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"image\",\"data\":\"QUJD\"},{\"type\":\"text\",\"text\":\"one\"},{\"type\":\"text\",\"text\":\"  \"},{\"type\":\"text\",\"text\":\"two\"}]}],\"usage\":{\"total_input_tokens\":100,\"total_cached_tokens\":30,\"total_output_tokens\":50,\"total_thought_tokens\":10,\"total_tokens\":160,\"output_tokens_by_modality\":[{\"modality\":\"text\",\"tokens\":5},{\"modality\":\"image\",\"tokens\":42}]}}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"vertex" route
       (j
          "{\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"image\",\"uri\":\"http://x/y.png\"}]}],\"usage\":{\"total_input_tokens\":10,\"total_cached_tokens\":25,\"total_thought_tokens\":7}}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j
          "{\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"image\",\"data\":\"QUJD\"}]}],\"usage\":\"nope\"}"));
  case "interactions-decode-empty";
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j "{\"errors\":[{\"code\":\"CONTENT_BLOCKED\",\"message\":\"nope\"}]}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j
          "{\"errors\":[{\"code\":\"x/image-safety\",\"message\":\"bad\"},{\"code\":\"OTHER\",\"message\":\"meh\"}]}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j
          "{\"status\":\"failed\",\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"text\",\"text\":\"sorry\"}]}]}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route (j "{}"));
  interactions_result
    (decode_interactions_images ~metadata_key:"google" route
       (j "{\"steps\":[{\"type\":\"model_output\",\"content\":[{\"type\":\"image\"}]}]}"))

let case_b64_sniff () =
  case "valid-base64";
  List.iter
    (fun s -> line (bool_s (valid_base64 s)))
    [
      "QUJD"; "QUE="; "QQ=="; ""; "QUJ"; "QUJ*"; "===="; "AB=C"; "QUJDRA==";
      "QUJDRA";
    ];
  case "sniff";
  List.iter
    (fun s -> line (opt_str (sniff_image_mime s)))
    [
      "iVBORw0KGgo=";
      "/9j/AAAA";
      "R0lGODlh";
      "UklGRgAAAABXRUJQ";
      "QUJD";
      "";
      "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFAAH/q842iQAAAABJRU5ErkJggg==";
    ]

let case_decode_data () =
  case "decode-images-data";
  let openai = route_get "openai-images" in
  image_result
    (decode_images openai
       (j
          "{\"data\":[{\"b64_json\":\"iVBORw0KGgo=\"},{\"url\":\"https://x/y.png\"}]}"));
  image_result
    (decode_images openai
       (j "{\"output_format\":\"webp\",\"data\":[{\"b64_json\":\"QUJD\"}]}"));
  image_result
    (decode_images openai (j "{\"data\":[{\"b64_json\":\"!!\"}]}"));
  image_result
    (decode_images openai
       (j "{\"data\":[{\"b64_json\":\"\",\"url\":\"https://x/y.png\"}]}"));
  image_result
    (decode_images openai
       (j "{\"data\":[{\"url\":\"data:image/jpeg;base64,/9j/AAAA\"}]}"));
  image_result
    (decode_images openai
       (j "{\"data\":[{\"url\":\"data:;base64,AAAA\"}]}"));
  image_result
    (decode_images openai
       (j "{\"data\":[{\"url\":\"data:image/png;base64\"}]}"));
  image_result
    (decode_images openai
       (j "{\"data\":[{\"url\":\"data:image/png;base64,!!!\"}]}"));
  image_result (decode_images openai (j "{\"data\":[{}]}"));
  image_result (decode_images openai (j "{\"data\":[]}"));
  image_result (decode_images openai (j "{\"data\":[{\"url\":\"\"}]}"));
  case "decode-images-meta";
  let meta = route_get "meta-images" in
  image_result
    (decode_images meta (j "{\"data\":[{\"b64_json\":\"QUJD\"}]}"));
  image_result
    (decode_images ~requested_format:"png" meta
       (j "{\"data\":[{\"b64_json\":\"QUJD\"}]}"));
  image_result
    (decode_images ~requested_format:"png" meta
       (j "{\"output_format\":\"jpeg\",\"data\":[{\"url\":\"https://x/y\"}]}"))

let case_decode_xai_zai () =
  case "decode-images-xai";
  let xai = route_get "xai-images" in
  image_result
    (decode_images xai
       (j
          "{\"data\":[{\"b64_json\":\"QUJD\",\"revised_prompt\":\"better\",\"mime_type\":\"image/png\"},{\"b64_json\":\"QUJD\",\"respect_moderation\":false}]}"));
  image_result
    (decode_images xai
       (j
          "{\"data\":[{\"b64_json\":\"QUJD\",\"respect_moderation\":false},{\"b64_json\":\"QUJD\"},{\"b64_json\":\"QUJD\",\"respect_moderation\":false},{\"b64_json\":\"QUJD\"},{\"b64_json\":\"QUJD\",\"respect_moderation\":false}]}"));
  image_result
    (decode_images xai
       (j
          "{\"data\":[{\"b64_json\":\"QUJD\",\"respect_moderation\":false},{\"url\":\"https://x/y\",\"respect_moderation\":false}]}"));
  image_result
    (decode_images xai
       (j
          "{\"data\":[{\"b64_json\":\"QUJD\",\"respect_moderation\":false,\"revised_prompt\":\"first\"},{\"b64_json\":\"QUJD\"}]}"));
  image_result
    (decode_images xai
       (j
          "{\"data\":[{\"b64_json\":\"!!\"},{\"b64_json\":\"QUJD\",\"respect_moderation\":false}]}"));
  case "decode-images-zai";
  let zai = route_get "zai-images" in
  image_result
    (decode_images zai
       (j
          "{\"created\":123,\"id\":\"z1\",\"request_id\":\"r1\",\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":[{\"role\":\"user\",\"level\":1}]}"));
  image_result
    (decode_images zai (j "{\"data\":[{\"b64_json\":\"QUJD\"}]}"));
  image_result
    (decode_images zai
       (j
          "{\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":[{\"role\":3}]}"));
  image_result
    (decode_images zai
       (j
          "{\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":[{\"level\":\"high\"}]}"));
  image_result
    (decode_images zai
       (j
          "{\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":[\"x\"]}"));
  image_result
    (decode_images zai
       (j
          "{\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":{}}"));
  image_result
    (decode_images zai
       (j
          "{\"data\":[{\"url\":\"https://x/y.png\"}],\"content_filter\":[{\"role\":null}]}"))

let case_decode_native_google () =
  case "decode-images-google";
  let google = route_get "google-images" in
  image_result
    (decode_images google
       (j
          "{\"candidates\":[{\"content\":{\"parts\":[{\"text\":\"draft\",\"thought\":true},{\"inlineData\":{\"data\":\"iVBORw0KGgo=\",\"thought\":true}},{\"inlineData\":{\"data\":\"iVBORw0KGgo=\",\"mimeType\":\"image/png\"}},{\"inlineData\":{\"data\":\"R0lGODlh\"}}]}}]}"));
  image_result
    (decode_images google
       (j
          "{\"candidates\":[{\"finishReason\":\"IMAGE_SAFETY\",\"content\":{\"parts\":[]}},{\"finishReason\":\"STOP\",\"content\":{\"parts\":[{\"text\":\"hi\"}]}}]}"));
  image_result
    (decode_images google
       (j
          "{\"promptFeedback\":{\"blockReason\":\"SAFETY\",\"blockReasonMessage\":\"bad prompt\"},\"candidates\":[]}"));
  image_result
    (decode_images google
       (j "{\"promptFeedback\":{\"blockReason\":\"OTHER\"}}"));
  image_result
    (decode_images google
       (j
          "{\"candidates\":[{\"finishReason\":\"STOP\",\"content\":{\"parts\":[{\"text\":\"  no image for you \"}]}}]}"));
  image_result
    (decode_images google
       (j
          "{\"candidates\":[{\"finishReason\":\"MAX_TOKENS\",\"content\":{\"parts\":[]}}]}"));
  image_result (decode_images google (j "{}"));
  image_result
    (decode_images google
       (j
          "{\"candidates\":[{\"content\":{\"parts\":[{\"inlineData\":{\"mimeType\":\"image/png\"}},{\"inlineData\":{\"data\":42}}]}}]}"))

let case_decode_native_others () =
  case "decode-images-minimax";
  let minimax = route_get "minimax-images" in
  image_result
    (decode_images minimax
       (j
          "{\"id\":\"mm1\",\"data\":{\"image_base64\":[\"iVBORw0KGgo=\",\"QUJD\"],\"image_urls\":[\"https://x/y.png\"]},\"metadata\":{\"success_count\":3,\"failed_count\":0}}"));
  image_result
    (decode_images minimax
       (j "{\"data\":{\"image_base64\":[\"QUJD\",\"!!\"]}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":1026,\"status_msg\":\"sensitive\"}}"));
  image_result
    (decode_images minimax (j "{\"base_resp\":{\"status_code\":1008}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":1002,\"status_msg\":\"slow down\"}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":2049,\"status_msg\":\"bad key\"}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":2013,\"status_msg\":\"bad param\"}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":9999,\"status_msg\":\"???\"}}"));
  image_result
    (decode_images minimax
       (j "{\"base_resp\":{\"status_code\":0},\"metadata\":{\"failed_count\":2}}"));
  image_result
    (decode_images minimax (j "{\"metadata\":{\"failed_count\":\"1\"}}"));
  image_result
    (decode_images minimax
       (j "{\"id\":null,\"data\":{\"image_urls\":[\"https://x/y.png\"]}}"));
  case "decode-images-alibaba-cloudflare";
  let alibaba = route_get "alibaba-images" in
  image_result
    (decode_images alibaba
       (j
          "{\"request_id\":\"r1\",\"usage\":{\"image_count\":2},\"output\":{\"choices\":[{\"message\":{\"content\":[{\"image\":\"https://x/1.png\"},{\"text\":\"done\"},{\"image\":\"https://x/2.png\"}]}}]}}"));
  image_result (decode_images alibaba (j "{}"));
  let cf = route_get "cloudflare-workers-ai-images" in
  image_result
    (decode_images cf
       (j "{\"result\":{\"image\":\"iVBORw0KGgo=\",\"usage\":{\"neurons\":3}}}"));
  image_result (decode_images cf (j "{\"result\":{\"image\":\"!!\"}}"));
  image_result (decode_images cf (j "{\"result\":\"QUJD\"}"));
  image_result (decode_images cf (j "{\"result\":\"!!\"}"));
  image_result (decode_images cf (j "{\"result\":{}}"));
  let openai = route_get "openai-images" in
  image_result (decode_images openai (j "{}"));
  image_result (decode_images openai (j "{\"data\":\"nope\"}"))

let case_speech_openai () =
  case "speech-openai";
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello" ~voice:"alloy" ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"gpt-4o-mini-tts" ~text:"hello"
             ~voice:"alloy" ~stream:true ~format:"pcm" ~speed:1.25
             ~instructions:"cheerful" ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1-hd" ~text:"hello" ~stream:true ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1-2024" ~text:"hello" ~stream:true ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello" ~format:"ogg" ())));
  let r6 = speech_request ~model:"tts-1" ~text:"hello" ~language:"en" () in
  line (json_result (openai_speech_body r6));
  line (json_result (openai_speech_body ~language_allowed:true r6));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello" ~timestamps:true ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello"
             ~voice_json:(j "{\"id\":\"custom-1\"}") ~voice:"alloy" ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello"
             ~voice_json:Json.Null ())));
  line
    (json_result
       (openai_speech_body
          (speech_request ~model:"tts-1" ~text:"hello"
             ~native:(j "{\"speed\":2,\"extra\":{\"a\":1}}")
             ~http_body:(j "{\"extra\":{\"b\":2},\"model\":\"other\"}") ())));
  case "speech-openai-sse";
  List.iter
    (fun m -> line (bool_s (openai_speech_supports_sse m)))
    [ "tts-1"; "tts-1-hd"; "tts-1-x"; "tts-1-hd-x"; "tts-10"; "gpt-4o" ]

let case_speech_cartesia () =
  case "speech-cartesia";
  let r1 = speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1" () in
  line (esc (cartesia_speech_path r1));
  line (json_result (cartesia_speech_body r1));
  let r2 =
    speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1" ~stream:true ()
  in
  line (esc (cartesia_speech_path r2));
  line (json_result (cartesia_speech_body r2));
  line
    (json_result
       (cartesia_speech_body
          (speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1"
             ~timestamps:true ~format:"wav" ())));
  line
    (json_result
       (cartesia_speech_body
          (speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1"
             ~format:"ogg" ())));
  line
    (json_result
       (cartesia_speech_body (speech_request ~model:"sonic-3" ~text:"hello" ())));
  line
    (json_result
       (cartesia_speech_body
          (speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1"
             ~speed:0.5 ~language:"fr"
             ~native:
               (j
                  "{\"sampleRate\":22050,\"bitRate\":64000,\"encoding\":\"pcm_f32le\",\"extra\":1}")
             ())));
  line
    (json_result
       (cartesia_output_format
          (speech_request ~model:"sonic-3" ~text:"hello" ~voice:"v1"
             ~format:"wav" ~native:(j "{\"sampleRate\":8000.5}") ())))

let case_speech_deepgram () =
  case "speech-deepgram-body";
  let r1 = speech_request ~model:"aura-2" ~text:"hello" () in
  line (json_result (deepgram_speech_body r1));
  line
    (json_result
       (deepgram_speech_body
          (speech_request ~model:"aura-2" ~text:"hello" ~timestamps:true ())));
  line
    (json_result
       (deepgram_speech_body
          (speech_request ~model:"aura-2" ~text:"hello" ~format:"ogg" ())));
  line
    (json_result
       (deepgram_speech_body
          (speech_request ~model:"aura-2" ~text:"hello" ~format:"ogg"
             ~native:(j "{\"encoding\":\"opus\"}") ())));
  line
    (json_result
       (deepgram_speech_body
          (speech_request ~model:"aura-2" ~text:"hello"
             ~http_body:(j "{\"text\":\"override\"}") ())));
  case "speech-deepgram-query";
  query_result (deepgram_speech_query r1);
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello" ~format:"wav"
          ~speed:1.5
          ~native:
            (j
               "{\"sampleRate\":16000,\"mip_opt_out\":true,\"tag\":[\"a\",\"b\"]}")
          ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello"
          ~native:(j "{\"model\":\"native-model\",\"encoding\":\"linear16\"}")
          ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello"
          ~native:
            (j
               "{\"a\":1e3,\"b\":2.0,\"c\":1.50,\"d\":-0,\"e\":123456789012345678,\"f\":null,\"g\":[1,true,\"x\"]}")
          ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello"
          ~native:(j "{\"bad\":{\"x\":1}}") ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello"
          ~native:(j "{\"bad\":[1,{}]}") ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello"
          ~native:(j "{\"empty\":[],\"container\":\"ogg\"}") ()));
  query_result
    (deepgram_speech_query
       (speech_request ~model:"aura-2" ~text:"hello" ~format:"pcm"
          ~native:(j "{\"bitRate\":32000}") ()))

let case_speech_elevenlabs () =
  case "speech-elevenlabs";
  let r1 =
    speech_request ~model:"eleven_multilingual_v2" ~text:"hello" ~voice:"voice-1"
      ()
  in
  line (esc (elevenlabs_speech_path r1));
  query_result (elevenlabs_speech_query r1);
  line (json_result (elevenlabs_speech_body r1));
  let r2 =
    speech_request ~model:"m" ~text:"hello" ~voice:"v x/y!z'()*~" ~stream:true
      ~timestamps:true ~format:"pcm" ()
  in
  line (esc (elevenlabs_speech_path r2));
  line (json_result (elevenlabs_speech_body r2));
  line
    (json_result
       (elevenlabs_speech_body
          (speech_request ~model:"m" ~text:"hello" ~voice:"v" ~format:"flac"
             ())));
  line
    (json_result
       (elevenlabs_speech_body
          (speech_request ~model:"m" ~text:"hello" ~voice:"v" ~format:"flac"
             ~native:(j "{\"outputFormat\":\"flac_44100\",\"stability\":0.5}")
             ())));
  line
    (json_result
       (elevenlabs_speech_body
          (speech_request ~model:"m" ~text:"hello" ~voice:"v" ~stream:true
             ~format:"wav" ())));
  let r6 = speech_request ~model:"m" ~text:"hello" () in
  line (json_result (elevenlabs_speech_body r6));
  line (esc (elevenlabs_speech_path r6));
  line
    (json_result
       (elevenlabs_speech_body
          (speech_request ~model:"m" ~text:"hello" ~voice:"v" ~speed:0.9
             ~language:"de" ())));
  case "encode-uri";
  line (esc (encode_uri_component "abc XYZ-_.~!'()*"));
  line (esc (encode_uri_component "a/b?c=d&e"));
  line (esc (encode_uri_component ""))

let case_speech_xai_google () =
  case "speech-xai";
  line (json_result (xai_speech_body (speech_request ~model:"grok-tts" ~text:"hello" ())));
  line
    (json_result
       (xai_speech_body
          (speech_request ~model:"grok-tts" ~text:"hello" ~voice:"ara"
             ~language:"es" ~format:"wav" ~timestamps:true ~speed:2.0 ())));
  line
    (json_result
       (xai_speech_body
          (speech_request ~model:"grok-tts" ~text:"hello"
             ~native:(j "{\"sampleRate\":44100,\"bitRate\":96000,\"extra\":\"y\"}")
             ())));
  line
    (json_result
       (xai_speech_body
          (speech_request ~model:"grok-tts" ~text:"hello" ~format:"ogg" ())));
  line
    (json_result
       (xai_speech_body
          (speech_request ~model:"grok-tts" ~text:"hello" ~format:"pcm"
             ~native:(j "{\"bitRate\":96000}") ())));
  case "speech-google";
  line
    (json_result
       (google_speech_body
          (speech_request ~model:"gemini-tts" ~text:"hello" ~voice:"Kore"
             ~language:"en-US" ())));
  line
    (json_result
       (google_speech_body
          (speech_request ~model:"gemini-tts" ~text:"hello" ~format:"mp3" ())));
  line
    (json_result
       (google_speech_body
          (speech_request ~model:"gemini-tts" ~text:"hello" ~timestamps:true
             ())));
  line
    (json_result
       (google_speech_body
          (speech_request ~model:"gemini-tts" ~text:"hello" ~format:"pcm"
             ~native:
               (j
                  "{\"speechConfig\":{\"languageCode\":\"fr\"},\"temperature\":0.2}")
             ~http_body:(j "{\"generationConfig\":{\"temperature\":0.9}}") ())));
  line (esc (google_speech_path ~model:"gemini-tts" ~stream:false));
  line (esc (google_speech_path ~model:"gemini-tts" ~stream:true))

let case_speech_events () =
  case "speech-events";
  let emit body =
    line
      (match decode_speech_event (j body) with
      | Error e -> error_line e
      | Ok (Speech_delta s) -> "delta " ^ esc s
      | Ok (Speech_done (i, o, t)) ->
          "done in=" ^ optf i ^ " out=" ^ optf o ^ " total=" ^ optf t
      | Ok (Speech_unknown s) -> "unknown " ^ esc s)
  in
  emit "{\"type\":\"speech.audio.delta\",\"audio\":\"QUJD\"}";
  emit "{\"type\":\"speech.audio.delta\"}";
  emit "{\"type\":\"speech.audio.delta\",\"audio\":3}";
  emit
    "{\"type\":\"speech.audio.done\",\"usage\":{\"input_tokens\":10,\"output_tokens\":20.5,\"total_tokens\":30}}";
  emit "{\"type\":\"speech.audio.done\"}";
  emit "{\"type\":\"speech.audio.done\",\"usage\":{\"input_tokens\":\"10\"}}";
  emit "{\"type\":\"other.event\"}";
  emit "{}";
  emit "{\"type\":3}"

let case_transcription () =
  case "transcription-fields";
  fields
    (openai_transcription_fields
       (transcription_request ~model:"whisper-1" ~language:"en"
          ~prompt:"names" ~format:"verbose_json" ~timestamps:true ()));
  fields (openai_transcription_fields (transcription_request ~model:"whisper-1" ()));
  fields
    (elevenlabs_transcription_fields
       (transcription_request ~model:"scribe_v1" ~diarize:true ~timestamps:true
          ()));
  case "transcription-bodies";
  line
    (json
       (assemblyai_transcription_body
          (transcription_request ~model:"universal"
             ~audio_url:"https://x/a.mp3" ~language:"en" ~diarize:true
             ~native:(j "{\"punctuate\":true}") ())));
  let r5 = transcription_request ~model:"nova-3" () in
  line (esc (deepgram_transcription_query r5));
  line
    (esc
       (deepgram_transcription_query
          (transcription_request ~model:"nova-3" ~language:"multi"
             ~diarize:true ())));
  line
    (json
       (google_transcription_body
          (transcription_request ~model:"gemini" ~audio_url:"gs://b/a.wav" ())));
  line
    (json
       (google_transcription_body
          (transcription_request ~model:"gemini" ~prompt:"Transcribe verbatim."
             ~native:(j "{\"generationConfig\":{\"temperature\":0}}") ())));
  case "transcription-decode";
  let route = route_get "openai-transcription" in
  let emit body =
    line
      (match decode_transcription route (j body) with
      | Error e -> error_line e
      | Ok (r : transcription_result) ->
          "ok text=" ^ esc r.text ^ " lang=" ^ opt_str r.language ^ " dur="
          ^ optf r.duration)
  in
  emit "{\"text\":\"hello\",\"language\":\"en\",\"duration\":12.5}";
  emit "{\"transcript\":\"hi\"}";
  emit "{\"text\":\"a\",\"transcript\":\"b\"}";
  emit "{\"text\":3,\"transcript\":\"b\"}";
  emit "{}";
  emit "{\"text\":\"x\",\"duration\":\"12\"}";
  case "assemblyai-status";
  let status body =
    string_of_int
      (match assemblyai_job_status (j body) with
      | `Pending -> 0
      | `Completed -> 1
      | `Failed -> 2
      | `Unknown -> 3)
  in
  line (status "{\"status\":\"queued\"}");
  line (status "{\"status\":\"processing\"}");
  line (status "{\"status\":\"completed\"}");
  line (status "{\"status\":\"error\"}");
  line (status "{\"status\":\"weird\"}");
  line (status "{}");
  line (status "{\"status\":3}")

let case_embeddings () =
  case "embeddings-bodies";
  let values = [ "hello"; "world" ] in
  line
    (json
       (openai_embeddings_body
          (embedding_request ~model:"text-embedding-3-small" ~values
             ~dimensions:256 ())));
  line
    (json
       (openai_embeddings_body
          (embedding_request ~model:"text-embedding-3-small" ~values
             ~native:(j "{\"encoding_format\":\"base64\",\"user\":\"u1\"}") ())));
  line
    (json
       (google_embed_body
          (embedding_request ~model:"gemini-embedding" ~values
             ~input_type:"query" ~dimensions:768 ())));
  line
    (json
       (google_embed_body
          (embedding_request ~model:"gemini-embedding" ~values
             ~input_type:"document" ())));
  line
    (json
       (google_embed_body
          (embedding_request ~model:"gemini-embedding" ~values
             ~input_type:"classification" ~native:(j "{\"requests\":[]}") ())));
  line
    (json
       (vertex_predict_embeddings_body
          (embedding_request ~model:"text-embedding-005" ~values
             ~input_type:"query" ())));
  line
    (json
       (vertex_predict_embeddings_body
          (embedding_request ~model:"text-embedding-005" ~values
             ~dimensions:128 ())));
  case "embeddings-cohere-body";
  line
    (json
       (cohere_embed_body
          (embedding_request ~model:"embed-v4.0" ~values ~input_type:"query"
             ~dimensions:512 ())));
  line
    (json
       (cohere_embed_body
          (embedding_request ~model:"embed-v4.0" ~values
             ~input_type:"document" ())));
  line
    (json
       (cohere_embed_body
          (embedding_request ~model:"embed-v4.0" ~values
             ~input_type:"clustering" ~native:(j "{\"truncate\":\"END\"}") ())));
  line
    (json
       (cohere_embed_body (embedding_request ~model:"embed-v4.0" ~values:[] ())));
  line
    (json
       (cohere_embed_body
          (embedding_request ~model:"embed-v4.0" ~values
             ~native:(j "{\"model\":\"override\"}") ())))

let case_embeddings_decode () =
  case "embeddings-decode-openai";
  embedding_result
    (decode_openai_embeddings
       (j
          "{\"data\":[{\"index\":1,\"embedding\":[0.5,-1.25]},{\"index\":0,\"embedding\":[3,4.5]}],\"usage\":{\"prompt_tokens\":7,\"total_tokens\":7}}"));
  embedding_result
    (decode_openai_embeddings
       (j "{\"data\":[{\"embedding\":[1,\"x\",true,null,2]}]}"));
  embedding_result
    (decode_openai_embeddings
       (j
          "{\"data\":[{\"index\":\"1\",\"embedding\":[9]},{\"index\":0,\"embedding\":[8]}]}"));
  embedding_result
    (decode_openai_embeddings
       (j
          "{\"data\":[{\"index\":1.5,\"embedding\":[9]},{\"index\":0,\"embedding\":[8]}]}"));
  embedding_result
    (decode_openai_embeddings
       (j
          "{\"data\":[{\"index\":0,\"embedding\":[1]},{\"index\":0,\"embedding\":[2]}]}"));
  embedding_result (decode_openai_embeddings (j "{\"data\":[]}"));
  embedding_result (decode_openai_embeddings (j "{}"));
  embedding_result (decode_openai_embeddings (j "{\"data\":[{\"index\":0}]}"));
  embedding_result
    (decode_openai_embeddings (j "{\"data\":[{\"embedding\":42}]}"));
  case "embeddings-decode-b64";
  List.iter
    (fun b64 ->
      embedding_result
        (decode_openai_embeddings
           (j ("{\"data\":[{\"embedding\":\"" ^ b64 ^ "\"}]}"))))
    [
      "AACAPw=="; "AAAACg=="; "AACA"; ""; "AAAAAA=="; "AAABAA=="; "AAABgA==";
      "AAAgQA==";
    ];
  case "embeddings-decode-google-cohere";
  embedding_result
    (decode_google_embeddings
       (j "{\"embeddings\":[{\"values\":[0.1,0.2]},{\"values\":[]},{}]}"));
  embedding_result
    (decode_google_embeddings (j "{\"embeddings\":[{\"values\":\"nope\"}]}"));
  embedding_result (decode_google_embeddings (j "{}"));
  embedding_result
    (decode_cohere_embeddings
       (j
          "{\"id\":\"e1\",\"embeddings\":{\"float\":[[0.5,1.5],[2]]},\"meta\":{\"billed_units\":{\"input_tokens\":3}}}"));
  embedding_result (decode_cohere_embeddings (j "{\"embeddings\":[[0.25]]}"));
  embedding_result
    (decode_cohere_embeddings
       (j
          "{\"embeddings\":{\"float\":[[1e2,0.30000000000000004]]},\"meta\":{\"billed_units\":{\"input_tokens\":1.5}}}"));
  embedding_result (decode_cohere_embeddings (j "{}"));
  embedding_result
    (decode_cohere_embeddings (j "{\"embeddings\":{\"int8\":[[1,2]]}}"))

let decision_input =
  [
    Text_part "Is this spam?";
    Json_part (j "{\"a\":1}");
    Json_part (j "[{\"a\":1},{\"b\":2}]");
    Json_part (j "[1,2]");
    Json_part (j "\"plain\"");
    Json_part (j "42");
    Json_part (j "[]");
    Image_part "https://x/y.png";
  ]

let decision_questions_full =
  [
    Predicate
      {
        name = "spam";
        instructions = "Decide if spam";
        criteria_true = Some "unsolicited ads";
        criteria_false = Some "personal mail";
      };
    Predicate
      {
        name = "urgent";
        instructions = "Is it urgent?";
        criteria_true = Some "needs reply today";
        criteria_false = None;
      };
    Choice
      {
        name = "priority";
        instructions = "Pick priority";
        choices = [ ("low", Some "not important"); ("high", None) ];
      };
    Score
      {
        name = "quality";
        instructions = "Rate quality";
        labels = [ "bad"; "ok"; "great" ];
      };
  ]

let case_decisions_body () =
  case "decisions-body";
  line
    (json
       (openai_decisions_body ~model:"gpt-decide" ~input:decision_input
          ~questions:decision_questions_full ()));
  line
    (json
       (openai_decisions_body ~model:"gpt-decide" ~input:decision_input
          ~questions:decision_questions_full
          ~native:(j "{\"temperature\":0,\"model\":\"override\"}") ()));
  line
    (json
       (openai_decisions_body ~model:"m" ~input:[] ~questions:[] ()))

let decision_questions =
  [
    Predicate
      {
        name = "spam";
        instructions = "Is spam?";
        criteria_true = None;
        criteria_false = None;
      };
    Choice
      {
        name = "priority";
        instructions = "Pick";
        choices = [ ("low", None) ];
      };
    Score { name = "quality"; instructions = "Rate"; labels = [ "bad" ] };
  ]

let case_decisions_decode () =
  case "decisions-decode";
  let route = route_get "openai-decisions" in
  let emit body =
    answers (decode_decisions route ~questions:decision_questions (j body))
  in
  emit
    "{\"answers\":[{\"name\":\"quality\",\"type\":\"score\",\"score\":2.5,\"probabilities\":[{\"value\":0,\"label\":\"bad\",\"probability\":0.1},{\"value\":2.0,\"label\":\"ok\",\"probability\":0.7},{\"value\":2.5,\"label\":\"x\",\"probability\":0.2}],\"confidence\":0.8},{\"name\":\"spam\",\"type\":\"predicate\",\"probability\":0.9},{\"name\":\"priority\",\"type\":\"choice\",\"choice\":\"low\",\"probabilities\":[{\"value\":\"low\",\"probability\":0.6},{\"value\":true,\"probability\":0.4}],\"confidence\":0.6}]}";
  emit "{\"answers\":[{\"name\":\"spam\",\"type\":\"predicate\",\"probability\":0.5}]}";
  emit "{\"answers\":[{\"name\":\"spam\",\"type\":\"predicate\",\"probability\":1.5}]}";
  emit "{\"answers\":[{\"name\":\"spam\",\"type\":\"predicate\"}]}";
  emit
    "{\"answers\":[{\"name\":\"spam\",\"type\":\"predicate\",\"probability\":\"0.5\"}]}";
  emit "{\"answers\":[{\"name\":\"priority\",\"type\":\"choice\",\"choice\":true}]}";
  emit
    "{\"answers\":[{\"name\":\"x\",\"type\":\"refusal\",\"message\":\"no\"},{\"type\":\"refusal\"}]}";
  emit "{\"answers\":[{\"name\":\"spam\",\"type\":\"weird\"}]}";
  emit "{\"answers\":[{\"name\":\"spam\"}]}";
  emit "{}";
  emit "{\"answers\":[]}";
  emit "{\"answers\":[{\"name\":\"quality\",\"type\":\"score\"}]}";
  case "decisions-cloudflare";
  line (json (cloudflare_decisions_body ~model:"cf-model" ~input_json:(j "{\"a\":1}")));
  line (opt_json (cloudflare_decisions_unwrap (j "{\"result\":{\"answers\":[]}}")));
  line
    (opt_json
       (cloudflare_decisions_unwrap
          (j "{\"result\":{\"state\":\"Completed\",\"result\":{\"answers\":[1]}}}")));
  line
    (opt_json
       (cloudflare_decisions_unwrap
          (j "{\"result\":{\"state\":\"Running\",\"result\":{\"answers\":[]}}}")));
  line
    (opt_json
       (cloudflare_decisions_unwrap (j "{\"result\":{\"state\":\"Completed\"}}")));
  line (opt_json (cloudflare_decisions_unwrap (j "{\"result\":42}")));
  line (opt_json (cloudflare_decisions_unwrap (j "{}")))

let () =
  case_routes ();
  case_paths ();
  case_merge ();
  case_sizing_basics ();
  case_fit ();
  case_nearest_describe ();
  case_exact ();
  case_openai_images ();
  case_openai_images_refs ();
  case_openai_images_sizing ();
  case_openai_images_native ();
  case_xai_zai ();
  case_google_images ();
  case_minimax ();
  case_meta_alibaba_cloudflare ();
  case_interactions_body ();
  case_interactions_decode ();
  case_interactions_decode2 ();
  case_b64_sniff ();
  case_decode_data ();
  case_decode_xai_zai ();
  case_decode_native_google ();
  case_decode_native_others ();
  case_speech_openai ();
  case_speech_cartesia ();
  case_speech_deepgram ();
  case_speech_elevenlabs ();
  case_speech_xai_google ();
  case_speech_events ();
  case_transcription ();
  case_embeddings ();
  case_embeddings_decode ();
  case_decisions_body ();
  case_decisions_decode ()
