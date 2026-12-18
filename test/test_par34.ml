open Ocaml_opencode_lib

module M = Provider_media

let check name cond = if not cond then failwith ("failed: " ^ name)
let sfield name body =
  match Json.find name body with Some (Json.String s) -> Some s | _ -> None
let ok = function Ok v -> v | Error e -> failwith e.M.message
let err = function Error e -> e.M.message | Ok _ -> failwith "expected error"
let req ?aspect ?resolution ?images ?mask ?native model =
  M.image_request ~model ~prompt:"a cat" ?aspect ?resolution ?images ?mask
    ?native ()

let () =
  (* OpenAI fixed size lists *)
  let b = ok (M.openai_images_body (req ~aspect:"16:9" "dall-e-3")) in
  check "dalle3 size" (sfield "size" b = Some "1792x1024");
  let b = ok (M.openai_images_body (req ~aspect:"1:1" "gpt-image-1")) in
  check "gpt1 size" (sfield "size" b = Some "1024x1024");
  let b =
    ok (M.openai_images_body (req ~aspect:"16:9" ~resolution:"2K" "gpt-image-2"))
  in
  check "gpt2 size" (sfield "size" b <> None);
  (* JSON edits references + mask *)
  let b =
    ok
      (M.openai_images_body
         (req ~images:[ "https://x/a.png"; "file_123" ]
            ~mask:"https://x/m.png" "gpt-image-2"))
  in
  check "images refs"
    (Json.to_string (Option.get (Json.find "images" b))
    = {|[{"image_url":"https://x/a.png"},{"file_id":"file_123"}]|});
  check "mask ref"
    (Json.to_string (Option.get (Json.find "mask" b))
    = {|{"image_url":"https://x/m.png"}|});
  check "mask needs image"
    (err (M.openai_images_body (req ~mask:"https://x/m.png" "gpt-image-2"))
    = "An OpenAI image mask requires at least one input image");
  check "native size conflict"
    (err
       (M.openai_images_body
          (req ~aspect:"1:1"
             ~native:(Json.Object [ ("size", Json.String "1024x1024") ])
             "gpt-image-2"))
    = "OpenAI native.size replaces aspect and resolution; set one or the other");
  let b =
    ok
      (M.openai_images_body
         (req
            ~native:
              (Json.Object
                 [ ("outputFormat", Json.String "webp");
                   ("partialImages", Json.Number "2") ])
            "gpt-image-2"))
  in
  check "output_format alias" (sfield "output_format" b = Some "webp");
  check "partialImages consumed" (Json.find "partialImages" b = None);
  (* Meta *)
  let b =
    ok
      (M.meta_images_body
         (req ~aspect:"16:9" ~images:[ "data:image/png;base64,AA" ] "muse-image"))
  in
  check "meta images key"
    (Json.to_string (Option.get (Json.find "images" b))
    = {|[{"image_url":"data:image/png;base64,AA"}]|});
  check "meta size hint" (sfield "size" b <> None);
  check "meta conflict"
    (err
       (M.meta_images_body
          (req ~aspect:"1:1"
             ~native:(Json.Object [ ("size", Json.String "1024x1024") ])
             "muse-image"))
    = "Meta native.size replaces aspect; set one or the other");
  (* MiniMax *)
  let b =
    ok (M.minimax_images_body (req ~aspect:"16:9" "image-01-live"))
  in
  check "minimax preset" (sfield "aspect_ratio" b = Some "16:9");
  check "minimax default format" (sfield "response_format" b = Some "base64");
  let b =
    ok
      (M.minimax_images_body
         (req ~images:[ "https://x/a.png" ] "image-01"))
  in
  check "minimax subject"
    (Json.to_string (Option.get (Json.find "subject_reference" b))
    = {|[{"type":"character","image_file":"https://x/a.png"}]|});
  check "minimax one subject"
    (String.length
       (err
          (M.minimax_images_body
             (req ~images:[ "a"; "b" ] "image-01")))
     > 0);
  check "minimax conflict"
    (err
       (M.minimax_images_body
          (req ~aspect:"1:1"
             ~native:(Json.Object [ ("width", Json.Number "1024") ])
             "image-01"))
    = "MiniMax native aspect_ratio, width and height replace aspect and \
       resolution; set one or the other");
  check "minimax live 21:9 unsupported"
    (match M.minimax_images_body (req ~aspect:"21:9" "image-01-live") with
     | Error _ -> true
     | Ok _ -> false);
  print_endline "test_par34 ok"
