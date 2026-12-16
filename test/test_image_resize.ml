open Ocaml_opencode_lib

(* Ported from packages/core/test/tool-read.test.ts image cases and
   packages/core/src/image/photon-normalize.ts decision rules.
   Fixture PNGs are generated with the same ffmpeg engine the module
   uses (the original generates them with Photon); assertions mirror
   the original cases: mime, dimensions, base64 limits, omission
   notes, and unchanged passthrough. *)

let pixel_png_b64 =
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="

let make_png width height pixel =
  let pixels = Bytes.create (width * height * 4) in
  for y = 0 to height - 1 do
    for x = 0 to width - 1 do
      for channel = 0 to 3 do
        Bytes.set pixels (((y * width) + x) * 4 + channel)
          (Char.chr (pixel x y channel land 0xff))
      done
    done
  done;
  match
    Image_resize.encode_rgba ~width ~height ~target:None ~mime:"image/png"
      ~quality:0 (Bytes.to_string pixels)
  with
  | Some png -> png
  | None -> failwith "ffmpeg unavailable for fixture generation"

let content_of_png png =
  { Image_resize.mime = "image/png"; base64 = Image_resize.base64_encode png }

let normalize ?(limits = Image_resize.default_limits) content =
  Image_resize.normalize ~limits ~resource:"image.png" content

let expect_ok = function
  | Ok content -> content
  | Error error -> failwith (Image_resize.error_message error)

let () =
  (* tool-read: returns a small PNG as native media (unchanged). *)
  let content =
    { Image_resize.mime = "image/png"; base64 = pixel_png_b64 }
  in
  assert (expect_ok (normalize content) = content);

  (* tool-read: preserves a PNG above the generic text limit as native
     media (256x256 = SMALL_PNG_MAX_PIXELS passthrough). *)
  let noise =
    make_png 256 256 (fun x y channel ->
        let index = ((y * 256) + x) * 4 + channel in
        let h = index * 2654435761 in (h lxor (h lsr 13)) lsr 24 land 0xff)
  in
  let content = content_of_png noise in
  assert (String.length content.base64 > 50 * 1024);
  assert (expect_ok (normalize content) = content);

  (* tool-read: returns the original image when the resizer is
     unavailable (ResizerUnavailableError fallback). *)
  Unix.putenv "OPENCODE_FFMPEG_PATH" "/nonexistent/ffmpeg";
  (match normalize content with
   | Error Image_resize.Resizer_unavailable -> ()
   | _ -> assert false);
  Unix.putenv "OPENCODE_FFMPEG_PATH" "";

  (* tool-read: drops undecodable image data from the outcome. *)
  let truncated =
    { Image_resize.mime = "image/png"; base64 = "iVBORw0KGgo=" }
  in
  (match normalize truncated with
   | Error (Image_resize.Decode_error "image.png") -> ()
   | _ -> assert false);
  assert (
    Image_resize.omitted_note ~count:1 (Image_resize.Decode_error "x")
    = "[1 image omitted: could not be decoded.]");
  assert (
    Image_resize.error_message (Image_resize.Decode_error "x.png")
    = "Image could not be decoded: x.png");

  (* tool-read: drops oversized images when resizing is disabled. *)
  let wide = content_of_png (make_png 16 1 (fun _ _ _ -> 255)) in
  let limits =
    Image_resize.configure Image_resize.default_limits ~auto_resize:false
      ~max_width:4 ()
  in
  (match normalize ~limits wide with
   | Error (Image_resize.Size_error e) ->
       assert (e.width = 16 && e.height = 1 && e.max_width = 4);
       assert (
         Image_resize.omitted_note ~count:1 (Image_resize.Size_error e)
         = "[1 image omitted: could not be resized below the image size \
            limit.]")
   | _ -> assert false);

  (* tool-read: resizes images to configured dimensions. *)
  let limits =
    Image_resize.configure Image_resize.default_limits ~max_width:4 ()
  in
  let resized = expect_ok (normalize ~limits wide) in
  (match Image_resize.base64_decode resized.base64 with
   | Some bytes -> (
       match Image_resize.dimensions bytes with
       | Some (width, height) -> assert (width <= 4 && height <= 2000)
       | None -> assert false)
   | None -> assert false);

  (* tool-read: stores large opaque PNG screenshots as JPEG. *)
  let width = 800 and height = 450 in
  let screenshot =
    content_of_png
      (make_png width height (fun x y channel ->
           if channel = 3 then 255
           else (let h = (((y * width) + x) * 4 + channel) * 2654435761 in (h lxor (h lsr 13)) lsr 24 land 0xff)))
  in
  assert (String.length screenshot.base64 > 384 * 1024);
  let stored = expect_ok (normalize screenshot) in
  assert (stored.mime = "image/jpeg");
  assert (String.length stored.base64 < String.length screenshot.base64);
  (match Image_resize.base64_decode stored.base64 with
   | Some bytes ->
       assert (Image_resize.dimensions bytes = Some (width, height))
   | None -> assert false);

  (* tool-read: keeps fitting PNGs that are small or transparent. *)
  let small =
    content_of_png
      (make_png 500 500 (fun _ y channel ->
           if channel = 3 then 255 else y mod 256))
  in
  assert (String.length small.base64 <= 384 * 1024);
  assert (expect_ok (normalize small) = small);
  let transparent =
    content_of_png
      (make_png 400 400 (fun x y channel ->
           if channel = 3 then (if y < 80 then 0 else 255)
           else (let h = (((y * 400) + x) * 4 + channel) * 2654435761 in (h lxor (h lsr 13)) lsr 24 land 0xff)))
  in
  assert (String.length transparent.base64 > 384 * 1024);
  assert (expect_ok (normalize transparent) = transparent);

  (* tool-read: accepts candidates at the exact base64 limit and
     skips them one byte below. *)
  let limits =
    Image_resize.configure Image_resize.default_limits ~max_width:4
      ~max_base64_bytes:1024 ()
  in
  let candidate = expect_ok (normalize ~limits wide) in
  assert (candidate.mime = "image/png");
  let exact =
    Image_resize.configure limits
      ~max_base64_bytes:(String.length candidate.base64) ()
  in
  assert (expect_ok (normalize ~limits:exact wide) = candidate);
  let below =
    Image_resize.configure limits
      ~max_base64_bytes:(String.length candidate.base64 - 1) ()
  in
  let smaller = expect_ok (normalize ~limits:below wide) in
  assert (String.length smaller.base64 < String.length candidate.base64);

  (* tool-read: drops images that cannot fit max base64 bytes after
     resize attempts. *)
  let limits =
    Image_resize.configure Image_resize.default_limits ~max_base64_bytes:1 ()
  in
  (match
     normalize ~limits
       { Image_resize.mime = "image/png"; base64 = pixel_png_b64 }
   with
   | Error (Image_resize.Size_error _) -> ()
   | _ -> assert false);

  (* image.ts SizeError message shapes. *)
  assert (
    Image_resize.error_message
      (Image_resize.Size_error
         {
           resource = "a.png";
           width = 0;
           height = 0;
           bytes = 10;
           max_width = 2000;
           max_height = 2000;
           max_bytes = 5;
         })
    = "Image a.png has base64 size 10, exceeding configured limit 5 bytes");
  assert (
    Image_resize.error_message
      (Image_resize.Size_error
         {
           resource = "a.png";
           width = 4000;
           height = 3000;
           bytes = 10;
           max_width = 2000;
           max_height = 2000;
           max_bytes = 5;
         })
    = "Image a.png is 4000x3000 with base64 size 10, exceeding configured \
       limits 2000x2000/5 bytes");

  (* config media.image observer fields. *)
  let limits =
    Image_resize.limits_of_config_json
      (Message.Object
         [
           ( "media",
             Message.Object
               [
                 ( "image",
                   Message.Object
                     [
                       ("auto_resize", Message.Bool false);
                       ("max_width", Message.Int 800);
                       ("max_base64_bytes", Message.Int 1234);
                     ] );
               ] );
         ])
  in
  assert (not limits.auto_resize);
  assert (limits.max_width = 800 && limits.max_height = 2000);
  assert (limits.max_base64_bytes = 1234);

  print_endline "test_image_resize ok"
