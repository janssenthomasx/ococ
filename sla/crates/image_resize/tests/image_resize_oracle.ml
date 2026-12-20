(* image_resize oracle: real lib/image_resize.ml with stubbed
   Which_util/Global_paths and a fake ffmpeg (tests/fake_ffmpeg.py)
   implementing the candidate rules shared with the SLA harness. *)

let esc s =
  let b = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let n = Char.code c in
      if n >= 32 && n <= 126 && c <> '\\' && c <> '|' then Buffer.add_char b c
      else Buffer.add_string b (Printf.sprintf "\\x%02x" n))
    s;
  Buffer.contents b

let line tag label value = Printf.printf "%s|%s|%s\n" tag label value
let bstr b = if b then "true" else "false"

let sum_s s =
  let acc = ref 0 in
  String.iter (fun c -> acc := (!acc + Char.code c) mod 1000003) s;
  !acc

let ev = "/home/hatch/workspace/goals/goal/hidden_files/ococ-port-w-evidence/image_resize"
let fake = ev ^ "/fake-ffmpeg"

(* ---- byte builders (mirrored in the harness) ---- *)

let be32 n =
  String.init 4 (fun i -> Char.chr ((n lsr (24 - 8 * i)) land 255))

let be16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 - 8 * i)) land 255))
let le16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * i)) land 255))

let le24 n = String.init 3 (fun i -> Char.chr ((n lsr (8 * i)) land 255))

let le32 n = String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 255))

let filler n = String.make n 'x'

let png_raw w h extra =
  "\137PNG\r\n\026\n" ^ be32 13 ^ "IHDR" ^ be32 w ^ be32 h ^ "\008\006\000\000\000"
  ^ filler extra

let jpeg_raw marker w h pre =
  "\255\216" ^ pre ^ "\255" ^ String.make 1 (Char.chr marker) ^ be16 17 ^ "\008"
  ^ be16 h ^ be16 w ^ filler 10

let gif_raw ver w h = ver ^ le16 w ^ le16 h ^ filler 4

let webp_x w h =
  "RIFF" ^ le32 22 ^ "WEBP" ^ "VP8X" ^ le32 10 ^ filler 4 ^ le24 (w - 1)
  ^ le24 (h - 1)

let webp_l w h =
  let bits = (w - 1) lor ((h - 1) lsl 14) in
  "RIFF" ^ le32 17 ^ "WEBP" ^ "VP8L" ^ le32 5 ^ "\047" ^ le32 bits

let webp_vp8 w h =
  "RIFF" ^ le32 22 ^ "WEBP" ^ "VP8 " ^ le32 10 ^ filler 6 ^ le16 w ^ le16 h

let bmp_raw w h = "BM" ^ filler 16 ^ le32 w ^ le32 h ^ filler 4

let pixels w h mode short =
  let b = Buffer.create (max 0 (w * h * 4)) in
  for y = 0 to h - 1 do
    for x = 0 to w - 1 do
      Buffer.add_char b (Char.chr ((x * 3 + y * 5) mod 256));
      Buffer.add_char b (Char.chr ((x + y) mod 256));
      Buffer.add_char b (Char.chr ((x * 7) mod 256));
      let a =
        match mode with
        | 0 -> 255
        | 1 -> 0
        | 2 -> if (x + y) mod 7 = 0 then 0 else 255
        | 3 -> 250
        | 4 -> 249
        | 5 -> if x * 2 < w then 0 else 255
        | _ -> 255
      in
      Buffer.add_char b (Char.chr a)
    done
  done;
  let s = Buffer.contents b in
  if short && String.length s > 0 then String.sub s 0 (String.length s - 1) else s

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(* ---- pure sections ---- *)

let pure_cases () =
  let enc label s = line "b64enc" label (Image_resize.base64_encode s) in
  enc "e00" "";
  enc "e01" "f";
  enc "e02" "fo";
  enc "e03" "foo";
  enc "e04" "foob";
  enc "e05" "fooba";
  enc "e06" "foobar";
  enc "e07" (String.init 256 Char.chr);
  enc "e08" (String.make 300 'a');
  let dec label s =
    line "b64dec" label
      (match Image_resize.base64_decode s with
       | Some v -> "some:" ^ esc v
       | None -> "none")
  in
  dec "d00" "Zg==";
  dec "d01" "Zm8=";
  dec "d02" "Zm9v";
  dec "d03" "Zm9vYg==";
  dec "d04" "Zm9vYmE=";
  dec "d05" "Zm9vYmFy";
  dec "d06" "Zg";
  dec "d07" "Zg=";
  dec "d08" "Z===";
  dec "d09" "====";
  dec "d10" "Zg==Zg==";
  dec "d11" "Zm9*";
  dec "d12" "Zm 9v";
  dec "d13" "Zm9v\n";
  dec "d14" "Zm9vYg";
  dec "d15" "QQ==QQ==";
  dec "d16" "QQ==QQ";
  dec "d17" "QUJD";
  dec "d18" "QUJDRA==";
  dec "d19" "QUJDREU=";
  dec "d20" "QUJDREVG";
  dec "d21" "/w==";
  dec "d22" "////";
  dec "d23" "AAAA";
  dec "d24" "AA=A";
  dec "d25" "AAA=";
  dec "d26" "";
  List.iter
    (fun n -> line "b64len" (string_of_int n) (string_of_int (Image_resize.base64_length n)))
    [ 0; 1; 2; 3; 4; 5; 100; 393216 ];
  let dims label s =
    line "dims" label
      (match Image_resize.dimensions s with
       | Some (w, h) -> Printf.sprintf "%dx%d" w h
       | None -> "none")
  in
  dims "m00" (png_raw 640 480 0);
  dims "m01" (String.sub (png_raw 640 480 0) 0 23);
  dims "m02" ("X" ^ String.sub (png_raw 640 480 0) 1 28);
  dims "m03" (jpeg_raw 0xc0 320 240 "");
  dims "m04" (jpeg_raw 0xc2 1024 768 "");
  dims "m05" (jpeg_raw 0xc0 10 20 ("\255\196" ^ be16 6 ^ filler 4));
  dims "m06" (jpeg_raw 0xc1 33 44 "\255\208");
  dims "m07" (jpeg_raw 0xc0 50 60 ("\255\224" ^ be16 16 ^ filler 14));
  dims "m08" "\255\216\255\224\000";
  dims "m09" "\255\216X\255\192";
  dims "m10" (jpeg_raw 0xc0 70 80 ("\255\200" ^ be16 4 ^ filler 2));
  dims "m11" (jpeg_raw 0xc0 90 100 ("\255\204" ^ be16 4 ^ filler 2));
  dims "m12" (gif_raw "GIF87a" 16 17);
  dims "m13" (gif_raw "GIF89a" 18 19);
  dims "m14" (String.sub (gif_raw "GIF89a" 18 19) 0 9);
  dims "m15" (webp_x 300 200);
  dims "m16" (webp_l 123 45);
  dims "m17" (webp_vp8 640 480);
  dims "m18" ("RIFF" ^ le32 22 ^ "WEBP" ^ "VP8Z" ^ le32 10 ^ filler 10);
  dims "m19" (String.sub (webp_x 300 200) 0 29);
  dims "m20" (bmp_raw 200 (-150));
  dims "m21" (bmp_raw 200 150);
  dims "m22" (String.sub (bmp_raw 200 150) 0 25);
  dims "m23" "";
  dims "m24" "BM";
  dims "m25" "hello world, no dims here....";
  dims "m26" (png_raw 0 0 0);
  dims "m27" (png_raw 4294967295 7 0);
  let ladder label w h (l : Image_resize.limits) =
    line "ladder" label
      (String.concat ","
         (List.map (fun (tw, th) -> Printf.sprintf "%dx%d" tw th)
            (Image_resize.size_ladder ~width:w ~height:h l)))
  in
  let l0 = Image_resize.default_limits in
  let l2 = { l0 with max_width = 100; max_height = 100; max_base64_bytes = 5000 } in
  ladder "s00" 300 200 l2;
  ladder "s01" 2000 2000 l0;
  ladder "s02" 100 100 l0;
  ladder "s03" 1 1000 l0;
  ladder "s04" 1000 1 l0;
  ladder "s05" 0 0 l0;
  ladder "s06" 5 5 { l0 with max_width = 3; max_height = 3 };
  ladder "s07" 7 7 { l0 with max_width = 2; max_height = 5 };
  ladder "s08" 333 222 l2;
  ladder "s09" 2001 10 l0;
  ladder "s10" 1200 900 { l0 with max_width = 1000; max_height = 1000 };
  ladder "s11" 3 3 l0;
  let transp label px w h =
    line "transp" label (bstr (Image_resize.has_transparency px w h))
  in
  transp "t00" (pixels 4 1 5 false) 4 1;
  transp "t01" (pixels 20 1 2 false) 20 1;
  transp "t02" (pixels 20 1 1 false) 20 1;
  transp "t03" (pixels 1 1 4 false) 1 1;
  transp "t04" (pixels 1 1 3 false) 1 1;
  transp "t05" (pixels 100 100 0 false) 100 100;
  transp "t06" (pixels 100 100 5 false) 100 100;
  transp "t07" (pixels 3 3 1 false) 3 3;
  transp "t08" (pixels 0 5 0 false) 0 5;
  transp "t09" (pixels 5 0 0 false) 5 0;
  transp "t10" (pixels 64 64 2 false) 64 64;
  transp "t11" (pixels 65 65 2 false) 65 65;
  let lim_s (l : Image_resize.limits) =
    Printf.sprintf "%s,%d,%d,%d" (bstr l.auto_resize) l.max_width l.max_height
      l.max_base64_bytes
  in
  let cfg label json = line "cfg" label (lim_s (Image_resize.limits_of_config_json json)) in
  let obj fields = Message.Object fields in
  cfg "c00" (obj []);
  cfg "c01" (obj [ ("media", obj [ ("image", obj [ ("max_width", Message.Int 100) ]) ]) ]);
  cfg "c02"
    (obj
       [
         ( "media",
           obj
             [
               ( "image",
                 obj
                   [
                     ("auto_resize", Message.Bool false);
                     ("max_width", Message.String "x");
                     ("max_height", Message.Float 1.5);
                     ("max_base64_bytes", Message.Int 42);
                   ] );
             ] );
       ]);
  cfg "c03" (obj [ ("media", Message.String "x") ]);
  cfg "c04" (obj [ ("media", obj [ ("image", Message.Int 3) ]) ]);
  cfg "c05"
    (obj
       [
         ( "media",
           obj
             [
               ( "image",
                 obj [ ("max_width", Message.Int 7); ("max_width", Message.Int 9) ] );
             ] );
       ]);
  cfg "c06" (obj [ ("media", obj [ ("image", obj [ ("max_width", Message.Int (-5)) ]) ]) ]);
  cfg "c07" (Message.Array []);
  cfg "c08"
    (obj [ ("media", obj [ ("image", obj [ ("auto_resize", Message.Int 1) ]) ]) ]);
  line "conf" "f00"
    (lim_s (Image_resize.configure l0 ~max_width:5 ()));
  line "conf" "f01"
    (lim_s (Image_resize.configure l0 ~auto_resize:false ~max_base64_bytes:9 ()));
  line "conf" "f02" (lim_s (Image_resize.configure l0 ()));
  let err_s e = esc (Image_resize.error_message e) in
  line "errmsg" "e00" (err_s Image_resize.Resizer_unavailable);
  line "errmsg" "e01" (err_s (Image_resize.Decode_error "img.png"));
  line "errmsg" "e02"
    (err_s
       (Image_resize.Size_error
          {
            resource = "a.jpg";
            width = 0;
            height = 0;
            bytes = 123;
            max_width = 2000;
            max_height = 2000;
            max_bytes = 100;
          }));
  line "errmsg" "e03"
    (err_s
       (Image_resize.Size_error
          {
            resource = "b.png";
            width = 3000;
            height = 100;
            bytes = 999;
            max_width = 2000;
            max_height = 2000;
            max_bytes = 500;
          }));
  line "errmsg" "e04"
    (err_s
       (Image_resize.Size_error
          {
            resource = "c.png";
            width = 5;
            height = 0;
            bytes = 10;
            max_width = 1;
            max_height = 2;
            max_bytes = 3;
          }));
  let note label count e =
    line "note" label (esc (Image_resize.omitted_note ~count e))
  in
  note "o00" 1 (Image_resize.Decode_error "x");
  note "o01" 2 (Image_resize.Decode_error "x");
  note "o02" 0 (Image_resize.Decode_error "x");
  note "o03" 1
    (Image_resize.Size_error
       { resource = "x"; width = 1; height = 1; bytes = 1; max_width = 1; max_height = 1; max_bytes = 1 });
  note "o04" 3
    (Image_resize.Size_error
       { resource = "x"; width = 1; height = 1; bytes = 1; max_width = 1; max_height = 1; max_bytes = 1 });
  note "o05" 5 Image_resize.Resizer_unavailable;
  ()

(* ---- normalize sections ---- *)

let read_trace () =
  let path = ev ^ "/args.log" in
  if not (Sys.file_exists path) then "0:0::"
  else
    let ic = open_in_bin path in
    let s = really_input_string ic (in_channel_length ic) in
    close_in ic;
    let calls = String.split_on_char '\n' s |> List.filter (fun x -> x <> "") in
    Printf.sprintf "%d:%d:%s:%s" (List.length calls) (sum_s s)
      (match calls with [] -> "" | c :: _ -> esc c)
      (match List.rev calls with [] -> "" | c :: _ -> esc c)

let norm_case label ~limits ~resource ~mime ~raw ~b64_override ~ffmpeg ~decodable
    ~decode ~pix ~rules ~default_len =
  (try Sys.remove (ev ^ "/args.log") with _ -> ());
  write_file (ev ^ "/pixels.bin") pix;
  Unix.putenv "IR_ARGS_FILE" (ev ^ "/args.log");
  Unix.putenv "IR_PIXELS" (ev ^ "/pixels.bin");
  Unix.putenv "IR_DECODABLE" (if decodable then "1" else "0");
  Unix.putenv "IR_DECODE" decode;
  Unix.putenv "IR_RULES" rules;
  Unix.putenv "IR_DEFAULT_LEN" (string_of_int default_len);
  (match ffmpeg with
   | `Present -> Unix.putenv "OPENCODE_FFMPEG_PATH" fake
   | `Absent -> Unix.putenv "OPENCODE_FFMPEG_PATH" "/nonexistent/ffmpeg"
   | `Which ->
       Unix.putenv "OPENCODE_FFMPEG_PATH" "";
       Unix.putenv "TG_WHICH" fake
   | `Which_none ->
       Unix.putenv "OPENCODE_FFMPEG_PATH" "";
       Unix.putenv "TG_WHICH" "");
  let b64 =
    match b64_override with Some s -> s | None -> Image_resize.base64_encode raw
  in
  let result =
    Image_resize.normalize ~limits ~resource { mime; base64 = b64 }
  in
  let body =
    match result with
    | Ok c ->
        Printf.sprintf "ok|%s|%d|%d|%s" c.mime (String.length c.base64)
          (sum_s c.base64)
          (esc (String.sub c.base64 0 (min 48 (String.length c.base64))))
    | Error e ->
        let kind =
          match e with
          | Image_resize.Resizer_unavailable -> "unavailable"
          | Image_resize.Decode_error _ -> "decode"
          | Image_resize.Size_error _ -> "size"
        in
        Printf.sprintf "err|%s|%s" kind (esc (Image_resize.error_message e))
  in
  line "norm" label (body ^ "|trace=" ^ read_trace ())

let bytes_case label ~limits ~resource ~mime ~raw ~ffmpeg ~decodable ~decode ~pix
    ~rules ~default_len =
  (try Sys.remove (ev ^ "/args.log") with _ -> ());
  write_file (ev ^ "/pixels.bin") pix;
  Unix.putenv "IR_ARGS_FILE" (ev ^ "/args.log");
  Unix.putenv "IR_PIXELS" (ev ^ "/pixels.bin");
  Unix.putenv "IR_DECODABLE" (if decodable then "1" else "0");
  Unix.putenv "IR_DECODE" decode;
  Unix.putenv "IR_RULES" rules;
  Unix.putenv "IR_DEFAULT_LEN" (string_of_int default_len);
  (match ffmpeg with
   | `Present -> Unix.putenv "OPENCODE_FFMPEG_PATH" fake
   | `Absent -> Unix.putenv "OPENCODE_FFMPEG_PATH" "/nonexistent/ffmpeg"
   | `Which ->
       Unix.putenv "OPENCODE_FFMPEG_PATH" "";
       Unix.putenv "TG_WHICH" fake
   | `Which_none ->
       Unix.putenv "OPENCODE_FFMPEG_PATH" "";
       Unix.putenv "TG_WHICH" "");
  let result = Image_resize.normalize_bytes ~limits ~resource ~mime raw in
  let body =
    match result with
    | Ok (m, bytes) ->
        Printf.sprintf "ok|%s|%d|%d" m (String.length bytes) (sum_s bytes)
    | Error e ->
        let kind =
          match e with
          | Image_resize.Resizer_unavailable -> "unavailable"
          | Image_resize.Decode_error _ -> "decode"
          | Image_resize.Size_error _ -> "size"
        in
        Printf.sprintf "err|%s|%s" kind (esc (Image_resize.error_message e))
  in
  line "bytes" label (body ^ "|trace=" ^ read_trace ())

let norm_cases () =
  let l0 = Image_resize.default_limits in
  let l1 = { l0 with auto_resize = false } in
  let l2 = { l0 with max_width = 100; max_height = 100; max_base64_bytes = 5000 } in
  let l4 = { l0 with max_base64_bytes = 100 } in
  let l5 = { l0 with max_width = 1000; max_height = 1000; max_base64_bytes = 100000 } in
  let small_png = png_raw 100 100 0 in
  norm_case "n00" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:""
    ~b64_override:(Some "!!!") ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n01" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:""
    ~b64_override:(Some "") ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n02" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:""
    ~b64_override:(Some "====") ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n03" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:small_png
    ~b64_override:None ~ffmpeg:`Absent ~decodable:true ~decode:"ok" ~pix:""
    ~rules:"" ~default_len:(-1);
  norm_case "n04" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:""
    ~b64_override:(Some "!!!") ~ffmpeg:`Absent ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n05" ~limits:l0 ~resource:"r.bin" ~mime:"image/png"
    ~raw:"hello world, no dims here...." ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n06" ~limits:l0 ~resource:"r.bin" ~mime:"image/png"
    ~raw:"hello world, no dims here...." ~b64_override:None ~ffmpeg:`Present
    ~decodable:false ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n07" ~limits:l4 ~resource:"r.bin" ~mime:"image/png"
    ~raw:(filler 200) ~b64_override:None ~ffmpeg:`Present ~decodable:true
    ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n08" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:small_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok" ~pix:""
    ~rules:"" ~default_len:(-1);
  norm_case "n09" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:small_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:false ~decode:"ok" ~pix:""
    ~rules:"" ~default_len:(-1);
  let big_png = png_raw 1000 1000 400000 in
  norm_case "n10" ~limits:l0 ~resource:"big.png" ~mime:"image/png" ~raw:big_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1000 1000 0 false) ~rules:"image/jpeg:80:0:0:1000"
    ~default_len:(-1);
  norm_case "n11" ~limits:l0 ~resource:"big.png" ~mime:"image/png" ~raw:big_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1000 1000 1 false) ~rules:"image/jpeg:80:0:0:1000"
    ~default_len:(-1);
  norm_case "n12" ~limits:l0 ~resource:"big.png" ~mime:"image/png" ~raw:big_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1000 1000 0 false) ~rules:"image/jpeg:80:0:0:600000"
    ~default_len:(-1);
  norm_case "n13" ~limits:l0 ~resource:"big.png" ~mime:"image/png" ~raw:big_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1000 1000 0 false) ~rules:"" ~default_len:(-1);
  norm_case "n14" ~limits:l0 ~resource:"big.jpg" ~mime:"image/jpeg"
    ~raw:(jpeg_raw 0xc0 1000 1000 "") ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n15" ~limits:l1 ~resource:"big.png" ~mime:"image/png" ~raw:big_png
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok" ~pix:""
    ~rules:"" ~default_len:(-1);
  norm_case "n16" ~limits:l1 ~resource:"wide.png" ~mime:"image/png"
    ~raw:(png_raw 3000 1000 0) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  let mid = png_raw 300 200 0 in
  norm_case "n17" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false)
    ~rules:"image/png:0:0:0:100000;image/jpeg:80:0:0:3000" ~default_len:(-1);
  norm_case "n18" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false) ~rules:"image/png:0:0:0:3000"
    ~default_len:(-1);
  norm_case "n19" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false)
    ~rules:
      "image/png:0:0:0:100000;image/jpeg:80:0:0:100000;image/jpeg:70:0:0:100000;image/jpeg:55:0:0:100000;image/jpeg:40:0:0:3000"
    ~default_len:(-1);
  norm_case "n20" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false)
    ~rules:
      "image/png:0:100:67:100000;image/jpeg:80:100:67:100000;image/jpeg:70:100:67:100000;image/jpeg:55:100:67:100000;image/jpeg:40:100:67:100000"
    ~default_len:3000;
  norm_case "n21" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false) ~rules:"" ~default_len:(-1);
  norm_case "n22" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"fail"
    ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n23" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 true) ~rules:"" ~default_len:(-1);
  let wide = png_raw 1200 900 0 in
  norm_case "n24" ~limits:l5 ~resource:"wide.png" ~mime:"image/png" ~raw:wide
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1200 900 2 false) ~rules:"image/png:0:0:0:50000"
    ~default_len:(-1);
  norm_case "n25" ~limits:l5 ~resource:"wide.png" ~mime:"image/png" ~raw:wide
    ~b64_override:None ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 1200 900 0 false) ~rules:"image/jpeg:80:0:0:50000"
    ~default_len:(-1);
  norm_case "n26" ~limits:l5 ~resource:"wide.jpg" ~mime:"image/jpeg"
    ~raw:(jpeg_raw 0xc0 1200 900 "") ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:(pixels 1200 900 1 false)
    ~rules:"image/jpeg:80:0:0:50000" ~default_len:(-1);
  norm_case "n27" ~limits:l0 ~resource:"zero.png" ~mime:"image/png"
    ~raw:(png_raw 0 100 0) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n28" ~limits:l4 ~resource:"zero.png" ~mime:"image/png"
    ~raw:(png_raw 0 0 200) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"image/png:0:0:0:10"
    ~default_len:(-1);
  norm_case "n29" ~limits:l0 ~resource:"p.jpg" ~mime:"image/jpeg"
    ~raw:(jpeg_raw 0xc2 640 480 "") ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n30" ~limits:l0 ~resource:"g.gif" ~mime:"image/gif"
    ~raw:(gif_raw "GIF89a" 50 50) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n31" ~limits:l0 ~resource:"w.webp" ~mime:"image/webp"
    ~raw:(webp_x 3000 100) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:(pixels 3000 100 0 false)
    ~rules:"image/jpeg:80:0:0:4000" ~default_len:(-1);
  norm_case "n32" ~limits:l0 ~resource:"b.bmp" ~mime:"image/bmp"
    ~raw:(bmp_raw 200 (-150)) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n36" ~limits:l4 ~resource:"s.png" ~mime:"image/png"
    ~raw:(png_raw 100 100 200) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:(pixels 100 100 0 false)
    ~rules:"image/png:0:0:0:100000;image/jpeg:80:0:0:60" ~default_len:(-1);
  norm_case "n37" ~limits:l2 ~resource:"s.png" ~mime:"image/png"
    ~raw:(png_raw 333 222 0) ~b64_override:None ~ffmpeg:`Present
    ~decodable:true ~decode:"ok" ~pix:(pixels 333 222 0 false)
    ~rules:"image/png:0:0:0:10" ~default_len:(-1);
  norm_case "n39" ~limits:l0 ~resource:"my img \195\169.png" ~mime:"image/png"
    ~raw:"" ~b64_override:(Some "!!!") ~ffmpeg:`Present ~decodable:true
    ~decode:"ok" ~pix:"" ~rules:"" ~default_len:(-1);
  norm_case "n40" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:small_png
    ~b64_override:None ~ffmpeg:`Which ~decodable:true ~decode:"ok" ~pix:""
    ~rules:"" ~default_len:(-1);
  norm_case "n41" ~limits:l0 ~resource:"r.png" ~mime:"image/png" ~raw:small_png
    ~b64_override:None ~ffmpeg:`Which_none ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  bytes_case "b00" ~limits:l0 ~resource:"r.png" ~mime:"image/png"
    ~raw:(png_raw 10 10 0) ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  bytes_case "b01" ~limits:l0 ~resource:"r.png" ~mime:"image/png"
    ~raw:(png_raw 10 10 0) ~ffmpeg:`Absent ~decodable:true ~decode:"ok"
    ~pix:"" ~rules:"" ~default_len:(-1);
  bytes_case "b02" ~limits:l0 ~resource:"big.png" ~mime:"image/png"
    ~raw:(png_raw 300 300 400000) ~ffmpeg:`Present ~decodable:true
    ~decode:"ok" ~pix:(pixels 300 300 0 false)
    ~rules:"image/jpeg:80:0:0:1000" ~default_len:(-1);
  bytes_case "b03" ~limits:l2 ~resource:"mid.png" ~mime:"image/png" ~raw:mid
    ~ffmpeg:`Present ~decodable:true ~decode:"ok"
    ~pix:(pixels 300 200 0 false) ~rules:"image/png:0:0:0:3000"
    ~default_len:(-1);
  ()

let () =
  pure_cases ();
  norm_cases ()
