(* Image normalization, mirroring opencode's Image service.
   Source evidence: packages/core/src/image.ts (limits, errors, host
   resizer contract) and packages/core/src/image/photon-normalize.ts
   (the built-in Photon decision logic) in the original tree, read as
   plain text only.

   The original decodes/resizes/encodes with the Photon WASM module.
   Here ffmpeg is the engine subprocess, the same pattern this codebase
   already uses for curl (provider transport), the sqlite3 CLI
   (persistence), gzip (catalog cache) and ripgrep (glob/grep): the
   decision logic -- limits, passthrough rules, transparency sampling,
   size ladder, encoder order, base64 accounting, error shapes -- is
   transcribed 1:1; only the pixel engine differs (ffmpeg Lanczos
   scaling and PNG/JPEG encoders instead of Photon). When ffmpeg is
   unavailable the result is [Resizer_unavailable], exactly the
   original's fallback when the Photon WASM artifact is missing, so
   callers keep the original image. *)

type limits = {
  auto_resize : bool;
  max_width : int;
  max_height : int;
  max_base64_bytes : int;
}

(* image.ts makeState initial limits. *)
let default_limits =
  {
    auto_resize = true;
    max_width = 2_000;
    max_height = 2_000;
    max_base64_bytes = 5 * 1024 * 1024;
  }

(* Editor.configure: partial limits merge field by field. *)
let configure limits ?auto_resize ?max_width ?max_height ?max_base64_bytes ()
    =
  {
    auto_resize = Option.value auto_resize ~default:limits.auto_resize;
    max_width = Option.value max_width ~default:limits.max_width;
    max_height = Option.value max_height ~default:limits.max_height;
    max_base64_bytes =
      Option.value max_base64_bytes ~default:limits.max_base64_bytes;
  }

(* Config media.image fields (config/plugin/observers.ts image observer):
   auto_resize / max_width / max_height / max_base64_bytes. *)
let limits_of_config_json json =
  let field name =
    match json with
    | Message.Object fields -> List.assoc_opt name fields
    | _ -> None
  in
  let image =
    match field "media" with
    | Some media -> (
        match media with
        | Message.Object fields -> List.assoc_opt "image" fields
        | _ -> None)
    | None -> None
  in
  match image with
  | Some (Message.Object fields) ->
      let bool name =
        match List.assoc_opt name fields with
        | Some (Message.Bool value) -> Some value
        | _ -> None
      in
      let int name =
        match List.assoc_opt name fields with
        | Some (Message.Int value) -> Some value
        | _ -> None
      in
      configure default_limits ?auto_resize:(bool "auto_resize")
        ?max_width:(int "max_width") ?max_height:(int "max_height")
        ?max_base64_bytes:(int "max_base64_bytes") ()
  | _ -> default_limits

type size_error = {
  resource : string;
  width : int;
  height : int;
  bytes : int;
  max_width : int;
  max_height : int;
  max_bytes : int;
}

type error =
  | Resizer_unavailable
  | Decode_error of string (* resource *)
  | Size_error of size_error

(* image.ts error messages, verbatim. *)
let error_message = function
  | Resizer_unavailable -> "Image resizer unavailable"
  | Decode_error resource -> "Image could not be decoded: " ^ resource
  | Size_error e ->
      if e.width <= 0 || e.height <= 0 then
        Printf.sprintf
          "Image %s has base64 size %d, exceeding configured limit %d bytes"
          e.resource e.bytes e.max_bytes
      else
        Printf.sprintf
          "Image %s is %dx%d with base64 size %d, exceeding configured \
           limits %dx%d/%d bytes"
          e.resource e.width e.height e.bytes e.max_width e.max_height
          e.max_bytes

type content = { mime : string; base64 : string }

(* photon-normalize.ts constants. *)
let png_passthrough_max_base64_bytes = 384 * 1024

let small_png_max_pixels = 256 * 256

let jpeg_qualities = [ 80; 70; 55; 40 ]

(* Base64 uses four bytes per three input bytes, including padding. *)
let base64_length bytes = ((bytes + 2) / 3) * 4

(* ---------- base64 (pure) ---------- *)

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode text =
  let n = String.length text in
  let buf = Buffer.create (base64_length n) in
  let rec go i =
    if i < n then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < n then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < n then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf base64_alphabet.[a lsr 2];
      Buffer.add_char buf base64_alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < n then
           base64_alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < n then base64_alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let base64_value c =
  match c with
  | 'A' .. 'Z' -> Char.code c - Char.code 'A'
  | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
  | '0' .. '9' -> Char.code c - Char.code '0' + 52
  | '+' -> 62
  | '/' -> 63
  | _ -> -1

(* Strict enough for the original's base64ToBytes failure path: invalid
   characters or padding yield [None] (a DecodeError upstream). *)
let base64_decode text =
  let n = String.length text in
  if n mod 4 <> 0 then None
  else
    let padding =
      if n >= 2 && text.[n - 1] = '=' && text.[n - 2] = '=' then 2
      else if n >= 1 && text.[n - 1] = '=' then 1
      else 0
    in
    let buf = Buffer.create (n / 4 * 3) in
    let valid = ref true in
    let rec go i =
      if i < n then begin
        let last = i + 4 = n in
        let v j =
          let c = text.[i + j] in
          if c = '=' then
            if last && j >= 4 - padding then 0
            else begin
              valid := false;
              0
            end
          else
            let value = base64_value c in
            if value < 0 then valid := false;
            max 0 value
        in
        let a = v 0 and b = v 1 and c = v 2 and d = v 3 in
        Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
        if not (last && padding = 2) then
          Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
        if not (last && padding >= 1) then
          Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d));
        go (i + 4)
      end
    in
    go 0;
    if !valid then Some (Buffer.contents buf) else None

(* ---------- dimensions (pure header parse) ---------- *)

let be16 s i = (Char.code s.[i] lsl 8) lor Char.code s.[i + 1]

let be32 s i =
  (Char.code s.[i] lsl 24)
  lor (Char.code s.[i + 1] lsl 16)
  lor (Char.code s.[i + 2] lsl 8)
  lor Char.code s.[i + 3]

let le16 s i = Char.code s.[i] lor (Char.code s.[i + 1] lsl 8)

let le24 s i =
  Char.code s.[i] lor (Char.code s.[i + 1] lsl 8) lor (Char.code s.[i + 2] lsl 16)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

(* PNG IHDR / JPEG SOF / GIF logical screen / WebP VP8* / BMP DIB.
   [None] when the header does not carry dimensions; the engine probe
   is the fallback and the decode authority. *)
let dimensions bytes =
  let n = String.length bytes in
  if starts_with bytes "\x89PNG\r\n\x1a\n" && n >= 24 then
    Some (be32 bytes 16, be32 bytes 20)
  else if starts_with bytes "\xff\xd8" then begin
    let rec scan i =
      if i + 9 > n then None
      else if bytes.[i] <> '\xff' then None
      else
        let marker = Char.code bytes.[i + 1] in
        if marker = 0xd8 || marker = 0x01 || (marker >= 0xd0 && marker <= 0xd7)
        then scan (i + 2)
        else
          let length = be16 bytes (i + 2) in
          if
            (marker >= 0xc0 && marker <= 0xcf)
            && marker <> 0xc4 && marker <> 0xc8 && marker <> 0xcc
          then Some (be16 bytes (i + 7), be16 bytes (i + 5))
          else scan (i + 2 + length)
    in
    scan 2
  end
  else if (starts_with bytes "GIF87a" || starts_with bytes "GIF89a") && n >= 10
  then Some (le16 bytes 6, le16 bytes 8)
  else if
    n >= 30 && String.sub bytes 0 4 = "RIFF" && String.sub bytes 8 4 = "WEBP"
  then
    let kind = String.sub bytes 12 4 in
    if kind = "VP8X" then Some (le24 bytes 24 + 1, le24 bytes 27 + 1)
    else if kind = "VP8L" && n >= 25 then
      let bits =
        Char.code bytes.[21]
        lor (Char.code bytes.[22] lsl 8)
        lor (Char.code bytes.[23] lsl 16)
        lor (Char.code bytes.[24] lsl 24)
      in
      Some ((bits land 0x3fff) + 1, ((bits lsr 14) land 0x3fff) + 1)
    else if kind = "VP8 " && n >= 30 then
      Some (le16 bytes 26 land 0x3fff, le16 bytes 28 land 0x3fff)
    else None
  else if starts_with bytes "BM" && n >= 26 then
    let width =
      Char.code bytes.[18]
      lor (Char.code bytes.[19] lsl 8)
      lor (Char.code bytes.[20] lsl 16)
      lor (Char.code bytes.[21] lsl 24)
    in
    let height =
      Char.code bytes.[22]
      lor (Char.code bytes.[23] lsl 8)
      lor (Char.code bytes.[24] lsl 16)
      lor (Char.code bytes.[25] lsl 24)
    in
    Some (width, abs height)
  else None

(* ---------- ffmpeg engine ---------- *)


let ffmpeg_path () =
  match Sys.getenv_opt "OPENCODE_FFMPEG_PATH" with
  | Some path when path <> "" ->
      (try
         Unix.access path [ Unix.X_OK ];
         Some path
       with Unix.Unix_error _ -> None)
  | _ -> (
      let dirs =
        String.split_on_char ':' (Option.value (Sys.getenv_opt "PATH") ~default:"")
      in
      List.find_map
        (fun dir ->
          let candidate = (if dir = "" then "." else dir) ^ "/ffmpeg" in
          try
            Unix.access candidate [ Unix.X_OK ];
            Some candidate
          with Unix.Unix_error _ -> None)
        dirs)

(* Run ffmpeg with [input] on stdin, capture stdout. [None] on spawn
   failure or nonzero exit. *)
let run_ffmpeg args input =
  match ffmpeg_path () with
  | None -> None
  | Some ffmpeg -> (
      try
        let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
        let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
        (* Without close-on-exec the child inherits the write end of
           its own stdin pipe and never sees EOF. *)
        List.iter Unix.set_close_on_exec
          [ stdin_read; stdin_write; stdout_read; stdout_write ];
        let devnull =
          Unix.openfile "/dev/null" [ Unix.O_WRONLY; Unix.O_CLOEXEC ] 0o600
        in
        let pid =
          Unix.create_process ffmpeg
            (Array.of_list (ffmpeg :: "-nostdin" :: "-v" :: "error" :: args))
            stdin_read stdout_write devnull
        in
        Unix.close stdin_read;
        Unix.close stdout_write;
        Unix.close devnull;
        (* Feed input and drain output concurrently via select so a
           large image cannot deadlock on pipe buffers. *)
        Unix.set_nonblock stdin_write;
        Unix.set_nonblock stdout_read;
        let out = Buffer.create 65536 in
        let chunk = Bytes.create 65536 in
        let written = ref 0 in
        let writing = ref true in
        let reading = ref true in
        while !writing || !reading do
          let reads = if !reading then [ stdout_read ] else [] in
          let writes = if !writing then [ stdin_write ] else [] in
          match Unix.select reads writes [] 120.0 with
          | [], [], [] ->
              Unix.kill pid Sys.sigkill;
              writing := false;
              reading := false
          | readable, writable, _ ->
              List.iter
                (fun _ ->
                  match Unix.read stdout_read chunk 0 (Bytes.length chunk) with
                  | 0 -> reading := false
                  | count -> Buffer.add_subbytes out chunk 0 count
                  | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ())
                readable;
              List.iter
                (fun _ ->
                  let remaining = String.length input - !written in
                  if remaining <= 0 then begin
                    Unix.close stdin_write;
                    writing := false
                  end
                  else
                    match
                      Unix.write stdin_write
                        (Bytes.unsafe_of_string input)
                        !written (min remaining 65536)
                    with
                    | count ->
                        written := !written + count;
                        if !written >= String.length input then begin
                          Unix.close stdin_write;
                          writing := false
                        end
                    | exception Unix.Unix_error (Unix.EPIPE, _, _) ->
                        (try Unix.close stdin_write with _ -> ());
                        writing := false
                    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ())
                writable
        done;
        (try Unix.close stdout_read with _ -> ());
        match Unix.waitpid [] pid with
        | _, Unix.WEXITED 0 -> Some (Buffer.contents out)
        | _ -> None
      with Unix.Unix_error _ -> None)

(* Decode to raw RGBA pixels (first frame). *)
let decode_rgba bytes =
  run_ffmpeg
    [
      "-i";
      "pipe:0";
      "-frames:v";
      "1";
      "-f";
      "rawvideo";
      "-pix_fmt";
      "rgba";
      "pipe:1";
    ]
    bytes

(* Validate decodability without materializing pixels. *)
let decodable bytes =
  match
    run_ffmpeg [ "-i"; "pipe:0"; "-frames:v"; "1"; "-f"; "null"; "-" ] bytes
  with
  | Some _ -> true
  | None -> false

(* Encode RGBA pixels at [width]x[height], optionally scaled to
   [target] with Lanczos (photon SamplingFilter.Lanczos3). *)
let encode_rgba ~width ~height ~target ~mime ~quality pixels =
  let scale =
    match target with
    | Some (tw, th) when tw <> width || th <> height ->
        [
          "-vf";
          Printf.sprintf "scale=%d:%d:flags=lanczos" tw th;
        ]
    | _ -> []
  in
  let codec =
    match mime with
    | "image/png" -> [ "-vcodec"; "png" ]
    | _ ->
        (* Photon JPEG quality 0-100 -> ffmpeg mjpeg qscale 2-31. *)
        let qscale =
          max 2 (min 31 (int_of_float (31.0 -. (float_of_int quality *. 0.29))))
        in
        [ "-vcodec"; "mjpeg"; "-q:v"; string_of_int qscale; "-pix_fmt"; "yuvj420p" ]
  in
  run_ffmpeg
    ([
       "-f";
       "rawvideo";
       "-pix_fmt";
       "rgba";
       "-s";
       Printf.sprintf "%dx%d" width height;
       "-i";
       "pipe:0";
       "-frames:v";
       "1";
     ]
    @ scale @ codec @ [ "-f"; "image2pipe"; "pipe:1" ])
    pixels

(* Samples an evenly spaced grid of up to 64x64 pixels
   (photon-normalize hasTransparency, transcribed). *)
let has_transparency pixels width height =
  let columns = min 64 width in
  let rows = min 64 height in
  let transparent = ref 0 in
  for row = 0 to rows - 1 do
    let y = int_of_float ((float_of_int row +. 0.5) *. float_of_int height /. float_of_int rows) in
    for column = 0 to columns - 1 do
      let x =
        int_of_float
          ((float_of_int column +. 0.5) *. float_of_int width
           /. float_of_int columns)
      in
      if Char.code pixels.[(y * width + x) * 4 + 3] < 250 then
        incr transparent
    done
  done;
  float_of_int !transparent /. float_of_int (columns * rows) > 0.05

(* The size ladder from photon-normalize: start at the fit scale, then
   shrink by 0.75 up to 32 distinct sizes. *)
let size_ladder ~width ~height (limits : limits) =
  let scale =
    min 1.0
      (min
         (float_of_int limits.max_width /. float_of_int width)
         (float_of_int limits.max_height /. float_of_int height))
  in
  let first =
    ( max 1 (int_of_float (Float.round (float_of_int width *. scale))),
      max 1 (int_of_float (Float.round (float_of_int height *. scale))) )
  in
  let rec go acc remaining =
    if remaining = 0 then List.rev acc
    else
      let previous = match acc with [] -> first | head :: _ -> head in
      let next =
        if acc = [] then previous
        else
          ( (if fst previous = 1 then 1
             else max 1 (int_of_float (float_of_int (fst previous) *. 0.75))),
            if snd previous = 1 then 1
            else max 1 (int_of_float (float_of_int (snd previous) *. 0.75)) )
      in
      if List.mem next acc then go acc (remaining - 1)
      else go (next :: acc) (remaining - 1)
  in
  go [] 32

(* ---------- normalize (photon-normalize decision logic) ---------- *)

let normalize ~limits ~resource (content : content) =
  match base64_decode content.base64 with
  | None -> Error (Decode_error resource)
  | Some raw when raw = "" -> Error (Decode_error resource)
  | Some raw -> (
      if ffmpeg_path () = None then Error Resizer_unavailable
      else
        match dimensions raw with
        | None ->
            (* No header dimensions: let the engine decide decodability;
               without dimensions the size limits cannot be checked, so
               an undecodable image is a DecodeError and anything else
               is kept subject to the base64 limit. *)
            if not (decodable raw) then Error (Decode_error resource)
            else if String.length content.base64 > limits.max_base64_bytes
            then
              Error
                (Size_error
                   {
                     resource;
                     width = 0;
                     height = 0;
                     bytes = String.length content.base64;
                     max_width = limits.max_width;
                     max_height = limits.max_height;
                     max_bytes = limits.max_base64_bytes;
                   })
            else Ok content
        | Some (width, height) ->
            let bytes = String.length content.base64 in
            let size_err =
              Size_error
                {
                  resource;
                  width;
                  height;
                  bytes;
                  max_width = limits.max_width;
                  max_height = limits.max_height;
                  max_bytes = limits.max_base64_bytes;
                }
            in
            let fits =
              width <= limits.max_width && height <= limits.max_height
              && bytes <= limits.max_base64_bytes
            in
            let small_png =
              bytes <= png_passthrough_max_base64_bytes
              || width * height <= small_png_max_pixels
            in
            if
              fits
              && ((not limits.auto_resize)
                  || content.mime <> "image/png" || small_png)
            then
              (* Photon decodes before deciding Unchanged, so truncated
                 data is a DecodeError even when it would pass through. *)
              if decodable raw then Ok content
              else Error (Decode_error resource)
            else if not limits.auto_resize then Error size_err
            else
              match decode_rgba raw with
              | None -> Error (Decode_error resource)
              | Some pixels ->
                  if String.length pixels < width * height * 4 then
                    Error (Decode_error resource)
                  else
                    let transparent =
                      content.mime <> "image/jpeg"
                      && has_transparency pixels width height
                    in
                    if fits then
                      (* An image that already fits only changes when JPEG
                         makes it smaller. *)
                      if transparent then Ok content
                      else
                        match
                          encode_rgba ~width ~height ~target:None
                            ~mime:"image/jpeg" ~quality:(List.hd jpeg_qualities)
                            pixels
                        with
                        | Some jpeg when base64_length (String.length jpeg) < bytes
                          ->
                            Ok
                              {
                                mime = "image/jpeg";
                                base64 = base64_encode jpeg;
                              }
                        | _ -> Ok content
                    else
                      let sizes = size_ladder ~width ~height limits in
                      let rec try_sizes = function
                        | [] -> Error size_err
                        | (tw, th) :: rest ->
                            let png_encoder = ("image/png", 0) in
                            let jpeg_encoders =
                              List.map (fun q -> ("image/jpeg", q)) jpeg_qualities
                            in
                            let png_first =
                              transparent || tw * th <= small_png_max_pixels
                            in
                            let encoders =
                              if png_first then png_encoder :: jpeg_encoders
                              else jpeg_encoders @ [ png_encoder ]
                            in
                            let rec try_encoders = function
                              | [] -> try_sizes rest
                              | (mime, quality) :: more -> (
                                  match
                                    encode_rgba ~width ~height
                                      ~target:(Some (tw, th)) ~mime ~quality
                                      pixels
                                  with
                                  | Some candidate
                                    when base64_length (String.length candidate)
                                         <= limits.max_base64_bytes ->
                                      Ok
                                        {
                                          mime;
                                          base64 = base64_encode candidate;
                                        }
                                  | _ -> try_encoders more)
                            in
                            try_encoders encoders
                      in
                      try_sizes sizes)

(* Convenience for byte-oriented callers (the read tool): returns the
   normalized mime and raw bytes. *)
let normalize_bytes ~limits ~resource ~mime bytes =
  match
    normalize ~limits ~resource { mime; base64 = base64_encode bytes }
  with
  | Ok result -> (
      match base64_decode result.base64 with
      | Some decoded -> Ok (result.mime, decoded)
      | None -> Error (Decode_error resource))
  | Error error -> Error error

(* tool.ts normalizeImages omission notes, verbatim shape:
   "[N image(s) omitted: could not be decoded.]" /
   "[N image(s) omitted: could not be resized below the image size
   limit.]" *)
let omitted_note ~count = function
  | Decode_error _ ->
      Printf.sprintf "[%d image%s omitted: could not be decoded.]" count
        (if count = 1 then "" else "s")
  | Size_error _ ->
      Printf.sprintf
        "[%d image%s omitted: could not be resized below the image size \
         limit.]"
        count
        (if count = 1 then "" else "s")
  | Resizer_unavailable -> ""
