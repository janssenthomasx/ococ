(* Mime detection aligned with opencode packages/core/src/mime.ts,
   sharing the container sniffer from
   packages/ai/src/utils/media-type.ts (Media.detectMediaType) so
   attachments, reads and stored blobs agree. *)

let starts_with bytes prefix =
  let len = String.length bytes in
  let rec go i =
    i >= List.length prefix
    || (i < len && Char.code bytes.[i] = List.nth prefix i && go (i + 1))
  in
  go 0

let ascii bytes start stop =
  let len = String.length bytes in
  let stop = min stop len in
  if start >= stop then "" else String.sub bytes start (stop - start)

let contains_sub haystack needle =
  let hlen = String.length haystack and nlen = String.length needle in
  let rec go i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || go (i + 1))
  in
  nlen = 0 || go 0

(* ai/src/utils/media-type.ts detectMediaType *)
let detect_media_type bytes =
  let len = String.length bytes in
  if starts_with bytes [ 0x89; 0x50; 0x4e; 0x47; 0x0d; 0x0a; 0x1a; 0x0a ]
  then Some "image/png"
  else if starts_with bytes [ 0xff; 0xd8; 0xff ] then Some "image/jpeg"
  else if starts_with bytes [ 0x47; 0x49; 0x46; 0x38 ] then Some "image/gif"
  else if len >= 12 && ascii bytes 0 4 = "RIFF" then
    match ascii bytes 8 12 with
    | "WEBP" -> Some "image/webp"
    | "WAVE" -> Some "audio/wav"
    | "AVI " -> Some "video/x-msvideo"
    | _ -> None
  else if
    len >= 12 && ascii bytes 0 4 = "FORM"
    && (ascii bytes 8 12 = "AIFF" || ascii bytes 8 12 = "AIFC")
  then Some "audio/aiff"
  else if starts_with bytes [ 0x25; 0x50; 0x44; 0x46 ] then
    Some "application/pdf"
  else if len >= 12 && ascii bytes 4 8 = "ftyp" then begin
    (* AVIF, HEIC, QuickTime and M4A share MP4's container; the major
       brand tells them apart, and generic HEIF brands list
       avif/avis among the compatible brands that follow the minor
       version. *)
    let brand = ascii bytes 8 12 in
    let box_size =
      (Char.code bytes.[0] lsl 24)
      lor (Char.code bytes.[1] lsl 16)
      lor (Char.code bytes.[2] lsl 8)
      lor Char.code bytes.[3]
    in
    let box_end = min box_size len in
    let compatible =
      let count = (box_end - 16) / 4 in
      List.init (max 0 count) (fun index ->
          ascii bytes (16 + (index * 4)) (20 + (index * 4)))
    in
    let generic = brand = "mif1" || brand = "msf1" in
    if
      brand = "avif" || brand = "avis"
      || (generic && (List.mem "avif" compatible || List.mem "avis" compatible))
    then Some "image/avif"
    else if generic || List.mem brand [ "heic"; "heix"; "hevc"; "hevx" ] then
      Some "image/heic"
    else if brand = "qt  " then Some "video/quicktime"
    else if brand = "M4A " then Some "audio/mp4"
    else Some "video/mp4"
  end
  else if starts_with bytes [ 0x1a; 0x45; 0xdf; 0xa3 ] then
    (* EBML header; its DocType element (ID 0x4282) names WebM or
       Matroska within the first few dozen bytes. *)
    Some
      (if contains_sub (ascii bytes 4 64) "\x42\x82\x88matroska" then
         "video/x-matroska"
       else "video/webm")
  else if
    starts_with bytes [ 0x49; 0x44; 0x33 ]
    && len >= 4
    && Char.code bytes.[3] >= 2
    && Char.code bytes.[3] <= 4
  then Some "audio/mpeg"
  else if len >= 3 && Char.code bytes.[0] = 0xff then begin
    let b1 = Char.code bytes.[1] and b2 = Char.code bytes.[2] in
    (* AAC ADTS: a 12-bit sync and layer bits 00. *)
    if b1 land 0xf6 = 0xf0 then Some "audio/aac"
    else
      (* MPEG audio Layer II or III frame: an 11-bit sync, a defined
         version and a valid bitrate and sample rate. Layer I is
         left out because its header matches a UTF-16LE byte order
         mark. *)
      let layer = (b1 lsr 1) land 0x03 in
      if
        b1 land 0xe0 = 0xe0
        && (b1 lsr 3) land 0x03 <> 1
        && (layer = 1 || layer = 2)
        && b2 lsr 4 <> 0x0f
        && (b2 lsr 2) land 0x03 <> 0x03
      then Some "audio/mpeg"
      else None
  end
  else if starts_with bytes [ 0x4f; 0x67; 0x67; 0x53; 0x00 ] then
    (* An Ogg page; a Theora identification header in the first
       packet marks video. *)
    Some (if ascii bytes 28 35 = "\x80theora" then "video/ogg" else "audio/ogg")
  else if starts_with bytes [ 0x66; 0x4c; 0x61; 0x43 ] then Some "audio/flac"
  else None

let extensions =
  [
    ("png", "image/png");
    ("jpg", "image/jpeg");
    ("jpeg", "image/jpeg");
    ("gif", "image/gif");
    ("webp", "image/webp");
    ("avif", "image/avif");
    ("heic", "image/heic");
    ("heif", "image/heif");
    ("pdf", "application/pdf");
    ("mp4", "video/mp4");
    ("mov", "video/quicktime");
    ("webm", "video/webm");
    ("mkv", "video/x-matroska");
    ("avi", "video/x-msvideo");
    ("mp3", "audio/mpeg");
    ("m4a", "audio/mp4");
    ("wav", "audio/wav");
    ("ogg", "audio/ogg");
    ("flac", "audio/flac");
    ("aac", "audio/aac");
    ("aif", "audio/aiff");
    ("aiff", "audio/aiff");
    ("txt", "text/plain");
    ("md", "text/markdown");
    ("csv", "text/csv");
  ]

let extension_media_type path =
  let dot =
    let rec go i =
      if i < 0 then -1 else if path.[i] = '.' then i else go (i - 1)
    in
    go (String.length path - 1)
  in
  let ext =
    String.lowercase_ascii
      (String.sub path (dot + 1) (String.length path - dot - 1))
  in
  List.assoc_opt ext extensions

(* Media type of a file's contents: sniffed magic bytes, then the
   path's extension. *)
let file_media_type bytes path =
  match detect_media_type bytes with
  | Some _ as found -> found
  | None -> extension_media_type path

let extension_aliases =
  [
    ("audio/mp3", "mp3");
    ("audio/m4a", "m4a");
    ("audio/x-m4a", "m4a");
    ("audio/webm", "webm");
    ("audio/wave", "wav");
    ("audio/x-wav", "wav");
    ("audio/x-flac", "flac");
  ]

(* The bare type, lowercased and without parameters:
   [Application/PDF; name=a.pdf] is [application/pdf]. *)
let essence mime =
  let bare =
    match String.index_opt mime ';' with
    | Some index -> String.sub mime 0 index
    | None -> mime
  in
  let trim s =
    let len = String.length s in
    let start = ref 0 and stop = ref len in
    while
      !start < len
      && (s.[!start] = ' ' || s.[!start] = '\t' || s.[!start] = '\n'
         || s.[!start] = '\r')
    do
      incr start
    done;
    while
      !stop > !start
      && (s.[!stop - 1] = ' ' || s.[!stop - 1] = '\t' || s.[!stop - 1] = '\n'
         || s.[!stop - 1] = '\r')
    do
      decr stop
    done;
    String.sub s !start (!stop - !start)
  in
  String.lowercase_ascii (trim bare)

let media_type_extension media_type =
  let type_ = essence media_type in
  match List.assoc_opt type_ extension_aliases with
  | Some _ as found -> found
  | None ->
      Option.map fst
        (List.find_opt (fun (_, known) -> known = type_) extensions)

(* core/src/mime.ts isText: a sample may end inside a UTF-8
   character (streaming decode), NUL bytes are binary, and more
   than 30% control bytes is binary. *)
let is_text bytes =
  let len = String.length bytes in
  if len = 0 then true
  else if String.contains bytes '\000' then false
  else
    let valid_utf8_prefix =
      let rec go i =
        if i >= len then true
        else
          let c = Char.code bytes.[i] in
          if c < 0x80 then go (i + 1)
          else
            let extra, min_code =
              if c >= 0xc2 && c <= 0xdf then (1, 0x80)
              else if c >= 0xe0 && c <= 0xef then (2, 0x800)
              else if c >= 0xf0 && c <= 0xf4 then (3, 0x10000)
              else (-1, 0)
            in
            if extra < 0 then false
            else if i + extra >= len then
              (* Truncated at the sample end: the continuation bytes
                 present must still be continuation bytes. *)
              let rec cont j =
                j >= len
                || (Char.code bytes.[j] land 0xc0 = 0x80 && cont (j + 1))
              in
              cont (i + 1)
            else
              let rec cont j code =
                if j > extra then
                  code >= min_code && code <= 0x10ffff
                  && not (code >= 0xd800 && code <= 0xdfff)
                  && go (i + extra + 1)
                else
                  let byte = Char.code bytes.[i + j] in
                  byte land 0xc0 = 0x80
                  && cont (j + 1) ((code lsl 6) lor (byte land 0x3f))
              in
              let lead_mask = if extra = 1 then 0x1f else if extra = 2 then 0x0f else 0x07 in
              cont 1 (c land lead_mask)
      in
      go 0
    in
    if not valid_utf8_prefix then false
    else
      let controls = ref 0 in
      String.iter
        (fun c ->
          let code = Char.code c in
          if code < 9 || (code > 13 && code < 32) then incr controls)
        bytes;
      float_of_int !controls /. float_of_int len <= 0.3

let detect_media bytes =
  let len = String.length bytes in
  if starts_with bytes [ 0x89; 0x50; 0x4e; 0x47; 0x0d; 0x0a; 0x1a; 0x0a ]
  then Some "image/png"
  else if starts_with bytes [ 0xff; 0xd8; 0xff ] then Some "image/jpeg"
  else
    let signature = ascii bytes 0 6 in
    if signature = "GIF87a" || signature = "GIF89a" then Some "image/gif"
    else if
      len >= 18
      && starts_with bytes [ 0x42; 0x4d ]
      &&
      let get_u32_le offset =
        Char.code bytes.[offset]
        lor (Char.code bytes.[offset + 1] lsl 8)
        lor (Char.code bytes.[offset + 2] lsl 16)
        lor (Char.code bytes.[offset + 3] lsl 24)
      in
      let pixels = get_u32_le 10 and dib = get_u32_le 14 in
      (* Pixels follow the 14-byte file header and a Windows or OS/2
         DIB header, possibly beyond this sample. *)
      List.mem dib [ 12; 16; 40; 52; 56; 64; 108; 124 ] && pixels >= 14 + dib
    then Some "image/bmp"
    else if starts_with bytes [ 0x25; 0x50; 0x44; 0x46; 0x2d ] then
      Some "application/pdf"
    else if
      starts_with bytes [ 0x52; 0x49; 0x46; 0x46 ]
      && ascii bytes 8 12 = "WEBP"
    then Some "image/webp"
    else
      (* Audio, video and ISO-BMFF images share the model layer's
         sniffer so attachments, reads and stored blobs agree. *)
      match detect_media_type bytes with
      | Some container
        when (String.length container >= 6
              && (String.sub container 0 6 = "audio/"
                  || String.sub container 0 6 = "video/"))
             || container = "image/avif" || container = "image/heic" ->
          Some container
      | _ ->
          (* A PDF header within the first kilobyte, preceded only by
             text, in an otherwise binary sample. *)
          let head = ascii bytes 0 1024 in
          let pdf_at =
            let rec search i =
              if i + 9 > String.length head then None
              else if
                String.sub head i 5 = "%PDF-"
                && head.[i + 5] >= '0' && head.[i + 5] <= '9'
                && head.[i + 6] = '.'
                && head.[i + 7] >= '0' && head.[i + 7] <= '9'
              then
                let rec skip_ws j =
                  if
                    j < String.length head
                    && (head.[j] = ' ' || head.[j] = '\t' || head.[j] = '\n'
                       || head.[j] = '\r' || head.[j] = '\x0b'
                       || head.[j] = '\x0c')
                  then skip_ws (j + 1)
                  else j
                in
                let j = skip_ws (i + 8) in
                if
                  j + 4 < String.length head
                  && head.[j] = '%'
                  && Char.code head.[j + 1] >= 0x80
                  && Char.code head.[j + 2] >= 0x80
                  && Char.code head.[j + 3] >= 0x80
                  && Char.code head.[j + 4] >= 0x80
                then Some i
                else search (i + 1)
              else search (i + 1)
            in
            search 0
          in
          (match pdf_at with
           | Some pdf
             when pdf > 0
                  && is_text (String.sub bytes 0 pdf)
                  && not (is_text bytes) ->
               Some "application/pdf"
           | _ -> None)

let detect bytes =
  match detect_media bytes with
  | Some mime -> mime
  | None -> if is_text bytes then "text/plain" else "application/octet-stream"

let valid_base64 value =
  let len = String.length value in
  len > 0
  && len mod 4 <> 1
  &&
  let rec go i =
    if i >= len then true
    else
      let c = value.[i] in
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c = '+' || c = '/'
      then go (i + 1)
      else if c = '=' then
        (* Only trailing padding, at most two. *)
        len - i <= 2
        && (let rec rest j = j >= len || (value.[j] = '=' && rest (j + 1)) in
            rest i)
      else false
  in
  go 0 && (value.[len - 1] <> '=' || len mod 4 = 0)

let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b' || c = '\x0c'

(* Validates non-empty standard base64 (ignoring ASCII whitespace)
   without copying clean inputs. *)
let is_valid_base64 value =
  if value = "" then false
  else if not (String.exists is_space value) then valid_base64 value
  else
    let buf = Buffer.create (String.length value) in
    String.iter (fun c -> if not (is_space c) then Buffer.add_char buf c) value;
    valid_base64 (Buffer.contents buf)

let base64_decode value =
  let value_of = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | _ -> 0
  in
  let buf = Buffer.create (String.length value * 3 / 4) in
  let len = String.length value in
  let rec go i =
    if i + 4 <= len then begin
      let a = value_of value.[i]
      and b = value_of value.[i + 1]
      and c = value_of value.[i + 2]
      and d = value_of value.[i + 3] in
      Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
      if value.[i + 2] <> '=' then
        Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
      if value.[i + 3] <> '=' then
        Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d));
      go (i + 4)
    end
  in
  go 0;
  Buffer.contents buf

(* Sniffs media magic bytes from the leading 48 decoded bytes of a
   base64 string. *)
let detect_media_from_base64 value =
  let slice s start stop =
    let len = String.length s in
    let stop = min stop len in
    if start >= stop then "" else String.sub s start (stop - start)
  in
  let sample =
    if String.exists is_space (slice value 0 96) then
      let buf = Buffer.create 256 in
      String.iter
        (fun c -> if not (is_space c) then Buffer.add_char buf c)
        (slice value 0 256);
      Buffer.contents buf
    else value
  in
  let head = slice sample 0 64 in
  if String.length head < 4 then None
  else
    detect_media
      (base64_decode
         (String.sub head 0 (String.length head - (String.length head mod 4))))

(* Audio and video formats Gemini, the main model family that
   accepts them, documents. Other containers stay binary files,
   since a stored attachment the provider rejects would fail every
   later request. *)
let audio_video =
  [
    "audio/wav";
    "audio/mpeg";
    "audio/aiff";
    "audio/aac";
    "audio/ogg";
    "audio/flac";
    "audio/mp4";
    "video/mp4";
    "video/mpeg";
    "video/quicktime";
    "video/x-msvideo";
    "video/x-flv";
    "video/webm";
    "video/x-ms-wmv";
    "video/3gpp";
  ]

let is_textual mime =
  mime = ""
  || (String.length mime >= 5 && String.sub mime 0 5 = "text/")
  || mime = "application/json"
  || (String.length mime >= 5
      && String.sub mime (String.length mime - 5) 5 = "+json")
  || mime = "application/xml"
  || (String.length mime >= 4
      && String.sub mime (String.length mime - 4) 4 = "+xml")
  || mime = "application/javascript"
  || mime = "application/x-javascript"
