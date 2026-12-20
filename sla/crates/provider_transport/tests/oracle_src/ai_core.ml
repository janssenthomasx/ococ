(* Ai_core stub: sanitize_surrogates verbatim from lib/ai_core.ml;
   Request_encoding.compress scripted (mode 1 = success with the
   deterministic ENC<enc>: transform both sides share). *)
let add_utf8 buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xc0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xe0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xf0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3f)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3f)))
  end

let sanitize_surrogates s =
  let len = String.length s in
  let buf = Buffer.create len in
  let decode i =
    let b0 = Char.code s.[i] in
    if b0 < 0x80 then Some (b0, 1)
    else if b0 land 0xe0 = 0xc0 && i + 1 < len then
      Some (((b0 land 0x1f) lsl 6) lor (Char.code s.[i + 1] land 0x3f), 2)
    else if b0 land 0xf0 = 0xe0 && i + 2 < len then
      Some
        ( ((b0 land 0x0f) lsl 12)
          lor ((Char.code s.[i + 1] land 0x3f) lsl 6)
          lor (Char.code s.[i + 2] land 0x3f),
          3 )
    else if b0 land 0xf8 = 0xf0 && i + 3 < len then
      Some
        ( ((b0 land 0x07) lsl 18)
          lor ((Char.code s.[i + 1] land 0x3f) lsl 12)
          lor ((Char.code s.[i + 2] land 0x3f) lsl 6)
          lor (Char.code s.[i + 3] land 0x3f),
          4 )
    else None
  in
  let rec go i =
    if i < len then
      match decode i with
      | None ->
          Buffer.add_char buf s.[i];
          go (i + 1)
      | Some (cp, width) ->
          if cp >= 0xd800 && cp <= 0xdbff then
            match if i + width < len then decode (i + width) else None with
            | Some (lo, width2) when lo >= 0xdc00 && lo <= 0xdfff ->
                add_utf8 buf
                  (0x10000 + ((cp - 0xd800) lsl 10) + (lo - 0xdc00));
                go (i + width + width2)
            | _ ->
                add_utf8 buf 0xfffd;
                go (i + width)
          else if cp >= 0xdc00 && cp <= 0xdfff then begin
            add_utf8 buf 0xfffd;
            go (i + width)
          end
          else begin
            Buffer.add_substring buf s i width;
            go (i + width)
          end
  in
  go 0;
  Buffer.contents buf

module Request_encoding = struct
  type t = Zstd | Gzip | None_encoding

  let to_string = function
    | Zstd -> "zstd"
    | Gzip -> "gzip"
    | None_encoding -> "none"

  let mode = ref 0

  let compress text = function
    | None | Some None_encoding -> None
    | Some enc ->
        if !mode = 1 then
          Some (enc, "ENC<" ^ to_string enc ^ ">:" ^ text)
        else None
end
