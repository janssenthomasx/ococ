(* Tui_util codepoint face: lib/tui_util.ml lines 101-259 verbatim
   (decode, replacement, truncated_tail, utf8_sanitize, utf8_prefix,
   utf8_length, utf8_byte_prefix, codepoints). push_sender reaches
   only Tui_util.codepoints; the full module pulls Notty/TUI deps
   absent here. *)
let decode s i =
  let n = String.length s in
  let byte j = Char.code s.[j] in
  let cont j = j < n && byte j >= 0x80 && byte j < 0xC0 in
  let c = byte i in
  if c < 0x80 then (c, 1)
  else if c >= 0xC2 && c < 0xE0 && cont (i + 1) then
    (((c land 0x1F) lsl 6) lor (byte (i + 1) land 0x3F), 2)
  else if
    c >= 0xE0 && c < 0xF0 && i + 2 < n && cont (i + 1) && cont (i + 2)
    && (match c with
       | 0xE0 -> byte (i + 1) >= 0xA0
       | 0xED -> byte (i + 1) < 0xA0
       | _ -> true)
  then
    ( ((c land 0x0F) lsl 12)
      lor ((byte (i + 1) land 0x3F) lsl 6)
      lor (byte (i + 2) land 0x3F),
      3 )
  else if
    c >= 0xF0 && c <= 0xF4 && i + 3 < n && cont (i + 1) && cont (i + 2)
    && cont (i + 3)
    && (match c with
       | 0xF0 -> byte (i + 1) >= 0x90
       | 0xF4 -> byte (i + 1) < 0x90
       | _ -> true)
  then
    ( ((c land 0x07) lsl 18)
      lor ((byte (i + 1) land 0x3F) lsl 12)
      lor ((byte (i + 2) land 0x3F) lsl 6)
      lor (byte (i + 3) land 0x3F),
      4 )
  else (0xFFFD, 1)

let replacement = "\239\191\189" (* U+FFFD *)

(* Is the tail starting at [i] a truncated prefix of a well-formed
   sequence (lead byte plus only valid continuations, cut off by
   end of string)? Streaming renders drop it instead of flashing
   U+FFFD for a character whose remaining bytes arrive next frame. *)
let truncated_tail s i =
  let n = String.length s in
  let c = Char.code s.[i] in
  let need =
    if c >= 0xC2 && c < 0xE0 then 2
    else if c >= 0xE0 && c < 0xF0 then 3
    else if c >= 0xF0 && c <= 0xF4 then 4
    else 0
  in
  need > 0 && i + need > n
  &&
  let rec valid_prefix j =
    if j >= n then true
    else
      let b = Char.code s.[j] in
      b >= 0x80 && b < 0xC0
      && (j > i + 1
          ||
          match c with
          | 0xE0 -> b >= 0xA0
          | 0xED -> b < 0xA0
          | 0xF0 -> b >= 0x90
          | 0xF4 -> b < 0x90
          | _ -> true)
      && valid_prefix (j + 1)
  in
  valid_prefix (i + 1)

(* Well-formed copy of [s]: invalid bytes become U+FFFD (one per
   byte, TextDecoder shape), a truncated tail sequence is dropped. *)
let utf8_sanitize s =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then begin
      let cp, step = decode s i in
      if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then begin
        if truncated_tail s i then
          (* drop the whole partial character, continuations too *)
          go n
        else begin
          Buffer.add_string buf replacement;
          go (i + 1)
        end
      end
      else begin
        Buffer.add_substring buf s i step;
        go (i + step)
      end
    end
  in
  go 0;
  Buffer.contents buf

(* First [count] code points (JS slice semantics for BMP text);
   never cuts a multi-byte character. Invalid bytes count as one
   U+FFFD each and are replaced in the output. *)
let utf8_prefix s count =
  if count <= 0 then ""
  else
    let n = String.length s in
    let buf = Buffer.create (min n (count * 2)) in
    let rec go i kept =
      if i < n && kept < count then begin
        let cp, step = decode s i in
        if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
          Buffer.add_string buf replacement
        else Buffer.add_substring buf s i step;
        go (i + step) (kept + 1)
      end
    in
    go 0 0;
    Buffer.contents buf

let utf8_length s =
  let n = String.length s in
  let rec go i count =
    if i >= n then count
    else
      let _, step = decode s i in
      go (i + step) (count + 1)
  in
  go 0 0

(* Longest well-formed prefix within [max] bytes (byte budgets:
   output caps); a character straddling the budget is dropped
   whole rather than cut. *)
let utf8_byte_prefix s max =
  if max <= 0 then ""
  else
    let n = min (String.length s) max in
    let buf = Buffer.create n in
    let rec go i =
      if i < n then begin
        let cp, step = decode s i in
        if i + step <= n then begin
          if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
            Buffer.add_string buf replacement
          else Buffer.add_substring buf s i step;
          go (i + step)
        end
      end
    in
    go 0;
    Buffer.contents buf

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      let text =
        if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
          replacement
        else String.sub s i step
      in
      go (i + step) ((cp, text) :: acc)
  in
  go 0 []
