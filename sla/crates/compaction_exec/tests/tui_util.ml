(* Oracle stub for lib/tui_util.ml: decode / utf8_prefix / utf8_length, verbatim. *)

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
