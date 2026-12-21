(* Face: Tui_util decode/codepoints (real). *)
let replacement = "\xef\xbf\xbd"
let decode s i =
  let n = String.length s in
  let byte j = Char.code s.[j] in
  let cont j = j < n && byte j >= 0x80 && byte j < 0xC0 in
  let c = byte i in
  if c < 0x80 then (c, 1)
  else if c >= 0xC2 && c < 0xE0 && cont (i + 1) then (((c land 0x1F) lsl 6) lor (byte (i + 1) land 0x3F), 2)
  else if c >= 0xE0 && c < 0xF0 && i + 2 < n && cont (i + 1) && cont (i + 2)
          && (match c with 0xE0 -> byte (i + 1) >= 0xA0 | 0xED -> byte (i + 1) < 0xA0 | _ -> true)
  then (((c land 0x0F) lsl 12) lor ((byte (i + 1) land 0x3F) lsl 6) lor (byte (i + 2) land 0x3F), 3)
  else if c >= 0xF0 && c <= 0xF4 && i + 3 < n && cont (i + 1) && cont (i + 2) && cont (i + 3)
          && (match c with 0xF0 -> byte (i + 1) >= 0x90 | 0xF4 -> byte (i + 1) < 0x90 | _ -> true)
  then (((c land 0x07) lsl 18) lor ((byte (i + 1) land 0x3F) lsl 12) lor ((byte (i + 2) land 0x3F) lsl 6) lor (byte (i + 3) land 0x3F), 4)
  else (0xFFFD, 1)
let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      let text = if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then replacement else String.sub s i step in
      go (i + step) ((cp, text) :: acc) in
  go 0 []
