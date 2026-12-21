(* Stub face for lib/fuzzy.ml: codepoints (Tui_util.decode
   verbatim), encode_cp and lowercase_cp verbatim. *)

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

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      go (i + step) (cp :: acc)
  in
  go 0 []

let encode_cp buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

let lowercase_cp cp =
  if cp >= 0x41 && cp <= 0x5A then [ cp + 32 ]
  else if cp = 0x130 then [ 0x69; 0x307 ]
  else if cp >= 0xC0 && cp <= 0xDE && cp <> 0xD7 then [ cp + 32 ]
  else if cp >= 0x100 && cp <= 0x12F && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x132 && cp <= 0x137 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x139 && cp <= 0x148 && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x14A && cp <= 0x177 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp = 0x178 then [ 0xFF ]
  else if cp >= 0x179 && cp <= 0x17E && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x391 && cp <= 0x3A1 then [ cp + 32 ]
  else if cp >= 0x3A3 && cp <= 0x3AB then [ cp + 32 ]
  else if cp >= 0x400 && cp <= 0x40F then [ cp + 80 ]
  else if cp >= 0x410 && cp <= 0x42F then [ cp + 32 ]
  else if cp >= 0xFF21 && cp <= 0xFF3A then [ cp + 32 ]
  else if cp = 0x212A then [ 0x6B ]
  else if cp = 0x212B then [ 0xE5 ]
  else [ cp ]
