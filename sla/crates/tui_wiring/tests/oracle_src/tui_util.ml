let timing_log label start =
  Twlog.logf "tui_util.timing_log label=%s start=%s" (Twlog.esc label)
    (Twlog.float_bits start)
let abbreviate_home ~home path =
  Twlog.logf "tui_util.abbreviate_home home=%s path=%s" (Twlog.esc home)
    (Twlog.esc path);
  if home <> "" && String.length path >= String.length home
     && String.sub path 0 (String.length home) = home then
    "~" ^ String.sub path (String.length home)
            (String.length path - String.length home)
  else path
(* width: codepoint count, wide ranges simplified to the scripted
   face (tests use ASCII + a few wide glyphs counted 2) *)
let decode s i =
  let c = Char.code s.[i] in
  if c < 0x80 then (c, 1)
  else if c < 0xE0 && i+1 < String.length s then
    (((c land 0x1F) lsl 6) lor (Char.code s.[i+1] land 0x3F), 2)
  else if c < 0xF0 && i+2 < String.length s then
    (((c land 0x0F) lsl 12) lor ((Char.code s.[i+1] land 0x3F) lsl 6)
     lor (Char.code s.[i+2] land 0x3F), 3)
  else if i+3 < String.length s then
    (((c land 0x07) lsl 18) lor ((Char.code s.[i+1] land 0x3F) lsl 12)
     lor ((Char.code s.[i+2] land 0x3F) lsl 6)
     lor (Char.code s.[i+3] land 0x3F), 4)
  else (c, 1)
let cp_width cp =
  if cp < 32 || (cp >= 0x7f && cp < 0xa0) then 0
  else if (cp >= 0x1100 && cp <= 0x115F) || (cp >= 0x2E80 && cp <= 0xA4CF)
       || (cp >= 0xAC00 && cp <= 0xD7A3) || (cp >= 0xF900 && cp <= 0xFAFF)
       || (cp >= 0xFE30 && cp <= 0xFE6F) || (cp >= 0xFF00 && cp <= 0xFF60)
       || (cp >= 0x1F300 && cp <= 0x1FAFF) || cp = 0x25D0 then 2
  else 1
let string_width s =
  let i = ref 0 and w = ref 0 in
  while !i < String.length s do
    let cp, len = decode s !i in
    w := !w + cp_width cp; i := !i + len
  done; !w
let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let i = ref 0 in
  while !i < String.length s do
    if s.[!i] = '\027' && !i+1 < String.length s && s.[!i+1] = '[' then begin
      i := !i + 2;
      while !i < String.length s
            && not (s.[!i] >= '@' && s.[!i] <= '~') do incr i done;
      if !i < String.length s then incr i
    end else begin Buffer.add_char buf s.[!i]; incr i end
  done; Buffer.contents buf
