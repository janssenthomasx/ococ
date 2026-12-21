(* Face: Tool_edit is_valid_utf8 (real). *)
let is_valid_utf8 s =
  let n = String.length s in
  let cont i = i < n && Char.code s.[i] land 0xC0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else if c >= 0xC2 && c <= 0xDF then cont (i + 1) && go (i + 2)
      else if c = 0xE0 then i + 2 < n && Char.code s.[i + 1] >= 0xA0 && Char.code s.[i + 1] <= 0xBF && cont (i + 2) && go (i + 3)
      else if c >= 0xE1 && c <= 0xEC then cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xED then i + 2 < n && Char.code s.[i + 1] >= 0x80 && Char.code s.[i + 1] <= 0x9F && cont (i + 2) && go (i + 3)
      else if c >= 0xEE && c <= 0xEF then cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xF0 then i + 3 < n && Char.code s.[i + 1] >= 0x90 && Char.code s.[i + 1] <= 0xBF && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c >= 0xF1 && c <= 0xF3 then cont (i + 1) && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c = 0xF4 then i + 3 < n && Char.code s.[i + 1] >= 0x80 && Char.code s.[i + 1] <= 0x8F && cont (i + 2) && cont (i + 3) && go (i + 4)
      else false in
  go 0
