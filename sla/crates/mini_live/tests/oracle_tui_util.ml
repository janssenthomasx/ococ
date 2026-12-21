(* Tui_util face used by real lib/form_present.ml: only
   [graphemes] (drop_last). Codepoint split; combining/ZWJ
   sequences are a documented GAP vs the real grapheme tables
   (the SLA form_present crate ports the real tables, so the
   differential avoids such text in form-view backspace). *)
let graphemes s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let b = Char.code s.[i] in
      let len =
        if b < 0x80 then 1 else if b < 0xE0 then 2
        else if b < 0xF0 then 3 else 4
      in
      let len = min len (n - i) in
      go (i + len) (String.sub s i len :: acc)
  in
  go 0 []
