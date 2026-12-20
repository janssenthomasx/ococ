(* Verbatim extraction: lib/tui_effects.ml lines 220-242 (base64). *)
let base64 alphabet_input =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let len = String.length alphabet_input in
  let buffer = Buffer.create ((len + 2) / 3 * 4) in
  let rec go i =
    if i < len then begin
      let a = Char.code alphabet_input.[i] in
      let b = if i + 1 < len then Char.code alphabet_input.[i + 1] else 0 in
      let c = if i + 2 < len then Char.code alphabet_input.[i + 2] else 0 in
      Buffer.add_char buffer alphabet.[a lsr 2];
      Buffer.add_char buffer alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buffer
        (if i + 1 < len then alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buffer
        (if i + 2 < len then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buffer
