(* Verbatim extraction: lib/mime.ml lines 391-417 (base64_decode). *)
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
