(* Mirror stub for lib/catalog_fetch.ml (base64 surface,
   copied verbatim). *)

let base64_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode text =
  let length = String.length text in
  let buf = Buffer.create ((length + 2) / 3 * 4) in
  let rec loop i =
    if i < length then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < length then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < length then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf base64_alphabet.[a lsr 2];
      Buffer.add_char buf base64_alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < length then
           base64_alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < length then base64_alphabet.[c land 63] else '=');
      loop (i + 3)
    end
  in
  loop 0;
  Buffer.contents buf

let base64_decode text =
  let value = function
    | 'A' .. 'Z' as c -> Char.code c - Char.code 'A'
    | 'a' .. 'z' as c -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' as c -> Char.code c - Char.code '0' + 52
    | '+' -> 62
    | '/' -> 63
    | '=' -> -1
    | _ -> -2
  in
  let clean =
    let out = Bytes.create (String.length text) in
    let n = String.length text in
    let written = ref 0 in
    let pending_start = ref (-1) in
    let pending_len = ref 0 in
    let at_line_start = ref true in
    for i = 0 to n - 1 do
      let c = text.[i] in
      if c = '\n' then begin
        pending_start := -1;
        pending_len := 0;
        at_line_start := true
      end
      else if c = ' ' || c = '\t' || c = '\r' || c = '\012' then begin
        if not !at_line_start then begin
          if !pending_len = 0 then pending_start := i;
          incr pending_len
        end
      end
      else begin
        if !pending_len > 0 then begin
          Bytes.blit_string text !pending_start out !written !pending_len;
          written := !written + !pending_len;
          pending_len := 0
        end;
        Bytes.set out !written c;
        incr written;
        at_line_start := false
      end
    done;
    Bytes.sub_string out 0 !written
  in
  let length = String.length clean in
  if length mod 4 <> 0 then None
  else
    let buf = Buffer.create (length / 4 * 3) in
    let ok = ref true in
    let rec loop i =
      if i < length && !ok then begin
        let v j = value clean.[i + j] in
        let a, b, c, d = (v 0, v 1, v 2, v 3) in
        if a < 0 || b < 0 || c = -2 || d = -2 then ok := false
        else begin
          Buffer.add_char buf (Char.chr ((a lsl 2) lor (b lsr 4)));
          if c >= 0 then
            Buffer.add_char buf (Char.chr (((b land 15) lsl 4) lor (c lsr 2)));
          if d >= 0 && c >= 0 then
            Buffer.add_char buf (Char.chr (((c land 3) lsl 6) lor d))
        end;
        loop (i + 4)
      end
    in
    loop 0;
    if !ok then Some (Buffer.contents buf) else None
