(* Mirror stub for lib/mime.ml: the surface provider_bedrock
   touches (essence, is_valid_base64, base64_decode), verbatim. *)

let essence mime =
  let bare =
    match String.index_opt mime ';' with
    | Some index -> String.sub mime 0 index
    | None -> mime
  in
  let trim s =
    let len = String.length s in
    let start = ref 0 and stop = ref len in
    while
      !start < len
      && (s.[!start] = ' ' || s.[!start] = '\t' || s.[!start] = '\n'
         || s.[!start] = '\r')
    do
      incr start
    done;
    while
      !stop > !start
      && (s.[!stop - 1] = ' ' || s.[!stop - 1] = '\t' || s.[!stop - 1] = '\n'
         || s.[!stop - 1] = '\r')
    do
      decr stop
    done;
    String.sub s !start (!stop - !start)
  in
  String.lowercase_ascii (trim bare)

let valid_base64 value =
  let len = String.length value in
  len > 0
  && len mod 4 <> 1
  &&
  let rec go i =
    if i >= len then true
    else
      let c = value.[i] in
      if
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || c = '+' || c = '/'
      then go (i + 1)
      else if c = '=' then
        (* Only trailing padding, at most two. *)
        len - i <= 2
        && (let rec rest j = j >= len || (value.[j] = '=' && rest (j + 1)) in
            rest i)
      else false
  in
  go 0 && (value.[len - 1] <> '=' || len mod 4 = 0)

let is_space c =
  c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b' || c = '\x0c'

let is_valid_base64 value =
  if value = "" then false
  else if not (String.exists is_space value) then valid_base64 value
  else
    let buf = Buffer.create (String.length value) in
    String.iter (fun c -> if not (is_space c) then Buffer.add_char buf c) value;
    valid_base64 (Buffer.contents buf)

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
