(* Face: Push_crypto scripted agree/seal (real shapes). *)
type agreement = { server_key : string; secret : string }
let b64_decode s =
  let val_of c = match c with 'A'..'Z' -> Char.code c - Char.code 'A' | 'a'..'z' -> Char.code c - Char.code 'a' + 26 | '0'..'9' -> Char.code c - Char.code '0' + 52 | '+' -> 62 | '/' -> 63 | '=' -> 0 | _ -> -1 in
  if String.length s mod 4 <> 0 then None
  else begin
    let buf = Buffer.create (String.length s) in
    let ok = ref true in
    let rec go i = if i + 3 < String.length s then begin
      let a = val_of s.[i] and b = val_of s.[i+1] and c = val_of s.[i+2] and d = val_of s.[i+3] in
      if a < 0 || b < 0 || c < 0 || d < 0 then ok := false
      else begin
        Buffer.add_char buf (Char.chr (((a lsl 2) lor (b lsr 4)) land 0xff));
        if s.[i+2] <> '=' then Buffer.add_char buf (Char.chr ((((b land 15) lsl 4) lor (c lsr 2)) land 0xff));
        if s.[i+3] <> '=' then Buffer.add_char buf (Char.chr ((((c land 3) lsl 6) lor d) land 0xff))
      end;
      go (i+4) end in
    go 0;
    if !ok then Some (Buffer.contents buf) else None
  end
let b64_encode s =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i+1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i+2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf (if i + 1 < String.length s then alphabet.[((b land 15) lsl 2) lor (c lsr 6)] else '=');
      Buffer.add_char buf (if i + 2 < String.length s then alphabet.[c land 63] else '=');
      go (i + 3) end in
  go 0; Buffer.contents buf
let agree ~phone_key ~id =
  match b64_decode phone_key with
  | None -> None
  | Some phone ->
      if b64_encode phone <> phone_key then None
      else if String.length phone <> 65 || phone.[0] <> '\004' then None
      else Some { server_key = b64_encode ("server-key-" ^ id); secret = "secret-" ^ id ^ "-" ^ string_of_int (String.length phone_key) }
let seal ~secret ~id message =
  if secret = "" then None else Some ("box:" ^ id ^ ":" ^ message)
