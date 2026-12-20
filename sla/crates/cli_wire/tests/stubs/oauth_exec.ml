(* Scripted transport/clock env for the Identity stub. *)

type request = {
  meth : string;
  url : string;
  headers : (string * string) list;
  body : string;
}

type response = { status : int; body : string }

type env = {
  now_ms : unit -> int;
  transport : request -> (response, string) result;
}

let base64url_decode text =
  let value_of c =
    if c >= 'A' && c <= 'Z' then Char.code c - Char.code 'A'
    else if c >= 'a' && c <= 'z' then Char.code c - Char.code 'a' + 26
    else if c >= '0' && c <= '9' then Char.code c - Char.code '0' + 52
    else if c = '-' then 62
    else if c = '_' then 63
    else -1
  in
  let buf = Buffer.create (String.length text) in
  let acc = ref 0 and nbits = ref 0 in
  String.iter
    (fun c ->
      let v = value_of c in
      if v >= 0 then begin
        acc := (!acc lsl 6) lor v;
        nbits := !nbits + 6;
        if !nbits >= 8 then begin
          nbits := !nbits - 8;
          Buffer.add_char buf (Char.chr ((!acc lsr !nbits) land 0xff))
        end
      end)
    text;
  Buffer.contents buf
