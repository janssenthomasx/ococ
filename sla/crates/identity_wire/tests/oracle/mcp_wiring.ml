let sha1_hex text =
  let ( &&& ) = Int32.logand in
  let ( ||| ) = Int32.logor in
  let ( ^^^ ) = Int32.logxor in
  let ( <<< ) value bits =
    Int32.logor (Int32.shift_left value bits)
      (Int32.shift_right_logical value (32 - bits))
  in
  let length = String.length text in
  let bit_length = Int64.mul (Int64.of_int length) 8L in
  let padded_length =
    let after_one = length + 1 in
    let rem = after_one mod 64 in
    after_one + (if rem <= 56 then 56 - rem else 120 - rem) + 8
  in
  let message = Bytes.make padded_length '\x00' in
  Bytes.blit_string text 0 message 0 length;
  Bytes.set message length '\x80';
  for i = 0 to 7 do
    Bytes.set message
      (padded_length - 1 - i)
      (Char.chr
         (Int64.to_int
            (Int64.logand (Int64.shift_right_logical bit_length (i * 8)) 0xffL)))
  done;
  let h =
    [|
      0x67452301l; 0xefcdab89l; 0x98badcfel; 0x10325476l; 0xc3d2e1f0l;
    |]
  in
  let w = Array.make 80 0l in
  let byte offset = Char.code (Bytes.get message offset) in
  for chunk = 0 to padded_length / 64 - 1 do
    let base = chunk * 64 in
    for i = 0 to 15 do
      let offset = base + (i * 4) in
      w.(i) <-
        Int32.of_int
          ((byte offset lsl 24)
          lor (byte (offset + 1) lsl 16)
          lor (byte (offset + 2) lsl 8)
          lor byte (offset + 3))
    done;
    for i = 16 to 79 do
      w.(i) <- (w.(i - 3) ^^^ w.(i - 8) ^^^ w.(i - 14) ^^^ w.(i - 16)) <<< 1
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) in
    let d = ref h.(3) and e = ref h.(4) in
    for i = 0 to 79 do
      let f, k =
        if i < 20 then
          ((!b &&& !c) ||| (Int32.lognot !b &&& !d), 0x5a827999l)
        else if i < 40 then (!b ^^^ !c ^^^ !d, 0x6ed9eba1l)
        else if i < 60 then
          ((!b &&& !c) ||| (!b &&& !d) ||| (!c &&& !d), 0x8f1bbcdcl)
        else (!b ^^^ !c ^^^ !d, 0xca62c1d6l)
      in
      let temp =
        Int32.add
          (Int32.add
             (Int32.add (!a <<< 5) f)
             (Int32.add !e k))
          w.(i)
      in
      e := !d;
      d := !c;
      c := !b <<< 30;
      b := !a;
      a := temp
    done;
    h.(0) <- Int32.add h.(0) !a;
    h.(1) <- Int32.add h.(1) !b;
    h.(2) <- Int32.add h.(2) !c;
    h.(3) <- Int32.add h.(3) !d;
    h.(4) <- Int32.add h.(4) !e
  done;
  let buffer = Buffer.create 40 in
  Array.iter (fun value -> Printf.bprintf buffer "%08lx" value) h;
  Buffer.contents buffer

(* index.ts register(): name + NUL + url, so two names for one url
   are distinct logical servers with distinct credential rows. *)
let integration_id ~name ~url =
  "mcp_" ^ String.sub (sha1_hex (name ^ "\x00" ^ url)) 0 16

let oauth_capable = function
  | Mcp.Remote remote ->
      remote.oauth <> Mcp.Oauth_disabled && remote.identity = None
  | Mcp.Local _ -> false

let server_integration_id ?(identities = []) name = function
  | Mcp.Remote remote -> (
      match remote.identity with
      | Some identity -> (
          match List.assoc_opt identity identities with
          | Some (Identity.Oidc _) ->
              Some (integration_id ~name ~url:remote.url)
          | _ -> None)
      | None ->
          if oauth_capable (Mcp.Remote remote) then
            Some (integration_id ~name ~url:remote.url)
          else None)
  | Mcp.Local _ -> None

