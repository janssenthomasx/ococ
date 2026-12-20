(* Stub face for lib/http_server.ml: only trim and base64_decode
   are used by pty.ml. Bodies copied from the original. *)

let trim s =
  let len = String.length s in
  let rec start i = if i < len && (s.[i] = ' ' || s.[i] = '\t') then start (i + 1) else i in
  let rec stop i =
    if i > 0 && (s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r')
    then stop (i - 1)
    else i
  in
  let a = start 0 and b = stop len in
  if b <= a then "" else String.sub s a (b - a)

let base64_decode s =
  let table =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let value c =
    match String.index_opt table c with Some i -> i | None -> -1
  in
  let clean =
    String.to_seq s
    |> Seq.filter (fun c -> c <> '=' && c <> '\n' && c <> '\r' && c <> ' ')
    |> String.of_seq
  in
  let buf = Buffer.create (String.length clean * 3 / 4 + 3) in
  let rec go i acc bits =
    if i >= String.length clean then Some (Buffer.contents buf)
    else
      let v = value clean.[i] in
      if v < 0 then None
      else begin
        let acc = (acc lsl 6) lor v and bits = bits + 6 in
        if bits >= 8 then begin
          let bits = bits - 8 in
          Buffer.add_char buf (Char.chr ((acc lsr bits) land 0xff));
          go (i + 1) (acc land ((1 lsl bits) - 1)) bits
        end
        else go (i + 1) acc bits
      end
  in
  go 0 0 0
