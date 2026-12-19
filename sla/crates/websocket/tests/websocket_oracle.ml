(* Differential oracle for websocket: drives the real
   lib/websocket.ml (+ Project_id.sha1_hex) over the same
   cases as the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let bool_s b = if b then "true" else "false"

let fnv1a s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c))) 1099511628211L)
    s;
  !h

let bytes_dump s =
  if String.length s <= 200 then esc s
  else
    Printf.sprintf "len:%d:h:%016Lx:head:%s:tail:%s" (String.length s)
      (fnv1a s)
      (esc (String.sub s 0 40))
      (esc (String.sub s (String.length s - 40) 40))

let line2 label value = Printf.printf "%s=%s\n" label value

let big_header_dump frame =
  Printf.sprintf "len:%d:hdr:%s:tail:%s" (String.length frame)
    (esc (String.sub frame 0 10))
    (esc (String.sub frame (String.length frame - 8) 8))

let pattern_bytes n =
  String.init n (fun i -> Char.chr ((i * 37 + 11) mod 251))

let opcode_dump = function
  | Websocket.Continuation -> "Continuation"
  | Websocket.Text -> "Text"
  | Websocket.Binary -> "Binary"
  | Websocket.Close -> "Close"
  | Websocket.Ping -> "Ping"
  | Websocket.Pong -> "Pong"
  | Websocket.Other n -> Printf.sprintf "Other(%d)" n

let frame_dump f =
  Printf.sprintf "fin=%s,op=%s,payload=%s" (bool_s f.Websocket.fin)
    (opcode_dump f.Websocket.opcode)
    (bytes_dump f.Websocket.payload)

let feed_dump = function
  | Websocket.Protocol_error msg -> "Protocol_error(" ^ esc msg ^ ")"
  | Websocket.Frames frames ->
      "Frames["
      ^ string_of_int (List.length frames)
      ^ String.concat "" (List.map (fun f -> ";" ^ frame_dump f) frames)
      ^ "]"

let feed_case label chunks =
  let parser = Websocket.make_parser () in
  let parts =
    List.map (fun chunk -> "|" ^ feed_dump (Websocket.feed parser chunk)) chunks
  in
  Printf.printf "%s%s|pending=%s\n" label (String.concat "" parts)
    (bytes_dump parser.Websocket.pending)

let client_frame ~fin ~opcode ~payload ~len_form =
  let buf = Buffer.create (String.length payload + 14) in
  Buffer.add_char buf (Char.chr ((if fin then 0x80 else 0) lor opcode));
  let len = String.length payload in
  (match len_form with
   | 0 -> Buffer.add_char buf (Char.chr (0x80 lor len))
   | 1 ->
       Buffer.add_char buf (Char.chr 254);
       Buffer.add_char buf (Char.chr (len lsr 8));
       Buffer.add_char buf (Char.chr (len land 0xff))
   | _ ->
       Buffer.add_char buf (Char.chr 255);
       for i = 7 downto 0 do
         Buffer.add_char buf (Char.chr ((len lsr (8 * i)) land 0xff))
       done);
  let mask = [| 17; 34; 51; 68 |] in
  Array.iter (fun m -> Buffer.add_char buf (Char.chr m)) mask;
  String.iteri
    (fun i c ->
      Buffer.add_char buf (Char.chr (Char.code c lxor mask.(i mod 4))))
    payload;
  Buffer.contents buf

let () =
  line2 "b64_empty" (esc (Websocket.base64_encode ""));
  line2 "b64_f" (esc (Websocket.base64_encode "f"));
  line2 "b64_fo" (esc (Websocket.base64_encode "fo"));
  line2 "b64_foo" (esc (Websocket.base64_encode "foo"));
  line2 "b64_foob" (esc (Websocket.base64_encode "foob"));
  line2 "b64_fooba" (esc (Websocket.base64_encode "fooba"));
  line2 "b64_foobar" (esc (Websocket.base64_encode "foobar"));
  line2 "b64_pattern" (bytes_dump (Websocket.base64_encode (pattern_bytes 64)));
  line2 "hex_empty" (esc (Websocket.hex_to_bytes ""));
  line2 "hex_one" (esc (Websocket.hex_to_bytes "0"));
  line2 "hex_zz" (esc (Websocket.hex_to_bytes "zz"));
  line2 "hex_0g" (esc (Websocket.hex_to_bytes "0g"));
  line2 "hex_ff00" (esc (Websocket.hex_to_bytes "FF00"));
  line2 "hex_abc" (esc (Websocket.hex_to_bytes "abc"));
  line2 "hex_mixed" (esc (Websocket.hex_to_bytes "aB3f"));
  line2 "sha_empty" (esc (Project_id.sha1_hex ""));
  line2 "sha_abc" (esc (Project_id.sha1_hex "abc"));
  line2 "sha_fox" (esc (Project_id.sha1_hex "The quick brown fox jumps over the lazy dog"));
  line2 "sha_55" (esc (Project_id.sha1_hex (pattern_bytes 55)));
  line2 "sha_56" (esc (Project_id.sha1_hex (pattern_bytes 56)));
  line2 "sha_64" (esc (Project_id.sha1_hex (pattern_bytes 64)));
  line2 "sha_65" (esc (Project_id.sha1_hex (pattern_bytes 65)));
  line2 "sha_1000" (esc (Project_id.sha1_hex (pattern_bytes 1000)));
  line2 "accept_rfc" (esc (Websocket.accept_key "dGhlIHNhbXBsZSBub25jZQ=="));
  line2 "accept_empty" (esc (Websocket.accept_key ""));
  line2 "handshake" (esc (Websocket.handshake_response "dGhlIHNhbXBsZSBub25jZQ=="));
  line2 "enc_text_empty" (bytes_dump (Websocket.text_frame ""));
  line2 "enc_text_hi" (bytes_dump (Websocket.text_frame "hi"));
  line2 "enc_binary_125" (bytes_dump (Websocket.binary_frame (pattern_bytes 125)));
  line2 "enc_binary_126" (bytes_dump (Websocket.binary_frame (pattern_bytes 126)));
  line2 "enc_binary_127" (bytes_dump (Websocket.binary_frame (pattern_bytes 127)));
  line2 "enc_nofin" (bytes_dump (Websocket.encode_frame ~fin:false Websocket.Text "part"));
  line2 "enc_other3" (bytes_dump (Websocket.encode_frame (Websocket.Other 3) "x"));
  line2 "enc_pong" (bytes_dump (Websocket.pong_frame "pingdata"));
  line2 "enc_binary_65535" (big_header_dump (Websocket.binary_frame (pattern_bytes 65535)));
  line2 "enc_binary_65536" (big_header_dump (Websocket.binary_frame (pattern_bytes 65536)));
  line2 "enc_close_1000" (bytes_dump (Websocket.close_frame 1000));
  line2 "enc_close_1002_reason" (bytes_dump (Websocket.close_frame ~reason:"protocol error" 1002));
  line2 "enc_close_0" (bytes_dump (Websocket.close_frame 0));
  line2 "enc_close_max" (bytes_dump (Websocket.close_frame ~reason:"x" 65535));
  let opt_i64_s = function
    | Some n -> Printf.sprintf "Some(%d)" n
    | None -> "None"
  in
  let close_payload = String.init 3 (fun i -> Char.chr [| 3; 238; 120 |].(i)) in
  line2 "close_code_empty" (opt_i64_s (Websocket.close_code ""));
  line2 "close_code_1" (opt_i64_s (Websocket.close_code (pattern_bytes 1)));
  line2 "close_code_2" (opt_i64_s (Websocket.close_code (String.sub close_payload 0 2)));
  line2 "close_code_3" (opt_i64_s (Websocket.close_code close_payload));
  line2 "opcode_roundtrip"
    (String.concat ","
       (List.init 12 (fun i ->
            string_of_int (Websocket.int_of_opcode (Websocket.opcode_of_int i)))));
  feed_case "feed_text" [ client_frame ~fin:true ~opcode:1 ~payload:"hi" ~len_form:0 ];
  feed_case "feed_empty_chunk" [ "" ];
  feed_case "feed_two_frames"
    [
      client_frame ~fin:true ~opcode:1 ~payload:"a" ~len_form:0
      ^ client_frame ~fin:true ~opcode:2 ~payload:"bc" ~len_form:0;
    ];
  feed_case "feed_unmasked" [ Websocket.text_frame "hi" ];
  feed_case "feed_unmasked_incomplete" [ "\x81\x05h" ];
  let hello = client_frame ~fin:true ~opcode:1 ~payload:"hello" ~len_form:0 in
  feed_case "feed_split"
    [ String.sub hello 0 1; String.sub hello 1 3; String.sub hello 4 7 ];
  feed_case "feed_16bit"
    [ client_frame ~fin:true ~opcode:2 ~payload:(pattern_bytes 300) ~len_form:1 ];
  feed_case "feed_64bit_small"
    [ client_frame ~fin:true ~opcode:1 ~payload:"yo" ~len_form:2 ];
  feed_case "feed_64bit_huge" [ "\x81\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01\x02\x03\x04" ];
  feed_case "feed_64bit_64mib1" [ "\x81\xff\x00\x00\x00\x00\x04\x00\x00\x01\x01\x02\x03\x04" ];
  feed_case "feed_incomplete_ext" [ "\x81\xfe\x00" ];
  let abc16 = client_frame ~fin:true ~opcode:1 ~payload:"abc" ~len_form:1 in
  feed_case "feed_incomplete_ext_then"
    [ "\x81\xfe\x00"; String.sub abc16 3 (String.length abc16 - 3) ];
  feed_case "feed_ping" [ client_frame ~fin:true ~opcode:9 ~payload:"p" ~len_form:0 ];
  feed_case "feed_continuation"
    [
      client_frame ~fin:false ~opcode:1 ~payload:"he" ~len_form:0;
      client_frame ~fin:true ~opcode:0 ~payload:"llo" ~len_form:0;
    ];
  feed_case "feed_other_op" [ client_frame ~fin:true ~opcode:3 ~payload:"z" ~len_form:0 ];
  let rsv =
    let f = client_frame ~fin:true ~opcode:1 ~payload:"r" ~len_form:0 in
    String.init (String.length f) (fun i -> if i = 0 then '\xc1' else f.[i])
  in
  feed_case "feed_rsv" [ rsv ];
  feed_case "feed_zero_payload" [ client_frame ~fin:true ~opcode:1 ~payload:"" ~len_form:0 ];
  feed_case "feed_partial_payload"
    [ String.sub hello 0 8; String.sub hello 8 3 ];
  feed_case "feed_error_then_more"
    [ Websocket.text_frame "hi"; client_frame ~fin:true ~opcode:1 ~payload:"ok" ~len_form:0 ]
