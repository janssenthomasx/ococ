(* WebSocket transport (RFC 6455) for the PTY connect routes.
   The original serves these through Effect's Socket upgrade
   (packages/server/src/handlers/pty.ts, persistent-pty.ts,
   pty-socket.ts): outbound frames are raw terminal chunks (binary)
   or JSON control text, inbound frames are terminal input, and
   either side closing ends the connection with every exit detaching.
   This module is only the wire codec: handshake accept key, frame
   encoding, and an incremental frame parser. *)

let guid = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

let base64_encode s =
  let alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
  in
  let buf = Buffer.create ((String.length s + 2) / 3 * 4) in
  let rec go i =
    if i < String.length s then begin
      let a = Char.code s.[i] in
      let b = if i + 1 < String.length s then Char.code s.[i + 1] else 0 in
      let c = if i + 2 < String.length s then Char.code s.[i + 2] else 0 in
      Buffer.add_char buf alphabet.[a lsr 2];
      Buffer.add_char buf alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      Buffer.add_char buf
        (if i + 1 < String.length s then
           alphabet.[((b land 15) lsl 2) lor (c lsr 6)]
         else '=');
      Buffer.add_char buf
        (if i + 2 < String.length s then alphabet.[c land 63] else '=');
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let hex_to_bytes hex =
  let value c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> 0
  in
  String.init (String.length hex / 2) (fun i ->
      Char.chr ((value hex.[2 * i] lsl 4) lor value hex.[(2 * i) + 1]))

let accept_key key =
  base64_encode (hex_to_bytes (Project_id.sha1_hex (key ^ guid)))

let handshake_response key =
  "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: \
   Upgrade\r\nSec-WebSocket-Accept: "
  ^ accept_key key ^ "\r\n\r\n"

type opcode = Continuation | Text | Binary | Close | Ping | Pong | Other of int

let opcode_of_int = function
  | 0 -> Continuation
  | 1 -> Text
  | 2 -> Binary
  | 8 -> Close
  | 9 -> Ping
  | 10 -> Pong
  | n -> Other n

let int_of_opcode = function
  | Continuation -> 0
  | Text -> 1
  | Binary -> 2
  | Close -> 8
  | Ping -> 9
  | Pong -> 10
  | Other n -> n

type frame = { fin : bool; opcode : opcode; payload : string }

(* Server frames are unmasked; payload lengths use the 7/16/64-bit
   forms. *)
let encode_frame ?(fin = true) opcode payload =
  let len = String.length payload in
  let buf = Buffer.create (len + 10) in
  Buffer.add_char buf
    (Char.chr ((if fin then 0x80 else 0) lor int_of_opcode opcode));
  if len < 126 then Buffer.add_char buf (Char.chr len)
  else if len <= 0xffff then begin
    Buffer.add_char buf (Char.chr 126);
    Buffer.add_char buf (Char.chr (len lsr 8));
    Buffer.add_char buf (Char.chr (len land 0xff))
  end
  else begin
    Buffer.add_char buf (Char.chr 127);
    for i = 7 downto 0 do
      Buffer.add_char buf (Char.chr ((len lsr (8 * i)) land 0xff))
    done
  end;
  Buffer.add_string buf payload;
  Buffer.contents buf

let text_frame payload = encode_frame Text payload
let binary_frame payload = encode_frame Binary payload
let pong_frame payload = encode_frame Pong payload

let close_frame ?(reason = "") code =
  let payload =
    String.make 2 '\x00' |> Bytes.of_string |> fun bytes ->
    Bytes.set bytes 0 (Char.chr (code lsr 8));
    Bytes.set bytes 1 (Char.chr (code land 0xff));
    Bytes.to_string bytes ^ reason
  in
  encode_frame Close payload

let close_code payload =
  if String.length payload >= 2 then
    Some ((Char.code payload.[0] lsl 8) lor Char.code payload.[1])
  else None

(* Incremental parser: feed raw bytes, get complete frames. Client
   frames must be masked (RFC 6455 §5.3); unmasked input is a
   protocol error the caller answers with close 1002. *)
type parser = { mutable pending : string }

let make_parser () = { pending = "" }

type feed_result = Frames of frame list | Protocol_error of string

let feed parser chunk =
  let data = parser.pending ^ chunk in
  let len = String.length data in
  let rec go offset acc =
    if len - offset < 2 then begin
      parser.pending <- String.sub data offset (len - offset);
      Frames (List.rev acc)
    end
    else
      let b0 = Char.code data.[offset] in
      let b1 = Char.code data.[offset + 1] in
      let fin = b0 land 0x80 <> 0 in
      let opcode = opcode_of_int (b0 land 0x0f) in
      let masked = b1 land 0x80 <> 0 in
      let short_len = b1 land 0x7f in
      let header_len, payload_len =
        if short_len < 126 then (2, short_len)
        else if short_len = 126 then
          if len - offset < 4 then (-1, 0)
          else
            ( 4,
              (Char.code data.[offset + 2] lsl 8)
              lor Char.code data.[offset + 3] )
        else if len - offset < 10 then (-1, 0)
        else
          let value = ref 0 in
          for i = 0 to 7 do
            value := (!value lsl 8) lor Char.code data.[offset + 2 + i]
          done;
          (10, !value)
      in
      if header_len < 0 then begin
        parser.pending <- String.sub data offset (len - offset);
        Frames (List.rev acc)
      end
      else if not masked then Protocol_error "unmasked client frame"
      else if payload_len < 0 || payload_len > 64 * 1024 * 1024 then
        Protocol_error "frame too large"
      else
        let mask_offset = offset + header_len in
        let payload_offset = mask_offset + 4 in
        if len < payload_offset + payload_len then begin
          parser.pending <- String.sub data offset (len - offset);
          Frames (List.rev acc)
        end
        else begin
          let payload =
            String.init payload_len (fun i ->
                Char.chr
                  (Char.code data.[payload_offset + i]
                  lxor Char.code data.[mask_offset + (i mod 4)]))
          in
          go (payload_offset + payload_len)
            ({ fin; opcode; payload } :: acc)
        end
  in
  go 0 []
