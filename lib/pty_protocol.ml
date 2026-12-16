(* pty/protocol.ts (PtyProtocol): wire protocol for PTY websocket
   transports. Outbound frames are raw UTF-8 terminal chunks. One
   control frame — a 0x00 byte followed by UTF-8 JSON — carries the
   absolute output cursor after replay so clients can resume later.
   Inbound client frames are UTF-8 text or binary; invalid UTF-8
   input is dropped. *)

(* Replay can be megabytes; send it in bounded frames. *)
let replay_chunk = 64 * 1024

let meta_frame cursor =
  "\000" ^ Printf.sprintf "{\"cursor\":%d}" cursor

(* Slicing is by UTF-16 code units in the original (JS string slice);
   replay text is terminal output, sliced here by byte. A multi-byte
   character straddling a boundary is split across frames either way
   and reassembled by concatenation. *)
let chunks data =
  let length = String.length data in
  let rec go offset acc =
    if offset >= length then List.rev acc
    else
      let size = min replay_chunk (length - offset) in
      go (offset + size) (String.sub data offset size :: acc)
  in
  go 0 []

(* Strict UTF-8 validation, as TextDecoder with fatal: true. Overlong
   forms, surrogates and code points past U+10FFFF are invalid. *)
let valid_utf8 s =
  let length = String.length s in
  let byte i = Char.code s.[i] in
  let continuation i = i < length && byte i land 0xC0 = 0x80 in
  let rec go i =
    if i >= length then true
    else
      let b = byte i in
      if b < 0x80 then go (i + 1)
      else if b >= 0xC2 && b <= 0xDF then continuation (i + 1) && go (i + 2)
      else if b = 0xE0 then
        i + 1 < length && byte (i + 1) >= 0xA0 && byte (i + 1) <= 0xBF
        && continuation (i + 2) && go (i + 3)
      else if b >= 0xE1 && b <= 0xEC then
        continuation (i + 1) && continuation (i + 2) && go (i + 3)
      else if b = 0xED then
        i + 1 < length && byte (i + 1) >= 0x80 && byte (i + 1) <= 0x9F
        && continuation (i + 2) && go (i + 3)
      else if b >= 0xEE && b <= 0xEF then
        continuation (i + 1) && continuation (i + 2) && go (i + 3)
      else if b = 0xF0 then
        i + 1 < length && byte (i + 1) >= 0x90 && byte (i + 1) <= 0xBF
        && continuation (i + 2) && continuation (i + 3) && go (i + 4)
      else if b >= 0xF1 && b <= 0xF3 then
        continuation (i + 1) && continuation (i + 2) && continuation (i + 3)
        && go (i + 4)
      else if b = 0xF4 then
        i + 1 < length && byte (i + 1) >= 0x80 && byte (i + 1) <= 0x8F
        && continuation (i + 2) && continuation (i + 3) && go (i + 4)
      else false
  in
  go 0

type input = Text of string | Binary of string

let decode_input = function
  | Text message -> Some message
  | Binary bytes -> if valid_utf8 bytes then Some bytes else None
