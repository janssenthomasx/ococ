(* Verbatim extraction of the Identifier module from lib/message.ml
   (lines 13-54), the only Message surface lib/credential.ml
   references (Credential.create_id). The full message.ml closure
   is a later slice. *)

module Identifier = struct
  (* identifier.ts: 26 chars, 12 hex chars of time/counter then
     14 base62 random chars. ascending for msg_, descending for ses_. *)
  let chars =
    "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

  let last_timestamp = ref 0L
  let counter = ref 0

  let create ~descending =
    let timestamp =
      Int64.of_float (Unix.gettimeofday () *. 1000.)
    in
    if timestamp <> !last_timestamp then begin
      last_timestamp := timestamp;
      counter := 0
    end;
    incr counter;
    let current =
      Int64.add (Int64.shift_left timestamp 12) (Int64.of_int !counter)
    in
    let value = if descending then Int64.lognot current else current in
    let time =
      String.init 12 (fun i ->
          let byte_index = i / 2 in
          let byte =
            Int64.to_int
              (Int64.logand
                 (Int64.shift_right_logical value (40 - (8 * byte_index)))
                 0xffL)
          in
          let nibble = if i mod 2 = 0 then byte lsr 4 else byte land 0xf in
          "0123456789abcdef".[nibble])
    in
    let random =
      String.init 14 (fun _ -> chars.[Random.int 62])
    in
    time ^ random

  let ascending () = create ~descending:false
  let descending () = create ~descending:true
end

let () = Random.self_init ()
