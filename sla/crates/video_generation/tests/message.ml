(* Message stub for the blob_store oracle: only the
   Identifier.descending face lib/blob_store.ml touches.
   Deterministic: fixed timestamp 1700000000000, counter
   increments per call, base62 tail from the counter by the
   formula the SLA harness mirrors. *)

module Identifier = struct
  let chars =
    "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

  let counter = ref 0

  let descending () =
    incr counter;
    let timestamp = 1700000000000L in
    let current =
      Int64.add (Int64.shift_left timestamp 12) (Int64.of_int !counter)
    in
    let value = Int64.lognot current in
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
      String.init 14 (fun i -> chars.[(!counter * 31 + i * 17 + 5) mod 62])
    in
    time ^ random
end
