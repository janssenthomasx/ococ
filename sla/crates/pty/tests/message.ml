(* Stub face for lib/message.ml: only the Identifier module is
   used by pty.ml. Deterministic counter face, identical to the
   SLA port's pt_identifier_ascending: counter from 1, 12 hex
   digits of the counter (48-bit big-endian nibbles), then 14
   base62 chars at (c*7 + i*13) mod 62. *)

module Identifier = struct
  let chars =
    "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"

  let counter = ref 0

  let create ~descending:_ =
    incr counter;
    let c = !counter in
    let hex = "0123456789abcdef" in
    let time =
      String.init 12 (fun i ->
          let shift = 44 - (4 * i) in
          hex.[(c lsr shift) land 15])
    in
    let random =
      String.init 14 (fun i -> chars.[(c * 7 + i * 13) mod 62])
    in
    time ^ random

  let ascending () = create ~descending:false
  let descending () = create ~descending:true
end
