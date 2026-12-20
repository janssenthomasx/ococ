(* Stub Machine_link for the machine_iroh differential oracle.
   machine_link.ml is not ported yet; this stub implements the
   exact surface machine_iroh.ml uses, with serve and
   configure_relays scripted through refs the oracle sets.
   base64url_encode is copied from the real machine_link.ml. *)

type identity = { seed : string; public_key : string }

type carrier = {
  send : string -> unit;
  receive : unit -> string option;
  describe : (unit -> Json.t) option;
}

type relay_mode = Public_relays | Custom_relays

type registry = {
  mutable relay_mode : relay_mode;
  mutable configure_count : int;
}

type connection = { id : int }

let b64url_alphabet =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"

let base64url_encode text =
  let buf = Buffer.create ((String.length text + 2) / 3 * 4) in
  let rec go i =
    if i < String.length text then begin
      let a = Char.code text.[i] in
      let b = if i + 1 < String.length text then Char.code text.[i + 1] else 0 in
      let c = if i + 2 < String.length text then Char.code text.[i + 2] else 0 in
      Buffer.add_char buf b64url_alphabet.[a lsr 2];
      Buffer.add_char buf b64url_alphabet.[((a land 3) lsl 4) lor (b lsr 4)];
      if i + 1 < String.length text then
        Buffer.add_char buf b64url_alphabet.[((b land 15) lsl 2) lor (c lsr 6)];
      if i + 2 < String.length text then
        Buffer.add_char buf b64url_alphabet.[c land 63];
      go (i + 3)
    end
  in
  go 0;
  Buffer.contents buf

let configure_relays registry mode =
  registry.relay_mode <- mode;
  registry.configure_count <- registry.configure_count + 1

(* Scripted serve: (ok, hello_refused, connection id). When
   [serve_gate] is false, serve waits until it opens (used to
   hold handshake slots for the budget test); [serve_entered]
   counts entries. *)
let serve_script = ref (true, false, 1)
let serve_gate = ref true
let serve_entered = ref 0

let serve ?persist:_ ?hello_refused ?budgets:_ _registry _carrier =
  incr serve_entered;
  while not !serve_gate do
    Thread.delay 0.001
  done;
  let ok, refused, id = !serve_script in
  if refused then (match hello_refused with Some f -> f () | None -> ());
  if ok then { id } else failwith "serve failed"
