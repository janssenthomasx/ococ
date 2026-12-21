(* AK2 oracle stub for notty.unix: scripted window size and a
   scripted Term whose event queue is fed from Cliscript stdin
   bytes through the Notty.Unescape stub parser. Term.image
   records canonical frame lines to the Cliscript log. *)
let winsize _fd = Some !Cliscript.winsize

module Term = struct
  type t = {
    unescape : Notty.Unescape.t;
    mutable size : int * int;
    mutable released : bool;
  }

  let create ?(mouse = true) ?(bpaste = false) ?(input = Unix.stdin)
      ?(output = Unix.stdout) () =
    ignore (mouse, bpaste, input, output);
    { unescape = Notty.Unescape.create (); size = !Cliscript.winsize; released = false }

  let release t = t.released <- true
  let refresh _t = ()
  let size t = t.size

  let image t img =
    Cliscript.log
      (Printf.sprintf "term-image %dx%d" (Notty.I.width img) (Notty.I.height img))

  let cursor _t pos =
    Cliscript.log
      (match pos with
       | Some (x, y) -> Printf.sprintf "term-cursor %d %d" x y
       | None -> "term-cursor none")

  let event t =
    let rec loop () =
      match Notty.Unescape.next t.unescape with
      | `Await ->
          (match Cliscript.read_stdin_byte () with
           | Some c ->
               Notty.Unescape.input t.unescape (Bytes.make 1 c) 0 1;
               loop ()
           | None -> `Key (`ASCII '\004', [ `Ctrl ]))
      | `End -> `Key (`ASCII '\004', [ `Ctrl ])
      | #Notty.Unescape.event as e -> e
    in
    loop ()

  let pending t = Notty.Unescape.pending t.unescape

  module Winch = struct
    let add _fd _f = `Revert (fun () -> ())
  end
end
