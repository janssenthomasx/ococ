(* Stub Notty_unix.Term over the Seam queues. *)

module Term = struct
  type t = unit

  let create () = ()
  let size _ = (!Seam.term_w, !Seam.term_h)
  let event _ = Seam.next_term_event ()
  let pending _ = Seam.next_pending ()
end
