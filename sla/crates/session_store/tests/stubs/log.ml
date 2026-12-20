(* Shared call log for the session_store differential:
   backend calls and remove-hook calls append here in
   chronological order so the driver can print one
   interleaved log. *)

let entries : string list ref = ref []

let add entry = entries := entry :: !entries

let take () =
  let taken = List.rev !entries in
  entries := [];
  taken
