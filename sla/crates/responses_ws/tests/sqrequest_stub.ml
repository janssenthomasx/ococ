(* Test stub for Sqrequest: find returns the fake host program
   named by FAKE_SQREQUEST, or None (the no-sqrequest fallback
   path) when unset. The real find searches PATH/install dirs. *)

let find () =
  match Sys.getenv_opt "FAKE_SQREQUEST" with
  | Some "" -> None
  | value -> value
