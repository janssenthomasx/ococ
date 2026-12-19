(* Minimal extract of lib/config.ml for the managed_policy
   differential oracle: only the policies field is touched by
   Managed_policy.statements_of_entries. *)
type t = { policies : Json.t list option }
