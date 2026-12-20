(* Mirror stub for lib/session_execution.ml: the hooks
   Session_store.remove runs and the is_active pin, with
   scripted active/owner sets. Every call appends to the
   shared Log. *)

let active : string list ref = ref []
let owner : string list ref = ref []

let set_active ids = active := ids
let set_owner ids = owner := ids
let is_active id = List.mem id !active
let is_owner id = List.mem id !owner

let interrupt id =
  Log.add ("interrupt:" ^ id);
  true

let settle_asks id = Log.add ("settle:" ^ id)
let await_idle id = Log.add ("await:" ^ id)
let notify_deleted id = Log.add ("notify:" ^ id)
