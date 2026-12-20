(* Oracle stub for Server_handlers: dispatch is not exercised
   by the differential (socket serving is out of scope). *)
type ctx = unit

let handler (_ : ctx) _request _route _params = None
