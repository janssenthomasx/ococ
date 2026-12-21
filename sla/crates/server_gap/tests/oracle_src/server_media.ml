(* Face: Server_media (no media routes claimed). *)
type state = { mutable db : Sqlite_store.t option }
let make_state () = { db = None }
let default_state = make_state ()
let attach_db state db = state.db <- Some db
let default_handler _request _route _params = None
