(* Stub: Sqlite_store.t as an opaque scripted database handle
   carrying the kv table the Kv stub reads/writes (G352). *)

type t = { id : int; kv : (string, Json.t) Hashtbl.t }

let next_id = ref 0

let make () =
  incr next_id;
  { id = !next_id; kv = Hashtbl.create 8 }
