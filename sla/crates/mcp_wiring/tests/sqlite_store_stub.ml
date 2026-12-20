(* Sqlite_store stub: a path identity plus the scripted clock
   the wiring reads through now_ms (injected time: the driver
   sets/advances it, the SLA side mirrors the same steps).
   Unix.gettimeofday in mcp_wiring's own now_ms is NOT used by
   any differentially compared value except the refresh-ahead
   expiry check inside auth_provider, which reads the real
   clock on the oracle side; the differential therefore keeps
   refresh-ahead scenarios on expiry margins that are decisive
   under both clocks (far past / far future), and the SLA port
   reads its injected clock there (G360). *)

type t = { path : string }

let clock = ref 1_700_000_000_000

let set_clock ms = clock := ms

let advance ms = clock := !clock + ms

let now_ms () = Int64.of_int !clock

let make path = { path }

let sql_text text =
  "'" ^ String.concat "''" (String.split_on_char '\'' text) ^ "'"

let exec db sql =
  Mwlog.add (Printf.sprintf "sqlite.exec %s %s" db.path sql);
  Ok ()
