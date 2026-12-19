(* Stub for Global_paths: only the log directory field that
   Debug_log.init reads. The real module resolves XDG paths;
   the oracle pins it to a scratch dir. *)

type t = { log : string }

let current () = { log = "/tmp/ococ-dl-oracle-log" }
