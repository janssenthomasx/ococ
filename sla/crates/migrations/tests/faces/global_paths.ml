(* Global_paths face: current().data scripted to the
   harness data directory, mirroring the SLA port's
   host.default_data_dir. *)

type t = { data : string }

let data_dir = ref "/data"

let current () = { data = !data_dir }
