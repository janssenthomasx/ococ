(* Mirror stub for lib/global_paths.ml: scripted current
   paths (the real module derives them from the environment;
   the differential scripts them identically on both sides). *)

type t = { data : string; db : string }

let scripted = ref { data = "/data"; db = "/data/opencode.db" }
let set_current paths = scripted := paths
let current () = !scripted
