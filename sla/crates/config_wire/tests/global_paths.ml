(* Minimal extract of lib/global_paths.ml for the config_wire
   differential oracle: the paths record faces Config_wire
   reads (home, data). *)
type paths = { home : string; data : string }
