(* Global_paths stub: only .bin is read by http_server (gzip lookup). *)
type t = { bin : string }
let bin_dir : string ref = ref ""
let current () = { bin = !bin_dir }
