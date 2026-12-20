(* Test stub for Global_paths: catalog_fetch reads only
   (Global_paths.current ()).bin (the Which_util search tail).
   The bin directory is injected via CF_BIN, mirrored by
   CfHost.bin on the SLA side. *)

type t = { bin : string }

let current () =
  { bin = Option.value (Sys.getenv_opt "CF_BIN") ~default:"cfwork/bin" }
