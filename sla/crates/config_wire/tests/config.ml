(* Minimal extract of lib/config.ml for the config_wire
   differential oracle: the fields Config_observers reads
   (shell, snapshots, extra). The id field is oracle-only
   render aid; no ported code reads it. *)
type t = {
  id : string;
  shell : string option;
  snapshots : bool option;
  extra : (string * Json.t) list;
}
