(* Mirror stub for lib/config.ml: the Config.t surface
   lib/plugin.ml reaches (the plugins field). The full
   Config module carries the whole configuration record;
   plugin.ml only reads config.plugins. *)

type t = { plugins : Json.t list option }
