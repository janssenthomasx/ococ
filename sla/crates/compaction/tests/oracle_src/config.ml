(* Extract of lib/config.ml: compaction.ml reads only
   [config.extra] (settings_of_config), so the oracle carries
   the Config.t record reduced to that field plus [empty];
   the full record's other fields are never observed here. *)

type t = { extra : (string * Json.t) list }

let empty = { extra = [] }
