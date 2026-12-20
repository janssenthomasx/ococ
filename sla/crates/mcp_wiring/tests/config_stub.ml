(* Config stub: only the extra-fields carrier Mcp.of_config
   reads the "mcp" key from. *)

type t = { extra : (string * Json.t) list }
