(* Stub face for lib/config.ml: Mcp.of_config reads only the
   extra field of Config.t. *)
type t = { extra : (string * Json.t) list }
