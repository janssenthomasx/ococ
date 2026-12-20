(* Mirror stub for lib/shell_select.ml service surface
   lib/tool_loop.ml uses. *)

type priority = Config | Compat

type t = { resolved : string }

let resolve_service service _priority = service.resolved
