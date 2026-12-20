(* Stub face for lib/tool_bash.ml: only select_shell is used by
   pty.ml. Same body as the original (Shell_select.environment
   compatible-only, then realpath). *)

let select_shell () =
  let shell = Shell_select.environment ~compatible_only:true () in
  try Unix.realpath shell with _ -> shell
