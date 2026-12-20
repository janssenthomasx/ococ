(* Scripted Message face: lib/tui_dialog.ml reaches only
   Message.now_ms (session_options default). The oracle always
   passes ~now_ms explicitly; this fixed value keeps the stub
   deterministic if a default is ever taken. *)
let now_ms () = 1767225600000L
