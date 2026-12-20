(* Mirror stub for lib/tui_theme.ml: only the surface
   connect reads (the two destructive stateful colors'
   focused values, as hex strings). The default carries
   the real opencode-dark values (red 400 background,
   neutral 900 text), matching the SLA tui_theme crate's
   tt_opencode_dark + tt_to_hex. *)

type color = string

type stateful = { focused : color }

type t = {
  background_action_destructive : stateful;
  text_action_destructive : stateful;
}

let default =
  {
    background_action_destructive = { focused = "#ef6c6c" };
    text_action_destructive = { focused = "#080808" };
  }
