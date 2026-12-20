(* Face of lib/tui_dialogs.ml: verbatim panel + make_panel. *)

type panel = {
  title : string;
  close_label : string;
  lines : string list;
  muted_lines : int list; (* line indices in muted color *)
  footer_actions : (string * string) list;
  footer_secondary : int; (* leading actions on the left *)
  size : Tui_dialog.size;
  new_designs : bool;
  theme : Tui_theme.t;
  color_enabled : bool;
}

let make_panel ?(close_label = "esc") ?(footer_actions = [])
    ?(footer_secondary = 0) ?(muted_lines = [])
    ?(size = Tui_dialog.Medium) ?(new_designs = true)
    ?(theme = Tui_theme.default) ?(color_enabled = true) ~title lines =
  {
    title;
    close_label;
    lines;
    muted_lines;
    footer_actions;
    footer_secondary;
    size;
    new_designs;
    theme;
    color_enabled;
  }

