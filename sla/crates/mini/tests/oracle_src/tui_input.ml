(* Tui_input face for the mini oracle: file_chip verbatim from
   lib/tui_input.ml (the only Tui_input surface mini reads). *)
type file_chip = {
  uri : string;
  name : string option;
  path : string option;
  label : string;
  start : int;
  stop : int;
}
