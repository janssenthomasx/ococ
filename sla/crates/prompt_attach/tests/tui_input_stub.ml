(* Verbatim extraction: lib/tui_input.ml lines 23-56 (types prompt_attach reaches + max_history_entries). *)
type mode = Normal | Shell

type pasted = { text : string; label : string; start : int; stop : int }

type mention_kind = File | Agent | Skill | Reference

type mention = {
  kind : mention_kind;
  name : string;
  start : int;
  stop : int;
  text : string; (* "@name" as shown *)
}

(* Inline attachment chip (prompt/attachment.ts): [Image N]/[PDF N]
   virtual text in the composer, uri carried to submit files. *)
type file_chip = {
  uri : string;
  name : string option;
  path : string option;
  label : string;
  start : int;
  stop : int;
}

type history_entry = {
  text : string;
  mode : mode;
  pasted : pasted list;
  mentions : mention list;
  files : file_chip list;
}

let max_history_entries = 50
