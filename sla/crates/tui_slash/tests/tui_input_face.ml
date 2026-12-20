(* Verbatim face of lib/tui_input.ml lines 61-88: the
   completion_option type and constructor tui_slash uses. *)

type option_kind = OFile | OAgent | OSkill | OReference | OCommand

type completion_option = {
  display : string;
  value : string;
  description : string option;
  kind : option_kind;
  is_directory : bool;
  aliases : string list;
  queueable : bool;
  takes_arguments : bool;
  command_id : string option;
}

let completion_option ?description ?(is_directory = false) ?(aliases = [])
    ?(queueable = false) ?(takes_arguments = false) ?command_id ~kind
    ~display value =
  {
    display;
    value;
    description;
    kind;
    is_directory;
    aliases;
    queueable;
    takes_arguments;
    command_id;
  }
