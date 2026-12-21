type entry_kind = System | User | Assistant | Tool
type entry = { kind : entry_kind; text : string }
type options = {
  prompt : string option; directory : string; model : string option;
  mono : bool; thinking_show : bool; tools_show : bool;
  shell_output_show : bool; turn_summary_show : bool;
  show_timing : bool; splash_show : bool;
  continue_ : bool; session_id : string option; fork : bool;
  agent : string option; version : string; demo : bool;
}
let default_options = { prompt=None; directory=""; model=None; mono=false; thinking_show=false; tools_show=false; shell_output_show=false; turn_summary_show=false; show_timing=false; splash_show=false; continue_=false; session_id=None; fork=false; agent=None; version=""; demo=false }
type state = {
  session : Session.t; agent : string; entries : entry list;
  input : string; cursor : int; notice : string; first : bool;
}
type mini_config = { id : string }
let validate_options _options = Ok ()
let fail message = prerr_endline message; 1
let read_all_stdin () = ""
let merge_input piped prompt = match prompt with Some _ -> prompt | None -> piped
let terminal_size () = (80, 24)
let scrollback_lines ~width:_ _state = []
let entry_lines ~width:_ ~mono:_ _entry = []
let codepoints text = List.init (String.length text) (fun i -> Char.code text.[i])
let read_key_timeout _fd _timeout = None
let exit_splash_lines ~width:_ _state = []
let mini_config_of_text _text = None
let merge_mini_config _file _content = None
let apply_mini_config options _config ~flag_replay:_ ~flag_replay_limit:_ = options
