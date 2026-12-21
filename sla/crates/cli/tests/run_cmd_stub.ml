type format = Text | Json
type worktree_option = Unnamed | Named of string
type outcome = { exit_code : int; session_id : string option; resume : bool; forked_from : string option; title : string option; archived : bool; worktree : worktree_option option }
type options = {
  message : string list; files : string list; model : string option;
  session : string option; continue_ : bool; fork : bool;
  agent : string option; title : string option; auto : bool;
  format : format; worktree : worktree_option option;
  server : string option; standalone : bool;
}
type sink = { stdout : string -> unit; stderr : string -> unit; is_tty : bool }
type request = { session_id : string; agent : string; model : Message.model_ref option; auto : bool }
type file_part = Text_file of string | Attachment of { uri : string; name : string }
let set_structured_error _error = ()
let report_error ~sink:_ ~format:_ ?session_id:_ _message = ()
let prepare_message (_options : options) _piped = Ok ""
let prepare_files ~directory:_ _files = Ok []
let parse _args : (options, string) result = Error "stub"
let set_cancelled _cancelled = ()
let validate (_options : options) = Ok ()
let execute ~store:_ ~transport:_ ~sink:_ ?piped:_ ~directory:_ ~validate_agent:_ (options : options) : outcome =
  { exit_code=0; session_id=None; resume=false; forked_from=None; title=None; archived=false; worktree=options.worktree }
let fork_session ?db:_ _store session = session
