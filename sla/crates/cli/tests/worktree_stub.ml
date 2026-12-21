let abbreviate_home ~home:_ path = path
let dialog_title = "Worktrees"
let dialog_empty_loading = "Loading"
let dialog_empty_none = "None"
let dialog_error_hint = "hint"
let dialog_error_title = "Error"
type directory_entry = { directory : string; branch : string option; is_canonical : bool; is_current : bool }
type session_binding = { session_id : string; parent_id : string option; project_id : string; directory : string; workspace_id : string option; subpath : string option }
type dialog_value = Directory of { directory : string; subdirectory : bool } | New of string
type dialog_option = { value : dialog_value; title : string; title_view : string option; category : string }
let dialog_options ~roots:_ ~current_directory:_ ~sessions:_ ~project_id:_ ~home:_ ~to_delete:_ ~removing:_ ~delete_shortcut:_ = []
type project = { id : string; worktree : string; start_command : string option }
type store = { id : string }
let store_create () = { id = "" }
type error = Operation of { message : string; force_required : bool option }
let create _service _project _input = Error (Operation { message="stub"; force_required=None })
let list _service _project = []
let remove _service _project _input = Ok ()
let refresh _service _project = Ok ()
let error_message (Operation {message; _}) = message
let git_discover _directory = None

type service = { store : store; local : bool; load_settings : string -> (Json.t, error) result; on_updated : project -> unit }
type selection = Directory of { directory : string; subdirectory : bool } | New of string
type created = { directory : string }
type create_input = { project_id : string; from : string option; branch : string option; directory : string option; name : string option }
type remove_input = { project_id : string; directory : string; force : bool }
