type command = {
  key : string; id : string option; title : string option;
  description : string option; group : string option;
  slash_name : string option; slash_aliases : string list;
  slash_arguments : bool; bind : string option; bind_disabled : bool;
  palette : bool; suggested : bool; enabled : bool;
  layer_mode : string; layer_priority : int; layer_enabled : bool;
  layer_target : string option; layer_target_active : bool;
}
type slot_input = { session_id : string }
type dialog_request = { id : string }
type layer_binding = {
  binding_id : string; binding_mode : string; binding_priority : int;
  binding_enabled : bool; binding_target_active : bool;
}
type loaded = {
  plugin_id : string; alive : bool; modes : string list;
  commands : command list; bindings : layer_binding list;
  pending_dialogs : (int * dialog_request) list;
  slots : string list;
  mutable panel_state : (string * string) option;
}
type toast = { message : string }
type panel_event = { id : string }
type key = { name : string }
let default_slot_input = { session_id = "" }
let answer_pending_dialog _loaded _seq _answer = ()
let deactivate _loaded = ()
let dispatch ~on_dialog:_ _loaded ~id:_ ?input:_ () : (toast list, string) result = Ok []
let load _entry : (loaded, string) result = Error ""
let render_slots _loaded _input = ([], [])
