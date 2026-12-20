type command = { id:string option; key:string; title:string option;
  group:string option; description:string option; bind:string option;
  suggested:bool; palette:bool; enabled:bool; bind_disabled:bool;
  layer_mode:string; layer_priority:int; layer_enabled:bool;
  layer_target_active:bool; slash_name:string option;
  slash_aliases:string list; slash_arguments:bool }
let command_s c =
  Printf.sprintf "id=%s key=%s title=%s group=%s desc=%s bind=%s sugg=%s palette=%s enabled=%s bind_dis=%s layer_mode=%s layer_pri=%d layer_en=%s layer_target=%s slash=%s aliases=[%s] slash_args=%s"
    (Twlog.opt_s c.id) (Twlog.esc c.key) (Twlog.opt_s c.title)
    (Twlog.opt_s c.group) (Twlog.opt_s c.description) (Twlog.opt_s c.bind)
    (Twlog.bool_s c.suggested) (Twlog.bool_s c.palette)
    (Twlog.bool_s c.enabled) (Twlog.bool_s c.bind_disabled)
    (Twlog.esc c.layer_mode) c.layer_priority
    (Twlog.bool_s c.layer_enabled) (Twlog.bool_s c.layer_target_active)
    (Twlog.opt_s c.slash_name) (Twlog.list_s c.slash_aliases)
    (Twlog.bool_s c.slash_arguments)
type dialog_option = { option_title:string;
  option_description:string option; option_footer:string option;
  option_category:string option; option_disabled:bool }
type dialog_action = { action_title:string; action_bind:string option;
  action_selection:string }
type dialog_request = { kind:string; title:string; size:string;
  centered:bool; message:string option; description:string option;
  placeholder:string option; value:string option;
  cancel_label:string option; confirm_label:string option;
  options:dialog_option list; current_index:int option;
  search_fn:(string -> int list option) option;
  actions:dialog_action list;
  action_fn:(int -> int option -> unit) option;
  clear_poll:(unit -> [ `Clear | `Set of string * bool | `None ]) }
let dialog_request_s r =
  Printf.sprintf "kind=%s title=%s size=%s centered=%s message=%s desc=%s ph=%s value=%s cancel=%s confirm=%s options=[%s] current=%s search=%s actions=[%s] action_fn=%s"
    (Twlog.esc r.kind) (Twlog.esc r.title) (Twlog.esc r.size)
    (Twlog.bool_s r.centered) (Twlog.opt_s r.message)
    (Twlog.opt_s r.description) (Twlog.opt_s r.placeholder)
    (Twlog.opt_s r.value) (Twlog.opt_s r.cancel_label)
    (Twlog.opt_s r.confirm_label)
    (String.concat ";" (List.map (fun o ->
       Printf.sprintf "title=%s desc=%s footer=%s cat=%s dis=%s"
         (Twlog.esc o.option_title) (Twlog.opt_s o.option_description)
         (Twlog.opt_s o.option_footer) (Twlog.opt_s o.option_category)
         (Twlog.bool_s o.option_disabled)) r.options))
    (Twlog.int_opt_s r.current_index)
    (if r.search_fn = None then "none" else "some")
    (String.concat ";" (List.map (fun a ->
       Printf.sprintf "title=%s bind=%s sel=%s" (Twlog.esc a.action_title)
         (Twlog.opt_s a.action_bind) (Twlog.esc a.action_selection)) r.actions))
    (if r.action_fn = None then "none" else "some")
type slot_input = { session_id:string; width:int }
let slot_input_s s = Printf.sprintf "session=%s width=%d"
  (Twlog.esc s.session_id) s.width
type panel_event = Panel_focus | Panel_close | Panel_toggle of string
let panel_event_s = function Panel_focus -> "focus" | Panel_close -> "close"
  | Panel_toggle s -> "toggle:" ^ Twlog.esc s
