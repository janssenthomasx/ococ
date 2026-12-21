type config = {
  client : Auth_login.client;
  integrations : unit -> Auth_login.integration list;
  open_url : string -> (unit, string) result;
  copy : string -> (unit, string) result;
  rename_credential : string -> string -> (unit, string) result;
  remove_credential : string -> (unit, string) result;
  activate_credential : string -> (unit, string) result;
  on_connected : (string -> Tui_app.state -> Tui_app.state) option;
  now_ms : unit -> int;
}
type t = { id : string }
type action = Tui_app.action
let create _config = { id="" }
let handle _t state _action = state
let poll _t state = (state, false)
let integrations _t = []
let set_on_connected _t _callback = ()
