let copy_to_clipboard text =
  let result = not (Twlog.get_flag "clipboard_fail") in
  Twlog.logf "tui_effects.copy_to_clipboard text=%s -> %s"
    (Twlog.esc text) (Twlog.bool_s result);
  result
let open_url url =
  let result = not (Twlog.get_flag "open_url_fail") in
  Twlog.logf "tui_effects.open_url url=%s -> %s" (Twlog.esc url)
    (Twlog.bool_s result);
  result
type config = { entries:(string * Tui_dialogs.setting_value) list }
let config_s c =
  "[" ^ String.concat ";" (List.map (fun (k,v) ->
    Twlog.esc k ^ "=" ^ Tui_dialogs.setting_value_s v) c.entries) ^ "]"
let load_config path =
  let config = { entries=[] } in
  Twlog.logf "tui_effects.load_config path=%s -> %s" (Twlog.esc path)
    (config_s config);
  config
let find_setting id : Tui_dialogs.setting option =
  let result =
    List.find_opt (fun (s:Tui_dialogs.setting) -> s.id = id)
      Tui_dialogs.settings in
  Twlog.logf "tui_effects.find_setting id=%s -> %s" (Twlog.esc id)
    (match result with Some s -> Twlog.esc s.id | None -> "-");
  result
let save_setting ~path config (setting : Tui_dialogs.setting) value =
  let result = { entries = (setting.Tui_dialogs.id, value)
                   :: List.remove_assoc setting.Tui_dialogs.id config.entries } in
  Twlog.logf "tui_effects.save_setting path=%s config=%s setting=%s value=%s -> %s"
    (Twlog.esc path) (config_s config) (Twlog.esc setting.Tui_dialogs.id)
    (Tui_dialogs.setting_value_s value) (config_s result);
  result
