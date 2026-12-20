type paths = { config_dir:string; state_dir:string }
type env = { paths:paths; store:Session_store.t; directory:string;
             deep:Session_deep.state option }
let tui_config_path paths =
  let result = paths.config_dir ^ "/tui.json" in
  Twlog.logf "tui_data.tui_config_path config_dir=%s -> %s"
    (Twlog.esc paths.config_dir) (Twlog.esc result);
  result
let stash_path paths =
  let result = paths.state_dir ^ "/prompt-stash.jsonl" in
  Twlog.logf "tui_data.stash_path state_dir=%s -> %s"
    (Twlog.esc paths.state_dir) (Twlog.esc result);
  result
let save_experiment ~path config id next =
  let result = { Tui_effects.entries =
    (id, Tui_dialogs.SBool next)
    :: List.remove_assoc id config.Tui_effects.entries } in
  Twlog.logf "tui_data.save_experiment path=%s config=%s id=%s next=%s -> %s"
    (Twlog.esc path) (Tui_effects.config_s config) (Twlog.esc id)
    (Twlog.bool_s next) (Tui_effects.config_s result);
  result
let stash_entries : Tui_screens.stash_entry list ref = ref []
let load_stash ~path =
  Twlog.logf "tui_data.load_stash path=%s -> [%s]" (Twlog.esc path)
    (String.concat ";" (List.map (fun (e:Tui_screens.stash_entry) ->
       Twlog.esc e.stash_id ^ "=" ^ Twlog.esc e.text) !stash_entries));
  !stash_entries
let stash_remove ~path stash_id =
  let existed = List.exists
    (fun (e:Tui_screens.stash_entry) -> e.stash_id = stash_id) !stash_entries in
  stash_entries := List.filter
    (fun (e:Tui_screens.stash_entry) -> e.stash_id <> stash_id) !stash_entries;
  Twlog.logf "tui_data.stash_remove path=%s id=%s -> %s" (Twlog.esc path)
    (Twlog.esc stash_id) (Twlog.bool_s existed);
  existed
let turn_files_result : Tui_feature.diff_file list ref = ref []
let turn_files_of_messages ~directory messages =
  Twlog.logf "tui_data.turn_files_of_messages dir=%s messages=%d -> [%s]"
    (Twlog.esc directory) (List.length messages)
    (String.concat ";" (List.map Tui_feature.diff_file_s !turn_files_result));
  !turn_files_result
let diff_result : (Tui_feature.diff_file list * string option) ref =
  ref ([], None)
let diff_files_of_source ~directory ~mode ?(turn_files=[]) ?base () =
  let files, detail = !diff_result in
  Twlog.logf
    "tui_data.diff_files_of_source dir=%s mode=%s turn_files=[%s] base=%s -> files=[%s] detail=%s"
    (Twlog.esc directory) (Twlog.esc mode)
    (String.concat ";" (List.map Tui_feature.diff_file_s turn_files))
    (Twlog.opt_s base)
    (String.concat ";" (List.map Tui_feature.diff_file_s files))
    (Twlog.opt_s detail);
  (files, detail)
