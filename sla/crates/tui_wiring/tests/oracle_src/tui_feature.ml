type plugin_entry = { name:string; status:string }
let plugin_entry_s e = Twlog.esc e.name ^ ":" ^ Twlog.esc e.status
let sort_plugin_entries entries =
  let result = List.sort (fun a b -> String.compare a.name b.name) entries in
  Twlog.logf "tui_feature.sort_plugin_entries [%s] -> [%s]"
    (String.concat ";" (List.map plugin_entry_s entries))
    (String.concat ";" (List.map plugin_entry_s result));
  result
type diff_file = { path:string; additions:int; deletions:int }
let diff_file_s f = Printf.sprintf "%s+%d-%d" (Twlog.esc f.path)
  f.additions f.deletions
type message_face = { id:string; text:string; restored:string option }
let message_copy_text m =
  Twlog.logf "tui_feature.message_copy_text id=%s" (Twlog.esc m.id);
  m.text
let restored_prompt_text m =
  Twlog.logf "tui_feature.restored_prompt_text id=%s -> %s"
    (Twlog.esc m.id) (Twlog.opt_s m.restored);
  m.restored
