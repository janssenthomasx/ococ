type source =
  | Package of {
      target : string;
      version : string option;
      outdated : bool;
      updating : bool;
    }
  | Local of string
  | Builtin
  | Sdk
type state = Active | Failed of { error : string; ref_ : string option }
type features = { tui : bool; server : bool }
type info = {
  id : string option;
  source : source;
  features : features;
  state : state;
}
let guarded_builtin_ids =
  [ "opencode.provider.opencode"; "opencode.config.policy" ]
(* Verbatim from lib/plugin.ml. *)
let remove_matches target id =
  if List.mem id guarded_builtin_ids then false
  else if target = "*" then true
  else if String.ends_with ~suffix:".*" target then
    let prefix = String.sub target 0 (String.length target - 1) in
    String.starts_with ~prefix id
  else target = id
let tui_enabled_of_targets targets id =
  List.fold_left
    (fun enabled target ->
      if String.starts_with ~prefix:"-" target then
        let name = String.sub target 1 (String.length target - 1) in
        if remove_matches name id then false else enabled
      else if remove_matches target id then true
      else enabled)
    true targets
