type project = {
  id : string;
  worktree : string;
  start_command : string option;
}

let discover_script : (string * string option) list ref = ref []

let git_discover directory =
  match List.assoc_opt directory !discover_script with
  | Some (Some top) -> Some (top, top ^ "/.git")
  | _ -> None
