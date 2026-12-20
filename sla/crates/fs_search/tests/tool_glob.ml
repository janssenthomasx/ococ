(* Scripted Tool_glob stub for the fs_search oracle: only the
   ripgrep runner surface fs_search uses. *)
type rg_outcome = {
  lines : string list;
  code : int;
  stderr : string;
  timed_out : bool;
}

let script_present = ref true
let script_error = ref false
let script_code = ref 0
let script_lines : string list ref = ref []

let find_rg () = if !script_present then Some "rg" else None

let run_rg ~cwd:_ ~args:_ ~max_items:_ ~is_item:_ =
  if !script_error then Error "scripted rg failure"
  else
    Ok
      {
        lines = !script_lines;
        code = !script_code;
        stderr = "";
        timed_out = false;
      }
