(* Scripted git_run: first exact args match wins, miss is
   (1, "", "") -- identical to the SLA TdGitCall table lookup. *)
let table : (string list * (int * string * string)) list ref = ref []
let git_run ~cwd:_ args =
  match List.find_opt (fun (a, _) -> a = args) !table with
  | Some (_, result) -> result
  | None -> (1, "", "")
