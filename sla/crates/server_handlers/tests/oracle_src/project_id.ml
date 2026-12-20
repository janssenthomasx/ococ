(* Oracle stub for Project_id: scripted directory -> id table
   (the git-reading resolve is verified in the project_id crate). *)

let script_table : (string * string) list ref = ref []

let resolve directory =
  match List.assoc_opt directory !script_table with
  | Some id -> id
  | None -> "project:" ^ directory
