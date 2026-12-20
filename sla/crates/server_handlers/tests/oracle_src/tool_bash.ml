(* Oracle stub for Tool_bash: scripted truncate_file pair. *)

let script_truncate : (string * bool) ref = ref ("", false)

let truncate_file ?max_lines:_ ?max_bytes:_ ~full_output_path:_ _path =
  !script_truncate
