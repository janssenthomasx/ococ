(* Differential stub: which result from TG_WHICH ("" = not found,
   "EMPTY" = Some ""); is_executable is the real access(2) check. *)
let which ~bin:_ _name =
  match Sys.getenv_opt "TG_WHICH" with
  | None | Some "" -> None
  | Some "EMPTY" -> Some ""
  | Some v -> Some v

let is_executable path =
  try
    Unix.access path [ Unix.X_OK ];
    true
  with Unix.Unix_error _ -> false
