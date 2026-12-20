(* Differential stub for lib/which_util.ml: is_executable is the
   real access(2) check (the OPENCODE_FFMPEG_PATH override path);
   which never resolves (the override is authoritative). *)

let which ~bin:_ _name = None

let is_executable path =
  try
    Unix.access path [ Unix.X_OK ];
    true
  with Unix.Unix_error _ -> false
