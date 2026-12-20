(* Differential stub for lib/global_paths.ml (image_resize ffmpeg
   resolution only; the runner sets OPENCODE_FFMPEG_PATH). *)

type t = { bin : string }

let current () = { bin = "/nonexistent-bin" }
