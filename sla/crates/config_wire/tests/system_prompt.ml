(* Mechanical extract of lib/system_prompt.ml for the
   config_wire differential oracle: is_git_directory
   (lines 675-683), verbatim. *)
let is_git_directory directory =
  let rec up dir =
    Sys.file_exists (Filename.concat dir ".git")
    ||
    let parent = Filename.dirname dir in
    parent <> dir && up parent
  in
  up directory

