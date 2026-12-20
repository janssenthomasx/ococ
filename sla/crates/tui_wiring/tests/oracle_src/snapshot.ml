type t = { directory:string }
let create ~directory ~project_directory ~data ~project_id ~vcs_git () =
  Twlog.logf
    "snapshot.create dir=%s proj_dir=%s data=%s proj=%s git=%s"
    (Twlog.esc directory) (Twlog.esc project_directory) (Twlog.esc data)
    (Twlog.esc project_id) (Twlog.bool_s vcs_git);
  { directory }
