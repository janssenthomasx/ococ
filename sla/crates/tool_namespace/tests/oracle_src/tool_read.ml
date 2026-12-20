(* Stub: verbatim Tool_read.dirname, access_context and
   resolve_target extracted from lib/tool_read.ml (the only
   Tool_read surface tool_namespace uses). *)
let dirname path =
  match String.rindex_opt path '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i

let access_context ~cwd ?project_directory ?home () : File_access.context =
  {
    directory = cwd;
    project_directory =
      (match project_directory with
       | Some directory -> directory
       | None ->
           Option.value
             (File_access.project_root ~exists:Sys.file_exists cwd)
             ~default:cwd);
    home =
      (match home with
       | Some home -> home
       | None -> Option.value (Sys.getenv_opt "HOME") ~default:cwd);
    environment_id = "local";
    type_following =
      (fun absolute ->
        try
          match (Unix.stat absolute).Unix.st_kind with
          | Unix.S_DIR -> Some File_access.Directory
          | _ -> Some File_access.File
        with Unix.Unix_error _ -> None);
    exists = Sys.file_exists;
    ready = true;
  }

let resolve_target ~cwd ?project_directory ?home ?kind path =
  File_access.resolve
    (access_context ~cwd ?project_directory ?home ())
    ?kind path

