(* Stub: Tool_read surface tool_namespace_wire and
   tool_namespace use (contains, dirname, access_context,
   resolve_target), verbatim from lib/tool_read.ml over the real
   lib/file_access.ml. *)

let contains ~root path =
  root = path
  || (String.length path > String.length root
      && String.sub path 0 (String.length root + 1) = root ^ "/")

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
