(* util/git-executable.ts: resolving the git executable per platform.
   On macOS /usr/bin/git is the Apple shim, which prompts to install
   developer tools when none exist; resolve through the developer
   directories instead, and fall back to a PATH lookup ("git") when
   no real git is found. On Linux the process lookup is left alone. *)

let darwin_shim = "/usr/bin/git"
let xcode_select_link = "/var/db/xcode_select_link"

let default_developer_dirs =
  [ "/Applications/Xcode.app/Contents/Developer"; "/Library/Developer/CommandLineTools" ]

(* path.posix.resolve / join / isAbsolute for the shapes used here:
   absolute paths with "." and ".." segments normalized away. *)
let posix_normalize path =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let segments =
    List.fold_left
      (fun acc segment ->
        match segment with
        | "" | "." -> acc
        | ".." -> ( match acc with _ :: rest -> rest | [] -> acc)
        | segment -> segment :: acc)
      [] (String.split_on_char '/' path)
  in
  let joined = String.concat "/" (List.rev segments) in
  if absolute then "/" ^ joined else if joined = "" then "." else joined

let posix_is_absolute path = String.length path > 0 && path.[0] = '/'
let posix_join dir file = posix_normalize (dir ^ "/" ^ file)

(* path.resolve on the host platform. The replica runs on Linux, where
   resolve is posix; a relative Windows candidate resolves against the
   working directory the same way. *)
let host_resolve path =
  if posix_is_absolute path then posix_normalize path
  else posix_normalize (Sys.getcwd () ^ "/" ^ path)

let read_xcode_select_link link =
  if not (Sys.file_exists link) then None
  else try Some (Unix.realpath link) with Unix.Unix_error _ -> None

(* DEVELOPER_DIR (trimmed) wins outright; otherwise the xcode-select
   link's target comes first, then the default directories. *)
let darwin_developer_dirs ?developer_dir ?(read_link = read_xcode_select_link) () =
  let developer_dir =
    match developer_dir with
    | Some _ as given -> given
    | None -> (
        match Sys.getenv_opt "DEVELOPER_DIR" with
        | Some value -> Some (String.trim value)
        | None -> None)
  in
  match developer_dir with
  | Some dir when dir <> "" -> [ dir ]
  | _ -> (
      match read_link xcode_select_link with
      | Some selected -> selected :: default_developer_dirs
      | None -> default_developer_dirs)

let resolve_git_executable ?developer_dirs ?exists platform resolved =
  let exists = match exists with Some exists -> exists | None -> Sys.file_exists in
  match platform with
  | "win32" -> ( match resolved with Some resolved -> host_resolve resolved | None -> "git")
  | "darwin" -> (
      match resolved with
      | None -> "git"
      | Some resolved ->
          let full = host_resolve resolved in
          if full <> darwin_shim then full
          else
            let dirs =
              match developer_dirs with
              | Some dirs -> dirs
              | None -> darwin_developer_dirs ()
            in
            let candidates =
              dirs
              |> List.filter (fun dir -> dir <> "" && posix_is_absolute dir)
              |> List.map (fun dir -> posix_join dir "usr/bin/git")
            in
            match
              List.find_opt
                (fun candidate -> candidate <> darwin_shim && exists candidate)
                candidates
            with
            | Some candidate -> candidate
            | None -> "git")
  | _ -> "git"

(* The lazy process-wide resolution: only win32/darwin consult the PATH
   lookup result; other platforms leave lookup to the process. *)
let git_executable platform which_git =
  let resolved =
    if platform = "win32" || platform = "darwin" then which_git () else None
  in
  resolve_git_executable platform resolved
