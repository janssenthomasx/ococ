(* snapshot.ts: content-addressed capture of the location-scoped
   filesystem state in a separate snapshot git repository.
   capture returns None when disabled, unsupported (not git / too
   broad), or the best-effort capture fails. *)

type error = { operation : string; message : string }

let error operation message = { operation; message }

type t = {
  directory : string;
  project_directory : string;
  data : string;
  project_id : string;
  vcs_git : bool;
  local : bool;
  mutable enabled : bool;
  mutable transforms : (bool ref -> unit) list;
}

let create ~directory ~project_directory ~data ~project_id ~vcs_git
    ?(local = true) () =
  {
    directory;
    project_directory;
    data;
    project_id;
    vcs_git;
    local;
    enabled = true;
    transforms = [];
  }

let reload t =
  let editor = ref true in
  List.iter (fun transform -> transform editor) t.transforms;
  t.enabled <- !editor

let transform t editor =
  t.transforms <- t.transforms @ [ (fun cell -> editor (fun v -> cell := v)) ];
  reload t

let enabled t = t.local && t.vcs_git && t.enabled

let real_path path = try Unix.realpath path with Unix.Unix_error _ -> path

let contains ~root path =
  root = path
  || (String.length path > String.length root
     && String.sub path 0 (String.length root) = root
     && path.[String.length root] = '/')

let too_broad t =
  let directory = real_path t.directory in
  directory = "/"
  || directory = real_path (Option.value (Sys.getenv_opt "HOME") ~default:"")

let run_git ~env args =
  let command =
    String.concat " "
      (List.map Filename.quote ("env" :: (env @ ("git" :: args))))
    ^ " 2>/dev/null"
  in
  let channel = Unix.open_process_in command in
  let buffer = Buffer.create 256 in
  (try
     while true do
       Buffer.add_channel buffer channel 256
     done
   with End_of_file -> ());
  match Unix.close_process_in channel with
  | Unix.WEXITED 0 -> Some (String.trim (Buffer.contents buffer))
  | _ -> None

let git_directory t =
  (* Hash.fast(worktree) in the original; a stable digest of the
     real worktree path names the store here. *)
  Filename.concat
    (Filename.concat (Filename.concat t.data "snapshot") t.project_id)
    (Digest.to_hex (Digest.string (real_path t.project_directory)))

let capture t =
  if not (enabled t) || too_broad t then None
  else
    let worktree = real_path t.project_directory in
    let directory = real_path t.directory in
    if not (contains ~root:worktree directory) then None
    else
      let store = git_directory t in
      let index = Filename.concat store "index" in
      let env = [ "GIT_INDEX_FILE=" ^ index ] in
      let setup =
        if Sys.file_exists (Filename.concat store "HEAD") then Some ()
        else
          match
            run_git ~env:[]
              [ "init"; "--bare"; "--quiet"; store ]
          with
          | Some _ -> Some ()
          | None -> None
      in
      match setup with
      | None -> None
      | Some () ->
          let scope =
            if directory = worktree then "."
            else
              String.sub directory (String.length worktree + 1)
                (String.length directory - String.length worktree - 1)
          in
          (match
             run_git ~env
               [
                 "--git-dir";
                 store;
                 "--work-tree";
                 worktree;
                 "add";
                 "-A";
                 "--";
                 scope;
               ]
           with
          | None -> None
          | Some _ ->
              run_git ~env [ "--git-dir"; store; "write-tree" ])

let files t ~from ~to_ =
  let store = git_directory t in
  match
    run_git ~env:[]
      [ "--git-dir"; store; "diff"; "--name-only"; from; to_ ]
  with
  | None -> Error (error "files" "snapshot diff failed")
  | Some "" -> Ok []
  | Some text -> Ok (String.split_on_char '\n' text)

let diff t ~from ~to_ ?context ?paths () =
  let store = git_directory t in
  let args =
    [ "--git-dir"; store; "diff"; "--name-only"; from; to_ ]
    @ (match paths with Some paths -> "--" :: paths | None -> [])
  in
  match run_git ~env:[] args with
  | None -> Error (error "diff" "snapshot diff failed")
  | Some "" -> Ok []
  | Some text ->
      let show tree path =
        run_git ~env:[]
          [ "--git-dir"; store; "show"; tree ^ ":" ^ path ]
        |> Option.value ~default:""
      in
      ignore context;
      Ok
        (String.split_on_char '\n' text
        |> List.map (fun path ->
               Tool_edit.file_diff path (show from path) (show to_ path)))

let restore t files_map =
  let store = git_directory t in
  let worktree = real_path t.project_directory in
  let rec go = function
    | [] -> Ok ()
    | (path, tree) :: rest ->
        let target = Filename.concat worktree path in
        (match
           run_git ~env:[]
             [ "--git-dir"; store; "show"; tree ^ ":" ^ path ]
         with
        | Some content ->
            Tool_output.ensure_dir (Filename.dirname target);
            Tool_output.write_file target content;
            go rest
        | None ->
            (try Sys.remove target with Sys_error _ -> ());
            go rest)
  in
  go files_map
