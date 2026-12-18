(* snapshot.ts + git.ts tree capture/files/diff/restore:
   content-addressed capture of the location-scoped filesystem state
   in a separate snapshot git repository under
   <data>/snapshot/<projectID>/<hash(worktree)>. capture returns
   None when disabled, unsupported (not git / too broad), or the
   best-effort capture fails. *)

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
  (* discovered (worktree, git_dir, common_dir), resolved lazily *)
  mutable discovered : (string * string * string) option option;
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
    discovered = None;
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
     && (root = "/" || path.[String.length root] = '/'))

let too_broad t =
  let directory = real_path t.directory in
  directory = "/"
  || directory = real_path (Option.value (Sys.getenv_opt "HOME") ~default:"")
  || contains ~root:directory (real_path t.data)

(* Run git with argv (no shell), optional stdin text and extra env,
   capturing stdout/stderr byte-exact. *)
let counter = ref 0

let run_git ?(env = []) ?stdin ?cwd args =
  incr counter;
  let stamp =
    Printf.sprintf "%d-%d-%d" (Unix.getpid ()) !counter
      (int_of_float (Unix.gettimeofday () *. 1000.) mod 100000000)
  in
  let stdin_file = Filename.temp_file ("opencode-git-" ^ stamp ^ "-") ".in" in
  let stderr_file = Filename.temp_file ("opencode-git-" ^ stamp ^ "-") ".err" in
  let cleanup () =
    (try Sys.remove stdin_file with Sys_error _ -> ());
    try Sys.remove stderr_file with Sys_error _ -> ()
  in
  try
    (match stdin with
    | Some text ->
        let oc = open_out_bin stdin_file in
        output_string oc text;
        close_out oc
    | None -> ());
    let stdin_fd = Unix.openfile stdin_file [ Unix.O_RDONLY ] 0 in
    let stderr_fd =
      Unix.openfile stderr_file [ Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
    in
    let out_r, out_w = Unix.pipe ~cloexec:true () in
    let environment =
      Array.of_list
        (List.filter
           (fun entry ->
             not
               (List.exists
                  (fun pair ->
                    let key =
                      match String.index_opt pair '=' with
                      | Some i -> String.sub pair 0 i
                      | None -> pair
                    in
                    String.length entry > String.length key
                    && String.sub entry 0 (String.length key + 1) = key ^ "=")
                  env))
           (Array.to_list (Unix.environment ()))
        @ env)
    in
    let argv = Array.of_list ("git" :: args) in
    let pid =
      match cwd with
      | None ->
          Unix.create_process_env "git" argv environment stdin_fd out_w
            stderr_fd
      | Some cwd -> (
          match Unix.fork () with
          | 0 ->
              (try Unix.chdir cwd with _ -> Unix._exit 127);
              Unix.dup2 stdin_fd Unix.stdin;
              Unix.dup2 out_w Unix.stdout;
              Unix.dup2 stderr_fd Unix.stderr;
              (try
                 Unix.execve "/usr/bin/env"
                   (Array.of_list ("env" :: (env @ ("git" :: args))))
                   (Unix.environment ())
               with _ -> Unix._exit 127)
          | pid -> pid)
    in
    Unix.close stdin_fd;
    Unix.close stderr_fd;
    Unix.close out_w;
    let buffer = Buffer.create 4096 in
    let chunk = Bytes.create 8192 in
    let rec loop () =
      match Unix.read out_r chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes buffer chunk 0 n;
          loop ()
    in
    (try loop () with Unix.Unix_error _ -> ());
    Unix.close out_r;
    let code =
      match Unix.waitpid [] pid with
      | _, Unix.WEXITED code -> code
      | _, Unix.WSIGNALED signal -> 128 + signal
      | _, Unix.WSTOPPED _ -> 1
    in
    let stderr =
      try
        let ic = open_in_bin stderr_file in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        text
      with Sys_error _ | End_of_file -> ""
    in
    cleanup ();
    (code, Buffer.contents buffer, stderr)
  with Unix.Unix_error _ | Sys_error _ ->
    cleanup ();
    (1, "", "")

let trim = String.trim

let nuls text =
  String.split_on_char '\x00' text |> List.filter (fun item -> item <> "")

let discover t =
  match t.discovered with
  | Some found -> found
  | None ->
      let code, stdout, _ =
        run_git
          [
            "-C";
            t.directory;
            "rev-parse";
            "--show-toplevel";
            "--git-dir";
            "--git-common-dir";
          ]
      in
      let found =
        if code <> 0 then None
        else
          match String.split_on_char '\n' (trim stdout) with
          | top :: git_dir :: common :: _ ->
              let absolutize path =
                if Filename.is_relative path then
                  Filename.concat t.directory path
                else path
              in
              Some
                ( real_path (trim top),
                  absolutize (trim git_dir),
                  absolutize (trim common) )
          | _ -> None
      in
      t.discovered <- Some found;
      found

let git_directory t worktree =
  Filename.concat
    (Filename.concat (Filename.concat t.data "snapshot") t.project_id)
    (Digest.to_hex (Digest.string worktree))

let snapshot_config =
  "[core]\n\tautocrlf = false\n\tlongpaths = true\n\tsymlinks = true\n\
   \tfsmonitor = false\n\tuntrackedCache = true\n\tsplitIndex = false\n\
   [feature]\n\tmanyFiles = true\n[index]\n\tversion = 4\n\tthreads = true\n"

let ensure_dir path =
  let rec go path =
    if path = "" || path = "/" || Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()
    end
  in
  go path

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Some text
  with Sys_error _ | End_of_file -> None

let copy_file from to_ =
  match read_file from with
  | None -> false
  | Some content ->
      (try
         write_file to_ content;
         (* preserve mtime: git uses it for racily-clean detection *)
         let stat = Unix.stat from in
         Unix.utimes to_ stat.Unix.st_atime stat.Unix.st_mtime;
         true
       with Sys_error _ | Unix.Unix_error _ -> false)

(* Initialize (or adopt) the snapshot store: init, opencode.gitconfig
   include, alternates into the source objects, seeded index. *)
let setup_store t ~worktree ~git_dir ~common_dir =
  let store = git_directory t worktree in
  let fresh = not (Sys.file_exists (Filename.concat store "HEAD")) in
  ensure_dir store;
  let code, _, _ =
    run_git [ "--git-dir"; store; "--work-tree"; worktree; "init"; "--quiet" ]
  in
  if code <> 0 then None
  else begin
    (try write_file (Filename.concat store "opencode.gitconfig") snapshot_config
     with Sys_error _ -> ());
    let config = Filename.concat store "config" in
    (match read_file config with
    | Some current
      when not
             (let needle = "path = opencode.gitconfig" in
              let rec go i =
                i + String.length needle <= String.length current
                && (String.sub current i (String.length needle) = needle
                   || go (i + 1))
              in
              go 0) ->
        (try
           let oc = open_out_gen [ Open_append; Open_binary ] 0o644 config in
           output_string oc
             ((if String.length current > 0
                  && current.[String.length current - 1] = '\n'
               then "\n"
               else "\n\n")
             ^ "[include]\n\tpath = opencode.gitconfig\n");
           close_out oc
         with Sys_error _ -> ())
    | _ -> ());
    if fresh then begin
      ensure_dir (Filename.concat (Filename.concat store "objects") "info");
      (try
         write_file
           (Filename.concat
              (Filename.concat (Filename.concat store "objects") "info")
              "alternates")
           (Filename.concat common_dir "objects" ^ "\n")
       with Sys_error _ -> ());
      ignore
        (copy_file (Filename.concat git_dir "index")
           (Filename.concat store "index"))
    end;
    Some store
  end

let ignored_paths ~worktree paths =
  if paths = [] then []
  else
    let code, stdout, _ =
      run_git ~cwd:worktree
        ~stdin:(String.concat "\x00" paths ^ "\x00")
        [ "check-ignore"; "--no-index"; "--stdin"; "-z" ]
    in
    if code = 0 || code = 1 then nuls stdout else []

let capture t =
  if not (enabled t) || too_broad t then None
  else
    match discover t with
    | None -> None
    | Some (worktree, git_dir, common_dir) ->
        let directory = real_path t.directory in
        if not (contains ~root:worktree directory) then None
        else
          match setup_store t ~worktree ~git_dir ~common_dir with
          | None -> None
          | Some store ->
              let scope =
                if directory = worktree then "."
                else
                  String.sub directory (String.length worktree + 1)
                    (String.length directory - String.length worktree - 1)
              in
              incr counter;
              let index =
                Filename.concat store
                  (Printf.sprintf "index.opencode-%d-%d"
                     (int_of_float (Unix.gettimeofday () *. 1000.))
                     !counter)
              in
              let store_index = Filename.concat store "index" in
              if Sys.file_exists store_index then
                ignore (copy_file store_index index);
              let env = [ "GIT_INDEX_FILE=" ^ index ] in
              let git args =
                run_git ~env ~cwd:worktree
                  ([ "--git-dir"; store; "--work-tree"; worktree ] @ args)
              in
              let git_stdin stdin args =
                run_git ~env ~cwd:worktree ~stdin
                  ([ "--git-dir"; store; "--work-tree"; worktree ] @ args)
              in
              let finish result =
                (match result with
                | Some _ ->
                    (try Unix.rename index store_index
                     with Unix.Unix_error _ -> ())
                | None -> ());
                (try Sys.remove index with Sys_error _ -> ());
                result
              in
              let exclude_from =
                let candidate =
                  Filename.concat (Filename.concat common_dir "info") "exclude"
                in
                if Sys.file_exists candidate then
                  [ "--exclude-from=" ^ candidate ]
                else []
              in
              let list args =
                let code, stdout, _ = git args in
                if code = 0 then
                  Some
                    (nuls stdout
                    |> List.map (fun file ->
                           if
                             String.length file > 1
                             && file.[String.length file - 1] = '/'
                           then String.sub file 0 (String.length file - 1)
                           else file))
                else None
              in
                          (match
                 ( list
                     [
                       "diff-files";
                       "--name-only";
                       "-z";
                       "--";
                       ":(literal)" ^ scope;
                     ],
                   list
                     ([
                        "ls-files";
                        "--others";
                      ]
                     @ exclude_from
                     @ [
                         "--exclude-standard";
                         "-z";
                         "--";
                         ":(literal)" ^ scope;
                       ]) )
               with
              | Some tracked, Some untracked ->
                  let candidates = tracked @ untracked in
                  let excluded = ignored_paths ~worktree candidates in
                  let oversized file =
                    try
                      let stat =
                        Unix.stat (Filename.concat worktree file)
                      in
                      stat.Unix.st_kind = Unix.S_REG
                      && stat.Unix.st_size > 2 * 1024 * 1024
                    with Unix.Unix_error _ -> false
                  in
                  let skipped =
                    List.filter
                      (fun file ->
                        (not (List.mem file excluded)) && oversized file)
                      untracked
                  in
                  let added =
                    List.filter
                      (fun file ->
                        (not (List.mem file excluded))
                        && not (List.mem file skipped))
                      candidates
                  in
                  let removed =
                    List.filter (fun file -> List.mem file excluded) tracked
                  in
                  let embedded =
                    List.filter
                      (fun file ->
                        (not (List.mem file excluded))
                        && Sys.file_exists
                             (Filename.concat
                                (Filename.concat worktree file)
                                ".git"))
                      tracked
                  in
                  let ok = ref true in
                  if removed <> [] then begin
                    let code, _, _ =
                      git_stdin
                        (String.concat "\x00" removed ^ "\x00")
                        [
                          "update-index";
                          "--force-remove";
                          "-z";
                          "--stdin";
                        ]
                    in
                    if code <> 0 then ok := false
                  end;
                  if !ok && added <> [] then begin
                    let code, _, _ =
                      git_stdin
                        (String.concat "\x00" (added @ embedded) ^ "\x00")
                        [
                          "update-index";
                          "--add";
                          "--remove";
                          "--replace";
                          "-z";
                          "--stdin";
                        ]
                    in
                    if code <> 0 then ok := false
                  end;
                  if not !ok then finish None
                  else
                    let code, stdout, _ = git [ "write-tree" ] in
                    let tree = trim stdout in
                    if code = 0 && String.length tree >= 40 then
                      finish (Some tree)
                    else finish None
              | _ ->
                  finish None)

let store_of t =
  match discover t with
  | None -> None
  | Some (worktree, _, _) -> Some (worktree, git_directory t worktree)

let files t ~from ~to_ =
  match store_of t with
  | None -> Error (error "files" "Project is not a Git repository")
  | Some (worktree, store) ->
      let code, stdout, stderr =
        run_git ~cwd:worktree
          [
            "--git-dir";
            store;
            "--work-tree";
            worktree;
            "diff";
            "--name-only";
            "--no-renames";
            "-z";
            from;
            to_;
          ]
      in
      if code <> 0 then
        Error
          (error "files"
             (let message = trim stderr in
              if message <> "" then message else "snapshot diff failed"))
      else
        let changed = nuls stdout in
        if changed = [] then Ok []
        else
          let skipped = ignored_paths ~worktree changed in
          Ok (List.filter (fun file -> not (List.mem file skipped)) changed)

let empty_patch file =
  Printf.sprintf "Index: %s\n%s\n--- %s\n+++ %s\n" file (String.make 67 '=')
    file file

(* Split git diff output into per-file chunks keyed by the b/ path. *)
let chunks_by_file text =
  let starts = ref [] in
  let n = String.length text in
  let rec scan i =
    if i + 11 <= n then begin
      if
        (i = 0 || text.[i - 1] = '\n')
        && String.sub text i 11 = "diff --git "
      then starts := i :: !starts;
      scan (i + 1)
    end
  in
  scan 0;
  let starts = List.rev !starts in
  List.mapi
    (fun index start ->
      let finish =
        match List.nth_opt starts (index + 1) with
        | Some next -> next
        | None -> n
      in
      String.sub text start (finish - start))
    starts

let file_of_chunk chunk =
  (* +++ b/<path> (or --- a/<path> for deletions) *)
  let lines = String.split_on_char '\n' chunk in
  let pick prefix =
    List.find_map
      (fun line ->
        if
          String.length line > 4
          && String.sub line 0 4 = prefix
          && line <> prefix ^ "/dev/null"
        then
          let path = String.sub line 4 (String.length line - 4) in
          let path =
            match String.index_opt path '\t' with
            | Some i -> String.sub path 0 i
            | None -> path
          in
          if
            String.length path > 2
            && (String.sub path 0 2 = "a/" || String.sub path 0 2 = "b/")
          then Some (String.sub path 2 (String.length path - 2))
          else Some path
        else None)
      lines
  in
  match pick "+++ " with Some _ as found -> found | None -> pick "--- "

let diff t ~from ~to_ ?context ?paths () =
  match paths with
  | Some [] -> Ok []
  | _ -> (
      match store_of t with
      | None -> Error (error "diff" "Project is not a Git repository")
      | Some (worktree, store) ->
          let context = Option.value context ~default:3 in
          let args =
            [ "--no-renames"; from; to_; "--" ]
            @ Option.value paths ~default:[]
          in
          let git extra =
            run_git ~cwd:worktree
              ([ "--literal-pathspecs"; "--git-dir"; store; "--work-tree"; worktree ]
              @ extra)
          in
          let names_code, names, names_err =
            git ("diff" :: "--name-status" :: "-z" :: args)
          in
          if names_code <> 0 then
            Error
              (error "diff"
                 (let message = trim names_err in
                  if message <> "" then message else "snapshot diff failed"))
          else
            let parts = nuls names in
            let rec pairs acc = function
              | code :: file :: rest ->
                  let status =
                    if String.length code > 0 && code.[0] = 'A' then
                      Tool_edit.Added
                    else if String.length code > 0 && code.[0] = 'D' then
                      Tool_edit.Deleted
                    else Tool_edit.Modified
                  in
                  pairs ((file, status) :: acc) rest
              | _ -> List.rev acc
            in
            let entries = pairs [] parts in
            if entries = [] then Ok []
            else
              let _, numbers, _ = git ("diff" :: "--numstat" :: "-z" :: args) in
              let stats =
                List.filter_map
                  (fun item ->
                    match String.split_on_char '\t' item with
                    | additions :: deletions :: rest when rest <> [] ->
                        let file = String.concat "\t" rest in
                        if additions = "-" || deletions = "-" then
                          Some (file, (0, 0, true))
                        else
                          Some
                            ( file,
                              ( Option.value (int_of_string_opt additions)
                                  ~default:0,
                                Option.value (int_of_string_opt deletions)
                                  ~default:0,
                                false ) )
                    | _ -> None)
                  (nuls numbers)
              in
              let _, patch_text, _ =
                run_git ~cwd:worktree
                  ([
                     "--literal-pathspecs";
                     "-c";
                     "core.quotepath=false";
                     "--git-dir";
                     store;
                     "--work-tree";
                     worktree;
                     "diff";
                     "--no-ext-diff";
                     Printf.sprintf "--unified=%d" context;
                   ]
                  @ args)
              in
              let chunks =
                chunks_by_file patch_text
                |> List.filter_map (fun chunk ->
                       Option.map (fun file -> (file, chunk))
                         (file_of_chunk chunk))
              in
              let budget = ref 10_000_000 in
              let diffs =
                List.map
                  (fun (file, status) ->
                    let additions, deletions, binary =
                      Option.value (List.assoc_opt file stats)
                        ~default:(0, 0, false)
                    in
                    let patch =
                      if binary then ""
                      else
                        match List.assoc_opt file chunks with
                        | Some chunk
                          when String.length chunk <= !budget ->
                            budget := !budget - String.length chunk;
                            chunk
                        | _ -> empty_patch file
                    in
                    {
                      Tool_edit.file;
                      patch;
                      additions;
                      deletions;
                      status;
                    })
                  entries
              in
              let skipped =
                ignored_paths ~worktree (List.map fst entries)
              in
              Ok
                (List.filter
                   (fun (diff : Tool_edit.file_diff) ->
                     not (List.mem diff.file skipped))
                   diffs))

let rec remove_recursive path =
  match (try Some (Unix.lstat path) with Unix.Unix_error _ -> None) with
  | None -> ()
  | Some stat ->
      if stat.Unix.st_kind = Unix.S_DIR then begin
        (try
           Array.iter
             (fun entry ->
               if entry <> "." && entry <> ".." then
                 remove_recursive (Filename.concat path entry))
             (Sys.readdir path)
         with Sys_error _ -> ());
        try Unix.rmdir path with Unix.Unix_error _ -> ()
      end
      else try Sys.remove path with Sys_error _ -> ()

let restore t files_map =
  if not (enabled t) then
    Error (error "restore" "Snapshots are disabled")
  else
    match store_of t with
    | None -> Error (error "restore" "Project is not a Git repository")
    | Some (worktree, store) ->
        let escape =
          List.find_opt
            (fun (path, _) ->
              let absolute =
                if Filename.is_relative path then
                  Filename.concat worktree path
                else path
              in
              (* lexical normalize .. segments *)
              let parts =
                List.fold_left
                  (fun acc part ->
                    match (acc, part) with
                    | acc, ("" | ".") -> acc
                    | _ :: rest, ".." -> rest
                    | acc, part -> part :: acc)
                  [] (String.split_on_char '/' absolute)
                |> List.rev
              in
              let normalized = "/" ^ String.concat "/" parts in
              not (contains ~root:worktree normalized))
            files_map
        in
        (match escape with
        | Some (path, _) ->
            Error
              (error "restore" ("Path escapes the project: " ^ path))
        | None ->
            (* group by tree; ls-tree decides presence, checkout
               restores bytes/mode/symlink, absent paths are removed *)
            let groups =
              List.fold_left
                (fun acc (path, tree) ->
                  match List.assoc_opt tree acc with
                  | Some paths ->
                      (tree, path :: paths)
                      :: List.remove_assoc tree acc
                  | None -> (tree, [ path ]) :: acc)
                [] files_map
            in
            let failure = ref None in
            List.iter
              (fun (tree, paths) ->
                if !failure = None then begin
                  let code, stdout, stderr =
                    run_git ~cwd:worktree
                      ([
                         "--git-dir";
                         store;
                         "--work-tree";
                         worktree;
                         "ls-tree";
                         "-z";
                         tree;
                         "--";
                       ]
                      @ List.map (fun path -> ":(literal)" ^ path) paths)
                  in
                  if code <> 0 then
                    failure :=
                      Some
                        (error "restore"
                           (let message = trim stderr in
                            if message <> "" then message
                            else "snapshot restore failed"))
                  else begin
                    let present =
                      nuls stdout
                      |> List.filter_map (fun record ->
                             match String.index_opt record '\t' with
                             | Some i ->
                                 Some
                                   (String.sub record (i + 1)
                                      (String.length record - i - 1))
                             | None -> None)
                    in
                    let checkout =
                      List.filter (fun path -> List.mem path present) paths
                    in
                    if checkout <> [] then begin
                      incr counter;
                      let index =
                        Filename.concat store
                          (Printf.sprintf "index.opencode-%d-%d"
                             (int_of_float (Unix.gettimeofday () *. 1000.))
                             !counter)
                      in
                      let code, _, stderr =
                        run_git ~cwd:worktree
                          ~env:[ "GIT_INDEX_FILE=" ^ index ]
                          ~stdin:
                            (String.concat "\x00"
                               (List.map
                                  (fun path -> ":(literal)" ^ path)
                                  checkout)
                            ^ "\x00")
                          [
                            "--git-dir";
                            store;
                            "--work-tree";
                            worktree;
                            "checkout";
                            tree;
                            "--pathspec-from-file=-";
                            "--pathspec-file-nul";
                          ]
                      in
                      (try Sys.remove index with Sys_error _ -> ());
                      if code <> 0 then
                        failure :=
                          Some
                            (error "restore"
                               (let message = trim stderr in
                                if message <> "" then message
                                else "snapshot restore failed"))
                    end;
                    if !failure = None then
                      List.iter
                        (fun path ->
                          if not (List.mem path present) then
                            remove_recursive (Filename.concat worktree path))
                        paths
                  end
                end)
              groups;
            (match !failure with
            | Some failure -> Error failure
            | None -> Ok ()))
