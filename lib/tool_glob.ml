(* The [glob] tool, mirroring opencode's built-in glob tool.
   Source evidence: packages/core/src/tool/plugin/glob.ts,
   packages/core/src/ripgrep.ts, packages/core/src/tool/search.ts and
   packages/core/src/filesystem.ts in the original tree.
   See docs/TOOL-SEARCH.md for the alignment record and remaining gaps.
   Like the original, searching is delegated to a ripgrep binary with the
   same arguments, so ignore files, hidden filtering and glob semantics
   match ripgrep exactly. *)

let name = "glob"

let id = "opencode.tool.glob"

let description =
  "Search file paths using a glob pattern (examples: \"**/*.ts\", \"src/**/*.tsx\")."

let default_search_limit = 100

let default_search_timeout_ms = 30_000

type input = {
  pattern : string;
  path : string option;
  hidden : bool option;
  limit : int option;
}

type entry = { path : string; entry_type : string }

type result = { entries : entry list; truncated : bool; count : int }

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  (* Native-typed assert metadata; undefined fields are omitted. *)
  metadata : (string * Message.json) list;
}

(* ---------- path handling (shared with Tool_grep) ---------- *)

let is_absolute path = String.length path > 0 && path.[0] = '/'

let expand_home path =
  if path = "~" then Sys.getenv_opt "HOME" |> Option.value ~default:path
  else if String.length path >= 2 && String.sub path 0 2 = "~/" then
    match Sys.getenv_opt "HOME" with
    | Some home -> home ^ String.sub path 1 (String.length path - 1)
    | None -> path
  else path

let normalize path =
  let absolute = is_absolute path in
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | _ :: tail -> go tail rest
        | [] -> if absolute then go [] rest else go [ ".." ] rest)
    | part :: rest -> go (part :: acc) rest
  in
  let joined = String.concat "/" (go [] parts) in
  if absolute then "/" ^ joined else if joined = "" then "." else joined

let resolve ~cwd path =
  let path = expand_home path in
  if is_absolute path then normalize path else normalize (cwd ^ "/" ^ path)

let contains ~root path =
  root = path
  || (String.length path > String.length root
      && String.sub path 0 (String.length root + 1) = root ^ "/")

let dirname path =
  match String.rindex_opt path '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i

let basename path =
  match String.rindex_opt path '/' with
  | None -> path
  | Some i -> String.sub path (i + 1) (String.length path - i - 1)

(* path.relative(from, to) for absolute POSIX paths. *)
let relative_to ~from path =
  let split p =
    String.split_on_char '/' p |> List.filter (fun part -> part <> "")
  in
  let from_parts = split from and path_parts = split path in
  let rec common a b =
    match (a, b) with
    | x :: xs, y :: ys when x = y -> common xs ys
    | _ -> (a, b)
  in
  let from_rest, path_rest = common from_parts path_parts in
  let ups = List.map (fun _ -> "..") from_rest in
  match ups @ path_rest with [] -> "." | parts -> String.concat "/" parts

let path_type absolute =
  match Unix.stat absolute with
  | { Unix.st_kind = Unix.S_DIR; _ } -> Some "directory"
  | { Unix.st_kind = Unix.S_REG; _ } -> Some "file"
  | _ -> Some "other"
  | exception Unix.Unix_error _ -> None

(* External targets ask external_directory first (FileAccess.
   resolve): internal is inside the session cwd or the project
   worktree; the boundary is the target itself for directories,
   its parent for files, and "always" saves the project root
   glob when one is found upward. *)
let external_request ?project_directory ~cwd ~kind absolute =
  let access : File_access.context =
    {
      directory = cwd;
      project_directory = Option.value project_directory ~default:cwd;
      home = Option.value (Sys.getenv_opt "HOME") ~default:"";
      environment_id = "local";
      type_following =
        (fun path ->
          match path_type path with
          | Some "directory" -> Some File_access.Directory
          | Some _ -> Some File_access.File
          | None -> None);
      exists = Sys.file_exists;
      ready = true;
    }
  in
  let target =
    File_access.resolve access ?kind absolute
  in
  match target.File_access.external_directory with
  | None -> []
  | Some external_ ->
      [
        {
          action = "external_directory";
          resources = [ external_.File_access.resource ];
          save =
            Option.map (fun save -> [ save ]) external_.File_access.save;
          metadata = [];
        };
      ]

let opt_field name value =
  match value with None -> [] | Some value -> [ (name, value) ]

let opt_text name value =
  opt_field name (Option.map (fun v -> Message.String v) value)

let opt_bool name value =
  opt_field name (Option.map (fun v -> Message.Bool v) value)

let opt_int name value =
  opt_field name (Option.map (fun v -> Message.Int v) value)

let permission_requests ?project_directory ~cwd (input : input) =
  let search_path = Option.value input.path ~default:"." in
  let absolute = resolve ~cwd search_path in
  external_request ?project_directory ~cwd
    ~kind:(Some File_access.Directory) absolute
  @ [
      {
        action = name;
        resources = [ input.pattern ];
        save = Some [ "*" ];
        metadata =
          [ ("root", Message.String search_path) ]
          @ opt_text "path" input.path
          @ opt_bool "hidden" input.hidden
          @ opt_int "limit" input.limit;
      };
    ]

(* ---------- ripgrep runner (shared with Tool_grep) ---------- *)

type rg_outcome = {
  lines : string list;
  code : int;
  stderr : string;
  timed_out : bool;
}

(* ripgrep/binary.ts [existing]: system [which] (PATH with the
   global bin appended), then OPENCODE_RIPGREP_PATH when it is a
   file, then the downloaded bin/ripgrep/<version>/rg. An env
   override pointing nowhere, or a non-executable PATH entry,
   must not shadow a working rg. *)
let find_rg () =
  let bin = (Global_paths.current ()).bin in
  match Which_util.which ~bin "rg" with
  | Some _ as found -> found
  | None -> (
      match Sys.getenv_opt "OPENCODE_RIPGREP_PATH" with
      | Some path when path <> "" && Which_util.is_executable path ->
          Some path
      | _ -> Deps.downloaded_rg bin)

(* Run ripgrep in [cwd], collecting stdout lines until [is_item] has
   matched [max_items] times (the original takes limit + 1 rows, then
   stops), or the search timeout passes. *)
let run_rg ~cwd ~args ~max_items ~is_item =
  match find_rg () with
  | None -> Error "Search is not available on local yet."
  | Some rg -> (
      let out_r, out_w = Unix.pipe ~cloexec:true () in
      let err_r, err_w = Unix.pipe ~cloexec:true () in
      match Unix.fork () with
      | 0 ->
          Unix.close out_r;
          Unix.close err_r;
          Unix.dup2 out_w Unix.stdout;
          Unix.dup2 err_w Unix.stderr;
          Unix.close out_w;
          Unix.close err_w;
          (try Unix.chdir cwd with Unix.Unix_error _ -> exit 126);
          (try Unix.execvp rg (Array.of_list (rg :: args))
           with Unix.Unix_error _ -> exit 127)
      | pid ->
          Unix.close out_w;
          Unix.close err_w;
          Unix.set_nonblock out_r;
          Unix.set_nonblock err_r;
          let deadline =
            Unix.gettimeofday ()
            +. (float_of_int default_search_timeout_ms /. 1000.)
          in
          let out_buf = Buffer.create 8192 in
          let err_buf = Buffer.create 1024 in
          let chunk = Bytes.create 8192 in
          let open_out = ref true and open_err = ref true in
          let timed_out = ref false in
          let enough = ref false in
          let count_items () =
            Buffer.contents out_buf |> String.split_on_char '\n'
            |> List.filter (fun line -> line <> "" && is_item line)
            |> List.length
          in
          while (!open_out || !open_err) && not !enough do
            let remaining = deadline -. Unix.gettimeofday () in
            if remaining <= 0. then begin
              timed_out := true;
              (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
              open_out := false;
              open_err := false
            end
            else begin
              let fds =
                (if !open_out then [ out_r ] else [])
                @ if !open_err then [ err_r ] else []
              in
              match Unix.select fds [] [] (min remaining 0.5) with
              | [], _, _ -> ()
              | ready, _, _ ->
                  List.iter
                    (fun fd ->
                      match Unix.read fd chunk 0 (Bytes.length chunk) with
                      | 0 ->
                          if fd = out_r then open_out := false
                          else open_err := false
                      | n ->
                          if fd = out_r then begin
                            Buffer.add_subbytes out_buf chunk 0 n;
                            if count_items () > max_items then
                              enough := true
                          end
                          else if Buffer.length err_buf < 8 * 1024 then
                            Buffer.add_subbytes err_buf chunk 0
                              (min n (8 * 1024 - Buffer.length err_buf))
                      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ())
                    ready
              | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
            end
          done;
          if !enough then
            (try Unix.kill pid Sys.sigkill with Unix.Unix_error _ -> ());
          Unix.close out_r;
          Unix.close err_r;
          let code =
            match Unix.waitpid [] pid with
            | _, Unix.WEXITED code -> code
            | _, Unix.WSIGNALED _ -> if !enough || !timed_out then 0 else 2
            | _, Unix.WSTOPPED _ -> 2
          in
          let lines =
            Buffer.contents out_buf |> String.split_on_char '\n'
            |> List.filter (fun line -> line <> "")
            |> List.map Tool_bash.utf8_lossy
          in
          Ok
            {
              lines;
              code;
              stderr = Buffer.contents err_buf;
              timed_out = !timed_out;
            })

let trim text =
  let n = String.length text in
  let rec first i =
    if i < n && (text.[i] = ' ' || text.[i] = '\n' || text.[i] = '\r' || text.[i] = '\t')
    then first (i + 1)
    else i
  in
  let rec last i =
    if i > 0 && (text.[i - 1] = ' ' || text.[i - 1] = '\n' || text.[i - 1] = '\r' || text.[i - 1] = '\t')
    then last (i - 1)
    else i
  in
  let a = first 0 and b = last n in
  if b <= a then "" else String.sub text a (b - a)

(* The original strips the [rg: ] prefix (rg 13 omits the program name)
   and reports the rest after [error parsing glob ]. *)
let invalid_glob_message stderr =
  let prefixes = [ "rg: error parsing glob "; "error parsing glob " ] in
  List.find_map
    (fun prefix ->
      if
        String.length stderr >= String.length prefix
        && String.sub stderr 0 (String.length prefix) = prefix
      then
        Some
          (trim
             (String.sub stderr (String.length prefix)
                (String.length stderr - String.length prefix)))
      else None)
    prefixes

let timeout_message =
  Printf.sprintf
    "Search timed out after %d seconds. Consider using a more specific path or pattern."
    (default_search_timeout_ms / 1000)

let normalize_entry_path line =
  let rec strip value =
    if String.length value >= 2 && String.sub value 0 2 = "./" then
      strip (String.sub value 2 (String.length value - 2))
    else if String.length value > 0 && value.[0] = '/' then
      strip (String.sub value 1 (String.length value - 1))
    else value
  in
  strip line

(* ---------- execute ---------- *)

let execute ?location ?project_directory ~cwd ~authorize (input : input) =
  match input.limit with
  | Some limit when limit <= 0 -> Error "Limit must be a positive integer"
  | _ ->
      (* glob.ts order: ripgrep availability, external directory,
         the glob permission, then search-path existence. *)
      if find_rg () = None then
        Error "Search is not available on local yet."
      else
      let requests = permission_requests ?project_directory ~cwd input in
      if not (List.for_all authorize requests) then
        Error
          (Printf.sprintf "Permission denied: %s %s" name input.pattern)
      else
        let search_path = Option.value input.path ~default:"." in
        let root = resolve ~cwd search_path in
        match path_type root with
        | None -> Error ("Search path does not exist: " ^ search_path)
        | Some kind when kind <> "directory" ->
            Error ("Search path is not a directory: " ^ search_path)
        | Some _ ->
            let limit =
              Option.value input.limit ~default:default_search_limit
            in
            let args =
              [ "--no-config"; "--files" ]
              @ (if input.hidden = Some true then [ "--hidden" ] else [])
              @ [ "--glob=" ^ input.pattern ]
              @ (if input.hidden = Some true then []
                 else [ "--glob=!**/.*" ])
              @ [ "--glob=!**/.git/**"; "." ]
            in
            (match
               run_rg ~cwd:root ~args ~max_items:limit
                 ~is_item:(fun _ -> true)
             with
             | Error message -> Error message
             | Ok outcome ->
                 if outcome.timed_out then Error timeout_message
                 else if
                   outcome.code = 2
                   && invalid_glob_message outcome.stderr <> None
                 then
                   Error
                     ("Invalid glob in pattern "
                     ^ Option.get (invalid_glob_message outcome.stderr))
                 else if
                   outcome.code <> 0 && outcome.code <> 1 && outcome.code <> 2
                 then
                   Error
                     ("Unable to find files matching " ^ input.pattern)
                 else
                   let rows =
                     if outcome.code = 1 then [] else outcome.lines
                   in
                   let truncated = List.length rows > limit in
                   let rows =
                     List.filteri (fun i _ -> i < limit) rows
                   in
                   let entries =
                     List.map
                       (fun line ->
                         let relative = normalize_entry_path line in
                         {
                           (* Structured paths are relative to the
                              Location, not the session cwd. *)
                           path =
                             relative_to
                               ~from:(Option.value location ~default:cwd)
                               (normalize (root ^ "/" ^ relative));
                           entry_type = "file";
                         })
                       rows
                   in
                   Ok
                     {
                       entries;
                       truncated;
                       count = List.length entries;
                     })

(* Model content lists absolute paths, as the original resolves each
   entry against the location directory before rendering. *)
let to_model_content ~cwd entries truncated =
  let lines =
    if entries = [] then [ "No files found" ]
    else
      List.map
        (fun entry -> normalize (resolve ~cwd entry.path))
        entries
  in
  let lines =
    if truncated then
      lines
      @ [
          "";
          Printf.sprintf
            "(Results are truncated: showing first %d results. Consider using a more specific path or pattern.)"
            (List.length entries);
        ]
    else lines
  in
  String.concat "\n" lines
