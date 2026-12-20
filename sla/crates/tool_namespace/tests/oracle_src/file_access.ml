(* File access path resolution aligned with opencode
   packages/core/src/file-access.ts (FileAccess.resolve /
   resolvePath / externalDirectoryRequest / key / always /
   parent), local-environment subset: cross-environment machine
   placement lives in the machine lines. Filesystem probes are
   injected so a memory driver answers exactly like the host. *)

type kind = File | Directory

type external_directory = {
  action : string; (* always "external_directory" *)
  directory : string;
  resource : string;
  save : string option;
}

type target = {
  absolute : string;
  resource : string;
  external_directory : external_directory option;
  environment_id : string;
  machine : string option;
}

(* Lexical POSIX path helpers (node:path posix resolve/relative/
   dirname/join semantics for the shapes resolve produces). *)
let split path =
  String.split_on_char '/' path |> List.filter (fun part -> part <> "")

let normalize_absolute path =
  let rec go acc = function
    | [] -> List.rev acc
    | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] (split path))

let is_absolute path = String.length path > 0 && path.[0] = '/'

let resolve_lexical directory input =
  if is_absolute input then normalize_absolute input
  else normalize_absolute (directory ^ "/" ^ input)

let dirname path =
  let path = normalize_absolute path in
  match String.rindex_opt path '/' with
  | Some 0 -> "/"
  | Some index -> String.sub path 0 index
  | None -> "/"

let join directory name = normalize_absolute (directory ^ "/" ^ name)

let relative from target =
  let from_parts = split (normalize_absolute from) in
  let target_parts = split (normalize_absolute target) in
  let rec common a b =
    match (a, b) with
    | x :: xs, y :: ys when x = y -> common xs ys
    | _ -> (a, b)
  in
  let from_rest, target_rest = common from_parts target_parts in
  String.concat "/"
    (List.map (fun _ -> "..") from_rest @ target_rest)

(* FSUtil.contains *)
let contains parent child =
  let result = relative parent child in
  result = ""
  || ((not (is_absolute result)) && result <> ".."
     && not
          (String.length result >= 3
          && String.sub result 0 3 = "../"))

(* FSUtil.windowsPath: identity off win32. *)
let windows_path ?(win32 = false) path =
  if not win32 then path
  else
    let drive rest =
      if String.length rest >= 1 then
        let letter = rest.[0] in
        if
          (letter >= 'a' && letter <= 'z')
          || (letter >= 'A' && letter <= 'Z')
        then
          Some
            (String.make 1 (Char.uppercase_ascii letter)
            ^ ":/"
            ^ String.sub rest 1 (String.length rest - 1))
        else None
      else None
    in
    let strip_prefix prefix =
      let len = String.length prefix in
      if String.length path > len && String.sub path 0 len = prefix then
        Some (String.sub path len (String.length path - len))
      else None
    in
    let after_drive rest =
      (* rest starts at the drive letter; require / or end after it
         (or :/ for the /C:/ form). *)
      if String.length rest = 1 then drive rest
      else if rest.[1] = '/' then drive rest
      else if
        rest.[1] = ':'
        && (String.length rest = 2 || rest.[2] = '/' || rest.[2] = '\\')
      then
        drive
          (String.make 1 rest.[0]
          ^ String.sub rest 2 (String.length rest - 2))
      else None
    in
    match strip_prefix "/cygdrive/" with
    | Some rest -> Option.value (after_drive rest) ~default:path
    | None -> (
        match strip_prefix "/mnt/" with
        | Some rest -> Option.value (after_drive rest) ~default:path
        | None -> (
            match strip_prefix "/" with
            | Some rest -> Option.value (after_drive rest) ~default:path
            | None -> path))

(* Expand a leading ~ and normalize Windows shell paths before
   lexical resolution. *)
let resolve_path ?(win32 = false) ~home directory input =
  let normalized = windows_path ~win32 input in
  let expanded =
    if normalized = "~" then home
    else if
      String.length normalized >= 2
      && String.sub normalized 0 2 = "~/"
    then join home (String.sub normalized 2 (String.length normalized - 2))
    else if
      win32 && String.length normalized >= 2
      && String.sub normalized 0 2 = "~\\"
    then join home (String.sub normalized 2 (String.length normalized - 2))
    else normalized
  in
  resolve_lexical directory expanded

let external_directory_request (targets : target list) =
  let external_items =
    List.filter_map (fun target -> target.external_directory) targets
    |> List.fold_left
         (fun (acc : external_directory list) (item : external_directory) ->
           if List.exists (fun (seen : external_directory) -> seen.resource = item.resource) acc
           then acc
           else acc @ [ item ])
         []
  in
  match external_items with
  | [] -> None
  | _ ->
      Some
        ( "external_directory",
          List.map (fun (item : external_directory) -> item.resource) external_items,
          if List.for_all (fun (item : external_directory) -> item.save <> None) external_items then
            Some (List.filter_map (fun (item : external_directory) -> item.save) external_items)
          else None )

(* The same path in two environments is two files; the id's length
   comes first so no id and path can read as another pair's key. *)
let key ~environment_id absolute =
  Printf.sprintf "%d:%s:%s" (String.length environment_id)
    environment_id absolute

let always target =
  match target.machine with
  | Some machine -> machine ^ ":*"
  | None -> "*"

let parent target = (dirname target.absolute, target.environment_id)

(* Project.root: nearest ancestor holding a .git or .hg marker. *)
let project_root ~exists directory =
  let rec go current =
    if exists (join current ".git") || exists (join current ".hg") then
      Some current
    else
      let parent = dirname current in
      if parent = current then None else go parent
  in
  go (normalize_absolute directory)

type context = {
  directory : string;
  project_directory : string;
  home : string;
  environment_id : string;
  (* typeFollowing: Some kind when the target exists (following
     symlinks), None when it does not. *)
  type_following : string -> kind option;
  exists : string -> bool;
  ready : bool;
}

let external_boundary context ~absolute ~kind =
  let type_ =
    match kind with
    | Some _ as kind -> kind
    | None -> if context.ready then context.type_following absolute else None
  in
  (* When a cold sandbox's target type is unknown, narrow the
     boundary to the path itself rather than widening to its
     parent directory. *)
  let narrow_cold = (not context.ready) && type_ = None in
  let directory =
    if type_ = Some Directory || narrow_cold then absolute
    else dirname absolute
  in
  let contents = if narrow_cold then absolute else join directory "*" in
  let root =
    if context.ready then project_root ~exists:context.exists directory
    else None
  in
  {
    action = "external_directory";
    directory;
    resource = contents;
    save =
      (if narrow_cold then None
       else Some (match root with Some root -> join root "*" | None -> contents));
  }

(* Real path of the longest existing prefix plus the lexical
   suffix, so a symlink inside the project pointing outside is
   judged by where it actually lands (audit S3). Nonexistent
   (memory-driver) paths fall back to the lexical form. *)
let rec real_prefix_depth depth path =
  let path = normalize_absolute path in
  let rec go current suffix =
    let stat =
      try Some (Unix.lstat current) with Unix.Unix_error _ -> None
    in
    match stat with
    | Some stat -> (
        match
          (try Some (Unix.realpath current)
           with Unix.Unix_error _ -> None)
        with
        | Some real ->
            normalize_absolute
              (List.fold_left Filename.concat real suffix)
        | None ->
            (* A dangling symlink (or a chain ending in one):
               realpath fails, but a write through the link still
               lands where it points, so judge by the link target
               resolved against its own directory, not by the
               lexical path inside the workspace.  Loops give up
               at the depth cap and keep the lexical form; the
               eventual open fails with ELOOP either way. *)
            if stat.Unix.st_kind = Unix.S_LNK && depth < 40 then
              match
                (try Some (Unix.readlink current)
                 with Unix.Unix_error _ -> None)
              with
              | Some target ->
                  real_prefix_depth (depth + 1)
                    (List.fold_left Filename.concat
                       (resolve_lexical (dirname current) target)
                       suffix)
              | None -> path
            else path)
    | None ->
        let parent = dirname current in
        if parent = current then path
        else
          go parent
            (String.sub current
               (String.length parent + if parent = "/" then 0 else 1)
               (String.length current - String.length parent
                - if parent = "/" then 0 else 1)
             :: suffix)
  in
  go path []

let real_prefix path = real_prefix_depth 0 path

let resolve context ?kind ?working_directory input =
  let working =
    Option.value working_directory ~default:context.directory
  in
  let absolute = resolve_path ~home:context.home working input in
  let worktree = normalize_absolute context.project_directory in
  let lexical_internal =
    contains working absolute
    || (worktree <> "/" && contains worktree absolute)
  in
  let real_absolute = real_prefix absolute in
  let real_internal =
    contains (real_prefix working) real_absolute
    || (worktree <> "/"
        && contains (real_prefix worktree) real_absolute)
  in
  let internal = lexical_internal && real_internal in
  if internal then
    let relative = relative working absolute in
    {
      absolute;
      resource = (if relative = "" then "." else relative);
      external_directory = None;
      environment_id = context.environment_id;
      machine = None;
    }
  else
    {
      absolute;
      resource = absolute;
      external_directory =
        Some
          (external_boundary context
             ~absolute:
               (if real_internal then absolute else real_absolute)
             ~kind);
      environment_id = context.environment_id;
      machine = None;
    }
