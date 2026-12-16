(* util/fs-util.ts (FSUtil): the safe-read / resolve fallbacks.
   Sandboxes deny reads outside granted paths; a path that cannot be
   canonicalized or read because access is denied (or it does not
   exist) resolves to itself / reads as undefined, while other
   failures stay fatal.

   Failures are the Effect PlatformError shape reduced to what the
   original inspects: the reason tag and the cause's code. *)

type failure = { tag : string; code : string option; method_ : string; path : string }

let is_access_denied failure =
  failure.tag = "PermissionDenied"
  || (failure.tag = "Unknown" && failure.code = Some "EPERM")

let recoverable failure = failure.tag = "NotFound" || is_access_denied failure

(* path.resolve for the host (posix) platform. *)
let path_resolve path =
  let absolute = String.length path > 0 && path.[0] = '/' in
  let full = if absolute then path else Sys.getcwd () ^ "/" ^ path in
  let segments =
    List.fold_left
      (fun acc segment ->
        match segment with
        | "" | "." -> acc
        | ".." -> ( match acc with _ :: rest -> rest | [] -> acc)
        | segment -> segment :: acc)
      [] (String.split_on_char '/' full)
  in
  "/" ^ String.concat "/" (List.rev segments)

type 'a outcome = Ok of 'a | Failed of failure

(* resolve: canonicalize what we can see; NotFound / access-denied
   falls back to the resolved path, anything else is fatal (the
   original orDie). On win32 a real path that only differs in case
   keeps the resolved spelling. *)
let resolve ?(platform = "linux") ~real_path input =
  let resolved = path_resolve input in
  match real_path resolved with
  | Ok real ->
      if
        platform = "win32"
        && String.lowercase_ascii real = String.lowercase_ascii resolved
      then resolved
      else real
  | Failed failure ->
      if recoverable failure then resolved
      else
        failwith
          (Printf.sprintf "Filesystem operation failed: %s%s" failure.method_
             (match failure.code with Some code -> ": " ^ code | None -> ""))

(* readFileStringSafe: NotFound / access-denied reads as undefined;
   other failures propagate. *)
let read_file_string_safe ~read_file path =
  match read_file path with
  | Ok text -> Some text
  | Failed failure -> if recoverable failure then None else raise (Failure failure.tag)

let exists_safe ~exists path =
  match exists path with Ok value -> value | Failed _ -> false

let is_dir ~stat path =
  match stat path with Ok kind -> kind = "Directory" | Failed _ -> false

let is_file ~stat path =
  match stat path with Ok kind -> kind = "File" | Failed _ -> false
