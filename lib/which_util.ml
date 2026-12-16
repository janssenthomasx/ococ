(* util/which.ts (read as plain text): PATH search with the global
   bin directory appended, Windows Path/PathExt casing fallbacks and
   PATHEXT extensions. The Microsoft Store app-execution-alias
   fallback is Windows-only; on this platform [is_app_execution_alias]
   is always false, exactly as the original's platform check. *)

let is_executable path =
  try
    let stat = Unix.stat path in
    stat.Unix.st_kind = Unix.S_REG
    &&
    (Unix.access path [ Unix.X_OK ];
     true)
  with Unix.Unix_error _ -> false

let is_app_execution_alias _file = false

let which ?env ?bin cmd =
  let getenv name =
    match env with
    | Some env -> List.assoc_opt name env
    | None -> Sys.getenv_opt name
  in
  let base =
    match getenv "PATH" with
    | Some path -> path
    | None -> (
        match getenv "Path" with
        | Some path -> path
        | None -> (
            match Sys.getenv_opt "PATH" with
            | Some path -> path
            | None -> Option.value (Sys.getenv_opt "Path") ~default:""))
  in
  let search =
    match bin with
    | Some bin when base <> "" && bin <> "" -> base ^ ":" ^ bin
    | Some bin when base = "" -> bin
    | _ -> base
  in
  if String.contains cmd '/' then
    if is_executable cmd then Some cmd else None
  else
    String.split_on_char ':' search
    |> List.find_map (fun directory ->
           let directory = if directory = "" then "." else directory in
           let candidate = Filename.concat directory cmd in
           if is_executable candidate then Some candidate else None)
