(* sqrequest: the standalone OCaml/SA request program that
   replaces the Bun fetch host (0.1.13 goal: no Bun/Node needed
   on the system; see AGENTS.md and docs/SQREQUEST.md).

   This module is the integration seam only. It resolves which
   transport engine a provider request runs on and defines the
   wire contract sqrequest must speak; the TLS/HTTP
   implementation lives in the sqrequest program itself
   (bear's ocaml-sci SA work), not here.

   Engine selection, [OPENCODE_TRANSPORT]:
   - [auto] (default): sqrequest when found, else curl. A
     sqrequest failure is final; there is no fallback retry.
   - [sqrequest]: sqrequest only; missing binary is an error
     surfaced through the curl-shaped failure path, never a
     silent curl request (acceptance testing relies on this).
   - [curl]: system curl only.
   Unknown values (including the removed [bun]) behave as
   [auto]. A custom [curl_path] in the request still pins the
   curl engine, as before.

   sqrequest discovery, in order: [$OPENCODE_SQREQUEST],
   a [sqrequest] binary next to the running executable
   (release layout; the GitHub release asset name
   [sqrequest-linux-x64] and other [sqrequest-*] names in
   that directory are accepted too, so downloading both
   assets side by side works without renaming), then PATH.
   "Next to" covers /proc/self/exe, Sys.executable_name and
   argv0 directories, so a renamed binary ([occ]) invoked
   relatively or through PATH still finds its sibling; a
   candidate that lost its executable bit in download is
   chmodded and used, and the missing error lists every
   path searched.

   Wire contract: sqrequest runs in two modes.
   - Host mode (no arguments): resident, multiplexed.
     OCaml -> sqrequest: one JSON meta line
     [{"id":N,"url":...,"method":...,"headers":{...},
     "body_len":M}] followed by M raw body bytes; a cancel
     frame is [{"id":N,"cancel":true}].
     sqrequest -> OCaml: JSON lines
     [{"id":N,"type":"head","status":S,"statusText":...,
     "headers":{...}}], [{"id":N,"type":"chunk","len":M}]
     followed by M raw bytes, [{"id":N,"type":"end"}], or
     [{"id":N,"type":"error","message":...,"code":...}].
     Demux by id, with per-request bounded queues.
   - One-shot mode ([--curl-compat]): reads one meta line
     (url/method/headers, the shape [fetch_meta] emits) plus
     the raw body on stdin and
     streams a [curl -i]-shaped response (status line,
     headers, blank line, body) on stdout; fetch-level
     failure writes the message to stderr and exits 1.
     [Provider_transport] runs the resident host mode by
     default (OPENCODE_SQREQUEST_HOST=0 disables it) and falls
     back to this one-shot mode pre-head / when the pool is
     full, so the response state machine, timeouts and error
     classification are shared across engines unchanged.
   Secrets never appear in argv in either mode. *)

type mode = Auto | Sqrequest_only | Curl_only

type engine = Sqrequest of string | Curl

let mode_of_string = function
  | Some value -> (
      match String.lowercase_ascii (String.trim value) with
      | "sqrequest" -> Sqrequest_only
      | "curl" -> Curl_only
      | _ -> Auto)
  | None -> Auto

let mode () = mode_of_string (Sys.getenv_opt "OPENCODE_TRANSPORT")

let is_regular_file path =
  try (Unix.stat path).Unix.st_kind = Unix.S_REG
  with Unix.Unix_error _ -> false

let executable path =
  is_regular_file path
  &&
  try
    Unix.access path [ Unix.X_OK ];
    true
  with Unix.Unix_error _ -> false

(* Release assets downloaded from GitHub lose the executable
   bit (cloudshell report: [occ] chmodded and running, the
   [sqrequest-linux-x64] next to it still 0644, so discovery
   silently skipped it and reported "not found"). A regular
   candidate file in a trusted discovery location is clearly
   meant to be run, so add the execute bits and retry before
   giving up; the error message names the file and the chmod
   command when even that fails (read-only filesystem, foreign
   owner). *)
let try_make_executable path =
  if executable path then true
  else if not (is_regular_file path) then false
  else
    try
      let perm = (Unix.stat path).Unix.st_perm in
      Unix.chmod path (perm lor 0o111);
      executable path
    with Unix.Unix_error _ -> false

let path_dirs_of = function
  | None -> []
  | Some path ->
      String.split_on_char ':' path
      |> List.map (fun dir -> if dir = "" then "." else dir)

(* Release asset names users download side by side without
   renaming (WSL report: sqrequest-linux-x64 next to
   opencode-fast-linux-x64 was missed and free models silently
   fell back to curl). *)
let candidate_names =
  [
    "sqrequest";
    "sqrequest-linux-x64";
    "sqrequest-linux-arm64";
    "sqrequest-darwin-x64";
    "sqrequest-darwin-arm64";
    "sqrequest.exe";
  ]

let has_prefix prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let find_in_dir dir =
  match
    List.find_map
      (fun name ->
        let candidate = Filename.concat dir name in
        if executable candidate then Some candidate else None)
      candidate_names
  with
  | Some _ as found -> found
  | None -> (
      (* Any other sqrequest-* executable in the directory. *)
      match Sys.readdir dir with
      | exception Sys_error _ -> None
      | entries ->
          Array.to_list entries |> List.sort String.compare
          |> List.find_map (fun name ->
                 if has_prefix "sqrequest-" name then
                   let candidate = Filename.concat dir name in
                   if executable candidate then Some candidate else None
                 else None))

let find_nonexec_in_dir dir =
  let nonexec name =
    let candidate = Filename.concat dir name in
    if is_regular_file candidate && not (executable candidate) then
      Some candidate
    else None
  in
  match List.find_map nonexec candidate_names with
  | Some _ as found -> found
  | None -> (
      match Sys.readdir dir with
      | exception Sys_error _ -> None
      | entries ->
          Array.to_list entries |> List.sort String.compare
          |> List.find_map (fun name ->
                 if has_prefix "sqrequest-" name then nonexec name
                 else None))

let find_in_path () =
  path_dirs_of (Sys.getenv_opt "PATH")
  |> List.find_map (fun dir -> find_in_dir dir)

(* --- executable directory resolution --- *)

let normalize_absolute path =
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: acc' -> go acc' rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let strip_deleted_suffix path =
  let suffix = " (deleted)" in
  if
    String.length path > String.length suffix
    && String.sub path
         (String.length path - String.length suffix)
         (String.length suffix)
       = suffix
  then
    String.sub path 0 (String.length path - String.length suffix)
  else path

(* Directory a possibly-relative, possibly bare [name] (argv0
   or Sys.executable_name) resolves to: absolute and slashful
   relative names resolve against [cwd]; a bare name resolves
   through PATH (renamed binary invoked as [occ] from PATH).
   [None] when a bare name is not on PATH. *)
let exe_dir_of ~cwd ~path name =
  if name = "" then None
  else if not (Filename.is_relative name) then
    Some (normalize_absolute (Filename.dirname name))
  else if String.contains name '/' then
    Some
      (normalize_absolute
         (Filename.dirname (Filename.concat cwd name)))
  else
    path_dirs_of path
    |> List.find_map (fun dir ->
           let candidate = Filename.concat dir name in
           if is_regular_file candidate then
             Some
               (normalize_absolute
                  (if Filename.is_relative dir then
                     Filename.concat cwd dir
                   else dir))
           else None)

(* Every directory that counts as "next to the executable":
   /proc/self/exe (symlink-resolved real binary),
   Sys.executable_name, and argv0 (covers a wrapper/symlink
   named e.g. [occ] with sqrequest next to the link, and
   platforms where executable_name is just argv0). *)
let exe_dirs_of ~proc_exe ~executable_name ~argv0 ~cwd ~path =
  [
    Option.map strip_deleted_suffix proc_exe;
    Some executable_name;
    Some argv0;
  ]
  |> List.filter_map (function
       | Some name -> exe_dir_of ~cwd ~path name
       | None -> None)
  |> List.fold_left
       (fun acc dir -> if List.mem dir acc then acc else acc @ [ dir ])
       []

let search_dirs () =
  let proc_exe =
    try Some (Unix.readlink "/proc/self/exe")
    with Unix.Unix_error _ -> None
  in
  exe_dirs_of ~proc_exe ~executable_name:Sys.executable_name
    ~argv0:(if Array.length Sys.argv > 0 then Sys.argv.(0) else "")
    ~cwd:(Sys.getcwd ()) ~path:(Sys.getenv_opt "PATH")

let candidates_of dirs =
  List.concat_map
    (fun dir -> List.map (Filename.concat dir) candidate_names)
    dirs

(* Diagnostics from the last [find], for the missing error. *)
let last_searched : string list ref = ref []
let last_path_dirs : string list ref = ref []
let last_nonexecutable : string list ref = ref []

let missing_message_of ~searched ~path_dirs ~nonexecutable =
  let base =
    "sqrequest not found: free models need the bundled sqrequest \
     program (the free gateway rejects curl with a free usage \
     limit)."
  in
  let searched_part =
    match searched with
    | [] -> ""
    | _ -> " Searched: " ^ String.concat ", " searched ^ "."
  in
  let path_part =
    match path_dirs with
    | [] -> ""
    | _ ->
        " Also searched PATH directories for sqrequest candidates: "
        ^ String.concat ":" path_dirs ^ "."
  in
  let nonexec_part =
    match nonexecutable with
    | [] -> ""
    | paths ->
        " Found but not executable: "
        ^ String.concat ", " paths
        ^ " (run chmod +x on it)."
  in
  base ^ searched_part ^ path_part ^ nonexec_part
  ^ " Download sqrequest-linux-x64 from the same GitHub release \
     and put it next to the opencode executable (keeping that \
     name is fine), or set OPENCODE_SQREQUEST=/path/to/sqrequest. \
     Set OPENCODE_TRANSPORT=curl to force curl anyway."

let missing_message () =
  let searched =
    if !last_searched <> [] then !last_searched
    else candidates_of (search_dirs ())
  in
  missing_message_of ~searched ~path_dirs:!last_path_dirs
    ~nonexecutable:!last_nonexecutable

(* Discovery memo: resolve() runs on every transport selection
   (5x during TUI startup, then per request path), each time
   stat-ing every candidate in every search dir + PATH. The
   result only changes with OPENCODE_SQREQUEST/PATH/argv0, so
   cache keyed by those; a cached hit is revalidated with one
   executable check, a cached miss is retried (the binary may
   be installed mid-session). *)
let find_cache : (string * string option) option ref = ref None
let find_cache_mutex = Mutex.create ()

let find_uncached () =
  let debug = Debug_log.enabled () in
  let dirs = search_dirs () in
  let path_dirs = path_dirs_of (Sys.getenv_opt "PATH") in
  last_searched := candidates_of dirs;
  last_path_dirs := path_dirs;
  last_nonexecutable := [];
  let note_nonexec path =
    if not (List.mem path !last_nonexecutable) then
      last_nonexecutable := !last_nonexecutable @ [ path ]
  in
  let env_path = Sys.getenv_opt "OPENCODE_SQREQUEST" in
  (if debug then
     match env_path with
     | Some path when path <> "" ->
         Debug_log.logf "sqrequest discovery: OPENCODE_SQREQUEST=%s executable=%b"
           path (executable path)
     | _ -> Debug_log.log "sqrequest discovery: OPENCODE_SQREQUEST unset");
  let from_env =
    match env_path with
    | Some path when path <> "" ->
        if executable path || try_make_executable path then Some path
        else begin
          if is_regular_file path then note_nonexec path;
          None
        end
    | _ -> None
  in
  match from_env with
  | Some path as found ->
      if debug then
        Debug_log.logf "sqrequest discovery: selected %s (env)" path;
      found
  | None -> (
      (if debug then
         List.iter
           (fun candidate ->
             Debug_log.logf "sqrequest candidate %s exists=%b executable=%b"
               candidate (Sys.file_exists candidate)
               (executable candidate))
           !last_searched);
      let found =
        match List.find_map find_in_dir dirs with
        | Some _ as found -> found
        | None -> find_in_path ()
      in
      match found with
      | Some path as found ->
          if debug then
            Debug_log.logf "sqrequest discovery: selected %s" path;
          found
      | None -> (
          (* Second pass: a candidate that exists but lost its
             executable bit (downloaded release asset). *)
          let nonexec_candidates =
            List.filter_map find_nonexec_in_dir (dirs @ path_dirs)
          in
          List.iter note_nonexec nonexec_candidates;
          match
            List.find_opt try_make_executable nonexec_candidates
          with
          | Some path as found ->
              if debug then
                Debug_log.logf
                  "sqrequest discovery: selected %s (chmod +x)" path;
              found
          | None ->
              if debug then
                Debug_log.log
                  "sqrequest discovery: not found (env, exe dir \
                   candidates, PATH all missed)";
              None))

let find () =
  let key =
    String.concat "\000"
      [
        Option.value (Sys.getenv_opt "OPENCODE_SQREQUEST") ~default:"";
        Option.value (Sys.getenv_opt "PATH") ~default:"";
        Sys.argv.(0);
      ]
  in
  Mutex.lock find_cache_mutex;
  let cached =
    match !find_cache with
    | Some (cached_key, Some path) when cached_key = key && executable path ->
        Some (Some path)
    | _ -> None
  in
  Mutex.unlock find_cache_mutex;
  match cached with
  | Some found -> found
  | None ->
      let found = find_uncached () in
      Mutex.lock find_cache_mutex;
      find_cache := Some (key, found);
      Mutex.unlock find_cache_mutex;
      found

let last_engine : engine option ref = ref None

let engine_name = function
  | Sqrequest _ -> "sqrequest"
  | Curl -> "curl"

let resolve ~curl_path =
  let engine =
    if curl_path <> "curl" then Curl
    else
      match mode () with
      | Curl_only -> Curl
      | Sqrequest_only -> (
          match find () with
          | Some path -> Sqrequest path
          | None ->
              (* Named but absent: still select sqrequest so the
                 spawn failure is loud, never a silent curl
                 request. *)
              Sqrequest "sqrequest")
      | Auto -> (
          match find () with Some path -> Sqrequest path | None -> Curl)
  in
  last_engine := Some engine;
  (if Debug_log.enabled () then
     Debug_log.logf "transport selected=%s mode=%s curl_path=%s%s"
       (engine_name engine)
       (match mode () with
        | Auto -> "auto"
        | Sqrequest_only -> "sqrequest"
        | Curl_only -> "curl")
       curl_path
       (match engine with
        | Sqrequest path -> " sqrequest=" ^ path
        | Curl ->
            if curl_path <> "curl" then " reason=custom curl_path pins curl"
            else if mode () = Curl_only then
              " reason=OPENCODE_TRANSPORT=curl"
            else " reason=sqrequest not found, curl fallback"));
  engine

(* --- host-mode frame codec (pure) --- *)

let json_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let headers_json headers =
  headers
  |> List.filter (fun (_, value) -> value <> "")
  |> List.map (fun (name, value) ->
         Printf.sprintf "\"%s\":\"%s\"" (json_escape name)
           (json_escape value))
  |> String.concat ","

let request_frame ~id ~url ~method_ ~headers ~body =
  Printf.sprintf
    "{\"id\":%d,\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s},\
     \"body_len\":%d}\n%s"
    id (json_escape url) (json_escape method_) (headers_json headers)
    (String.length body) body

let cancel_frame ~id = Printf.sprintf "{\"id\":%d,\"cancel\":true}\n" id

type response_frame =
  | Head of { id : int; status : int; headers : (string * string) list }
  | Chunk of { id : int; len : int }
  | End of { id : int }
  | Error_frame of { id : int; message : string; code : string option }

(* Parse one host->OCaml JSON line. Chunk payload bytes follow
   the line on the wire and are read by the caller using [len];
   a per-request queue bound keeps RSS well under the 1G red
   line. *)
let parse_response_frame line =
  match Json.parse line with
  | Ok (Json.Object fields) -> (
      let int_field name =
        match List.assoc_opt name fields with
        | Some (Json.Number n) -> (
            match int_of_string_opt n with Some i -> i | None -> 0)
        | _ -> 0
      in
      let string_field name =
        match List.assoc_opt name fields with
        | Some (Json.String s) -> Some s
        | _ -> None
      in
      let id = int_field "id" in
      match string_field "type" with
      | Some "head" ->
          let headers =
            (* sqrequest emits [[k,v],..] pairs (a header may
               repeat); accept the object form too. *)
            match List.assoc_opt "headers" fields with
            | Some (Json.Array pairs) ->
                List.filter_map
                  (function
                    | Json.Array [ Json.String name; Json.String value ]
                      ->
                        Some (name, value)
                    | _ -> None)
                  pairs
            | Some (Json.Object pairs) ->
                List.filter_map
                  (function
                    | name, Json.String value -> Some (name, value)
                    | _ -> None)
                  pairs
            | _ -> []
          in
          Some (Head { id; status = int_field "status"; headers })
      | Some "chunk" -> Some (Chunk { id; len = int_field "len" })
      | Some "end" -> Some (End { id })
      | Some "error" ->
          Some
            (Error_frame
               {
                 id;
                 message =
                   Option.value (string_field "message") ~default:"";
                 code = string_field "code";
               })
      | _ -> None)
  | _ -> None
