(* Repository reference parsing, mirroring core/src/repository.ts
   (read as plain text). *)

type reference = {
  host : string;
  path : string;
  segments : string list;
  repo : string;
  remote : string;
  label : string;
  protocol : string option;
}

exception Invalid_reference of string * string
exception Unsupported_local of string * string
exception Invalid_branch of string * string

let trim text =
  let len = String.length text in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' in
  let start = ref 0 in
  while !start < len && is_space text.[!start] do
    incr start
  done;
  let stop = ref len in
  while !stop > !start && is_space text.[!stop - 1] do
    decr stop
  done;
  String.sub text !start (!stop - !start)

let starts_with prefix text =
  String.length text >= String.length prefix
  && String.sub text 0 (String.length prefix) = prefix

let ends_with suffix text =
  String.length text >= String.length suffix
  && String.sub text (String.length text - String.length suffix)
       (String.length suffix)
     = suffix

let strip_suffix suffix text =
  if ends_with suffix text then
    String.sub text 0 (String.length text - String.length suffix)
  else text

let normalize_input input =
  let text = trim input in
  let text =
    if starts_with "git+" text then
      String.sub text 4 (String.length text - 4)
    else text
  in
  let text =
    match String.index_opt text '#' with
    | Some i -> String.sub text 0 i
    | None -> text
  in
  let rec strip_slashes text =
    if ends_with "/" text then
      strip_slashes (String.sub text 0 (String.length text - 1))
    else text
  in
  strip_slashes text

let trim_git_suffix input = strip_suffix ".git" input

let parts input =
  String.split_on_char '/' input
  |> List.map (fun item -> trim_git_suffix (trim item))
  |> List.filter (fun item -> item <> "")

let safe_segment input =
  input <> "." && input <> ".."
  && not (String.contains input ':')
  && not
       (String.exists
          (fun c -> c = ' ' || c = '\t' || c = '\n' || c = '/' || c = '\\')
          input)

(* cachePath makes each `:`-separated host part a directory. *)
let safe_host input =
  input <> "" && not (starts_with "-" input)
  && List.for_all safe_segment (String.split_on_char ':' input)

let host_like input =
  String.contains input '.' || String.contains input ':'
  || input = "localhost"

let github_remote pathname =
  match Sys.getenv_opt "OPENCODE_REPO_CLONE_GITHUB_BASE_URL" with
  | None | Some "" -> "https://github.com/" ^ pathname ^ ".git"
  | Some base ->
      let base = if ends_with "/" base then base else base ^ "/" in
      base ^ pathname ^ ".git"

let build_remote ~host ~segments ?remote ?protocol () =
  let segments =
    List.map trim_git_suffix segments |> List.filter (fun s -> s <> "")
  in
  if
    (not (safe_host host)) || segments = []
    || List.exists (fun segment -> not (safe_segment segment)) segments
  then None
  else
    let repository_path = String.concat "/" segments in
    let host = String.lowercase_ascii host in
    Some
      {
        host;
        path = repository_path;
        segments;
        repo = List.nth segments (List.length segments - 1);
        remote =
          (match remote with
          | Some remote -> remote
          | None ->
              if host = "github.com" then github_remote repository_path
              else "https://" ^ host ^ "/" ^ repository_path ^ ".git");
        label =
          (if host = "github.com" && List.length segments = 2 then
             repository_path
           else host ^ "/" ^ repository_path);
        protocol;
      }

let percent_decode text =
  let buf = Buffer.create (String.length text) in
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  in
  let rec loop i =
    if i < String.length text then
      if
        text.[i] = '%' && i + 2 < String.length text
        && hex text.[i + 1] <> None && hex text.[i + 2] <> None
      then (
        let hi = Option.get (hex text.[i + 1]) in
        let lo = Option.get (hex text.[i + 2]) in
        Buffer.add_char buf (Char.chr ((hi * 16) + lo));
        loop (i + 3))
      else (
        Buffer.add_char buf text.[i];
        loop (i + 1))
  in
  loop 0;
  Buffer.contents buf

let build_file ~url_path ~remote =
  let file_path = percent_decode url_path in
  let segments =
    String.split_on_char '/' file_path
    |> List.concat_map (String.split_on_char '\\')
    |> List.filter (fun s -> s <> "")
  in
  if segments = [] then None
  else
    Some
      {
        host = "file";
        path = file_path;
        segments = List.map (strip_suffix ":") segments;
        repo = trim_git_suffix (List.nth segments (List.length segments - 1));
        remote;
        label = file_path;
        protocol = Some "file:";
      }

let contains_sub text sub =
  let lt = String.length text and ls = String.length sub in
  let rec loop i =
    if i + ls > lt then false
    else if String.sub text i ls = sub then true
    else loop (i + 1)
  in
  loop 0

let parse input =
  let cleaned = normalize_input input in
  if cleaned = "" then None
  else if starts_with "github:" cleaned then
    let rest = String.sub cleaned 7 (String.length cleaned - 7) in
    match parts rest with
    | [ owner; repo ]
      when (not (String.contains owner ' '))
           && not (String.contains repo ' ') ->
        build_remote ~host:"github.com" ~segments:[ owner; repo ] ()
    | _ -> None
  else if not (contains_sub cleaned "://") then
    (* scp-like [user@]host:path *)
    let scp =
      match String.index_opt cleaned ':' with
      | Some colon ->
          let before = String.sub cleaned 0 colon in
          let after =
            String.sub cleaned (colon + 1) (String.length cleaned - colon - 1)
          in
          let host =
            match String.rindex_opt before '@' with
            | Some at ->
                String.sub before (at + 1) (String.length before - at - 1)
            | None -> before
          in
          if
            host <> "" && after <> ""
            && (not (String.contains before '/'))
            && not (String.contains host ' ')
          then Some (host, after)
          else None
      | None -> None
    in
    match scp with
    | Some (host, path) ->
        build_remote ~host ~segments:(parts path) ~remote:cleaned ()
    | None -> (
        let direct = parts cleaned in
        match direct with
        | first :: rest when List.length direct >= 2 && host_like first ->
            build_remote ~host:first ~segments:rest ()
        | [ _; _ ] -> build_remote ~host:"github.com" ~segments:direct ()
        | _ -> None)
  else
    (* URL form *)
    let scheme_end =
      let rec find i =
        if i + 2 < String.length cleaned && String.sub cleaned i 3 = "://"
        then Some i
        else if i < String.length cleaned then find (i + 1)
        else None
      in
      find 0
    in
    match scheme_end with
    | None -> None
    | Some colon ->
        let protocol = String.sub cleaned 0 (colon + 1) in
        let rest =
          String.sub cleaned (colon + 3) (String.length cleaned - colon - 3)
        in
        if protocol = "file:" then
          let path =
            if starts_with "/" rest then rest
            else
              match String.index_opt rest '/' with
              | Some i -> String.sub rest i (String.length rest - i)
              | None -> "/" ^ rest
          in
          build_file ~url_path:path ~remote:cleaned
        else
          let authority, pathname =
            match String.index_opt rest '/' with
            | Some i ->
                ( String.sub rest 0 i,
                  String.sub rest i (String.length rest - i) )
            | None -> (rest, "")
          in
          let host =
            match String.rindex_opt authority '@' with
            | Some at ->
                String.sub authority (at + 1)
                  (String.length authority - at - 1)
            | None -> authority
          in
          let host = percent_decode host in
          let segments = parts (percent_decode pathname) in
          build_remote ~host ~segments
            ~remote:
              (if String.lowercase_ascii host = "github.com" then
                 github_remote (String.concat "/" segments)
               else cleaned)
            ~protocol ()

let is_file reference = reference.protocol = Some "file:"
let is_remote reference = not (is_file reference)

let parse_remote input =
  match parse input with
  | None ->
      raise
        (Invalid_reference
           ( input,
             "Repository must be a git URL, host/path reference, or \
              GitHub owner/repo shorthand" ))
  | Some reference ->
      if not (is_remote reference) then
        raise
          (Unsupported_local
             (input, "Local file repositories are not supported"));
      reference

let validate_branch branch =
  let valid_char c =
    (c >= 'A' && c <= 'Z')
    || (c >= 'a' && c <= 'z')
    || (c >= '0' && c <= '9')
    || c = '/' || c = '_' || c = '.' || c = '-'
  in
  if
    branch <> "" && String.for_all valid_char branch
    && not (starts_with "-" branch)
    && not (contains_sub branch "..")
  then ()
  else
    raise
      (Invalid_branch
         ( branch,
           "Branch must contain only alphanumeric characters, /, _, ., \
            and -, and cannot start with - or contain .." ))

let encode_uri_component text =
  let buf = Buffer.create (String.length text) in
  String.iter
    (fun c ->
      let unreserved =
        (c >= 'A' && c <= 'Z')
        || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9')
        || List.mem c [ '-'; '_'; '.'; '!'; '~'; '*'; '\''; '('; ')' ]
      in
      if unreserved then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" (Char.code c)))
    text;
  Buffer.contents buf

(* Checkouts are keyed by remote and branch: a branch-specific
   reference gets its own directory so branchless refreshes can never
   move it. The branch is percent-encoded because valid branch names
   may contain `/`. *)
let cache_path root reference ?branch () =
  let base =
    List.fold_left Filename.concat root
      (String.split_on_char ':' reference.host @ reference.segments)
  in
  match branch with
  | Some branch when branch <> "" ->
      base ^ "@" ^ encode_uri_component branch
  | _ -> base

let cache_identity reference = reference.host ^ "/" ^ reference.path
let same left right = cache_identity left = cache_identity right
