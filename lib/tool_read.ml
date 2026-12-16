(* The [read] tool, mirroring opencode's built-in read tool.
   Source evidence: packages/core/src/tool/plugin/read.ts and
   packages/core/src/tool/read-filesystem.ts in the original tree.
   See docs/TOOL-READ.md for the alignment record and remaining gaps. *)

let name = "read"

let id = "opencode.tool.read"

let description =
  String.concat " "
    [
      "Read the contents of a file or directory. Supports text files, images, and PDFs.";
      "Each text line is prefixed by its 1-based line number as <line>: <content>. The prefix is for reference and is not part of the file content. Directory entries are returned one per line.";
      "Use offset and limit to read large files or directories in sections. Prefer one larger read over many small slices, and use grep to find specific content in large files.";
    ]

let max_read_lines = 2_000

let max_read_bytes = 50 * 1024

let max_media_ingest_bytes = 20 * 1024 * 1024

let excerpt_chars = 2_000

let tail_lines = 100

type input = { path : string; offset : int option; limit : int option }

type oversized_line = { line : int; bytes : int; excerpt : string }

type output =
  | Text of {
      offset : int;
      next : int option;
      content : string;
      line_count : int;
      oversized : oversized_line option;
    }
  | Directory of { next : int option; entries : string list }
  | Media of { mime : string; name : string; uri : string; bytes : string }

type result = { output : output; path : string; truncated : bool }

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
}

(* ---------- path handling ---------- *)

let is_absolute path = String.length path > 0 && path.[0] = '/'

let expand_home path =
  if path = "~" then Sys.getenv_opt "HOME" |> Option.value ~default:path
  else if String.length path > 2 && String.sub path 0 2 = "~/" then
    match Sys.getenv_opt "HOME" with
    | Some home -> home ^ String.sub path 1 (String.length path - 1)
    | None -> path
  else path

(* Lexical normalization: collapse "." and ".." without touching the disk,
   matching the original's lexical resolution before permission checks. *)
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

let resource_of ~cwd absolute =
  if contains ~root:cwd absolute then
    if absolute = cwd then "."
    else String.sub absolute (String.length cwd + 1)
           (String.length absolute - String.length cwd - 1)
  else absolute

let dirname path =
  match String.rindex_opt path '/' with
  | None -> "."
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i

let basename path =
  match String.rindex_opt path '/' with
  | None -> path
  | Some i -> String.sub path (i + 1) (String.length path - i - 1)

(* Permission requests in the original's order: external_directory first
   when the target is outside the working directory, then read. *)
let permission_requests ~cwd (input : input) =
  let absolute = resolve ~cwd input.path in
  let resource = resource_of ~cwd absolute in
  let read_request = { action = "read"; resources = [ resource ]; save = [ "*" ] } in
  if contains ~root:cwd absolute then [ read_request ]
  else
    let boundary = dirname absolute in
    [
      {
        action = "external_directory";
        resources = [ boundary ^ "/*" ];
        save = [ boundary ^ "/*" ];
      };
      read_request;
    ]

(* ---------- helpers ---------- *)

let read_whole path =
  let ic = open_in_bin path in
  let buf = Buffer.create 8192 in
  (try
     while true do
       Buffer.add_channel buf ic 8192
     done
   with End_of_file -> ());
  close_in ic;
  Buffer.contents buf

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let media_mime bytes =
  if starts_with bytes "\x89PNG\r\n\x1a\n" then Some "image/png"
  else if starts_with bytes "\xff\xd8\xff" then Some "image/jpeg"
  else if starts_with bytes "GIF87a" || starts_with bytes "GIF89a" then
    Some "image/gif"
  else if
    String.length bytes >= 12
    && String.sub bytes 0 4 = "RIFF"
    && String.sub bytes 8 4 = "WEBP"
  then Some "image/webp"
  else if starts_with bytes "%PDF-" then Some "application/pdf"
  else None

(* First [excerpt_chars] UTF-8 code points, as the original excerpt. *)
let excerpt text =
  let n = String.length text in
  let rec go i count =
    if i >= n || count >= excerpt_chars then String.sub text 0 i
    else
      let c = Char.code text.[i] in
      let step =
        if c < 0x80 then 1 else if c < 0xe0 then 2 else if c < 0xf0 then 3 else 4
      in
      go (min n (i + step)) (count + 1)
  in
  go 0 0

let strip_cr line =
  let n = String.length line in
  if n > 0 && line.[n - 1] = '\r' then String.sub line 0 (n - 1) else line

let split_lines content =
  if content = "" then []
  else
    let lines = String.split_on_char '\n' content in
    match List.rev lines with
    | "" :: rest -> List.rev rest
    | _ -> lines

(* ---------- missing path suggestions ---------- *)

let stem name =
  match String.rindex_opt name '.' with
  | Some i when i > 0 -> String.sub name 0 i
  | _ -> name

let similar names requested =
  let lower = String.lowercase_ascii in
  let wanted = lower requested in
  let wanted_stem = stem wanted in
  names
  |> List.filter (fun entry -> entry <> requested)
  |> List.filter_map (fun entry ->
         let candidate = lower entry in
         let rank =
           if candidate = wanted then Some 1
           else if stem candidate = wanted_stem then Some 2
           else if
             String.length candidate >= 3
             && (starts_with candidate wanted || starts_with wanted candidate)
           then Some 3
           else None
         in
         Option.map (fun rank -> (rank, entry)) rank)
  |> List.sort (fun (a, x) (b, y) ->
         if a <> b then compare a b else String.compare x y)
  |> List.filteri (fun i _ -> i < 3)
  |> List.map snd

let list_names dir =
  try Ok (Array.to_list (Sys.readdir dir)) with Sys_error _ -> Error ()

let missing_message ~input ~absolute =
  let folder = dirname absolute in
  match list_names folder with
  | Ok names ->
      let suggestions =
        similar names (basename input)
        |> List.map (fun entry -> dirname input ^ "/" ^ entry)
      in
      let base = "File not found: " ^ input in
      if suggestions = [] then base
      else
        base ^ "\n\nDid you mean one of these?\n"
        ^ String.concat "\n" suggestions
  | Error () ->
      (* Walk up to the nearest existing folder, as the original does. *)
      let rec up child parent =
        if parent = child then
          "File not found: " ^ input
        else
          match list_names parent with
          | Ok names ->
              let suggestions =
                similar names (basename child)
                |> List.map (fun entry -> parent ^ "/" ^ entry)
              in
              let base =
                Printf.sprintf
                  "File not found: %s\n\nThe folder %s does not exist. The nearest folder that does is %s."
                  input child parent
              in
              if suggestions = [] then base
              else
                base ^ "\n\nDid you mean one of these?\n"
                ^ String.concat "\n" suggestions
          | Error () -> up parent (dirname parent)
      in
      up folder (dirname folder)

(* ---------- text paging ---------- *)

let text_output ~resource content (input : input) =
  let lines = split_lines content |> List.map strip_cr in
  let total = List.length lines in
  if
    input.offset = None && input.limit = None
    && String.length content <= max_read_bytes
    && total <= max_read_lines
  then
    if String.contains content '\000' then
      Error ("Cannot read binary file: " ^ resource)
    else
      Ok
        (Text
           {
             offset = 1;
             next = None;
             content;
             line_count = total;
             oversized = None;
           })
  else
  let requested = Option.value input.offset ~default:1 in
  let limit = min (Option.value input.limit ~default:max_read_lines) max_read_lines in
  let from, tail =
    if requested < 0 then (max 1 (total + 1 + requested), false)
    else if requested > total && total > 0 then
      (max 1 (total + 1 - min (Option.value input.limit ~default:tail_lines) tail_lines), true)
    else (requested, false)
  in
  let indexed = List.mapi (fun i line -> (i + 1, line)) lines in
  let selected = List.filter (fun (n, _) -> n >= from) indexed in
  let rec collect acc size count = function
    | [] -> (List.rev acc, None, None)
    | (n, line) :: rest ->
        let bytes = String.length line in
        if bytes > max_read_bytes then
          if count > 0 && not tail then (List.rev acc, Some n, None)
          else
            let oversized =
              { line = n; bytes; excerpt = excerpt line }
            in
            let next = if rest = [] then None else Some (n + 1) in
            ([], next, Some oversized)
        else if (not tail) && count >= limit then (List.rev acc, Some n, None)
        else
          let cost = bytes + if count > 0 then 1 else 0 in
          if (not tail) && count > 0 && size + cost > max_read_bytes then
            (List.rev acc, Some n, None)
          else collect ((n, line) :: acc) (size + cost) (count + 1) rest
  in
  let page, next, oversized = collect [] 0 0 selected in
  let page, from =
    if tail then
      (* A past-end tail is also bounded by the byte cap. *)
      let rec trim lines =
        let size =
          List.fold_left (fun acc (_, line) -> acc + String.length line + 1) 0 lines
        in
        if size > max_read_bytes && List.length lines > 1 then
          trim (List.tl lines)
        else lines
      in
      let trimmed = trim page in
      let start =
        match trimmed with (n, _) :: _ -> n | [] -> from
      in
      (trimmed, start)
    else (page, from)
  in
  let content = String.concat "\n" (List.map snd page) in
  if String.contains content '\000'
     || (match oversized with
         | Some o -> String.contains o.excerpt '\000'
         | None -> false)
  then Error ("Cannot read binary file: " ^ resource)
  else
    Ok
      (Text
         {
           offset =
             (match oversized with Some o -> o.line | None -> from);
           next;
           content;
           line_count = List.length page;
           oversized;
         })

let directory_output absolute (input : input) resource =
  match input.offset with
  | Some offset when offset < 0 ->
      Error
        (Printf.sprintf
           "A negative offset only works for files, and %s is a directory"
           resource)
  | _ ->
      let offset = max 1 (Option.value input.offset ~default:1) in
      let limit =
        min (Option.value input.limit ~default:max_read_lines) max_read_lines
      in
      let entries =
        Sys.readdir absolute |> Array.to_list
        |> List.filter_map (fun entry ->
               let path = absolute ^ "/" ^ entry in
               match (Unix.stat path).Unix.st_kind with
               | Unix.S_DIR -> Some (entry ^ "/", true)
               | Unix.S_REG -> Some (entry, false)
               | _ -> None
               | exception Unix.Unix_error _ -> None)
        |> List.sort (fun (a, a_dir) (b, b_dir) ->
               if a_dir <> b_dir then compare b_dir a_dir
               else String.compare a b)
        |> List.map fst
      in
      let total = List.length entries in
      let selected =
        entries
        |> List.filteri (fun i _ -> i >= offset - 1 && i < offset - 1 + limit)
      in
      let next =
        if offset - 1 + List.length selected < total then
          Some (offset + List.length selected)
        else None
      in
      Ok (Directory { next; entries = selected })

(* ---------- execute ---------- *)

(* [authorize] receives each permission request in order and returns
   whether it is allowed. The original asserts external_directory then
   read through its Permission service before touching the filesystem. *)
let execute ~cwd ~authorize (input : input) =
  if input.limit = Some 0 then Error "Limit must be a positive integer"
  else
    let requests = permission_requests ~cwd input in
    if not (List.for_all authorize requests) then
      Error
        (Printf.sprintf "Permission denied: %s %s"
           (List.hd (List.rev requests)).action
           (String.concat ", " (List.hd (List.rev requests)).resources))
    else
      let absolute = resolve ~cwd input.path in
      let resource = resource_of ~cwd absolute in
      match Unix.stat absolute with
      | exception Unix.Unix_error (Unix.ENOENT, _, _) ->
          Error (missing_message ~input:input.path ~absolute)
      | exception Unix.Unix_error _ ->
          Error ("Unable to read " ^ input.path)
      | stat -> (
          match stat.Unix.st_kind with
          | Unix.S_DIR -> (
              match directory_output absolute input resource with
              | Ok output ->
                  let truncated =
                    match output with
                    | Directory { next; _ } -> next <> None
                    | _ -> false
                  in
                  Ok { output; path = input.path; truncated }
              | Error message -> Error message)
          | Unix.S_REG -> (
              let bytes = read_whole absolute in
              match media_mime bytes with
              | Some mime ->
                  if String.length bytes > max_media_ingest_bytes then
                    Error
                      (Printf.sprintf
                         "Media exceeds %d byte ingestion limit: %s"
                         max_media_ingest_bytes resource)
                  else
                    Ok
                      {
                        output =
                          Media
                            {
                              mime;
                              name = basename absolute;
                              uri = "file://" ^ absolute;
                              bytes;
                            };
                        path = input.path;
                        truncated = false;
                      }
              | None -> (
                  match text_output ~resource bytes input with
                  | Ok output ->
                      let truncated =
                        match output with
                        | Text { next; oversized; _ } ->
                            next <> None || oversized <> None
                        | _ -> false
                      in
                      Ok { output; path = input.path; truncated }
                  | Error message -> Error message))
          | _ ->
              Error ("Path is not a file or directory: " ^ resource))

(* ---------- model content ---------- *)

let size_text bytes =
  if bytes >= 1024 * 1024 then
    Printf.sprintf "%.1f MB" (float_of_int bytes /. 1024. /. 1024.)
  else Printf.sprintf "%d KB" ((bytes + 1023) / 1024)

let media_kind mime =
  if mime = "application/pdf" then "PDF"
  else if starts_with mime "audio/" then "Audio"
  else if starts_with mime "video/" then "Video"
  else "Image"

let to_model_content ~path ~offset output =
  match output with
  | Media { mime; _ } -> media_kind mime ^ " read successfully"
  | Directory { next; entries } ->
      let start = Option.value offset ~default:1 in
      let header =
        if entries = [] then
          Printf.sprintf "Read directory %s, 0 entries" path
        else
          Printf.sprintf "Read directory %s, entries %d-%d" path start
            (start + List.length entries - 1)
      in
      let lines = header :: entries in
      let lines =
        match next with
        | Some next ->
            lines
            @ [
                Printf.sprintf
                  "[Output truncated. Continue reading with offset: %d]" next;
              ]
        | None -> lines
      in
      String.concat "\n" lines
  | Text { offset = start; next; content; line_count; oversized } ->
      let past_end =
        match offset with Some requested -> start < requested | None -> false
      in
      let truncated_line =
        match next with
        | Some next ->
            [
              Printf.sprintf
                "[Output truncated. Continue reading with offset: %d]" next;
            ]
        | None -> []
      in
      (match oversized with
       | Some o ->
           let total = o.line in
           let header =
             Printf.sprintf "Read file %s, line %d" path o.line
             ^ (if past_end then
                  Printf.sprintf
                    " (offset %d is past the end; the file has %d %s)"
                    (Option.get offset) total
                    (if total = 1 then "line" else "lines")
                else "")
           in
           String.concat "\n"
             ([
                header;
                Printf.sprintf
                  "%d: [line %d is %s; only its first %s characters are shown below]"
                  o.line o.line (size_text o.bytes)
                  "2,000";
                o.excerpt;
              ]
             @ truncated_line)
       | None ->
           let lines =
             if line_count = 0 then []
             else
               String.split_on_char '\n' content
               |> List.filteri (fun i _ -> i < line_count)
           in
           let total = start + List.length lines - 1 in
           let header =
             (if lines = [] then Printf.sprintf "Read file %s, 0 lines" path
              else Printf.sprintf "Read file %s, lines %d-%d" path start total)
             ^ (if past_end then
                  Printf.sprintf
                    " (offset %d is past the end; the file has %d %s)"
                    (Option.get offset) total
                    (if total = 1 then "line" else "lines")
                else "")
           in
           let numbered =
             List.mapi
               (fun i line -> Printf.sprintf "%d: %s" (start + i) line)
               lines
           in
           String.concat "\n" ((header :: numbered) @ truncated_line))
