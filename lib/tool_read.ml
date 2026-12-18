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

(* read.ts description(true): catalog/search text under full_codemode. *)
let codemode_description =
  "Read a file or directory: text, images, and PDFs. An image or \
   PDF is attached to the execute result even if the program \
   doesn't return it. A call returns one page, at most 2000 lines \
   or 50 KB, and `next` is where the following page starts. Use \
   `Bun.file` to read files without these limits."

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

(* A virtual (skill://) skill as the read leaf needs it: the
   manifest body plus its other files, and the Skill.approval
   resources/save for the skill assert. *)
type virtual_skill = {
  skill_id : string;
  approval_resources : string list;
  approval_save : string list;
  manifest : string;
  files : (string * string) list;
}

(* SessionInstructions.discover input, local-environment subset. *)
type discover_info = {
  absolute : string;
  is_directory : bool;
  external_ : bool;
}

(* ---------- path handling ---------- *)

let is_absolute path = String.length path > 0 && path.[0] = '/'

let expand_home path =
  if path = "~" then Sys.getenv_opt "HOME" |> Option.value ~default:path
  else if String.length path >= 2 && String.sub path 0 2 = "~/" then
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

(* TextDecoder semantics: strip BOM, replace invalid UTF-8. *)
let utf8_lossy text =
  let text =
    if String.length text >= 3 && String.sub text 0 3 = "\xef\xbb\xbf"
    then String.sub text 3 (String.length text - 3)
    else text
  in
  let buf = Buffer.create (String.length text) in
  let n = String.length text in
  let rec go i =
    if i < n then
      let c = Char.code text.[i] in
      let len, min =
        if c < 0x80 then (1, 0)
        else if c >= 0xc2 && c <= 0xdf then (2, 0x80)
        else if c >= 0xe0 && c <= 0xef then (3, 0x800)
        else if c >= 0xf0 && c <= 0xf4 then (4, 0x10000)
        else (0, 0)
      in
      if len = 0 || i + len > n then begin
        Buffer.add_string buf "\xef\xbf\xbd"; go (i + 1)
      end else
        let cp = ref (c land (0x7f lsr len)) in
        let ok = ref true in
        for j = 1 to len - 1 do
          let cc = Char.code text.[i + j] in
          if cc < 0x80 || cc > 0xbf then ok := false
          else cp := (!cp lsl 6) lor (cc land 0x3f)
        done;
        if (not !ok) || !cp < min || !cp > 0x10ffff
           || (!cp >= 0xd800 && !cp <= 0xdfff)
        then begin Buffer.add_string buf "\xef\xbf\xbd"; go (i + 1) end
        else begin Buffer.add_substring buf text i len; go (i + len) end
  in
  go 0; Buffer.contents buf

(* FileAccess context for the local environment: internal is the
   cwd or the worktree (project directory, defaulting to the
   nearest .git/.hg ancestor of the cwd), resources stay relative
   to the cwd, and an external boundary is the directory itself or
   a file's parent with save widened to the project root. *)
let access_context ~cwd ?project_directory ?home () : File_access.context =
  {
    directory = cwd;
    project_directory =
      (match project_directory with
       | Some directory -> directory
       | None ->
           Option.value
             (File_access.project_root ~exists:Sys.file_exists cwd)
             ~default:cwd);
    home =
      (match home with
       | Some home -> home
       | None -> Option.value (Sys.getenv_opt "HOME") ~default:cwd);
    environment_id = "local";
    type_following =
      (fun absolute ->
        try
          match (Unix.stat absolute).Unix.st_kind with
          | Unix.S_DIR -> Some File_access.Directory
          | _ -> Some File_access.File
        with Unix.Unix_error _ -> None);
    exists = Sys.file_exists;
    ready = true;
  }

let resolve_target ~cwd ?project_directory ?home ?kind path =
  File_access.resolve
    (access_context ~cwd ?project_directory ?home ())
    ?kind path

let external_request (target : File_access.target) =
  match target.external_directory with
  | None -> None
  | Some external_ ->
      Some
        {
          action = "external_directory";
          resources = [ external_.resource ];
          save = [ Option.value external_.save ~default:external_.resource ];
        }

(* Permission requests in the original's order: external_directory
   first when the target is outside cwd/worktree, then read with
   save ["*"] (FileAccess.authorizeRead). *)
let permission_requests ~cwd ?project_directory ?home (input : input) =
  let target = resolve_target ~cwd ?project_directory ?home input.path in
  (match external_request target with Some request -> [ request ] | None -> [])
  @ [ { action = "read"; resources = [ target.resource ]; save = [ "*" ] } ]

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

(* read-filesystem.ts: Mime.detectMedia(first.bytes), kept only
   for MEDIA_MIMES or Mime.audioVideo. *)
let media_mimes =
  [ "image/png"; "image/jpeg"; "image/gif"; "image/webp"; "application/pdf" ]

let media_mime bytes =
  match Mime.detect_media bytes with
  | Some mime
    when List.mem mime media_mimes || List.mem mime Mime.audio_video ->
      Some mime
  | _ -> None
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

let count_lines_text content =
  if content = "" then 0
  else
    let count = ref 0 in
    String.iter (fun c -> if c = '\n' then incr count) content;
    !count + if content.[String.length content - 1] = '\n' then 0 else 1

(* ---------- missing path suggestions ---------- *)

(* Decode UTF-8 code points; invalid bytes decode as their own
   byte value so comparisons stay total. *)
let codepoints s =
  let n = String.length s in
  let rec go i acc =
    if i >= n then List.rev acc
    else
      let c = Char.code s.[i] in
      let len, cp =
        if c < 0x80 then (1, c)
        else if c >= 0xC2 && c <= 0xDF && i + 1 < n then
          (2, ((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F))
        else if c >= 0xE0 && c <= 0xEF && i + 2 < n then
          ( 3,
            ((c land 0x0F) lsl 12)
            lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
            lor (Char.code s.[i + 2] land 0x3F) )
        else if c >= 0xF0 && c <= 0xF4 && i + 3 < n then
          ( 4,
            ((c land 0x07) lsl 18)
            lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
            lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
            lor (Char.code s.[i + 3] land 0x3F) )
        else (1, c)
      in
      go (i + len) (cp :: acc)
  in
  go 0 []

(* read.ts canonical: NFC, NBSP/NNBSP as space, curly single
   quotes as '.  Compared as NFD code points (NFC equivalence). *)
let canonical name =
  codepoints name
  |> List.map (function
       | 0x00A0 | 0x202F -> Char.code ' '
       | 0x2018 | 0x2019 -> Char.code '\''
       | cp -> cp)
  |> Unicode_norm.decompose

(* node:path extname for a basename. *)
let extname name =
  let n = String.length name in
  let rec last_dot i =
    if i < 0 then None
    else if name.[i] = '.' then Some i
    else last_dot (i - 1)
  in
  match last_dot (n - 1) with
  | None -> ""
  | Some 0 -> ""
  | Some i ->
      (* "..foo" / "..." have no extension. *)
      let rec all_dots j = j >= i || (name.[j] = '.' && all_dots (j + 1)) in
      if all_dots 0 then ""
      else String.sub name i (n - i)

let stem name =
  let ext = extname name in
  let stem = String.sub name 0 (String.length name - String.length ext) in
  if stem = "" then name else stem

let edit_distance a b =
  let la = String.length a and lb = String.length b in
  let previous = Array.init (lb + 1) (fun index -> index) in
  for i = 1 to la do
    let current = Array.make (lb + 1) i in
    for j = 1 to lb do
      current.(j) <-
        min
          (min (previous.(j) + 1) (current.(j - 1) + 1))
          (previous.(j - 1) + if a.[i - 1] = b.[j - 1] then 0 else 1)
    done;
    Array.blit current 0 previous 0 (lb + 1)
  done;
  previous.(lb)

let contains_sub haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

(* read.ts similar: same name ignoring case, then same stem with
   another extension, then one containing the other, then a typo
   in the stem.  Names differing only in look-alike characters
   (canonical-equal) are alternatePath's, never suggestions. *)
let similar names requested =
  let lower = String.lowercase_ascii in
  let name = lower requested in
  let wanted = stem name in
  let typos =
    if String.length wanted < 3 then 0
    else if String.length wanted < 5 then 1
    else 2
  in
  let tier candidate =
    if candidate = name then Some 1
    else if canonical candidate = canonical name then None
    else
      let found = stem candidate in
      if found = wanted then Some 2
      else if
        min (String.length found) (String.length wanted) >= 3
        && (contains_sub candidate name || contains_sub name candidate
           || contains_sub found wanted || contains_sub wanted found)
      then Some 3
      else if
        typos > 0
        && abs (String.length found - String.length wanted) <= typos
        && edit_distance found wanted <= typos
      then Some 4
      else None
  in
  names
  |> List.filter (fun entry -> entry <> requested)
  |> List.filter_map (fun entry ->
         Option.map
           (fun rank -> (rank, edit_distance (lower entry) name, entry))
           (tier (lower entry)))
  |> List.sort (fun (rank_a, dist_a, a) (rank_b, dist_b, b) ->
         if rank_a <> rank_b then compare rank_a rank_b
         else if dist_a <> dist_b then compare dist_a dist_b
         else String.compare a b)
  |> List.filteri (fun i _ -> i < 3)
  |> List.map (fun (_, _, entry) -> entry)

(* Environment listing outcome: a missing folder walks up, any
   other failure is unknown and only the plain message is shown. *)
type listing = Found of string list | Missing_folder | Unknown_folder

let listing dir =
  match Sys.readdir dir with
  | entries -> Found (Array.to_list entries)
  | exception Sys_error _ -> (
      match Unix.stat dir with
      | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
          Missing_folder
      | exception Unix.Unix_error _ -> Unknown_folder
      | _ -> Unknown_folder)

let did_you_mean suggestions =
  match suggestions with
  | [] -> []
  | _ ->
      [
        "Did you mean one of these?\n"
        ^ String.concat "\n" (List.filteri (fun i _ -> i < 3) suggestions);
      ]

(* A path written from the wrong root usually means
   <cwd>/<path relative to cwd's parent>; suggest that one path
   when it exists and reading it is already allowed. *)
let reroot ~cwd ~allows_read ~input (target : File_access.target) =
  let root = normalize cwd in
  if
    contains ~root target.absolute
    || not (contains ~root:(dirname root) target.absolute)
  then []
  else
    let parent = dirname root in
    let relative =
      if parent = "/" then
        String.sub target.absolute 1 (String.length target.absolute - 1)
      else
        String.sub target.absolute
          (String.length parent + 1)
          (String.length target.absolute - String.length parent - 1)
    in
    let candidate = normalize (root ^ "/" ^ relative)
    in
    let exists =
      try
        ignore (Unix.stat candidate);
        true
      with Unix.Unix_error _ -> false
    in
    if not exists then []
    else
      let resource = resource_of ~cwd candidate in
      if not (allows_read resource) then []
      else if is_absolute input || starts_with input "~/" then [ candidate ]
      else [ resource ]

let missing_message ~cwd ~allows_read ~input (target : File_access.target) =
  let moved = reroot ~cwd ~allows_read ~input target in
  let folder = dirname target.absolute in
  let join_suggestion dir entry =
    if dir = "." then entry
    else if dir = "/" then "/" ^ entry
    else dir ^ "/" ^ entry
  in
  match listing folder with
  | Found names ->
      let suggestions =
        moved
        @ List.map
            (join_suggestion (dirname input))
            (similar names (basename input))
      in
      String.concat "\n\n"
        (("File not found: " ^ input) :: did_you_mean suggestions)
  | Unknown_folder ->
      String.concat "\n\n"
        (("File not found: " ^ input) :: did_you_mean moved)
  | Missing_folder ->
      (* Name the first missing folder and its nearest existing
         parent; a listing failure on the way up ends the walk
         with only the plain message (plus any reroot). *)
      let rec up child parent =
        if parent = child then
          String.concat "\n\n"
            (("File not found: " ^ input) :: did_you_mean moved)
        else
          match listing parent with
          | Unknown_folder ->
              String.concat "\n\n"
                (("File not found: " ^ input) :: did_you_mean moved)
          | Found names ->
              let suggestions =
                moved
                @ List.map
                    (join_suggestion parent)
                    (similar names (basename child))
              in
              String.concat "\n\n"
                ([
                   "File not found: " ^ input;
                   Printf.sprintf
                     "The folder %s does not exist. The nearest folder that does is %s."
                     child parent;
                 ]
                @ did_you_mean suggestions)
          | Missing_folder -> up parent (dirname parent)
      in
      up folder (dirname folder)

(* ---------- text paging ---------- *)

let text_output ~resource content (input : input) =
  (* Lines with their byte offsets, for the binary check: a NUL
     anywhere before the consumed end of the page (including
     lines skipped by offset) makes the file binary, one after
     the page does not (read-filesystem.ts firstNul < consumed). *)
  let raw_lines =
    let rec go start acc =
      if start >= String.length content then List.rev acc
      else
        match String.index_from_opt content start '\n' with
        | Some index ->
            go (index + 1)
              ((start, String.sub content start (index - start), true) :: acc)
        | None ->
            List.rev
              (( start,
                 String.sub content start (String.length content - start),
                 false )
              :: acc)
    in
    go 0 []
  in
  let lines =
    List.map (fun (start, line, newline) -> (start, strip_cr line, newline)) raw_lines
  in
  let total = List.length lines in
  let first_nul = String.index_opt content '\000' in
  if
    input.offset = None && input.limit = None
    && String.length content <= max_read_bytes
    && total <= max_read_lines
  then
    if first_nul <> None then Error ("Cannot read binary file: " ^ resource)
    else
      Ok
        (Text
           {
             offset = 1;
             next = None;
             content = utf8_lossy content;
             line_count = total;
             oversized = None;
           })
  else
    let requested = Option.value input.offset ~default:1 in
    let requested = if requested = 0 then 1 else requested in
    let limit =
      min (Option.value input.limit ~default:max_read_lines) max_read_lines
    in
    let from, tail =
      if requested < 0 then (max 1 (total + 1 + requested), false)
      else if requested > total && total > 0 then
        ( max
            1
            (total + 1
            - min (Option.value input.limit ~default:tail_lines) tail_lines),
          true )
      else (requested, false)
    in
    let selected =
      lines
      |> List.mapi (fun i (start, line, newline) -> (i + 1, start, line, newline))
      |> List.filter (fun (n, _, _, _) -> n >= from)
    in
    let line_end (start, line, newline) =
      start + String.length line
      + (if newline then 1 else 0)
      + (if
           start + String.length line < String.length content
           && content.[start + String.length line] = '\r'
         then 1
         else 0)
    in
    let rec collect acc size count consumed = function
      | [] -> (List.rev acc, None, None, consumed)
      | (n, start, line, newline) :: rest ->
          let bytes = String.length line in
          if bytes > max_read_bytes then
            if count > 0 && not tail then (List.rev acc, Some n, None, consumed)
            else
              let oversized = { line = n; bytes; excerpt = excerpt line } in
              let next = if rest = [] then None else Some (n + 1) in
              ( [],
                next,
                Some oversized,
                line_end (start, line, newline) )
          else if (not tail) && count >= limit then
            (List.rev acc, Some n, None, consumed)
          else
            let cost = bytes + if count > 0 then 1 else 0 in
            if (not tail) && count > 0 && size + cost > max_read_bytes then
              (List.rev acc, Some n, None, consumed)
            else
              collect
                ((n, line) :: acc)
                (size + cost) (count + 1)
                (line_end (start, line, newline))
                rest
    in
    let page, next, oversized, consumed = collect [] 0 0 0 selected in
    let consumed = if tail then String.length content else consumed in
    let page, from =
      if tail then
        let rec trim lines =
          let size =
            List.fold_left
              (fun acc (_, line) -> acc + String.length line + 1)
              0 lines
          in
          if size > max_read_bytes && List.length lines > 1 then
            trim (List.tl lines)
          else lines
        in
        let trimmed = trim page in
        let start = match trimmed with (n, _) :: _ -> n | [] -> from in
        (trimmed, start)
      else (page, from)
    in
    let page_content = String.concat "\n" (List.map snd page) in
    if
      match first_nul with
      | Some index -> index < consumed
      | None -> false
    then Error ("Cannot read binary file: " ^ resource)
    else
      Ok
        (Text
           {
             offset =
               (match oversized with Some o -> o.line | None -> from);
             next;
             content = utf8_lossy page_content;
             line_count = List.length page;
             oversized =
               Option.map
                 (fun (o : oversized_line) ->
                   { o with excerpt = utf8_lossy o.excerpt })
                 oversized;
           })

(* ---------- streaming text paging ----------
   Bounded-memory replacement for reading the whole file: a positive
   offset streams line by line and stops at the end of the page
   (keeping only the last [tail_lines] line offsets, so a past-end
   offset can seek back for the tail); a negative offset first counts
   lines in fixed-size chunks, then seeks and streams the page.  A
   single line is never stored beyond [max_read_bytes + 1] bytes:
   longer lines only need their byte count and excerpt.  All loops
   are tail-recursive, so line count cannot overflow the stack. *)

type streamed_line = {
  no : int;
  start : int; (* byte offset of the line in the file *)
  length : int; (* bytes after stripping a trailing CR *)
  raw_length : int; (* bytes before the newline, CR included *)
  has_newline : bool;
  text : string option; (* [None] when [length > max_read_bytes] *)
  excerpt : string;
}

(* Byte offset just past this line, newline included: the
   [consumed] frontier of read-filesystem.ts. *)
let line_consumed (line : streamed_line) =
  line.start + line.raw_length + if line.has_newline then 1 else 0

type line_reader = {
  fd : Unix.file_descr;
  chunk : Bytes.t;
  mutable pos : int;
  mutable filled : int;
  mutable eof : bool;
  mutable consumed : int; (* bytes consumed from the file so far *)
  mutable next_no : int;
  mutable first_nul : int option;
}

let reader_of_fd fd =
  {
    fd;
    chunk = Bytes.create 65536;
    pos = 0;
    filled = 0;
    eof = false;
    consumed = 0;
    next_no = 1;
    first_nul = None;
  }

let reader_seek reader offset line_no =
  ignore (Unix.lseek reader.fd offset Unix.SEEK_SET);
  reader.pos <- 0;
  reader.filled <- 0;
  reader.eof <- false;
  reader.consumed <- offset;
  reader.next_no <- line_no

(* Read one line.  [store] controls whether the (capped) prefix is
   kept; skipped lines cost O(1) memory.  Returns [None] at EOF when
   no bytes remain. *)
let reader_next reader ~store =
  let start = reader.consumed in
  let stored = Buffer.create 256 in
  let raw = ref 0 in
  let last = ref '\000' in
  let saw_any = ref false in
  let has_newline = ref false in
  let rec loop () =
    if reader.pos >= reader.filled then
      if reader.eof then `Eof
      else begin
        let read = Unix.read reader.fd reader.chunk 0 (Bytes.length reader.chunk) in
        if read = 0 then begin
          reader.eof <- true;
          `Eof
        end
        else begin
          reader.pos <- 0;
          reader.filled <- read;
          loop ()
        end
      end
    else begin
      (* Consume up to the next newline within this chunk. *)
      let from = reader.pos in
      let rec scan i =
        if i >= reader.filled then i
        else if Bytes.get reader.chunk i = '\n' then i
        else scan (i + 1)
      in
      let stop = scan from in
      let take = stop - from in
      if take > 0 then begin
        saw_any := true;
        if reader.first_nul = None then begin
          let rec find_nul i =
            if i < stop then
              if Bytes.get reader.chunk i = '\000' then
                reader.first_nul <- Some (reader.consumed + (i - from))
              else find_nul (i + 1)
          in
          find_nul from
        end;
        last := Bytes.get reader.chunk (stop - 1);
        if store then begin
          let room = max_read_bytes + 1 - Buffer.length stored in
          if room > 0 then
            Buffer.add_subbytes stored reader.chunk from (min room take)
        end;
        raw := !raw + take;
        reader.consumed <- reader.consumed + take;
        reader.pos <- stop
      end;
      if stop < reader.filled then begin
        (* The newline itself. *)
        saw_any := true;
        has_newline := true;
        reader.pos <- stop + 1;
        reader.consumed <- reader.consumed + 1;
        `Line
      end
      else loop ()
    end
  in
  match loop () with
  | `Eof when not !saw_any -> None
  | `Eof | `Line ->
      let length = if !raw > 0 && !last = '\r' then !raw - 1 else !raw in
      let prefix = Buffer.contents stored in
      let text =
        if (not store) || length > max_read_bytes then None
        else Some (String.sub prefix 0 length)
      in
      let line =
        {
          no = reader.next_no;
          start;
          length;
          raw_length = !raw;
          has_newline = !has_newline;
          text;
          excerpt = (if store then excerpt prefix else "");
        }
      in
      reader.next_no <- reader.next_no + 1;
      Some line

(* Count lines in fixed-size chunks without storing anything. *)
let count_lines_fd fd =
  ignore (Unix.lseek fd 0 Unix.SEEK_SET);
  let chunk = Bytes.create 65536 in
  let rec loop count last =
    let read = Unix.read fd chunk 0 (Bytes.length chunk) in
    if read = 0 then
      if last = -1 then 0 else count + if last = Char.code '\n' then 0 else 1
    else begin
      let count = ref count in
      for i = 0 to read - 1 do
        if Bytes.get chunk i = '\n' then incr count
      done;
      loop !count (Char.code (Bytes.get chunk (read - 1)))
    end
  in
  loop 0 (-1)

let read_prefix_fd fd limit =
  ignore (Unix.lseek fd 0 Unix.SEEK_SET);
  let buf = Buffer.create (min limit 8192) in
  let chunk = Bytes.create 8192 in
  let rec loop remaining =
    if remaining > 0 then begin
      let read = Unix.read fd chunk 0 (min remaining (Bytes.length chunk)) in
      if read > 0 then begin
        Buffer.add_subbytes buf chunk 0 read;
        loop (remaining - read)
      end
    end
  in
  loop limit;
  Buffer.contents buf

(* Read at most [limit + 1] bytes; [None] when the file is larger. *)
let read_bounded_fd fd limit =
  ignore (Unix.lseek fd 0 Unix.SEEK_SET);
  let buf = Buffer.create 8192 in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    let read = Unix.read fd chunk 0 (Bytes.length chunk) in
    if read = 0 then Some (Buffer.contents buf)
    else if Buffer.length buf + read > limit then None
    else begin
      Buffer.add_subbytes buf chunk 0 read;
      loop ()
    end
  in
  loop ()

type page_result = {
  page : streamed_line list;
  page_next : int option;
  page_oversized : oversized_line option;
  page_from : int;
  page_consumed : int;
  page_first_nul : int option;
}

(* Collect a page starting at the reader's current line, mirroring
   the collect loop in [text_output].  Stops as soon as the page is
   full; never reads past the first line of the next page. *)
let collect_page reader ~from ~limit ~tail =
  let result page next oversized consumed =
    {
      page;
      page_next = next;
      page_oversized = oversized;
      page_from = from;
      page_consumed = consumed;
      page_first_nul = reader.first_nul;
    }
  in
  let rec loop acc size count consumed =
    match reader_next reader ~store:true with
    | None -> result (List.rev acc) None None consumed
    | Some line ->
        if line.length > max_read_bytes then
          if count > 0 && not tail then
            result (List.rev acc) (Some line.no) None consumed
          else
            let oversized =
              { line = line.no; bytes = line.length; excerpt = line.excerpt }
            in
            let next =
              match reader_next reader ~store:false with
              | Some _ -> Some (line.no + 1)
              | None -> None
            in
            result [] next (Some oversized) (line_consumed line)
        else if (not tail) && count >= limit then
          result (List.rev acc) (Some line.no) None consumed
        else
          let cost = line.length + if count > 0 then 1 else 0 in
          if (not tail) && count > 0 && size + cost > max_read_bytes then
            result (List.rev acc) (Some line.no) None consumed
          else
            loop (line :: acc) (size + cost) (count + 1) (line_consumed line)
  in
  loop [] 0 0 0

let finish_page ~resource result =
  let content =
    let buf = Buffer.create 1024 in
    let rec go first = function
      | [] -> ()
      | line :: rest ->
          if not first then Buffer.add_char buf '\n';
          Buffer.add_string buf (Option.value line.text ~default:"");
          go false rest
    in
    go true result.page;
    Buffer.contents buf
  in
  (* A NUL before the consumed frontier (skipped lines included)
     is binary; one in a later line is not. *)
  if
    match result.page_first_nul with
    | Some index -> index < result.page_consumed
    | None -> false
  then Error ("Cannot read binary file: " ^ resource)
  else
    Ok
      (Text
         {
           offset =
             (match result.page_oversized with
              | Some o -> o.line
              | None -> result.page_from);
           next = result.page_next;
           content = utf8_lossy content;
           line_count = List.length result.page;
           oversized =
             Option.map
               (fun (o : oversized_line) -> { o with excerpt = utf8_lossy o.excerpt })
               result.page_oversized;
         })

(* Past-end tail: seek back to the first tail line (offsets kept in
   the ring) and collect with [tail] semantics, then byte-trim. *)
let tail_page reader ~ring ~total ~limit =
  let wanted = min (Option.value limit ~default:tail_lines) tail_lines in
  if wanted <= 0 then
    {
      page = [];
      page_next = None;
      page_oversized = None;
      page_from = total + 1 - wanted;
      page_consumed = 0;
      page_first_nul = reader.first_nul;
    }
  else
    let from = max 1 (total + 1 - wanted) in
    (match List.find_opt (fun (no, _) -> no = from) ring with
     | Some (_, start) -> reader_seek reader start from
     | None -> reader_seek reader 0 1);
    let result = collect_page reader ~from ~limit:max_read_lines ~tail:true in
    (* Byte-trim from the front, as in [text_output]. *)
    let rec trim lines size =
      match lines with
      | _ :: (_ :: _ as rest) when size > max_read_bytes ->
          let dropped = List.hd lines in
          trim rest (size - dropped.length - 1)
      | _ -> lines
    in
    let size =
      List.fold_left (fun acc line -> acc + line.length + 1) 0 result.page
    in
    let page = trim result.page size in
    let page_from =
      match page with line :: _ -> line.no | [] -> result.page_from
    in
    (* A tail consumes to EOF for the binary check. *)
    {
      result with
      page;
      page_from;
      page_consumed = max result.page_consumed reader.consumed;
      page_first_nul =
        (match (result.page_first_nul, reader.first_nul) with
         | Some a, Some b -> Some (min a b)
         | Some _ as some, None -> some
         | None, other -> other);
    }

let streamed_text_output ~resource fd size (input : input) =
  let limit =
    min (Option.value input.limit ~default:max_read_lines) max_read_lines
  in
  match input.offset with
  | Some requested when requested < 0 ->
      (* Count first (chunked, O(1) memory), then stream the page. *)
      let total = count_lines_fd fd in
      let from = max 1 (total + 1 + requested) in
      let reader = reader_of_fd fd in
      reader_seek reader 0 1;
      let rec skip () =
        if reader.next_no < from then
          match reader_next reader ~store:false with
          | Some _ -> skip ()
          | None -> ()
      in
      skip ();
      finish_page ~resource (collect_page reader ~from ~limit ~tail:false)
  | _ ->
      let requested = max 1 (Option.value input.offset ~default:1) in
      let reader = reader_of_fd fd in
      reader_seek reader 0 1;
      (* Skip to [requested], keeping the last [tail_lines] line
         offsets in a ring for a possible past-end tail. *)
      let ring = ref [] in
      let ring_len = ref 0 in
      let total = ref 0 in
      let hit_eof = ref false in
      let rec skip () =
        if reader.next_no < requested then
          match reader_next reader ~store:false with
          | Some line ->
              total := line.no;
              ring := (line.no, line.start) :: !ring;
              incr ring_len;
              if !ring_len > tail_lines then begin
                (* Drop the oldest entry; the ring stays <= 100. *)
                ring := List.rev (List.tl (List.rev !ring));
                decr ring_len
              end;
              skip ()
          | None -> hit_eof := true
      in
      skip ();
      if size <= max_read_bytes && input.offset = None && input.limit = None
      then begin
        (* Small file, whole read: raw content, as before.  Bounded
           by [max_read_bytes]; the line cap is checked on the text. *)
        match read_bounded_fd fd max_read_bytes with
        | Some content when count_lines_text content <= max_read_lines ->
            if String.contains content '\000' then
              Error ("Cannot read binary file: " ^ resource)
            else
              Ok
                (Text
                   {
                     offset = 1;
                     next = None;
                     content = utf8_lossy content;
                     line_count = count_lines_text content;
                     oversized = None;
                   })
        | _ ->
            reader_seek reader 0 1;
            finish_page ~resource
              (collect_page reader ~from:1 ~limit ~tail:false)
      end
      else
        let result = collect_page reader ~from:requested ~limit ~tail:false in
        if
          result.page = [] && result.page_next = None
          && result.page_oversized = None && requested > 1
        then
          (* EOF at or before the requested line: past-end tail. *)
          let total = if !hit_eof then !total else requested - 1 in
          if total = 0 then
            finish_page ~resource { result with page_from = 1 }
          else
            finish_page ~resource
              (tail_page reader ~ring:(List.rev !ring) ~total
                 ~limit:input.limit)
        else finish_page ~resource result


(* Directory paging shared by disk and virtual (skill://)
   listings: directories first with a trailing slash. *)
let directory_page entries (input : input) resource =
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
        entries
        |> List.sort (fun (a, a_dir) (b, b_dir) ->
               if a_dir <> b_dir then compare b_dir a_dir
               else
                 let c =
                   String.compare (String.lowercase_ascii a)
                     (String.lowercase_ascii b)
                 in
                 if c <> 0 then c else String.compare a b)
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

let directory_output absolute (input : input) resource =
  let entries =
    Sys.readdir absolute |> Array.to_list
    |> List.fold_left
         (fun acc entry ->
           let path =
             if absolute = "/" then "/" ^ entry else absolute ^ "/" ^ entry
           in
           match (Unix.lstat path).Unix.st_kind with
           | Unix.S_DIR -> (entry ^ "/", true) :: acc
           | Unix.S_REG | Unix.S_LNK -> (entry, false) :: acc
           | _ -> acc
           | exception Unix.Unix_error _ -> acc)
         []
    |> List.rev
  in
  directory_page entries input resource

(* ---------- skill:// virtual paths (skill.ts) ---------- *)

let is_skill_uri value = starts_with value "skill://"

let is_safe_segment value =
  value <> "" && value <> "." && value <> ".."
  && not (String.exists (fun c -> c = '/' || c = '\\' || c = '\000') value)

let decode_uri_component value =
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - Char.code '0')
    | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
    | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
    | _ -> None
  in
  let buffer = Buffer.create (String.length value) in
  let rec go index =
    if index >= String.length value then Some (Buffer.contents buffer)
    else if value.[index] = '%' then
      if index + 2 < String.length value then
        match (hex value.[index + 1], hex value.[index + 2]) with
        | Some high, Some low ->
            Buffer.add_char buffer (Char.chr ((high * 16) + low));
            go (index + 3)
        | _ -> None
      else None
    else begin
      Buffer.add_char buffer value.[index];
      go (index + 1)
    end
  in
  go 0

let is_safe_relative_path value =
  let has_scheme =
    match String.index_opt value ':' with
    | Some colon when colon > 0 ->
        let scheme = String.sub value 0 colon in
        let alpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
        alpha scheme.[0]
        && String.for_all
             (fun c ->
               alpha c || (c >= '0' && c <= '9') || c = '+' || c = '-'
               || c = '.')
             scheme
    | _ -> false
  in
  value <> ""
  && not
       (String.exists
          (fun c -> c = '\\' || c = '\000' || c = '?' || c = '#')
          value)
  && not has_scheme
  && not (String.length value > 0 && value.[0] = '/')
  && List.for_all
       (fun segment ->
         match decode_uri_component segment with
         | Some decoded -> is_safe_segment decoded
         | None -> false)
       (String.split_on_char '/' value)

type skill_address = { address_id : string; file : string option; uri : string }

let parse_skill_address value =
  if not (is_skill_uri value) then None
  else
    let trimmed =
      let rest = String.sub value 8 (String.length value - 8) in
      let rec strip text =
        if text <> "" && text.[String.length text - 1] = '/' then
          strip (String.sub text 0 (String.length text - 1))
        else text
      in
      strip rest
    in
    match String.index_opt trimmed '/' with
    | None ->
        if is_safe_segment trimmed then
          Some
            { address_id = trimmed; file = None; uri = "skill://" ^ trimmed }
        else None
    | Some slash ->
        let id = String.sub trimmed 0 slash in
        let file =
          String.sub trimmed (slash + 1) (String.length trimmed - slash - 1)
        in
        if is_safe_segment id && is_safe_relative_path file then
          Some
            {
              address_id = id;
              file = Some file;
              uri = "skill://" ^ id ^ "/" ^ file;
            }
        else None

let size_text bytes =
  if bytes >= 1024 * 1024 then
    Printf.sprintf "%.1f MB" (float_of_int bytes /. 1024. /. 1024.)
  else Printf.sprintf "%d KB" ((bytes + 1023) / 1024)

(* read.ts tooLarge: a codemode script gets exact text, so an
   oversized line fails its read instead of excerpting. *)
let too_large (line : oversized_line) next =
  Printf.sprintf
    "Line %d is %s, more than the %s one read returns, so it isn't shown.%s"
    line.line (size_text line.bytes) (size_text max_read_bytes)
    (match next with
     | Some next -> Printf.sprintf " Continue reading with offset: %d." next
     | None -> "")

(* ---------- execute ---------- *)

exception Not_found_path
exception Unable_read

let denied (request : permission_request) =
  Error
    (Printf.sprintf "Permission denied: %s %s" request.action
       (String.concat ", " request.resources))

(* [authorize] receives each permission request in order and
   returns whether it is allowed; the original asserts
   external_directory then read through its Permission service
   before touching the filesystem.  [skill_lookup] resolves a
   virtual skill by id, [allows_read] gates the reroot suggestion,
   [discover] is SessionInstructions.discover after a successful
   disk read (its failures never fail the read), and [codemode]
   makes an oversized line fail instead of excerpting. *)
let execute ~cwd ~authorize ?project_directory ?home ?skill_lookup
    ?(allows_read = fun _ -> false) ?discover ?(codemode = false)
    (input : input) =
  if input.limit = Some 0 then Error "Limit must be a positive integer"
  else
    let finish result =
      match result with
      | Ok ({ output = Text { oversized = Some line; next; _ }; _ } as ok)
        when codemode ->
          ignore ok;
          Error (too_large line next)
      | other -> other
    in
    if is_skill_uri input.path then
      finish
        (match parse_skill_address input.path with
         | None -> Error ("File not found: " ^ input.path)
         | Some parsed -> (
             match Option.bind skill_lookup (fun lookup -> lookup parsed.address_id) with
             | None -> Error ("File not found: " ^ input.path)
             | Some skill ->
                 (* Skill assert first, then read on the canonical
                    uri with save ["*"]. *)
                 let skill_request =
                   {
                     action = "skill";
                     resources = skill.approval_resources;
                     save = skill.approval_save;
                   }
                 in
                 if not (authorize skill_request) then denied skill_request
                 else
                   let read_request =
                     {
                       action = "read";
                       resources = [ parsed.uri ];
                       save = [ "*" ];
                     }
                   in
                   if not (authorize read_request) then denied read_request
                   else
                     let files =
                       ("SKILL.md", skill.manifest)
                       :: List.filter (fun (file, _) -> file <> "SKILL.md") skill.files
                     in
                     let listing prefix =
                       let seen = ref [] in
                       List.iter
                         (fun (file, _) ->
                           let rest =
                             if prefix = "" then Some file
                             else if starts_with file (prefix ^ "/") then
                               Some
                                 (String.sub file
                                    (String.length prefix + 1)
                                    (String.length file - String.length prefix - 1))
                             else None
                           in
                           match rest with
                           | None -> ()
                           | Some rest -> (
                               match String.index_opt rest '/' with
                               | Some slash ->
                                   let name =
                                     String.sub rest 0 slash ^ "/"
                                   in
                                   if not (List.mem_assoc name !seen) then
                                     seen := (name, true) :: !seen
                               | None ->
                                   if not (List.mem_assoc rest !seen) then
                                     seen := (rest, false) :: !seen))
                         files;
                       List.rev !seen
                     in
                     let output_result =
                       match parsed.file with
                       | None -> directory_page (listing "") input input.path
                       | Some file -> (
                           match List.assoc_opt file files with
                           | Some bytes -> (
                               match media_mime bytes with
                               | Some mime ->
                                   if String.length bytes > max_media_ingest_bytes
                                   then
                                     Error
                                       (Printf.sprintf
                                          "Media exceeds %d byte ingestion limit: %s"
                                          max_media_ingest_bytes input.path)
                                   else
                                     Ok
                                       (Media
                                          {
                                            mime;
                                            name = basename file;
                                            uri = input.path;
                                            bytes;
                                          })
                               | None -> text_output ~resource:input.path bytes input)
                           | None ->
                               let entries = listing file in
                               if entries = [] then
                                 Error ("File not found: " ^ input.path)
                               else directory_page entries input input.path)
                     in
                     match output_result with
                     | Error message -> Error message
                     | Ok output ->
                         let truncated =
                           match output with
                           | Text { next; oversized; _ } ->
                               next <> None || oversized <> None
                           | Directory { next; _ } -> next <> None
                           | Media _ -> false
                         in
                         Ok { output; path = input.path; truncated }))
    else
      let target = resolve_target ~cwd ?project_directory ?home input.path in
      let authorize_target ?sibling_of (target : File_access.target) =
        (* Filename recovery shares the requested file's directory
           approval (authorizeRead siblingOf), but only when that
           approval actually covers the recovered file: a sibling
           symlink landing outside the workspace has its own
           external boundary and must ask for it, even though the
           requested path was internal. *)
        let shared =
          match sibling_of with
          | None -> false
          | Some (requested : File_access.target) -> (
              match
                (requested.external_directory, target.external_directory)
              with
              | _, None -> true
              | Some requested_external, Some external_ ->
                  requested_external.resource = external_.resource
              | None, Some _ -> false)
        in
        let external_ok =
          if shared then Ok ()
          else
            match external_request target with
            | None -> Ok ()
            | Some request ->
                if authorize request then Ok () else denied request
        in
        match external_ok with
        | Error _ as error -> error
        | Ok () ->
            let request =
              {
                action = "read";
                resources = [ target.resource ];
                save = [ "*" ];
              }
            in
            if authorize request then Ok () else denied request
      in
      (* Read one authorized target; Not_found_path is the
         original's Environment.NotFound (ENOENT/ENOTDIR), every
         other filesystem failure is Unable to read. *)
      let read_target (target : File_access.target) shown_path =
        let absolute = target.absolute in
        let resource = target.resource in
        let stat =
          match Unix.stat absolute with
          | stat -> stat
          | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
              raise Not_found_path
          | exception Unix.Unix_error _ -> raise Unable_read
        in
        match stat.Unix.st_kind with
        | Unix.S_DIR -> (
            match
              try directory_output absolute input resource
              with
              | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                  raise Not_found_path
              | Unix.Unix_error _ | Sys_error _ -> raise Unable_read
            with
            | Ok output ->
                let truncated =
                  match output with
                  | Directory { next; _ } -> next <> None
                  | _ -> false
                in
                Ok { output; path = shown_path; truncated }
            | Error message -> Error message)
        | Unix.S_REG ->
            let fd =
              match Unix.openfile absolute [ Unix.O_RDONLY ] 0 with
              | fd -> fd
              | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                  raise Not_found_path
              | exception Unix.Unix_error _ -> raise Unable_read
            in
            let protect f =
              match f () with
              | result ->
                  Unix.close fd;
                  result
              | exception exn ->
                  Unix.close fd;
                  raise exn
            in
            protect (fun () ->
                try
                  let prefix = read_prefix_fd fd 65536 in
                  match media_mime prefix with
                  | Some mime ->
                      if stat.Unix.st_size > max_media_ingest_bytes then
                        Error
                          (Printf.sprintf
                             "Media exceeds %d byte ingestion limit: %s"
                             max_media_ingest_bytes resource)
                      else
                        (match read_bounded_fd fd max_media_ingest_bytes with
                         | Some bytes ->
                             Ok
                               {
                                 output =
                                   Media
                                     {
                                       mime;
                                       name = basename absolute;
                                       uri =
                                         "file://"
                                         ^ String.concat ""
                                             (List.init
                                                (String.length absolute)
                                                (fun i ->
                                                  let c = absolute.[i] in
                                                  if
                                                    (c >= 'A' && c <= 'Z')
                                                    || (c >= 'a' && c <= 'z')
                                                    || (c >= '0' && c <= '9')
                                                    || String.contains
                                                         "/-._~!$&'()*+,;=:@"
                                                         c
                                                  then String.make 1 c
                                                  else
                                                    Printf.sprintf "%%%02X"
                                                      (Char.code c)));
                                       bytes;
                                     };
                                 path = shown_path;
                                 truncated = false;
                               }
                         | None ->
                             Error
                               (Printf.sprintf
                                  "Media exceeds %d byte ingestion limit: %s"
                                  max_media_ingest_bytes resource))
                  | None -> (
                      match
                        streamed_text_output ~resource fd stat.Unix.st_size
                          input
                      with
                      | Ok output ->
                          let truncated =
                            match output with
                            | Text { next; oversized; _ } ->
                                next <> None || oversized <> None
                            | _ -> false
                          in
                          Ok { output; path = shown_path; truncated }
                      | Error message -> Error message)
                with
                | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                    raise Not_found_path
                | Unix.Unix_error _ -> raise Unable_read)
        | _ -> Error ("Path is not a file or directory: " ^ resource)
      in
      (* Filename recovery: a unique sibling whose name is
         canonical-equal (NFC/NBSP/curly quote) to the requested
         basename.  It shares the directory approval but checks
         its own read rules; a directory recovery is still
         missing. *)
      let alternate_path (target : File_access.target) =
        let folder = dirname target.absolute in
        match Sys.readdir folder with
        | exception Sys_error _ -> None
        | entries ->
            let wanted = canonical (basename target.absolute) in
            let matches =
              Array.to_list entries
              |> List.filter (fun entry ->
                     let path =
                       if folder = "/" then "/" ^ entry
                       else folder ^ "/" ^ entry
                     in
                     (match (Unix.stat path).Unix.st_kind with
                      | Unix.S_REG -> true
                      | _ -> false
                      | exception Unix.Unix_error _ -> false)
                     && canonical entry = wanted)
            in
            (match matches with
             | [ entry ] ->
                 Some
                   (if folder = "/" then "/" ^ entry
                    else folder ^ "/" ^ entry)
             | _ -> None)
      in
      let missing () =
        Error (missing_message ~cwd ~allows_read ~input:input.path target)
      in
      match authorize_target target with
      | Error message -> Error message
      | Ok () -> (
          let effective = ref target in
          let result =
            try read_target target input.path
            with
            | Unable_read -> Error ("Unable to read " ^ input.path)
            | Not_found_path -> (
                match alternate_path target with
                | None -> missing ()
                | Some alternate -> (
                    let alternate_target =
                      resolve_target ~cwd ?project_directory ?home
                        ~kind:File_access.File alternate
                    in
                    match
                      authorize_target ~sibling_of:target alternate_target
                    with
                    | Error message -> Error message
                    | Ok () -> (
                        effective := alternate_target;
                        try
                          match read_target alternate_target input.path with
                          | Ok { output = Directory _; _ } -> missing ()
                          | Ok result ->
                              let shown =
                                let dir = dirname input.path in
                                if dir = "." then basename alternate
                                else if dir = "/" then "/" ^ basename alternate
                                else dir ^ "/" ^ basename alternate
                              in
                              Ok { result with path = shown }
                          | Error _ as error -> error
                        with
                        | Not_found_path -> missing ()
                        | Unable_read ->
                            Error ("Unable to read " ^ input.path))))
          in
          (* After a successful read, discover nearby AGENTS.md /
             CLAUDE.md; discovery failures never fail the read. *)
          (match (result, discover) with
           | Ok ok, Some discover ->
               (try
                  discover
                    {
                      absolute = !effective.absolute;
                      is_directory =
                        (match ok.output with
                         | Directory _ -> true
                         | _ -> false);
                      external_ = !effective.external_directory <> None;
                    }
                with _ -> ())
           | _ -> ());
          finish result)

(* ---------- model content ---------- *)

let media_kind mime =
  if mime = "application/pdf" then "PDF"
  else if starts_with mime "audio/" then "Audio"
  else if starts_with mime "video/" then "Video"
  else "Image"

let to_model_content ~path ~offset output =
  match output with
  | Media { mime; _ } -> media_kind mime ^ " read successfully"
  | Directory { next; entries } ->
      let start = max 1 (Option.value offset ~default:1) in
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
