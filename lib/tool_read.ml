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
  let lines = split_lines content |> List.rev_map strip_cr |> List.rev in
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
  let requested = max 1 (Option.value input.offset ~default:1) in
  let limit = min (Option.value input.limit ~default:max_read_lines) max_read_lines in
  let from, tail =
    if requested < 0 then (max 1 (total + 1 + requested), false)
    else if requested > total && total > 0 then
      (max 1 (total + 1 - min (Option.value input.limit ~default:tail_lines) tail_lines), true)
    else (requested, false)
  in
  let selected =
    let _, acc =
      List.fold_left
        (fun (i, acc) line ->
          (i + 1, if i + 1 >= from then (i + 1, line) :: acc else acc))
        (0, []) lines
    in
    List.rev acc
  in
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
           content = utf8_lossy content;
           line_count = List.length page;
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
  text : string option; (* [None] when [length > max_read_bytes] *)
  excerpt : string;
}

type line_reader = {
  fd : Unix.file_descr;
  chunk : Bytes.t;
  mutable pos : int;
  mutable filled : int;
  mutable eof : bool;
  mutable consumed : int; (* bytes consumed from the file so far *)
  mutable next_no : int;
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
}

(* Collect a page starting at the reader's current line, mirroring
   the collect loop in [text_output].  Stops as soon as the page is
   full; never reads past the first line of the next page. *)
let collect_page reader ~from ~limit ~tail =
  let rec loop acc size count =
    match reader_next reader ~store:true with
    | None -> { page = List.rev acc; page_next = None; page_oversized = None; page_from = from }
    | Some line ->
        if line.length > max_read_bytes then
          if count > 0 && not tail then
            {
              page = List.rev acc;
              page_next = Some line.no;
              page_oversized = None;
              page_from = from;
            }
          else
            let oversized =
              { line = line.no; bytes = line.length; excerpt = line.excerpt }
            in
            let next =
              match reader_next reader ~store:false with
              | Some _ -> Some (line.no + 1)
              | None -> None
            in
            { page = []; page_next = next; page_oversized = Some oversized; page_from = from }
        else if (not tail) && count >= limit then
          {
            page = List.rev acc;
            page_next = Some line.no;
            page_oversized = None;
            page_from = from;
          }
        else
          let cost = line.length + if count > 0 then 1 else 0 in
          if (not tail) && count > 0 && size + cost > max_read_bytes then
            {
              page = List.rev acc;
              page_next = Some line.no;
              page_oversized = None;
              page_from = from;
            }
          else loop (line :: acc) (size + cost) (count + 1)
  in
  loop [] 0 0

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
  if
    String.contains content '\000'
    || (match result.page_oversized with
        | Some o -> String.contains o.excerpt '\000'
        | None -> false)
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
    { result with page; page_from }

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
        |> List.fold_left
             (fun acc entry ->
               let path = absolute ^ "/" ^ entry in
               match (Unix.lstat path).Unix.st_kind with
               | Unix.S_DIR -> (entry ^ "/", true) :: acc
               | Unix.S_REG | Unix.S_LNK -> (entry, false) :: acc
               | _ -> acc
               | exception Unix.Unix_error _ -> acc)
             []
        |> List.rev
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
              (* Sniff only a bounded prefix for media; text is paged
                 by streaming, never read whole. *)
              let fd = Unix.openfile absolute [ Unix.O_RDONLY ] 0 in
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
                                           (List.init (String.length absolute)
                                              (fun i ->
                                                let c = absolute.[i] in
                                                if
                                                  (c >= 'A' && c <= 'Z')
                                                  || (c >= 'a' && c <= 'z')
                                                  || (c >= '0' && c <= '9')
                                                  || String.contains "/-._~!$&'()*+,;=:@" c
                                                then String.make 1 c
                                                else
                                                  Printf.sprintf "%%%02X"
                                                    (Char.code c)));
                                       bytes;
                                     };
                                 path = input.path;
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
                          Ok { output; path = input.path; truncated }
                      | Error message -> Error message)))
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
