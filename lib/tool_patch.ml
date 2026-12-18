(* The [patch] tool, mirroring opencode's built-in.
   Source evidence: packages/core/src/tool/plugin/patch.ts,
   packages/core/src/tool/patch.txt, patch-grammar.txt,
   packages/util/src/patch.ts and bom.ts,
   packages/core/src/file-mutation.ts in the original tree.
   Runs under the process-global per-file mutation lock
   (File_mutation), like the original.
   Formatter execution is injected by the caller ([format_file],
   wired from Formatter by Tool_loop). *)

let name = "patch"
let id = "opencode.tool.patch"
let permission_action = "edit"
let codemode = false

let codemode_description =
  "Apply multi-file edits inside `*** Begin Patch` ... `*** End Patch`. \
   Start each operation with `*** Add File: <path>` (every content line \
   prefixed with `+`), `*** Delete File: <path>`, or `*** Update File: \
   <path>` (optional `*** Move to: <path>`, then `@@ [context]` hunks \
   with space/`-`/`+` line prefixes)."

(* packages/core/src/tool/patch.txt, verbatim *)
let description =
  "Use the `patch` tool to edit files. Your patch language is a \
   stripped\xe2\x80\x91down, file\xe2\x80\x91oriented diff format designed to be easy to parse \
   and safe to apply. You can think of it as a high\xe2\x80\x91level envelope:\n\n\
   *** Begin Patch\n\
   [ one or more file sections ]\n\
   *** End Patch\n\n\
   Within that envelope, you get a sequence of file operations.\n\
   You MUST include a header to specify the action you are taking.\n\
   Each operation starts with one of three headers:\n\n\
   *** Add File: <path> - create a new file. Every following line is a + \
   line (the initial contents).\n\
   *** Delete File: <path> - remove an existing file. Nothing follows.\n\
   *** Update File: <path> - patch an existing file in place (optionally \
   with a rename).\n\n\
   Example patch:\n\n\
   ```\n\
   *** Begin Patch\n\
   *** Add File: hello.txt\n\
   +Hello world\n\
   *** Update File: src/app.py\n\
   *** Move to: src/main.py\n\
   @@ def greet():\n\
   -print(\"Hi\")\n\
   +print(\"Hello, world!\")\n\
   *** Delete File: obsolete.txt\n\
   *** End Patch\n\
   ```\n\n\
   It is important to remember:\n\n\
   - You must include a header with your intended action (Add/Delete/Update)\n\
   - You must prefix new lines with `+` even when creating a new file\n"

(* packages/core/src/tool/patch-grammar.txt, verbatim *)
let grammar =
  "start: begin_patch hunk+ end_patch\n\
   begin_patch: \"*** Begin Patch\" LF\n\
   end_patch: \"*** End Patch\" LF?\n\n\
   hunk: add_hunk | delete_hunk | update_hunk\n\
   add_hunk: \"*** Add File: \" filename LF add_line+\n\
   delete_hunk: \"*** Delete File: \" filename LF\n\
   update_hunk: \"*** Update File: \" filename LF change_move? change?\n\n\
   filename: /(.+)/\n\
   add_line: \"+\" /(.*)/ LF -> line\n\n\
   change_move: \"*** Move to: \" filename LF\n\
   change: (change_context | change_line)+ eof_line?\n\
   change_context: (\"@@\" | \"@@ \" /(.+)/) LF\n\
   change_line: (\"+\" | \"-\" | \" \") /(.*)/ LF\n\
   eof_line: \"*** End of File\" LF\n\n\
   %import common.LF\n"

(* ---------- small helpers ---------- *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with s suffix =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

(* JS String.trim / trimEnd whitespace: ASCII plus the Unicode space
   separators and line/paragraph separators. *)
let is_js_space cp =
  match cp with
  | 0x09 | 0x0A | 0x0B | 0x0C | 0x0D | 0x20 | 0xA0 | 0x1680 | 0x2000
  | 0x2001 | 0x2002 | 0x2003 | 0x2004 | 0x2005 | 0x2006 | 0x2007 | 0x2008
  | 0x2009 | 0x200A | 0x2028 | 0x2029 | 0x202F | 0x205F | 0x3000 | 0xFEFF ->
      true
  | _ -> false

let trim_end s =
  let cps = Tool_edit.codepoints s in
  let rec drop = function
    | [] -> 0
    | (cp, offset, len) :: rest ->
        if is_js_space cp then drop rest else offset + len
  in
  String.sub s 0 (drop (List.rev cps))

let trim s =
  let cps = Tool_edit.codepoints s in
  let start =
    let rec go = function
      | [] -> String.length s
      | (cp, offset, len) :: rest ->
          if is_js_space cp then go rest else offset + (0 * len)
    in
    go cps
  in
  trim_end (String.sub s start (String.length s - start))

let split_bom = Tool_edit.split_bom
let join_bom = Tool_edit.join_bom

(* ---------- parse (util/patch.ts) ---------- *)

type chunk = {
  old_lines : string list;
  new_lines : string list;
  change_context : string option;
  end_of_file : bool;
}

type hunk =
  | Add of { path : string; contents : string }
  | Delete of { path : string }
  | Update of {
      path : string;
      move_path : string option;
      chunks : chunk list;
    }

let hunk_path = function
  | Add { path; _ } -> path
  | Delete { path } -> path
  | Update { path; _ } -> path

let boundary_error boundary =
  Printf.sprintf "The %s line of the patch must be '%s'" boundary
    (if boundary = "first" then "*** Begin Patch" else "*** End Patch")

let invalid_hunk ?reason line line_number =
  match reason with
  | Some reason -> Printf.sprintf "Invalid hunk at line %d: %s" line_number reason
  | None ->
      Printf.sprintf
        "Invalid hunk at line %d: '%s' is not a valid hunk header. Valid \
         hunk headers: '*** Add File: {path}', '*** Delete File: {path}', \
         '*** Update File: {path}'"
        line_number line

let is_boundary line =
  line = "*** End Patch"
  || starts_with line "*** Add File: "
  || starts_with line "*** Delete File: "
  || starts_with line "*** Update File: "

(* stripHeredoc wrapper: optional cat, <<WORD or <<'WORD', body, WORD *)
let strip_heredoc input =
  let n = String.length input in
  let is_word c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c = '_'
  in
  let is_space c = c = ' ' || c = '\t' || c = '\n' || c = '\r' || c = '\x0b' || c = '\x0c' in
  let start =
    if starts_with input "cat" then
      let i = ref 3 in
      while !i < n && is_space input.[!i] do
        incr i
      done;
      if !i > 3 && starts_with (String.sub input !i (n - !i)) "<<" then !i
      else 0
    else 0
  in
  if not (starts_with (String.sub input start (n - start)) "<<") then input
  else
    let i = ref (start + 2) in
    let quote =
      if !i < n && (input.[!i] = '\'' || input.[!i] = '"') then (
        let q = input.[!i] in
        incr i;
        Some q)
      else None
    in
    let word_start = !i in
    while !i < n && is_word input.[!i] do
      incr i
    done;
    if !i = word_start then input
    else
      let word = String.sub input word_start (!i - word_start) in
      let quote_ok =
        match quote with
        | None -> true
        | Some q -> !i < n && input.[!i] = q && (incr i; true)
      in
      if not quote_ok then input
      else (
        while !i < n && is_space input.[!i] && input.[!i] <> '\n' do
          incr i
        done;
        (* \s*\n : whitespace (possibly including newlines) then a newline;
           the lazy body makes the first such split that lets the tail
           match win, which for well-formed heredocs is the first newline
           after the marker. *)
        if !i >= n || input.[!i] <> '\n' then input
        else
          let body_start = !i + 1 in
          (* find "\n" ^ word ^ \s*$ *)
          let tail = "\n" ^ word in
          let rec find pos =
            if pos + String.length tail > n then None
            else if String.sub input pos (String.length tail) = tail then
              let rest =
                String.sub input
                  (pos + String.length tail)
                  (n - pos - String.length tail)
              in
              if String.for_all is_space rest then Some pos else find (pos + 1)
            else find (pos + 1)
          in
          match find body_start with
          | Some pos -> String.sub input body_start (pos - body_start)
          | None -> input)

let parse_add lines start end_ path =
  let content = Buffer.create 256 in
  let rec go index =
    if index >= end_ || is_boundary (trim lines.(index)) then
      Ok (Buffer.contents content, index)
    else if not (starts_with lines.(index) "+") then
      let line = trim lines.(index) in
      Error
        (invalid_hunk
           ~reason:
             (Printf.sprintf
                "Invalid Add File line for '%s': expected a line starting \
                 with '+', got '%s'"
                path line)
           line (index + 1))
    else (
      Buffer.add_string content
        (String.sub lines.(index) 1 (String.length lines.(index) - 1));
      Buffer.add_char content '\n';
      go (index + 1))
  in
  go start

type chunk_mut = {
  mutable m_old : string list;
  mutable m_new : string list;
  m_context : string option;
  mutable m_eof : bool;
}

let parse_update lines start end_ path hunk_index =
  let chunks : chunk_mut list ref = ref [] in
  let last () = match !chunks with [] -> None | c :: _ -> Some c in
  let rec go index after_eof =
    if index >= end_ then finish index
    else
      let line = lines.(index) in
      let update_line = trim_end line in
      if after_eof && update_line = "" then go (index + 1) true
      else if
        after_eof
        && not
             (update_line = "@@" || starts_with update_line "@@ "
             || is_boundary update_line)
      then
        Error
          (invalid_hunk
             ~reason:
               (Printf.sprintf
                  "Expected update hunk to start with a @@ context marker, \
                   got: '%s'"
                  line)
             line (index + 1))
      else if update_line = "*** End of File" then
        match last () with
        | Some chunk when chunk.m_old = [] && chunk.m_new = [] ->
            Error
              (invalid_hunk ~reason:"Update hunk does not contain any lines"
                 update_line (index + 1))
        | Some chunk ->
            chunk.m_eof <- true;
            go (index + 1) true
        | None -> go (index + 1) after_eof
      else if is_boundary update_line then finish index
      else if update_line = "@@" || starts_with update_line "@@ " then
        match last () with
        | Some previous when previous.m_old = [] && previous.m_new = [] ->
            Error
              (invalid_hunk
                 ~reason:
                   (Printf.sprintf
                      "Unexpected line found in update hunk: '%s'. Every \
                       line should start with ' ' (context line), '+' \
                       (added line), or '-' (removed line)"
                      line)
                 line (index + 1))
        | _ ->
            chunks :=
              {
                m_old = [];
                m_new = [];
                m_context =
                  (if update_line = "@@" then None
                   else
                     Some
                       (String.sub update_line 3
                          (String.length update_line - 3)));
                m_eof = false;
              }
              :: !chunks;
            go (index + 1) false
      else
        let chunk =
          match last () with
          | Some chunk -> chunk
          | None ->
              let chunk =
                { m_old = []; m_new = []; m_context = None; m_eof = false }
              in
              chunks := [ chunk ];
              chunk
        in
        if line = "" then (
          chunk.m_old <- "" :: chunk.m_old;
          chunk.m_new <- "" :: chunk.m_new;
          go (index + 1) false)
        else if starts_with line " " then (
          let rest = String.sub line 1 (String.length line - 1) in
          chunk.m_old <- rest :: chunk.m_old;
          chunk.m_new <- rest :: chunk.m_new;
          go (index + 1) false)
        else if starts_with line "-" then (
          chunk.m_old <-
            String.sub line 1 (String.length line - 1) :: chunk.m_old;
          go (index + 1) false)
        else if starts_with line "+" then (
          chunk.m_new <-
            String.sub line 1 (String.length line - 1) :: chunk.m_new;
          go (index + 1) false)
        else
          let populated = chunk.m_old <> [] || chunk.m_new <> [] in
          Error
            (invalid_hunk
               ~reason:
                 (if populated then
                    Printf.sprintf
                      "Expected update hunk to start with a @@ context \
                       marker, got: '%s'"
                      line
                  else
                    Printf.sprintf
                      "Unexpected line found in update hunk: '%s'. Every \
                       line should start with ' ' (context line), '+' \
                       (added line), or '-' (removed line)"
                      line)
               line (index + 1))
  and finish index =
    match !chunks with
    | [] ->
        Error
          (invalid_hunk
             ~reason:
               (Printf.sprintf "Update file hunk for path '%s' is empty" path)
             (trim lines.(hunk_index))
             (hunk_index + 1))
    | last :: _ when last.m_old = [] && last.m_new = [] ->
        let line = trim lines.(index) in
        Error
          (invalid_hunk
             ~reason:
               (if line = "*** End Patch" then
                  "Update hunk does not contain any lines"
                else
                  Printf.sprintf
                    "Unexpected line found in update hunk: '%s'. Every line \
                     should start with ' ' (context line), '+' (added \
                     line), or '-' (removed line)"
                    line)
             line (index + 1))
    | _ ->
        Ok
          ( List.rev_map
              (fun chunk ->
                {
                  old_lines = List.rev chunk.m_old;
                  new_lines = List.rev chunk.m_new;
                  change_context = chunk.m_context;
                  end_of_file = chunk.m_eof;
                })
              !chunks,
            index )
  in
  go start false

let parse patch_text =
  let lines =
    strip_heredoc (trim patch_text)
    |> String.split_on_char '\n'
    |> List.map (fun line ->
           if ends_with line "\r" then
             String.sub line 0 (String.length line - 1)
           else line)
    |> Array.of_list
  in
  let count = Array.length lines in
  let begin_ = if count > 0 && trim lines.(0) = "*** Begin Patch" then 0 else -1 in
  let end_ =
    if count > 0 && trim lines.(count - 1) = "*** End Patch" then count - 1
    else -1
  in
  if begin_ = -1 then Error (boundary_error "first")
  else if end_ = -1 || begin_ >= end_ then Error (boundary_error "last")
  else
    let rec go index acc =
      if index >= end_ then Ok (List.rev acc)
      else
        let header = trim lines.(index) in
        if
          index = begin_ + 1
          && starts_with header "*** Environment ID:"
          && trim
               (String.sub header
                  (String.length "*** Environment ID:")
                  (String.length header - String.length "*** Environment ID:"))
             <> ""
        then go (index + 1) acc
        else if starts_with header "*** Add File: " then
          let path =
            trim
              (String.sub header
                 (String.length "*** Add File: ")
                 (String.length header - String.length "*** Add File: "))
          in
          match parse_add lines (index + 1) end_ path with
          | Error message -> Error message
          | Ok (contents, next) -> go next (Add { path; contents } :: acc)
        else if starts_with header "*** Delete File: " then
          let path =
            trim
              (String.sub header
                 (String.length "*** Delete File: ")
                 (String.length header - String.length "*** Delete File: "))
          in
          let next =
            if index + 1 < count then Some (trim lines.(index + 1)) else None
          in
          match next with
          | Some next when index + 1 < end_ && not (is_boundary next) ->
              if starts_with next "*** " then
                Error (invalid_hunk next (index + 2))
              else
                Error
                  (invalid_hunk
                     ~reason:
                       (Printf.sprintf
                          "Unexpected line after Delete File '%s': '%s'. \
                           Delete hunks do not contain body lines"
                          path next)
                     next (index + 2))
          | _ -> go (index + 1) (Delete { path } :: acc)
        else if starts_with header "*** Update File: " then
          let path =
            trim
              (String.sub header
                 (String.length "*** Update File: ")
                 (String.length header - String.length "*** Update File: "))
          in
          let next = ref (index + 1) in
          while
            !next < count && trim_end lines.(!next) = "*** End of File"
          do
            incr next
          done;
          let move =
            if !next < count then Some (trim_end lines.(!next)) else None
          in
          let move_path_result =
            match move with
            | Some move
              when move = "*** Move to:" || starts_with move "*** Move to: " ->
                let move_path =
                  if String.length move <= String.length "*** Move to: " then ""
                  else
                    trim
                      (String.sub move
                         (String.length "*** Move to: ")
                         (String.length move - String.length "*** Move to: "))
                in
                if move_path = "" then
                  Error
                    (invalid_hunk
                       ~reason:
                         (Printf.sprintf
                            "Move destination for '%s' must not be empty" path)
                       (trim lines.(!next)) (!next + 1))
                else (
                  incr next;
                  Ok (Some move_path))
            | _ -> Ok None
          in
          match move_path_result with
          | Error message -> Error message
          | Ok move_path -> (
              match parse_update lines !next end_ path index with
              | Error message -> Error message
              | Ok (chunks, next) ->
                  go next (Update { path; move_path; chunks } :: acc))
        else Error (invalid_hunk header (index + 1))
    in
    go (begin_ + 1) []
(* ---------- derive (util/patch.ts) ---------- *)

let normalize_line s =
  Tool_edit.codepoints (trim s)
  |> List.map (fun (cp, _, _) ->
         match Tool_edit.normalize_codepoint cp with
         | Some c -> Char.code c
         | None -> cp)
  |> Unicode_norm.decompose

let seek lines pattern start eof =
  let lines = Array.of_list lines and pattern = Array.of_list pattern in
  let n = Array.length lines and m = Array.length pattern in
  if m = 0 then -1
  else
    let matches offset compare =
      let rec go i =
        i >= m || (compare lines.(offset + i) pattern.(i) && go (i + 1))
      in
      go 0
    in
    let tiers =
      [
        (fun a b -> a = b);
        (fun a b -> trim_end a = trim_end b);
        (fun a b -> trim a = trim b);
        (fun a b -> normalize_line a = normalize_line b);
      ]
    in
    if eof then
      let offset = n - m in
      if offset < start then -1
      else if List.exists (fun compare -> matches offset compare) tiers then
        offset
      else -1
    else
      let rec tier = function
        | [] -> -1
        | compare :: rest ->
            let rec scan offset =
              if offset > n - m then tier rest
              else if matches offset compare then offset
              else scan (offset + 1)
            in
            scan start
      in
      tier tiers

let drop_last list =
  match List.rev list with [] -> [] | _ :: rest -> List.rev rest

let last_opt list = match List.rev list with [] -> None | x :: _ -> Some x

let compute_replacements lines path chunks =
  let rec go line_index replacements = function
    | [] -> Ok (List.stable_sort (fun a b -> compare (fst3 a) (fst3 b)) replacements)
    | chunk :: rest -> (
        let context_result =
          match chunk.change_context with
          | None -> Ok line_index
          | Some context -> (
              match seek lines [ context ] line_index false with
              | -1 ->
                  Error
                    (Printf.sprintf "Failed to find context '%s' in %s" context
                       path)
              | found -> Ok (found + 1))
        in
        match context_result with
        | Error message -> Error message
        | Ok line_index ->
            if chunk.old_lines = [] then
              go line_index
                (replacements @ [ (List.length lines, 0, chunk.new_lines) ])
                rest
            else
              let found =
                seek lines chunk.old_lines line_index chunk.end_of_file
              in
              let old_lines, new_lines, found =
                if found = -1 && last_opt chunk.old_lines = Some "" then
                  let old_lines = drop_last chunk.old_lines in
                  let new_lines =
                    if last_opt chunk.new_lines = Some "" then
                      drop_last chunk.new_lines
                    else chunk.new_lines
                  in
                  ( old_lines,
                    new_lines,
                    seek lines old_lines line_index chunk.end_of_file )
                else (chunk.old_lines, chunk.new_lines, found)
              in
              if found = -1 then
                if List.for_all (fun line -> line = "") chunk.old_lines then
                  let expected =
                    if List.length chunk.old_lines = 1 then
                      "an expected blank line"
                    else
                      Printf.sprintf "%d consecutive blank lines"
                        (List.length chunk.old_lines)
                  in
                  Error
                    (Printf.sprintf "Failed to find %s in %s" expected path)
                else
                  Error
                    (Printf.sprintf "Failed to find expected lines in %s:\n%s"
                       path
                       (String.concat "\n" chunk.old_lines))
              else
                go
                  (found + List.length old_lines)
                  (replacements @ [ (found, List.length old_lines, new_lines) ])
                  rest)
  and fst3 (a, _, _) = a in
  go 0 [] chunks

let derive path chunks original =
  let source_bom, source_text = split_bom original in
  let lines = String.split_on_char '\n' source_text in
  let lines =
    match last_opt lines with Some "" -> drop_last lines | _ -> lines
  in
  match compute_replacements lines path chunks with
  | Error message -> Error message
  | Ok replacements ->
      let lines = ref lines in
      List.iter
        (fun (start, remove, insert) ->
          let before = List.filteri (fun i _ -> i < start) !lines in
          let after =
            List.filteri (fun i _ -> i >= start + remove) !lines
          in
          lines := before @ insert @ after)
        (List.rev replacements);
      (* The split removed the file's terminating newline, so restore
         exactly one and keep any trailing blank line. *)
      let joined = String.concat "\n" (!lines @ [ "" ]) in
      let next_bom, next_text = split_bom joined in
      Ok (next_text, source_bom || next_bom)

(* ---------- execute (tool/plugin/patch.ts) ---------- *)

type input = { patch_text : string }

type result = {
  output : string;
  files : Tool_edit.file_diff list;
}

(* Lossy UTF-8 decode (TextDecoder): invalid sequences become
   U+FFFD, used where the original only reads for the diff. *)
let decode_lossy bytes =
  if Tool_edit.is_valid_utf8 bytes then bytes
  else
    let buf = Buffer.create (String.length bytes) in
    let n = String.length bytes in
    let cont i = i < n && Char.code bytes.[i] land 0xC0 = 0x80 in
    let rec go i =
      if i >= n then ()
      else
        let c = Char.code bytes.[i] in
        let len =
          if c < 0x80 then 1
          else if c >= 0xC2 && c <= 0xDF && cont (i + 1) then 2
          else if c >= 0xE0 && c <= 0xEF && cont (i + 1) && cont (i + 2)
          then 3
          else if
            c >= 0xF0 && c <= 0xF4 && cont (i + 1) && cont (i + 2)
            && cont (i + 3)
          then 4
          else 0
        in
        if len = 0 then (
          Buffer.add_string buf "\xef\xbf\xbd";
          go (i + 1))
        else (
          Buffer.add_substring buf bytes i len;
          go (i + len))
    in
    go 0;
    Buffer.contents buf

(* Environment.Failed cause message, node:fs shaped:
   "EACCES: permission denied, open '<path>'". *)
let cause_message error syscall path =
  let code =
    match error with
    | Unix.EACCES -> "EACCES"
    | Unix.EPERM -> "EPERM"
    | Unix.ENOTDIR -> "ENOTDIR"
    | Unix.EISDIR -> "EISDIR"
    | Unix.ENOENT -> "ENOENT"
    | Unix.EEXIST -> "EEXIST"
    | Unix.ENOSPC -> "ENOSPC"
    | Unix.EROFS -> "EROFS"
    | Unix.ELOOP -> "ELOOP"
    | Unix.ENAMETOOLONG -> "ENAMETOOLONG"
    | _ -> "EIO"
  in
  Printf.sprintf "%s: %s, %s '%s'" code
    (String.lowercase_ascii (Unix.error_message error))
    syscall path

let read_bytes path =
  match Unix.stat path with
  | exception Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
      Error "file does not exist"
  | exception Unix.Unix_error (error, _, _) ->
      Error (cause_message error "stat" path)
  | stat -> (
      match stat.Unix.st_kind with
      | Unix.S_DIR -> Error "path is a directory"
      | Unix.S_REG | Unix.S_LNK -> (
          try Ok (Tool_edit.read_whole path)
          with
          | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
              Error "file does not exist"
          | Unix.Unix_error (Unix.EISDIR, _, _) -> Error "path is a directory"
          | Unix.Unix_error (error, _, _) ->
              Error (cause_message error "open" path)
          | Sys_error message -> Error message)
      | _ -> Error "path is other")

let read_text path =
  match read_bytes path with
  | Error message -> Error message
  | Ok bytes -> Ok (split_bom (decode_lossy bytes))

let invalid_utf8_message =
  "file is not valid UTF-8. It was left unchanged because rewriting it as \
   text would replace every byte that is not UTF-8 with U+FFFD; change it \
   with a tool that preserves its bytes, or convert it to UTF-8 first"

let read_editable path =
  match read_bytes path with
  | Error message -> Error message
  | Ok bytes ->
      if not (Tool_edit.is_valid_utf8 bytes) then Error invalid_utf8_message
      else Ok (split_bom bytes)

type prepared =
  | PAdd of {
      target : Tool_edit.target;
      content : string;
      before : string;
      after : string;
    }
  | PDelete of { target : Tool_edit.target; before : string }
  | PUpdate of {
      target : Tool_edit.target;
      content : string;
      before : string;
      after : string;
      move_target : Tool_edit.target option;
    }

let prepared_target = function
  | PAdd { target; _ } -> target
  | PDelete { target; _ } -> target
  | PUpdate { target; _ } -> target

let trim_diff diff =
  let lines = String.split_on_char '\n' diff in
  let is_content line =
    (starts_with line "+" || starts_with line "-" || starts_with line " ")
    && not (starts_with line "---")
    && not (starts_with line "+++")
  in
  let content = List.filter is_content lines in
  if content = [] then diff
  else
    let indent =
      List.fold_left
        (fun result line ->
          let value = String.sub line 1 (String.length line - 1) in
          if trim value = "" then result
          else
            let rec count i =
              if i < String.length value && (value.[i] = ' ' || value.[i] = '\t')
              then count (i + 1)
              else i
            in
            min result (count 0))
        max_int content
    in
    if indent = max_int || indent = 0 then diff
    else
      lines
      |> List.map (fun line ->
             if is_content line then
               String.make 1 line.[0]
               ^ String.sub line (1 + indent)
                   (String.length line - 1 - indent)
             else line)
      |> String.concat "\n"

let patch_file change after_override =
  let target, before, after, status =
    match change with
    | PAdd { target; before; after; _ } ->
        (target, before, Option.value after_override ~default:after, Tool_edit.Added)
    | PDelete { target; before } -> (target, before, "", Tool_edit.Deleted)
    | PUpdate { target; before; after; move_target; _ } ->
        ( Option.value move_target ~default:target,
          before,
          Option.value after_override ~default:after,
          Tool_edit.Modified )
  in
  let source = prepared_target change in
  let diff =
    Tool_edit.file_diff ~status source.Tool_edit.absolute before after
  in
  {
    diff with
    Tool_edit.file = target.Tool_edit.resource;
    patch = trim_diff diff.Tool_edit.patch;
  }

let dedup list =
  List.fold_left
    (fun acc item -> if List.mem item acc then acc else acc @ [ item ])
    [] list

(* [authorize] receives permission requests in the original's order:
   external_directory per external target while preparing (before
   reading it), then one edit request for all targets with the diff
   preview. It returns whether the request is allowed; callers that
   settle permission outcomes (tool_loop) raise instead.
   [format_file] mirrors Formatter.file: it may rewrite the file and
   returns whether it formatted it. *)
let execute_locked ~cwd ~authorize ?(format_file = fun _ -> false) (input : input) =
  if input.patch_text = "" then Error "patchText is required"
  else
    match parse input.patch_text with
    | Error message -> Error ("patch verification failed: " ^ message)
    | Ok [] -> Error "patch rejected: empty patch"
    | Ok hunks -> (
        let resolve_target value =
          let target = Tool_edit.resolve_target ~cwd value in
          let metadata =
            Option.map
              (fun (external_ : File_access.external_directory) ->
                [
                  ("filepath", target.Tool_edit.absolute);
                  ("parentDir", external_.directory);
                ])
              target.Tool_edit.external_directory
          in
          match Tool_edit.external_request ?metadata target with
          | None -> Ok target
          | Some request ->
              if authorize request then Ok target
              else Error ("Permission denied: " ^ request.action)
        in
        (* updates: absolute path -> (target, content option), in
           insertion order like the original's Map *)
        let updates : (string * (Tool_edit.target * string option)) list ref =
          ref []
        in
        let updates_get key = List.assoc_opt key !updates in
        let updates_set key value =
          if List.mem_assoc key !updates then
            updates :=
              List.map
                (fun (k, v) -> if k = key then (k, value) else (k, v))
                !updates
          else updates := !updates @ [ (key, value) ]
        in
        let prepare hunk =
          match resolve_target (hunk_path hunk) with
          | Error message -> Error message
          | Ok target -> (
              let key = target.Tool_edit.absolute in
              match hunk with
              | Add { contents; _ } ->
                  updates_set key (target, Some contents);
                  Ok
                    (PAdd
                       {
                         target;
                         content = contents;
                         before = "";
                         after = snd (split_bom contents);
                       })
              | Delete _ -> (
                  match updates_get key with
                  | Some (_, None) ->
                      Error
                        (Printf.sprintf
                           "patch verification failed: Failed to delete %s: \
                            file does not exist"
                           target.Tool_edit.resource)
                  | Some (_, Some previous) ->
                      updates_set key (target, None);
                      Ok
                        (PDelete
                           { target; before = snd (split_bom previous) })
                  | None -> (
                      match read_text target.Tool_edit.absolute with
                      | Error message ->
                          Error
                            (Printf.sprintf
                               "patch verification failed: Failed to delete \
                                %s: %s"
                               target.Tool_edit.resource message)
                      | Ok (_bom, before) ->
                          updates_set key (target, None);
                          Ok (PDelete { target; before })))
              | Update { path; move_path; chunks } -> (
                  match updates_get key with
                  | Some (_, None) ->
                      Error
                        (Printf.sprintf
                           "patch verification failed: Failed to read file \
                            to update %s: file does not exist"
                           target.Tool_edit.absolute)
                  | previous -> (
                      let original_result =
                        match previous with
                        | Some (_, Some previous) -> Ok previous
                        | _ -> (
                            match read_editable target.Tool_edit.absolute with
                            | Error message ->
                                Error
                                  (Printf.sprintf
                                     "patch verification failed: Failed to \
                                      read file to update %s: %s"
                                     target.Tool_edit.absolute message)
                            | Ok (bom, text) -> Ok (join_bom text bom))
                      in
                      match original_result with
                      | Error message -> Error message
                      | Ok original -> (
                          let before = snd (split_bom original) in
                          match derive path chunks original with
                          | Error message ->
                              Error ("patch verification failed: " ^ message)
                          | Ok (content, bom) -> (
                              let move_result =
                                match move_path with
                                | None -> Ok None
                                | Some move_path -> (
                                    match resolve_target move_path with
                                    | Error message -> Error message
                                    | Ok move ->
                                        Ok
                                          (if move.Tool_edit.absolute = key
                                           then None
                                           else Some move))
                              in
                              match move_result with
                              | Error message -> Error message
                              | Ok move_target ->
                                  let next = join_bom content bom in
                                  (match move_target with
                                   | Some move ->
                                       updates_set key (target, None);
                                       updates_set move.Tool_edit.absolute
                                         (move, Some next)
                                   | None ->
                                       updates_set key (target, Some next));
                                  Ok
                                    (PUpdate
                                       {
                                         target;
                                         content = next;
                                         before;
                                         after = content;
                                         move_target;
                                       }))))))
        in
        let rec prepare_all acc = function
          | [] -> Ok (List.rev acc)
          | hunk :: rest -> (
              match prepare hunk with
              | Error message -> Error message
              | Ok change -> prepare_all (change :: acc) rest)
        in
        match prepare_all [] hunks with
        | Error message -> Error message
        | Ok prepared -> (
            let patch_files =
              List.map (fun change -> patch_file change None) prepared
            in
            let targets =
              List.concat_map
                (fun change ->
                  prepared_target change
                  ::
                  (match change with
                   | PUpdate { move_target = Some move; _ } -> [ move ]
                   | _ -> []))
                prepared
            in
            let request : Tool_edit.permission_request =
              {
                action = "edit";
                resources =
                  dedup
                    (List.map (fun t -> t.Tool_edit.resource) targets);
                save = [ "*" ];
                files = Some patch_files;
                metadata = None;
              }
            in
            if not (authorize request) then
              Error ("Permission denied: " ^ request.action)
            else
              let completed = ref [] in
              let fail operation message =
                operation ^ ": " ^ message
                ^
                if !completed = [] then ""
                else
                  ". Completed before failure: "
                  ^ String.concat ", " (List.rev !completed)
              in
              let write_file path content =
                try
                  Tool_edit.write_whole path content;
                  Ok ()
                with
                | Unix.Unix_error (error, _, _) ->
                    Error (cause_message error "open" path)
                | Sys_error message -> Error message
              in
              (* fs.rm force: a file that already vanished is a
                 successful delete. *)
              let remove_file path =
                try
                  Unix.unlink path;
                  Ok ()
                with
                | Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                    Ok ()
                | Unix.Unix_error (error, _, _) ->
                    Error (cause_message error "unlink" path)
                | Sys_error message -> Error message
              in
              let is_regular_file path =
                match Unix.lstat path with
                | exception Unix.Unix_error _ -> false
                | stat -> stat.Unix.st_kind = Unix.S_REG
              in
              let exists path =
                match Unix.lstat path with
                | exception Unix.Unix_error _ -> false
                | _ -> true
              in
              let apply change =
                let move_target =
                  match change with
                  | PUpdate { move_target; _ } -> move_target
                  | _ -> None
                in
                let source = prepared_target change in
                let target = Option.value move_target ~default:source in
                (* A move that only changes case targets the same file
                   on case-insensitive filesystems; write in place and
                   rename. Symlinks keep write-and-remove. *)
                let recased =
                  match move_target with
                  | None -> false
                  | Some move ->
                      String.lowercase_ascii move.Tool_edit.absolute
                      = String.lowercase_ascii source.Tool_edit.absolute
                      && is_regular_file source.Tool_edit.absolute
                      && exists move.Tool_edit.absolute
                in
                let step =
                  match change with
                  | PDelete _ -> (
                      match remove_file source.Tool_edit.absolute with
                      | Ok () -> Ok ()
                      | Error message ->
                          Error
                            (fail
                               ("Failed to delete " ^ source.Tool_edit.resource)
                               message))
                  | PAdd { content; _ } | PUpdate { content; _ } -> (
                      let written = if recased then source else target in
                      match write_file written.Tool_edit.absolute content with
                      | Ok () -> Ok ()
                      | Error message ->
                          Error
                            (fail
                               ("Failed to write " ^ target.Tool_edit.resource)
                               message))
                in
                match step with
                | Error message -> Error message
                | Ok () -> (
                    let move_step =
                      match move_target with
                      | None -> Ok ()
                      | Some move when recased -> (
                          try
                            Tool_edit.mkdir_p
                              (Tool_read.dirname move.Tool_edit.absolute);
                            Unix.rename source.Tool_edit.absolute
                              move.Tool_edit.absolute;
                            Ok ()
                          with
                          | Unix.Unix_error (error, _, _) ->
                              Error
                                (fail
                                   ("Failed to rename "
                                   ^ source.Tool_edit.resource)
                                   (cause_message error "rename"
                                      source.Tool_edit.absolute))
                          | Sys_error message ->
                              Error
                                (fail
                                   ("Failed to rename "
                                   ^ source.Tool_edit.resource)
                                   message))
                      | Some move -> (
                          match remove_file source.Tool_edit.absolute with
                          | Ok () -> Ok ()
                          | Error message ->
                              Error
                                (fail
                                   (Printf.sprintf
                                      "Wrote %s but failed to remove %s"
                                      move.Tool_edit.resource
                                      source.Tool_edit.resource)
                                   message))
                    in
                    match move_step with
                    | Error message -> Error message
                    | Ok () ->
                        completed := target.Tool_edit.resource :: !completed;
                        Ok ())
              in
              let rec apply_all = function
                | [] -> Ok ()
                | change :: rest -> (
                    match apply change with
                    | Error message -> Error message
                    | Ok () -> apply_all rest)
              in
              match apply_all prepared with
              | Error message -> Error message
              | Ok () -> (
                  let formatted = ref [] in
                  let format_targets =
                    List.filter_map
                      (fun (_key, (target, content)) ->
                        match content with
                        | None -> None
                        | Some _ -> Some target)
                      !updates
                  in
                  let rec format_all = function
                    | [] -> Ok ()
                    | target :: rest -> (
                        match read_text target.Tool_edit.absolute with
                        | Error message ->
                            Error
                              (fail
                                 ("Failed to read " ^ target.Tool_edit.absolute)
                                 message)
                        | Ok (bom, text) ->
                            if format_file target.Tool_edit.absolute then
                              match read_text target.Tool_edit.absolute with
                              | Error message ->
                                  Error
                                    (fail
                                       ("Failed to sync "
                                       ^ target.Tool_edit.absolute)
                                       message)
                              | Ok (_bom, formatted_text) -> (
                                  match
                                    write_file target.Tool_edit.absolute
                                      (join_bom formatted_text bom)
                                  with
                                  | Error message ->
                                      Error
                                        (fail
                                           ("Failed to sync "
                                           ^ target.Tool_edit.absolute)
                                           message)
                                  | Ok () ->
                                      formatted :=
                                        (target.Tool_edit.absolute, formatted_text)
                                        :: !formatted;
                                      format_all rest)
                            else (
                              formatted :=
                                (target.Tool_edit.absolute, text) :: !formatted;
                              format_all rest))
                  in
                  match format_all format_targets with
                  | Error message -> Error message
                  | Ok () ->
                      let files =
                        List.map
                          (fun change ->
                            match change with
                            | PDelete _ -> patch_file change None
                            | _ ->
                                let target =
                                  match change with
                                  | PUpdate { move_target = Some move; _ } ->
                                      move
                                  | _ -> prepared_target change
                                in
                                patch_file change
                                  (List.assoc_opt target.Tool_edit.absolute
                                     !formatted))
                          prepared
                      in
                      Ok
                        {
                          output =
                            String.concat "\n"
                              ("Success. Updated the following files:"
                              :: List.map
                                   (fun (file : Tool_edit.file_diff) ->
                                     (match file.status with
                                      | Tool_edit.Added -> "A "
                                      | Tool_edit.Deleted -> "D "
                                      | Tool_edit.Modified -> "M ")
                                     ^ file.file)
                                   files);
                          files;
                        })))

(* file-mutation.ts withLock over every target (and move
   destination), sorted inside File_mutation so concurrent
   multi-file patches cannot deadlock. *)
let execute ~cwd ~authorize ?format_file (input : input) =
  match parse input.patch_text with
  | Error _ -> execute_locked ~cwd ~authorize ?format_file input
  | Ok hunks ->
      let paths =
        List.concat_map
          (fun hunk ->
            let target = Tool_edit.resolve_target ~cwd (hunk_path hunk) in
            target.Tool_edit.absolute
            ::
            (match hunk with
             | Update { move_path = Some move; _ } ->
                 [ (Tool_edit.resolve_target ~cwd move).Tool_edit.absolute ]
             | _ -> []))
          hunks
      in
      File_mutation.with_lock paths (fun () ->
          execute_locked ~cwd ~authorize ?format_file input)
