(* Stub face of lib/tool_patch.ml: verbatim parse/derive chain. *)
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

