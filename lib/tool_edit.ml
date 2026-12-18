(* The [edit], [write] and [patch] tools, mirroring opencode's built-ins.
   Source evidence: packages/core/src/tool/plugin/edit.ts, write.ts,
   patch.ts, file-diff.ts, packages/core/src/file-write.ts,
   file-mutation.ts and file-access.ts in the original tree.
   See docs/TOOL-EDIT.md for the alignment record and remaining gaps. *)

type status = Added | Deleted | Modified

let status_to_string = function
  | Added -> "added"
  | Deleted -> "deleted"
  | Modified -> "modified"

(* FileDiff.Info *)
type file_diff = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : status;
}

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  (* metadata.files preview shown with the edit approval, when known *)
  files : file_diff list option;
  (* Extra permission metadata (patch's external {filepath,
     parentDir}); [None] lets the caller build its default. *)
  metadata : (string * string) list option;
}

(* ---------- small string helpers ---------- *)

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let replace_all s ~from ~to_ =
  if from = "" then s
  else
    let buf = Buffer.create (String.length s) in
    let n = String.length s and m = String.length from in
    let rec go i =
      if i >= n then ()
      else if i + m <= n && String.sub s i m = from then (
        Buffer.add_string buf to_;
        go (i + m))
      else (
        Buffer.add_char buf s.[i];
        go (i + 1))
    in
    go 0;
    Buffer.contents buf

let count_occurrences s needle =
  if needle = "" then 0
  else
    let n = String.length s and m = String.length needle in
    let rec go i acc =
      if i + m > n then acc
      else if String.sub s i m = needle then go (i + m) (acc + 1)
      else go (i + 1) acc
    in
    go 0 0

let trim_end s =
  (* JS trimEnd: ASCII whitespace plus NBSP / U+3000 / U+FEFF. *)
  let rec go i =
    if i > 0
       && (s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r'
          || s.[i - 1] = '\n' || s.[i - 1] = '\x0b' || s.[i - 1] = '\x0c')
    then go (i - 1)
    else if i >= 2 && String.sub s (i - 2) 2 = "\xc2\xa0" then go (i - 2)
    else if i >= 3
            && (String.sub s (i - 3) 3 = "\xe3\x80\x80"
               || String.sub s (i - 3) 3 = "\xef\xbb\xbf")
    then go (i - 3)
    else i
  in
  String.sub s 0 (go (String.length s))

let trim s = String.trim s

(* UTF-8 validation, mirroring readEditableText's isUtf8 refusal. *)
let is_valid_utf8 s =
  let n = String.length s in
  let cont i = i < n && Char.code s.[i] land 0xC0 = 0x80 in
  let rec go i =
    if i >= n then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else if c >= 0xC2 && c <= 0xDF then cont (i + 1) && go (i + 2)
      else if c = 0xE0 then
        i + 2 < n
        && Char.code s.[i + 1] >= 0xA0
        && Char.code s.[i + 1] <= 0xBF
        && cont (i + 2) && go (i + 3)
      else if c >= 0xE1 && c <= 0xEC then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xED then
        i + 2 < n
        && Char.code s.[i + 1] >= 0x80
        && Char.code s.[i + 1] <= 0x9F
        && cont (i + 2) && go (i + 3)
      else if c >= 0xEE && c <= 0xEF then
        cont (i + 1) && cont (i + 2) && go (i + 3)
      else if c = 0xF0 then
        i + 3 < n
        && Char.code s.[i + 1] >= 0x90
        && Char.code s.[i + 1] <= 0xBF
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c >= 0xF1 && c <= 0xF3 then
        cont (i + 1) && cont (i + 2) && cont (i + 3) && go (i + 4)
      else if c = 0xF4 then
        i + 3 < n
        && Char.code s.[i + 1] >= 0x80
        && Char.code s.[i + 1] <= 0x8F
        && cont (i + 2) && cont (i + 3) && go (i + 4)
      else false
  in
  go 0

(* Decode UTF-8 code points with byte offsets; invalid bytes decode as
   their own byte value so offsets stay usable. *)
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
      go (i + len) ((cp, i, len) :: acc)
  in
  go 0 []

(* ---------- BOM (util/bom.ts) ---------- *)

let bom_bytes = "\xEF\xBB\xBF"

let split_bom text =
  let rec strip s =
    if starts_with s bom_bytes then
      strip (String.sub s 3 (String.length s - 3))
    else s
  in
  let stripped = strip text in
  (stripped <> text, stripped)

let join_bom text bom =
  let _, stripped = split_bom text in
  if bom then bom_bytes ^ stripped else stripped

(* ---------- file diff (file-diff.ts over the diff package) ---------- *)

(* Lines as the diff package sees them: each token keeps its newline,
   except a final line without one. *)
let diff_lines text =
  if text = "" then []
  else
    let n = String.length text in
    let rec go start acc =
      if start >= n then List.rev acc
      else
        match String.index_from_opt text start '\n' with
        | Some i -> go (i + 1) (String.sub text start (i + 1 - start) :: acc)
        | None -> List.rev (String.sub text start (n - start) :: acc)
    in
    go 0 []

type diff_op = Keep of string | Add of string | Remove of string

(* Bounded-memory line diff.  The old full LCS matrix was O(n*m)
   memory (a 20k-line edit allocated gigabytes).  Now: trim the
   common prefix/suffix, then Hirschberg's algorithm (linear space,
   O(n*m) time only on the changed middle), and past a product
   threshold fall back to remove-all/add-all for the middle, which
   is a valid unified diff with exact addition/deletion counts.
   Deletions come before additions at each change, like the diff
   package. *)
type index_op = Keep_i of int | Add_i of int | Remove_i of int

let diff_product_threshold = 16_000_000

let diff_index_ops ~na ~nb ~eq =
  let prefix = ref 0 in
  while !prefix < na && !prefix < nb && eq !prefix !prefix do
    incr prefix
  done;
  let suffix = ref 0 in
  while
    !suffix < na - !prefix && !suffix < nb - !prefix
    && eq (na - 1 - !suffix) (nb - 1 - !suffix)
  do
    incr suffix
  done;
  let ops = ref [] in
  let push op = ops := op :: !ops in
  for i = 0 to !prefix - 1 do
    push (Keep_i i)
  done;
  let alo = !prefix and ahi = na - !suffix in
  let blo = !prefix and bhi = nb - !suffix in
  let push_adds from upto =
    for j = from to upto - 1 do
      push (Add_i j)
    done
  in
  let push_removes from upto =
    for i = from to upto - 1 do
      push (Remove_i i)
    done
  in
  if ahi - alo > 0 && bhi - blo > 0
     && (ahi - alo) * (bhi - blo) > diff_product_threshold
  then begin
    push_removes alo ahi;
    push_adds blo bhi
  end
  else begin
    (* LCS lengths of a[alo..ahi) against every prefix (or, when
       [reverse], every suffix) of b[blo..bhi), in O(nb) space. *)
    let lcs_row alo ahi blo bhi ~reverse =
      let width = bhi - blo in
      let row = Array.make (width + 1) 0 in
      for i = alo to ahi - 1 do
        let ai = if reverse then ahi - 1 - (i - alo) else i in
        let prev = ref 0 in
        for j = 1 to width do
          let bj = if reverse then bhi - j else blo + j - 1 in
          let tmp = row.(j) in
          row.(j) <-
            (if eq ai bj then !prev + 1 else max row.(j) row.(j - 1));
          prev := tmp
        done
      done;
      row
    in
    let rec solve alo ahi blo bhi =
      if alo >= ahi then push_adds blo bhi
      else if blo >= bhi then push_removes alo ahi
      else if ahi - alo = 1 then begin
        let rec find j =
          if j >= bhi then None else if eq alo j then Some j else find (j + 1)
        in
        match find blo with
        | None ->
            push (Remove_i alo);
            push_adds blo bhi
        | Some j ->
            push_adds blo j;
            push (Keep_i alo);
            push_adds (j + 1) bhi
      end
      else begin
        let mid = (alo + ahi) / 2 in
        let left = lcs_row alo mid blo bhi ~reverse:false in
        let right = lcs_row mid ahi blo bhi ~reverse:true in
        let width = bhi - blo in
        let best = ref 0 in
        let best_score = ref (-1) in
        for k = 0 to width do
          let score = left.(k) + right.(width - k) in
          if score > !best_score then begin
            best_score := score;
            best := k
          end
        done;
        solve alo mid blo (blo + !best);
        solve mid ahi (blo + !best) bhi
      end
    in
    solve alo ahi blo bhi
  end;
  for i = 0 to !suffix - 1 do
    push (Keep_i (ahi + i))
  done;
  List.rev !ops

let diff_ops before after =
  let a = Array.of_list before and b = Array.of_list after in
  let hash_a = Array.map Hashtbl.hash a and hash_b = Array.map Hashtbl.hash b in
  let eq i j = hash_a.(i) = hash_b.(j) && a.(i) = b.(j) in
  diff_index_ops ~na:(Array.length a) ~nb:(Array.length b) ~eq
  |> List.rev_map (function
       | Keep_i i -> Keep a.(i)
       | Remove_i i -> Remove a.(i)
       | Add_i j -> Add b.(j))
  |> List.rev

(* Lines of a text as slices (no per-line copy), each with an FNV-1a
   hash so equality usually decides without touching the bytes. *)
type line_slice = { off : int; len : int; hash : int }

let slice_lines text =
  let n = String.length text in
  let hash_slice off len =
    let hash = ref 0x811c9dc5 in
    for i = off to off + len - 1 do
      hash := (!hash lxor Char.code text.[i]) * 0x01000193 land 0x3fffffff
    done;
    !hash
  in
  let rec go start acc =
    if start >= n then List.rev acc
    else
      match String.index_from_opt text start '\n' with
      | Some i ->
          go (i + 1)
            ({ off = start; len = i + 1 - start; hash = hash_slice start (i + 1 - start) }
             :: acc)
      | None ->
          List.rev
            ({ off = start; len = n - start; hash = hash_slice start (n - start) }
             :: acc)
  in
  Array.of_list (go 0 [])

let slice_equal before after (a : line_slice) (b : line_slice) =
  a.len = b.len && a.hash = b.hash
  &&
  let rec go i =
    i >= a.len || (before.[a.off + i] = after.[b.off + i] && go (i + 1))
  in
  go 0


let patch_header file =
  Printf.sprintf "Index: %s\n%s\n--- %s\n+++ %s\n" file (String.make 67 '=')
    file file

let range_text start count =
  if count = 1 then string_of_int start
  else Printf.sprintf "%d,%d" start count

(* structuredPatch + formatPatch with the diff package's default
   4 lines of context. *)
let structured_patch file before after =
  let a = slice_lines before and b = slice_lines after in
  let eq i j = slice_equal before after a.(i) b.(j) in
  let ops =
    diff_index_ops ~na:(Array.length a) ~nb:(Array.length b) ~eq
    |> Array.of_list
  in
  let context = 4 in
  let total = Array.length ops in
  (* Old/new 1-based line numbers per op, in flat arrays. *)
  let old_no = Array.make total 0 and new_no = Array.make total 0 in
  let additions = ref 0 and deletions = ref 0 in
  let old_line = ref 1 and new_line = ref 1 in
  for i = 0 to total - 1 do
    old_no.(i) <- !old_line;
    new_no.(i) <- !new_line;
    match ops.(i) with
    | Keep_i _ ->
        incr old_line;
        incr new_line
    | Remove_i _ ->
        incr deletions;
        incr old_line
    | Add_i _ ->
        incr additions;
        incr new_line
  done;
  let changes =
    let acc = ref [] in
    for i = total - 1 downto 0 do
      match ops.(i) with Keep_i _ -> () | _ -> acc := i :: !acc
    done;
    !acc
  in
  match changes with
  | [] -> (patch_header file, 0, 0)
  | first :: rest ->
      let groups =
        List.fold_left
          (fun acc index ->
            match acc with
            | (start, last) :: tail when index - last <= (2 * context) + 1 ->
                (start, index) :: tail
            | _ -> (index, index) :: acc)
          [ (first, first) ] rest
        |> List.rev
      in
      let buf = Buffer.create 4096 in
      Buffer.add_string buf (patch_header file);
      List.iter
        (fun (first_change, last_change) ->
          let from = max 0 (first_change - context) in
          let upto = min (total - 1) (last_change + context) in
          let old_count = ref 0 and new_count = ref 0 in
          for i = from to upto do
            match ops.(i) with
            | Add_i _ -> incr new_count
            | Remove_i _ -> incr old_count
            | Keep_i _ ->
                incr old_count;
                incr new_count
          done;
          let old_start =
            if !old_count = 0 then old_no.(from) - 1 else old_no.(from)
          in
          let new_start =
            if !new_count = 0 then new_no.(from) - 1 else new_no.(from)
          in
          Buffer.add_string buf
            (Printf.sprintf "@@ -%s +%s @@
"
               (range_text old_start !old_count)
               (range_text new_start !new_count));
          for i = from to upto do
            let sign, src, slice =
              match ops.(i) with
              | Keep_i index -> (" ", before, a.(index))
              | Remove_i index -> ("-", before, a.(index))
              | Add_i index -> ("+", after, b.(index))
            in
            Buffer.add_string buf sign;
            Buffer.add_substring buf src slice.off slice.len;
            if slice.len = 0 || src.[slice.off + slice.len - 1] <> '\n' then
              Buffer.add_string buf "\n\\ No newline at end of file\n"
          done)
        groups;
      (Buffer.contents buf, !additions, !deletions)

let whole_diff file before after status =
  let header = patch_header file in
  let added = before = "" in
  let text = if added then after else before in
  if text = "" then { file; patch = header; additions = 0; deletions = 0; status }
  else
    let sign = if added then '+' else '-' in
    let ended = text.[String.length text - 1] = '\n' in
    let body_len = if ended then String.length text - 1 else String.length text in
    let count =
      let count = ref 1 in
      for i = 0 to body_len - 1 do
        if text.[i] = '\n' then incr count
      done;
      !count
    in
    let range =
      if added then Printf.sprintf "@@ -0,0 +1,%d @@" count
      else Printf.sprintf "@@ -1,%d +0,0 @@" count
    in
    let buf = Buffer.create (body_len + count + 128) in
    Buffer.add_string buf header;
    Buffer.add_string buf range;
    Buffer.add_char buf '\n';
    Buffer.add_char buf sign;
    let segment = ref 0 in
    for i = 0 to body_len - 1 do
      if text.[i] = '\n' then begin
        Buffer.add_substring buf text !segment (i + 1 - !segment);
        Buffer.add_char buf sign;
        segment := i + 1
      end
    done;
    Buffer.add_substring buf text !segment (body_len - !segment);
    Buffer.add_char buf '\n';
    if not ended then Buffer.add_string buf "\\ No newline at end of file\n";
    {
      file;
      patch = Buffer.contents buf;
      additions = (if added then count else 0);
      deletions = (if added then 0 else count);
      status;
    }


let file_diff ?(status = Modified) file before after =
  if before = "" || after = "" then whole_diff file before after status
  else
    let patch, additions, deletions = structured_patch file before after in
    { file; patch; additions; deletions; status }

(* ---------- target resolution and permission ---------- *)

type target = {
  absolute : string;
  resource : string;
  external_ : bool;
  external_directory : File_access.external_directory option;
}

(* FileAccess.resolve with kind "file": internal is the cwd or
   the worktree, the resource stays relative to the cwd, and an
   external boundary is the file's parent directory with save
   widened to the project root. *)
let resolve_target ~cwd ?project_directory ?home path =
  let target =
    Tool_read.resolve_target ~cwd ?project_directory ?home
      ~kind:File_access.File path
  in
  {
    absolute = target.absolute;
    resource = target.resource;
    external_ = target.external_directory <> None;
    external_directory = target.external_directory;
  }

(* FileWrite.target approves external_directory first; FileWrite.authorize
   then asserts action "edit" with save ["*"] and the diff preview in
   metadata.files. *)
let external_request ?metadata target =
  match target.external_directory with
  | None -> None
  | Some external_ ->
      Some
        {
          action = "external_directory";
          resources = [ external_.resource ];
          save = [ Option.value external_.save ~default:external_.resource ];
          files = None;
          metadata;
        }

let edit_request target preview =
  {
    action = "edit";
    resources = [ target.resource ];
    save = [ "*" ];
    files = Option.map (fun diff -> [ diff ]) preview;
    metadata = None;
  }

let permission_requests ~cwd path preview =
  let target = resolve_target ~cwd path in
  (match external_request target with Some r -> [ r ] | None -> [])
  @ [ edit_request target preview ]

let denied request = Error ("Permission denied: " ^ request.action)

(* ---------- filesystem ---------- *)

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

let rec mkdir_p dir =
  if dir = "" || dir = "." || dir = "/" then ()
  else if Sys.file_exists dir then ()
  else (
    mkdir_p (Tool_read.dirname dir);
    Unix.mkdir dir 0o755)

let write_whole path content =
  mkdir_p (Tool_read.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

(* FileMutation.writeTextPreservingBom *)
let commit_text target content =
  let next_bom, next_text = split_bom content in
  let current_bom, existed =
    match Unix.stat target.absolute with
    | exception Unix.Unix_error _ -> (false, false)
    | stat ->
        if stat.Unix.st_kind <> Unix.S_REG then (false, true)
        else
          let bytes = read_whole target.absolute in
          (starts_with bytes bom_bytes, true)
  in
  let bom = current_bom || next_bom in
  write_whole target.absolute (join_bom next_text bom);
  (existed, bom)

(* FileWrite.commit: write, run the formatter, then sync the BOM
   back to the written file's BOM (FileMutation.syncTextBom).
   Returns (existed, formatted text when a formatter succeeded). *)
let commit_formatted target content format_file =
  let existed, bom = commit_text target content in
  if not (format_file target.absolute) then (existed, None)
  else
    let current_bom, text = split_bom (read_whole target.absolute) in
    if current_bom <> bom then
      write_whole target.absolute (join_bom text bom);
    (existed, Some text)

(* ---------- edit matching (edit.ts) ---------- *)

type match_ = { start : int; end_ : int }

let find_occurrences content search =
  if search = "" then []
  else
    let n = String.length content and m = String.length search in
    let rec go i acc =
      if i + m > n then List.rev acc
      else if String.sub content i m = search then
        go (i + m) ({ start = i; end_ = i + m } :: acc)
      else go (i + 1) acc
    in
    go 0 []

(* normalizeForMatch: typographic quotes, dashes and spaces fold to
   ASCII, one code point to one character. *)
let normalize_codepoint cp =
  match cp with
  | 0x2018 | 0x2019 | 0x201A | 0x201B -> Some '\''
  | 0x201C | 0x201D | 0x201E | 0x201F -> Some '"'
  | 0x2010 | 0x2011 | 0x2012 | 0x2013 | 0x2014 | 0x2015 | 0x2212 ->
      Some '-'
  | 0x00A0 | 0x2002 | 0x2003 | 0x2004 | 0x2005 | 0x2006 | 0x2007 | 0x2008
  | 0x2009 | 0x200A | 0x202F | 0x205F | 0x3000 ->
      Some ' '
  | _ -> None

let normalize_for_match s =
  let buf = Buffer.create (String.length s) in
  codepoints s
  |> List.iter (fun (cp, offset, len) ->
         match normalize_codepoint cp with
         | Some c -> Buffer.add_char buf c
         | None -> Buffer.add_substring buf s offset len);
  Buffer.contents buf

(* Unicode tier: compare normalized code-point sequences so byte
   offsets map back into the view exactly. *)
let find_unicode_occurrences content search =
  let view =
    codepoints content
    |> List.map (fun (cp, offset, len) ->
           ( (match normalize_codepoint cp with
              | Some c -> String.make 1 c
              | None -> String.sub content offset len),
             offset,
             len ))
    |> Array.of_list
  in
  let needle =
    codepoints search
    |> List.map (fun (cp, offset, len) ->
           match normalize_codepoint cp with
           | Some c -> String.make 1 c
           | None -> String.sub search offset len)
    |> Array.of_list
  in
  let nv = Array.length view and nn = Array.length needle in
  if nn = 0 then []
  else
    let rec go i acc =
      if i + nn > nv then List.rev acc
      else
        let rec matches j =
          j >= nn || (fst3 view.(i + j) = needle.(j) && matches (j + 1))
        and fst3 (a, _, _) = a in
        if matches 0 then
          let _, start, _ = view.(i) in
          let _, last_offset, last_len = view.(i + nn - 1) in
          go (i + nn) ({ start; end_ = last_offset + last_len } :: acc)
        else go (i + 1) acc
    in
    go 0 []

(* Trailing-whitespace tier: whole lines compared after trimEnd and
   typographic normalization. *)
let find_line_occurrences content search =
  let trailing_newline =
    String.length search > 0 && search.[String.length search - 1] = '\n'
  in
  let expected =
    let lines = String.split_on_char '\n' search in
    if trailing_newline then
      match List.rev lines with _ :: rest -> List.rev rest | [] -> []
    else lines
  in
  if expected = [] then []
  else
    let lines =
      let rec go start acc =
        if start >= String.length content then List.rev acc
        else
          match String.index_from_opt content start '\n' with
          | Some i ->
              let text = String.sub content start (i - start) in
              let content_end =
                i
                - (if String.length text > 0
                      && text.[String.length text - 1] = '\r'
                   then 1
                   else 0)
              in
              go (i + 1) ((start, i + 1, text, content_end, true) :: acc)
          | None ->
              let text =
                String.sub content start (String.length content - start)
              in
              let content_end =
                String.length content
                - (if String.length text > 0
                      && text.[String.length text - 1] = '\r'
                   then 1
                   else 0)
              in
              List.rev ((start, String.length content, text, content_end, false) :: acc)
      in
      go 0 [] |> Array.of_list
    in
    let expected = Array.of_list expected in
    let ne = Array.length expected and nl = Array.length lines in
    let candidates = ref [] in
    for index = 0 to nl - ne do
      let ok = ref true in
      for j = 0 to ne - 1 do
        let _, _, text, _, _ = lines.(index + j) in
        if normalize_for_match (trim_end text)
           <> normalize_for_match (trim_end expected.(j))
        then ok := false
      done;
      if !ok then (
        let start, _, _, _, _ = lines.(index) in
        let _, last_end, _, last_content_end, last_newline =
          lines.(index + ne - 1)
        in
        if (not trailing_newline) || last_newline then
          candidates :=
            {
              start;
              end_ = (if trailing_newline then last_end else last_content_end);
            }
            :: !candidates)
    done;
    List.rev !candidates
    |> List.fold_left
         (fun acc candidate ->
           if
             List.exists
               (fun m -> m.end_ > candidate.start && m.start < candidate.end_)
               acc
           then acc
           else acc @ [ candidate ])
         []

let has_bare_lf text =
  let rec go i =
    match String.index_from_opt text i '\n' with
    | None -> false
    | Some index ->
        if index = 0 || text.[index - 1] <> '\r' then true else go (index + 1)
  in
  go 0

let line_ending text fallback =
  if not (String.contains text '\r') then
    if String.contains text '\n' then "\n" else fallback
  else
    let crlf_count = count_occurrences text "\r\n" in
    if crlf_count = 0 then
      if String.contains text '\n' then "\n" else fallback
    else
      let lf_count = count_occurrences text "\n" - crlf_count in
      if crlf_count = lf_count then fallback
      else if crlf_count > lf_count then "\r\n"
      else "\n"

let align_lines before after =
  let before = Array.of_list before and after = Array.of_list after in
  let nb = Array.length before and na = Array.length after in
  let width = na + 1 in
  let table = Array.make ((nb + 1) * width) 0 in
  for i = nb - 1 downto 0 do
    for j = na - 1 downto 0 do
      table.(i * width + j) <-
        if before.(i) = after.(j) then table.((i + 1) * width + j + 1) + 1
        else max table.((i + 1) * width + j) table.(i * width + j + 1)
    done
  done;
  let result = Array.make na None in
  let gap_before = ref [] and gap_after = ref [] in
  let flush () =
    List.iteri
      (fun k j ->
        result.(j) <-
          (match List.nth_opt (List.rev !gap_before) k with
           | Some i -> Some i
           | None -> None))
      (List.rev !gap_after);
    gap_before := [];
    gap_after := []
  in
  let i = ref 0 and j = ref 0 in
  while !i < nb && !j < na do
    if before.(!i) = after.(!j) then (
      flush ();
      result.(!j) <- Some !i;
      incr i;
      incr j)
    else if table.((!i + 1) * width + !j) >= table.(!i * width + !j + 1) then (
      gap_before := !i :: !gap_before;
      incr i)
    else (
      gap_after := !j :: !gap_after;
      incr j)
  done;
  while !i < nb do
    gap_before := !i :: !gap_before;
    incr i
  done;
  while !j < na do
    gap_after := !j :: !gap_after;
    incr j
  done;
  flush ();
  result

let with_region_endings region replacement fallback =
  if not (String.contains replacement '\n') then replacement
  else if not (String.contains region '\n') then
    if fallback = "\n" then replacement
    else replace_all replacement ~from:"\n" ~to_:fallback
  else if fallback = "\n" && count_occurrences region "\r\n" = 0 then
    replacement
  else if fallback = "\r\n" && not (has_bare_lf region) then
    replace_all replacement ~from:"\n" ~to_:"\r\n"
  else
    let before =
      replace_all region ~from:"\r\n" ~to_:"\n" |> String.split_on_char '\n'
    in
    let endings =
      let rec go i acc =
        match String.index_from_opt region i '\n' with
        | None -> List.rev acc
        | Some index ->
            let ending =
              if index > 0 && region.[index - 1] = '\r' then "\r\n" else "\n"
            in
            go (index + 1) (ending :: acc)
      in
      go 0 [] |> Array.of_list
    in
    let after = String.split_on_char '\n' replacement in
    let key line = normalize_for_match (trim_end line) in
    let source = align_lines (List.map key before) (List.map key after) in
    after
    |> List.mapi (fun index line ->
           if index = List.length after - 1 then line
           else
             let ending =
               match source.(index) with
               | Some i when i < Array.length endings -> endings.(i)
               | _ -> fallback
             in
             line ^ ending)
    |> String.concat ""

(* matchView: match against the LF view, map offsets back to source. *)
let match_view source old_string new_string =
  let has_cr = String.contains source '\r' in
  let view = if has_cr then replace_all source ~from:"\r\n" ~to_:"\n" else source in
  let search = replace_all old_string ~from:"\r\n" ~to_:"\n" in
  let replacement = replace_all new_string ~from:"\r\n" ~to_:"\n" in
  let exact = find_occurrences view search in
  let unicode =
    if exact <> [] then [] else find_unicode_occurrences view search
  in
  let trailing =
    if exact <> [] || unicode <> [] then []
    else find_line_occurrences view search
  in
  let found =
    if exact <> [] then exact else if unicode <> [] then unicode else trailing
  in
  if not has_cr then (found, fun _ -> replacement)
  else
    let removed =
      let rec go i index acc =
        match String.index_from_opt source i '\r' with
        | Some pos
          when pos + 1 < String.length source && source.[pos + 1] = '\n' ->
            go (pos + 2) (index + 1) ((pos - index) :: acc)
        | Some pos -> go (pos + 1) index acc
        | None -> List.rev acc
      in
      go 0 0 []
    in
    let count_before offset =
      List.fold_left (fun acc pos -> if pos < offset then acc + 1 else acc) 0 removed
    in
    let matches =
      found
      |> List.map (fun m ->
             {
               start = m.start + count_before m.start;
               end_ = m.end_ + count_before m.end_;
             })
    in
    let file_ending = line_ending source "\n" in
    ( matches,
      fun m ->
        let region = String.sub source m.start (m.end_ - m.start) in
        with_region_endings region replacement
          (line_ending region file_ending) )

let hint_lines = 12
let hint_line_length = 200

let miss_hint source old_string new_string =
  let view = replace_all source ~from:"\r\n" ~to_:"\n" in
  let replacement = replace_all new_string ~from:"\r\n" ~to_:"\n" in
  if
    List.length (codepoints (trim replacement)) >= 20
    && count_occurrences (normalize_for_match view)
         (normalize_for_match replacement)
       > 0
  then Some "newString is already in the file, so this edit may already be applied."
  else
    let key line =
      let normalized = normalize_for_match line in
      let buf = Buffer.create (String.length normalized) in
      let last_space = ref true in
      String.iter
        (fun c ->
          if c = ' ' || c = '\t' || c = '\r' then (
            if not !last_space then Buffer.add_char buf ' ';
            last_space := true)
          else (
            Buffer.add_char buf c;
            last_space := false))
        normalized;
      trim (Buffer.contents buf)
    in
    let distinct line =
      codepoints line
      |> List.exists (fun (cp, _, _) ->
             (cp >= Char.code 'a' && cp <= Char.code 'z')
             || (cp >= Char.code 'A' && cp <= Char.code 'Z')
             || (cp >= Char.code '0' && cp <= Char.code '9')
             || cp > 127)
    in
    let lines = String.split_on_char '\n' view |> Array.of_list in
    let search =
      replace_all old_string ~from:"\r\n" ~to_:"\n"
      |> String.split_on_char '\n' |> Array.of_list
    in
    let positions = Hashtbl.create 64 in
    Array.iteri
      (fun index line ->
        let value = key line in
        if distinct value then
          Hashtbl.replace positions value
            (index :: Option.value (Hashtbl.find_opt positions value) ~default:[]))
      lines;
    let votes = Hashtbl.create 16 in
    let wanted = ref 0 in
    Array.iteri
      (fun offset line ->
        let value = key line in
        if distinct value then (
          incr wanted;
          List.iter
            (fun index ->
              let start = index - offset in
              Hashtbl.replace votes start
                (Option.value (Hashtbl.find_opt votes start) ~default:0 + 1))
            (Option.value (Hashtbl.find_opt positions value) ~default:[])))
      search;
    let best_start, best_count =
      Hashtbl.fold
        (fun start count (best_start, best_count) ->
          if count > best_count then (start, count)
          else (best_start, best_count))
        votes (0, 0)
    in
    if best_count = 0 || best_count * 2 < !wanted then None
    else
      let matched =
        search |> Array.to_list
        |> List.mapi (fun offset line -> (offset, line))
        |> List.filter_map (fun (offset, line) ->
               let value = key line in
               let index = best_start + offset in
               if
                 value <> "" && index >= 0 && index < Array.length lines
                 && key lines.(index) = value
               then Some index
               else None)
      in
      match matched with
      | [] -> None
      | from :: _ ->
          let last = List.fold_left max from matched in
          let upto = min (last + 1) (from + hint_lines) in
          let shown =
            List.init (upto - from) (fun i ->
                let index = from + i in
                let line = lines.(index) in
                let shown_line =
                  let cps = codepoints line in
                  if List.length cps > hint_line_length then
                    let cut =
                      match List.nth_opt cps hint_line_length with
                      | Some (_, start, _) -> start
                      | None -> String.length line
                    in
                    String.sub line 0 cut ^ "…"
                  else line
                in
                Printf.sprintf "%d: %s" (index + 1) shown_line)
          in
          Some ("The closest lines in the file:\n" ^ String.concat "\n" shown)

(* ---------- edit tool ---------- *)

module Edit = struct
  let name = "edit"
  let id = "opencode.tool.edit"
  let permission_action = "edit"
  let codemode = false

  let codemode_description =
    "Edit a file by replacing `oldString` with `newString` (must differ). Preserve exact indentation without line-number prefixes. Use `\\n` for line breaks; existing LF/CRLF endings are preserved unless `oldString` and `newString` differ only in `\\r`. `oldString` must match once unless `replaceAll` is true; add context to disambiguate."

  let description =
    "Edit the contents of a file by finding and replacing exact text. When editing text from Read output, preserve the exact indentation (tabs or spaces) and omit the line-number prefix, such as `1: `. Never include the prefix in oldString or newString. Write line breaks as \\n; the file's existing CRLF or LF line endings are matched and preserved. To change line endings themselves, make oldString and newString differ only in \\r; that edit applies to the exact bytes. If there is no exact match, the edit retries while ignoring typographic quote, dash, and space variants, then trailing whitespace on each line. The edit fails if oldString is not found. By default, oldString must identify a UNIQUE location. Multiple matches FAIL unless replaceAll is true. Add more surrounding context to disambiguate, or set replaceAll to true to replace every occurrence. Use replaceAll when the change should apply to every occurrence, such as renaming a variable."

  type input = {
    path : string;
    old_string : string;
    new_string : string;
    replace_all : bool;
  }

  type result = {
    output : string;
    resource : string;
    replacements : int;
    diff : file_diff;
  }

  let permission_requests ~cwd (input : input) =
    permission_requests ~cwd input.path None

  (* [authorize] receives each permission request in order (external
     directory, then edit with the diff preview) and returns whether it
     is allowed, mirroring FileWrite.target/authorize. [allows_read]
     gates the miss hint, which discloses file contents. *)
  let execute_locked ~cwd ~authorize ?(allows_read = false)
      ?(format_file = fun _ -> false) (input : input) =
    if input.old_string = input.new_string then
      Error "No changes to apply: oldString and newString are identical."
    else if input.old_string = "" then
      Error "oldString must not be empty. Use write to create or overwrite a file."
    else
      let target = resolve_target ~cwd input.path in
      let external_ok =
        match external_request target with
        | None -> Ok ()
        | Some request -> if authorize request then Ok () else denied request
      in
      match external_ok with
      | Error message -> Error message
      | Ok () -> (
          let read_result =
            match Unix.stat target.absolute with
            | exception
                Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                Error ("File not found: " ^ input.path)
            | exception Unix.Unix_error _ ->
                Error ("Unable to edit " ^ input.path)
            | stat -> (
                match stat.Unix.st_kind with
                | Unix.S_DIR ->
                    Error ("Path is a directory, not a file: " ^ input.path)
                | Unix.S_REG -> (
                    match
                      try Ok (read_whole target.absolute)
                      with
                      | Unix.Unix_error
                          ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                          Error ("File not found: " ^ input.path)
                      | Unix.Unix_error _ | Sys_error _ ->
                          Error ("Unable to edit " ^ input.path)
                    with
                    | Error message -> Error message
                    | Ok bytes ->
                    if not (is_valid_utf8 bytes) then
                      Error
                        (Printf.sprintf
                           "Unable to edit %s: file is not valid UTF-8. It was left unchanged because rewriting it as text would replace every byte that is not UTF-8 with U+FFFD; change it with a tool that preserves its bytes, or convert it to UTF-8 first"
                           input.path)
                    else Ok (split_bom bytes))
                | _ -> Error ("Unable to edit " ^ input.path))
          in
          match read_result with
          | Error message -> Error message
          | Ok (_bom, source) -> (
              let endings_only =
                replace_all input.old_string ~from:"\r" ~to_:""
                = replace_all input.new_string ~from:"\r" ~to_:""
              in
              let matches, replace =
                if endings_only then
                  ( find_occurrences source input.old_string,
                    fun _ -> input.new_string )
                else match_view source input.old_string input.new_string
              in
              let replacements = List.length matches in
              let selected =
                if input.replace_all then matches
                else match matches with first :: _ -> [ first ] | [] -> []
              in
              let replaced =
                let buf = Buffer.create (String.length source) in
                let cursor = ref 0 in
                List.iter
                  (fun m ->
                    Buffer.add_substring buf source !cursor (m.start - !cursor);
                    Buffer.add_string buf (replace m);
                    cursor := m.end_)
                  selected;
                Buffer.add_substring buf source !cursor
                  (String.length source - !cursor);
                Buffer.contents buf
              in
              let preview =
                if replacements > 0 && (replacements = 1 || input.replace_all)
                then Some (file_diff target.resource source replaced)
                else None
              in
              let request = edit_request target preview in
              if not (authorize request) then denied request
              else if replacements = 0 then
                let hint =
                  if allows_read then
                    miss_hint source input.old_string input.new_string
                  else None
                in
                Error
                  (Printf.sprintf
                     "Could not find oldString in %s. It must match exactly, including whitespace and indentation.%s"
                     input.path
                     (match hint with
                      | Some hint -> "\n\n" ^ hint
                      | None -> ""))
              else if replacements > 1 && not input.replace_all then
                Error
                  (Printf.sprintf
                     "Found %d matches for oldString, but expected exactly one. Add more surrounding context to make oldString unique, or set replaceAll to true to replace every occurrence."
                     replacements)
              else if replaced = source then
                Error
                  (if endings_only then
                     Printf.sprintf
                       "No changes to apply: %s already has those line endings."
                       input.path
                   else
                     Printf.sprintf
                       "No changes to apply: the edit leaves %s unchanged. Line endings follow the file; to change them, write \\r explicitly in oldString or newString."
                       input.path)
              else
                match
                  (try
                     let _existed, formatted =
                       commit_formatted target replaced format_file
                     in
                     (* edit.ts rereads disk bytes when no formatter
                        succeeded: a formatter may have modified the
                        file and still returned false. *)
                     let final =
                       match formatted with
                       | Some text -> text
                       | None -> snd (split_bom (read_whole target.absolute))
                     in
                     Ok final
                   with Unix.Unix_error _ | Sys_error _ ->
                     Error ("Unable to edit " ^ input.path))
                with
                | Error message -> Error message
                | Ok final ->
                    let diff =
                      match preview with
                      | Some diff when final = replaced -> diff
                      | _ -> file_diff target.resource source final
                    in
                    Ok
                      {
                        output =
                          Printf.sprintf "Edited %s (%d replacement%s)"
                            target.resource replacements
                            (if replacements = 1 then "" else "s");
                        resource = target.resource;
                        replacements;
                        diff;
                      }))
  (* file-mutation.ts: the whole read-modify-write holds the
     process-global per-file lock. *)
  let execute ~cwd ~authorize ?allows_read ?format_file (input : input) =
    let target = resolve_target ~cwd input.path in
    File_mutation.with_path target.absolute (fun () ->
        execute_locked ~cwd ~authorize ?allows_read ?format_file input)
end

(* ---------- write tool ---------- *)

module Write = struct
  let name = "write"
  let id = "opencode.tool.write"
  let permission_action = "edit"
  let codemode = false

  let codemode_description =
    "Create a new file or overwrite an existing file on the local filesystem, creating missing parent directories automatically. Prefer `edit` for partial changes to existing files."

  let description =
    "Writes a file to the local filesystem, overwriting if one exists.\n\nMissing parent directories are created automatically.\n\nUse this tool to create new files or overwrite existing files. For partial changes, use the edit tool instead."

  type input = { path : string; content : string }

  type result = {
    output : string;
    resource : string;
    existed : bool;
    diff : file_diff;
  }

  let permission_requests ~cwd (input : input) =
    permission_requests ~cwd input.path None

  let execute_locked ~cwd ~authorize ?(format_file = fun _ -> false)
      (input : input) =
    let target = resolve_target ~cwd input.path in
    let external_ok =
      match external_request target with
      | None -> Ok ()
      | Some request -> if authorize request then Ok () else denied request
    in
    match external_ok with
    | Error message -> Error message
    | Ok () -> (
        let current =
          match Unix.stat target.absolute with
          | exception
              Unix.Unix_error ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
              (* readOptionalText: NotFound is no current file; the
                 commit then fails on the missing parent. *)
              Ok None
          | exception Unix.Unix_error _ ->
              Error ("Unable to write " ^ input.path)
          | stat -> (
              match stat.Unix.st_kind with
              | Unix.S_REG -> (
                  match
                    try Ok (Some (read_whole target.absolute))
                    with
                    | Unix.Unix_error
                        ((Unix.ENOENT | Unix.ENOTDIR), _, _) ->
                        Ok None
                    | Unix.Unix_error _ | Sys_error _ ->
                        Error ("Unable to write " ^ input.path)
                  with
                  | Error message -> Error message
                  | Ok None -> Ok None
                  | Ok (Some bytes) ->
                      (* Bom.decodeBytes: lossy UTF-8 for the diff
                         preview, BOM split off. *)
                      let _, text =
                        split_bom (Tool_read.utf8_lossy bytes)
                      in
                      Ok (Some text))
              | _ -> Error ("Unable to write " ^ input.path))
        in
        match current with
        | Error message -> Error message
        | Ok current -> (
            let _, next_text = split_bom input.content in
            let diff =
              file_diff
                ~status:(match current with Some _ -> Modified | None -> Added)
                target.resource
                (Option.value current ~default:"")
                next_text
            in
            let request = edit_request target (Some diff) in
            if not (authorize request) then denied request
            else
              match
                (try Ok (commit_formatted target input.content format_file)
                 with Unix.Unix_error _ | Sys_error _ ->
                   Error ("Unable to write " ^ input.path))
              with
              | Error message -> Error message
              | Ok (existed, formatted) ->
                  let diff =
                    match formatted with
                    | Some text when text <> next_text ->
                        file_diff
                          ~status:
                            (match current with
                             | Some _ -> Modified
                             | None -> Added)
                          target.resource
                          (Option.value current ~default:"")
                          text
                    | _ -> diff
                  in
                  Ok
                    {
                      output =
                        Printf.sprintf "%s file successfully: %s"
                          (if existed then "Wrote" else "Created")
                          target.resource;
                      resource = target.resource;
                      existed;
                      diff;
                    }))
  let execute ~cwd ~authorize ?format_file (input : input) =
    let target = resolve_target ~cwd input.path in
    File_mutation.with_path target.absolute (fun () ->
        execute_locked ~cwd ~authorize ?format_file input)
end

(* ---------- patch tool identity ---------- *)

module Patch = struct
  let name = "patch"
  let id = "opencode.tool.patch"
  let permission_action = "edit"
  let codemode = false

  let codemode_description =
    "Apply multi-file edits inside `*** Begin Patch` ... `*** End Patch`. Start each operation with `*** Add File: <path>` (every content line prefixed with `+`), `*** Delete File: <path>`, or `*** Update File: <path>` (optional `*** Move to: <path>`, then `@@ [context]` hunks with space/`-`/`+` line prefixes)."

  type input = { patch_text : string }

  (* Structured output is intentionally empty in the original; model
     content lists A/D/M per file; application lives in
     tool_patch.ml. *)
  type output = unit
end
