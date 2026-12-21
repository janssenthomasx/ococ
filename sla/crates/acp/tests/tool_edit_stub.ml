(* Stub face of lib/tool_edit.ml for the acp oracle: verbatim extractions
   of the surface acp/tool_patch use. *)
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
let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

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

