(* fuzzysort 3.1.0 (the version opencode pins) go/single scoring,
   transcribed 1:1 from the algorithm as ported in
   packages/cli-rs/crates/ui/src/fuzzy.rs, which mirrors fuzzysort's
   prepare/algorithm/algorithmSpaces/normalize/denormalize and its
   fastpriorityqueue heap tie order. Strings are compared as UTF-16
   code units, accents folded (Fuzzy_accents), then lowercased.
   Scores handed to [score_fn] are fuzzysort's normalized scores:
   1 is a perfect match, 0 is no match; [threshold] and [limit]
   behave as fuzzysort's options of the same name. *)

let neg = Float.neg_infinity

(* --- UTF-8 decode / encode, JS whitespace, lowercase --- *)

let decode s i =
  let c = Char.code s.[i] in
  if c < 0x80 then (c, 1)
  else if c < 0xE0 && i + 1 < String.length s then
    (((c land 0x1F) lsl 6) lor (Char.code s.[i + 1] land 0x3F), 2)
  else if c < 0xF0 && i + 2 < String.length s then
    ( ((c land 0x0F) lsl 12)
      lor ((Char.code s.[i + 1] land 0x3F) lsl 6)
      lor (Char.code s.[i + 2] land 0x3F),
      3 )
  else if i + 3 < String.length s then
    ( ((c land 0x07) lsl 18)
      lor ((Char.code s.[i + 1] land 0x3F) lsl 12)
      lor ((Char.code s.[i + 2] land 0x3F) lsl 6)
      lor (Char.code s.[i + 3] land 0x3F),
      4 )
  else (c, 1)

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      go (i + step) (cp :: acc)
  in
  go 0 []

let encode_cp buf cp =
  if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
  else if cp < 0x800 then begin
    Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end
  else if cp < 0x10000 then begin
    Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end
  else begin
    Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
    Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F)))
  end

(* JavaScript white space, as \s and String.prototype.trim see it. *)
let is_js_whitespace cp =
  (cp >= 0x09 && cp <= 0x0D)
  || cp = 0x20 || cp = 0xA0 || cp = 0x1680
  || (cp >= 0x2000 && cp <= 0x200A)
  || cp = 0x2028 || cp = 0x2029 || cp = 0x202F || cp = 0x205F
  || cp = 0x3000 || cp = 0xFEFF

(* String.prototype.toLowerCase for the ranges dialog/autocomplete
   text realistically carries: ASCII, Latin-1 and Latin Extended-A
   pairs, Greek, Cyrillic, fullwidth, and the dotted capital I
   special case. Full Unicode case mapping is not reproduced. *)
let lowercase_cp cp =
  if cp >= 0x41 && cp <= 0x5A then [ cp + 32 ]
  else if cp = 0x130 then [ 0x69; 0x307 ]
  else if cp >= 0xC0 && cp <= 0xDE && cp <> 0xD7 then [ cp + 32 ]
  else if cp >= 0x100 && cp <= 0x12F && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x132 && cp <= 0x137 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp >= 0x139 && cp <= 0x148 && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x14A && cp <= 0x177 && cp mod 2 = 0 then [ cp + 1 ]
  else if cp = 0x178 then [ 0xFF ]
  else if cp >= 0x179 && cp <= 0x17E && cp mod 2 = 1 then [ cp + 1 ]
  else if cp >= 0x391 && cp <= 0x3A1 then [ cp + 32 ]
  else if cp >= 0x3A3 && cp <= 0x3AB then [ cp + 32 ]
  else if cp >= 0x400 && cp <= 0x40F then [ cp + 80 ]
  else if cp >= 0x410 && cp <= 0x42F then [ cp + 32 ]
  else if cp >= 0xFF21 && cp <= 0xFF3A then [ cp + 32 ]
  else if cp = 0x212A then [ 0x6B ]
  else if cp = 0x212B then [ 0xE5 ]
  else [ cp ]

let remove_accents s =
  if String.for_all (fun c -> Char.code c < 0x80) s then s
  else begin
    let buf = Buffer.create (String.length s) in
    List.iter
      (fun cp ->
        let rec find lo hi =
          if lo > hi then None
          else
            let mid = (lo + hi) / 2 in
            let key, value = Fuzzy_accents.fold.(mid) in
            if cp = key then Some value
            else if cp < key then find lo (mid - 1)
            else find (mid + 1) hi
        in
        match find 0 (Array.length Fuzzy_accents.fold - 1) with
        | Some folded -> Buffer.add_string buf folded
        | None -> encode_cp buf cp)
      (codepoints s);
    Buffer.contents buf
  end

let utf16_units cps =
  let units = ref [] in
  List.iter
    (fun cp ->
      if cp < 0x10000 then units := cp :: !units
      else begin
        let v = cp - 0x10000 in
        units := (0xDC00 lor (v land 0x3FF)) :: (0xD800 lor (v lsr 10)) :: !units
      end)
    cps;
  Array.of_list (List.rev !units)

let lower_units text =
  remove_accents text |> codepoints
  |> List.concat_map lowercase_cp
  |> utf16_units

let lower_info text =
  let lower = lower_units text in
  let bitflags = ref 0 in
  let space = ref false in
  Array.iter
    (fun code ->
      if code = 32 then space := true
      else begin
        let bit =
          if code >= 97 && code <= 122 then code - 97
          else if code >= 48 && code <= 57 then 26
          else if code <= 127 then 30
          else 31
        in
        bitflags := !bitflags lor (1 lsl bit)
      end)
    lower;
  (lower, !bitflags, !space)

type search = {
  lower : int array;
  bitflags : int;
  contains_space : bool;
  spaces : search list;
}

type prepared = { lower : int array; bitflags : int; next : int array }

let trim_js s =
  let cps = codepoints s in
  let rec drop = function
    | cp :: rest when is_js_whitespace cp -> drop rest
    | rest -> rest
  in
  let kept = drop cps |> List.rev |> drop |> List.rev in
  let buf = Buffer.create (String.length s) in
  List.iter (encode_cp buf) kept;
  Buffer.contents buf

let split_js_whitespace s =
  let buf = Buffer.create 16 in
  let words = ref [] in
  let flush () =
    if Buffer.length buf > 0 then begin
      words := Buffer.contents buf :: !words;
      Buffer.clear buf
    end
  in
  List.iter
    (fun cp -> if is_js_whitespace cp then flush () else encode_cp buf cp)
    (codepoints s);
  flush ();
  List.rev !words

let prepare_search text : search =
  let text = trim_js text in
  let lower, bitflags, contains_space = lower_info text in
  let spaces =
    if not contains_space then []
    else begin
      let seen = ref [] in
      split_js_whitespace text
      |> List.filter_map (fun word ->
             if word = "" || List.mem word !seen then None
             else begin
               seen := word :: !seen;
               Some
                 {
                   lower = lower_units word;
                   bitflags = 0;
                   contains_space = false;
                   spaces = [];
                 }
             end)
    end
  in
  { lower; bitflags; contains_space; spaces }

let next_beginnings target =
  let codes = remove_accents target |> codepoints |> utf16_units in
  let beginnings = ref [] in
  let was_upper = ref false in
  let was_alnum = ref false in
  Array.iteri
    (fun i code ->
      let upper = code >= 65 && code <= 90 in
      let alnum =
        upper || (code >= 97 && code <= 122) || (code >= 48 && code <= 57)
      in
      if (upper && not !was_upper) || (not !was_alnum) || not alnum then
        beginnings := i :: !beginnings;
      was_upper := upper;
      was_alnum := alnum)
    codes;
  let beginnings = Array.of_list (List.rev !beginnings) in
  let len = Array.length codes in
  let next = Array.make len 0 in
  let last_i = ref 0 in
  let last () =
    if !last_i < Array.length beginnings then Some beginnings.(!last_i)
    else None
  in
  (* fuzzysort: last starts at beginnings[0], last_i at 0, and the
     first slot already advances past it. *)
  let current = ref (last ()) in
  for i = 0 to len - 1 do
    match !current with
    | Some l when l > i -> next.(i) <- l
    | _ ->
        incr last_i;
        current := last ();
        next.(i) <- Option.value !current ~default:len
  done;
  next

let prepare target =
  let lower, bitflags, _ = lower_info target in
  { lower; bitflags; next = next_beginnings target }

let find_sub haystack needle from =
  let h = Array.length haystack and n = Array.length needle in
  if n = 0 then Some (min from h)
  else begin
    let rec go i =
      if i > h - n then None
      else begin
        let rec eq j = j = n || (haystack.(i + j) = needle.(j) && eq (j + 1)) in
        if eq 0 then Some i else go (i + 1)
      end
    in
    go from
  end

(* algorithm: score of one search against one target, plus the match
   indexes it scored. *)
let single search codes next =
  let search_len = Array.length search in
  let target_len = Array.length codes in
  if search_len = 0 || target_len = 0 then None
  else begin
    let simple = Array.make search_len 0 in
    let rec scan search_i target_i =
      if target_i >= target_len then false
      else if search.(search_i) = codes.(target_i) then begin
        simple.(search_i) <- target_i;
        if search_i + 1 = search_len then true
        else scan (search_i + 1) (target_i + 1)
      end
      else scan search_i (target_i + 1)
    in
    if not (scan 0 0) then None
    else begin
      let strict = Array.make search_len 0 in
      let success = ref false in
      let search_i = ref 0 in
      let target_i = ref (if simple.(0) = 0 then 0 else next.(simple.(0) - 1)) in
      let backtracks = ref 0 in
      if !target_i <> target_len then begin
        let stop = ref false in
        while not !stop do
          if !target_i >= target_len then begin
            if !search_i = 0 then stop := true
            else begin
              incr backtracks;
              if !backtracks > 200 then stop := true
              else begin
                decr search_i;
                target_i := next.(strict.(!search_i))
              end
            end
          end
          else if search.(!search_i) = codes.(!target_i) then begin
            strict.(!search_i) <- !target_i;
            incr search_i;
            if !search_i = search_len then begin
              success := true;
              stop := true
            end
            else incr target_i
          end
          else target_i := next.(!target_i)
        done
      end;
      let substring =
        ref (if search_len <= 1 then None else find_sub codes search simple.(0))
      in
      let substring_beginning =
        ref
          (match !substring with
           | Some i -> i = 0 || next.(i - 1) = i
           | None -> false)
      in
      (match !substring with
       | Some found when not !substring_beginning ->
           let i = ref 0 in
           let searching = ref true in
           while !searching && !i < Array.length next do
             if
               !i > found
               && (let rec eq s =
                     s = search_len
                     || (!i + s < target_len
                         && codes.(!i + s) = search.(s)
                         && eq (s + 1))
                   in
                   eq 0)
             then begin
               substring := Some !i;
               substring_beginning := true;
               searching := false
             end
             else i := next.(!i)
           done
       | _ -> ());
      let is_substring = Option.is_some !substring in
      let score_of matches =
        let score = ref 0.0 in
        let groups = ref 0.0 in
        for i = 1 to search_len - 1 do
          if matches.(i) - matches.(i - 1) <> 1 then begin
            score := !score -. float_of_int matches.(i);
            groups := !groups +. 1.0
          end
        done;
        let unmatched =
          float_of_int (matches.(search_len - 1) - matches.(0) - (search_len - 1))
        in
        score := !score -. ((12.0 +. unmatched) *. !groups);
        if matches.(0) <> 0 then
          score := !score -. (float_of_int (matches.(0) * matches.(0)) *. 0.2);
        if not !success then score := !score *. 1000.0
        else begin
          let unique = ref 1 in
          let i = ref next.(0) in
          while !i < target_len do
            incr unique;
            i := next.(!i)
          done;
          if !unique > 24 then
            score := !score *. (float_of_int (!unique - 24) *. 10.0)
        end;
        let longer = float_of_int (target_len - search_len) /. 2.0 in
        score := !score -. longer;
        let bonus = 1.0 +. float_of_int (search_len * search_len) in
        if is_substring then score := !score /. bonus;
        if !substring_beginning then score := !score /. bonus;
        !score -. longer
      in
      let best =
        match (!success, !substring) with
        | false, Some start -> Array.init search_len (fun i -> start + i)
        | false, None -> simple
        | true, Some start when !substring_beginning ->
            Array.init search_len (fun i -> start + i)
        | true, _ -> strict
      in
      Some (score_of best, best)
    end
  end

(* algorithmSpaces; only the score is kept. *)
let spaces (search : search) (target : prepared) partial_match partial =
  let count = List.length search.spaces in
  let moved = ref None in
  let score = ref 0.0 in
  let first_seen = ref 0 in
  let any = ref false in
  let failed = ref false in
  List.iteri
    (fun i (word : search) ->
      if not !failed then begin
        partial.(i) <- neg;
        let next =
          match !moved with Some m -> m | None -> target.next
        in
        match single word.lower target.lower next with
        | None -> if not partial_match then failed := true
        | Some (result, indexes) ->
            any := true;
            if
              i <> count - 1
              && (let rec consecutive j =
                    j >= Array.length indexes
                    || (indexes.(j) - indexes.(j - 1) = 1 && consecutive (j + 1))
                  in
                  consecutive 1)
            then begin
              let beginning = indexes.(Array.length indexes - 1) + 1 in
              let m =
                match !moved with
                | Some m -> m
                | None ->
                    let m = Array.copy target.next in
                    moved := Some m;
                    m
              in
              let replace = m.(beginning - 1) in
              let at = ref (beginning - 1) in
              while !at >= 0 && m.(!at) = replace do
                m.(!at) <- beginning;
                decr at
              done
            end;
            score := !score +. (result /. float_of_int count);
            partial.(i) <- result /. float_of_int count;
            if indexes.(0) < !first_seen then
              score :=
                !score -. (float_of_int (!first_seen - indexes.(0)) *. 2.0);
            first_seen := indexes.(0)
      end)
    search.spaces;
  if !failed then None
  else if partial_match && not !any then None
  else
    match single search.lower target.lower target.next with
    | Some (whole, _) when whole > !score ->
        if partial_match then
          Array.iteri
            (fun i _ -> partial.(i) <- whole /. float_of_int count)
            partial;
        Some whole
    | _ -> Some !score

let algorithm (search : search) target allow_spaces partial_match partial =
  if (not allow_spaces) && search.contains_space then
    spaces search target partial_match partial
  else
    match single search.lower target.lower target.next with
    | Some (score, _) -> Some score
    | None -> None

let normalize score =
  if score = neg then 0.0
  else if score > 1.0 then score
  else Float.exp ((((-.score +. 1.0) ** 0.04307) -. 1.0) *. -2.0)

let denormalize score =
  if score = 0.0 then neg
  else if score > 1.0 then score
  else 1.0 -. (((log score /. -2.0) +. 1.0) ** (1.0 /. 0.04307))

(* fastpriorityqueue as fuzzysort hacks it: a min-heap on the score,
   polled in this exact order, ties included. *)
type heap = { mutable items : (float * int) array; mutable len : int }

let heap_create () = { items = Array.make 16 (0.0, 0); len = 0 }

let heap_sift heap =
  let o = heap.len in
  let a = ref 0 in
  let v = heap.items.(0) in
  let c = ref 1 in
  while !c < o do
    let s = !c + 1 in
    a := !c;
    if s < o && fst heap.items.(s) < fst heap.items.(!c) then a := s;
    heap.items.((!a - 1) lsr 1) <- heap.items.(!a);
    c := 1 + (!a lsl 1)
  done;
  let rec up () =
    if !a > 0 then begin
      let f = (!a - 1) lsr 1 in
      if fst v < fst heap.items.(f) then begin
        heap.items.(!a) <- heap.items.(f);
        a := f;
        up ()
      end
    end
  in
  up ();
  heap.items.(!a) <- v

let heap_add heap item =
  if Array.length heap.items <= heap.len then begin
    let grown = Array.make (max 16 (2 * Array.length heap.items)) (0.0, 0) in
    Array.blit heap.items 0 grown 0 heap.len;
    heap.items <- grown
  end;
  let a = ref heap.len in
  heap.len <- heap.len + 1;
  let rec up () =
    if !a > 0 then begin
      let parent = (!a - 1) lsr 1 in
      if fst item < fst heap.items.(parent) then begin
        heap.items.(!a) <- heap.items.(parent);
        a := parent;
        up ()
      end
    end
  in
  up ();
  heap.items.(!a) <- item

let heap_poll heap =
  if heap.len = 0 then None
  else begin
    let top = heap.items.(0) in
    heap.len <- heap.len - 1;
    heap.items.(0) <- heap.items.(heap.len);
    heap_sift heap;
    Some top
  end

(* fuzzysort.go: [keys] gives each target's searchable strings
   (empty/missing keys match nothing), [score_fn] receives the
   per-key normalized scores, fuzzysort's own normalized score for
   the target (best key, with a bonus for matching several), and
   the target index. Returns matching indexes, best first. *)
let go ?(threshold = 0.0) ?(limit = max_int) ~keys ~score_fn search targets =
  if search = "" then []
  else begin
    let search = prepare_search search in
    let threshold = denormalize threshold in
    let heap = heap_create () in
    let partial = Array.make (List.length search.spaces) neg in
    let best = Array.make (List.length search.spaces) neg in
    List.iteri
      (fun index target ->
        let prepared =
          keys target
          |> List.map (function
               | Some key when key <> "" -> Some (prepare key)
               | _ -> None)
        in
        let bitflags =
          List.fold_left
            (fun flags -> function
              | Some (p : prepared) -> flags lor p.bitflags
              | None -> flags)
            0 prepared
        in
        if search.bitflags land bitflags = search.bitflags then begin
          Array.fill best 0 (Array.length best) neg;
          let results = Array.make (List.length prepared) neg in
          List.iteri
            (fun key target ->
              match target with
              | None -> ()
              | Some target -> (
                  match
                    algorithm search target false search.contains_space partial
                  with
                  | None -> ()
                  | Some result ->
                      results.(key) <- result;
                      if search.contains_space then
                        for i = 0 to Array.length best - 1 do
                          if partial.(i) > -1000.0 && best.(i) > neg then begin
                            let tmp = (best.(i) +. partial.(i)) /. 4.0 in
                            if tmp > best.(i) then best.(i) <- tmp
                          end;
                          if partial.(i) > best.(i) then best.(i) <- partial.(i)
                        done))
            prepared;
          let matched =
            if search.contains_space then
              not (Array.exists (fun s -> s = neg) best)
            else not (Array.for_all (fun s -> s = neg) results)
          in
          if matched then begin
            let combined =
              if search.contains_space then
                Array.fold_left ( +. ) 0.0 best
              else
                Array.fold_left
                  (fun combined result ->
                    let bonus =
                      if result > -1000.0 && combined > neg then
                        max ((combined +. result) /. 4.0) combined
                      else combined
                    in
                    max bonus result)
                  neg results
            in
            let normalized = Array.map normalize results in
            let total =
              score_fn (Array.to_list normalized) (normalize combined) index
            in
            if total <> 0.0 && not (Float.is_nan total) then begin
              let total = denormalize total in
              if total >= threshold then begin
                if heap.len < limit then heap_add heap (total, index)
                else if limit > 0 && total > fst heap.items.(0) then begin
                  heap.items.(0) <- (total, index);
                  heap_sift heap
                end
              end
            end
          end
        end)
      targets;
    let out = Array.make heap.len 0 in
    for slot = Array.length out - 1 downto 0 do
      match heap_poll heap with
      | Some (_, index) -> out.(slot) <- index
      | None -> ()
    done;
    Array.to_list out
  end

(* fuzzysort.single: normalized score of one search in one target. *)
let single_score search target =
  if search = "" || target = "" then None
  else begin
    let search = prepare_search search in
    let partial = Array.make (List.length search.spaces) neg in
    match algorithm search (prepare target) false false partial with
    | Some score -> Some (normalize score)
    | None -> None
  end

(* a.localeCompare(b) for the root locale, as Bun's ICU orders
   ASCII: punctuation and symbols first in ICU's order, then
   digits, then letters without regard to case; ties go to
   lowercase first, then to code points. Other characters sort
   after letters by code point. Transcribed from
   packages/cli-rs/crates/api-types/src/js.rs locale_compare. *)
let locale_symbols = " _-,;:!?.'\"()[]{}@*/\\&#%`^+<=>|~$"

let locale_primary cp =
  let rec find i =
    if i >= String.length locale_symbols then None
    else if Char.code locale_symbols.[i] = cp then Some i
    else find (i + 1)
  in
  match find 0 with
  | Some index -> (0, index)
  | None ->
      if cp >= 0x30 && cp <= 0x39 then (1, cp)
      else if cp >= 0x41 && cp <= 0x5A then (2, cp + 32)
      else if cp >= 0x61 && cp <= 0x7A then (2, cp)
      else (3, cp)

let is_uppercase_cp cp =
  (cp >= 0x41 && cp <= 0x5A)
  || (cp >= 0xC0 && cp <= 0xDE && cp <> 0xD7)
  || (cp >= 0x391 && cp <= 0x3AB && cp <> 0x3A2)
  || (cp >= 0x410 && cp <= 0x42F)

let rec compare_lists compare a b =
  match (a, b) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: xs, y :: ys ->
      let c = compare x y in
      if c <> 0 then c else compare_lists compare xs ys

let locale_compare a b =
  let a_cps = codepoints a and b_cps = codepoints b in
  let primary =
    compare_lists
      (fun (a1, a2) (b1, b2) ->
        let c = compare a1 b1 in
        if c <> 0 then c else compare a2 b2)
      (List.map locale_primary a_cps)
      (List.map locale_primary b_cps)
  in
  if primary <> 0 then primary
  else begin
    let case =
      compare_lists compare
        (List.map is_uppercase_cp a_cps)
        (List.map is_uppercase_cp b_cps)
    in
    if case <> 0 then case else String.compare a b
  end

(* localeCompare with sensitivity "base": only base letters count,
   case and accents ignored. *)
let locale_compare_base a b =
  let fold s =
    remove_accents s |> codepoints |> List.concat_map lowercase_cp
    |> List.map locale_primary
  in
  compare_lists
    (fun (a1, a2) (b1, b2) ->
      let c = compare a1 b1 in
      if c <> 0 then c else compare a2 b2)
    (fold a) (fold b)
