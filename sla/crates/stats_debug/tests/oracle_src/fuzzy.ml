(* Verbatim extract: Tui_util.decode (lib/tui_util.ml) as
   Fuzzy.codepoints decoder, Fuzzy.codepoints and the
   locale_compare section of lib/fuzzy.ml (without
   locale_compare_base, which needs Fuzzy_accents). *)
let decode s i =
  let n = String.length s in
  let byte j = Char.code s.[j] in
  let cont j = j < n && byte j >= 0x80 && byte j < 0xC0 in
  let c = byte i in
  if c < 0x80 then (c, 1)
  else if c >= 0xC2 && c < 0xE0 && cont (i + 1) then
    (((c land 0x1F) lsl 6) lor (byte (i + 1) land 0x3F), 2)
  else if
    c >= 0xE0 && c < 0xF0 && i + 2 < n && cont (i + 1) && cont (i + 2)
    && (match c with
       | 0xE0 -> byte (i + 1) >= 0xA0
       | 0xED -> byte (i + 1) < 0xA0
       | _ -> true)
  then
    ( ((c land 0x0F) lsl 12)
      lor ((byte (i + 1) land 0x3F) lsl 6)
      lor (byte (i + 2) land 0x3F),
      3 )
  else if
    c >= 0xF0 && c <= 0xF4 && i + 3 < n && cont (i + 1) && cont (i + 2)
    && cont (i + 3)
    && (match c with
       | 0xF0 -> byte (i + 1) >= 0x90
       | 0xF4 -> byte (i + 1) < 0x90
       | _ -> true)
  then
    ( ((c land 0x07) lsl 18)
      lor ((byte (i + 1) land 0x3F) lsl 12)
      lor ((byte (i + 2) land 0x3F) lsl 6)
      lor (byte (i + 3) land 0x3F),
      4 )
  else (0xFFFD, 1)

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      go (i + step) (cp :: acc)
  in
  go 0 []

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

