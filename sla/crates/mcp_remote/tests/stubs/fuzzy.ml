(* Fuzzy stub for the mcp_remote oracle: locale_compare surface verbatim from lib/fuzzy.ml (auth_models only sorts with it); decode verbatim from lib/tui_util.ml. *)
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
