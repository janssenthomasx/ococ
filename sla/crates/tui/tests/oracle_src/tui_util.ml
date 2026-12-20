(* Verbatim copy of lib/tui_util.ml. *)
(* Pure TUI/CLI decision helpers mirroring opencode:
   packages/tui/src/util/{path-format,locale,filetype,marquee,
   connected-provider,model,session,diff,permission,error-details,
   collapse-tool-output,presentation}.ts,
   packages/tui/src/prompt/{parse,traits}.ts and
   packages/tui/src/routes/session/permission.ts.
   Ported unit tests live in test/test_ut_tui.ml. *)

(* Debug timing (OPENCODE_DEBUG_TIMING=<file>): append one line per
   measured section; off unless the env names a file. *)
let timing_log label started =
  match Sys.getenv_opt "OPENCODE_DEBUG_TIMING" with
  | None -> ()
  | Some path ->
      (try
         let oc =
           open_out_gen [ Open_append; Open_creat; Open_text ] 0o644 path
         in
         Printf.fprintf oc "%s %.1fms\n" label
           ((Unix.gettimeofday () -. started) *. 1000.);
         close_out oc
       with _ -> ())

(* Terminal sizes are not fixed: every real size renders as-is
   (20x5 up to 500x200 and beyond). Only absurd reports are
   clamped -- some web terminals (Google Colab) report rows in
   the tens of thousands or 0, and a frame built at that height
   is a list with that many lines, whose non-tail-recursive
   List.map in the render chain overflowed the stack on open.
   2000x1000 is far past any physical display. *)
let clamp_terminal_size width height =
  (max 1 (min 2000 width), max 1 (min 1000 height))

(* Tail-recursive List.map for frame-sized lists. *)
let map_tail f xs =
  let rec go acc = function
    | [] -> List.rev acc
    | x :: rest -> go (f x :: acc) rest
  in
  go [] xs

let take_tail n xs =
  let rec go acc n = function
    | [] -> List.rev acc
    | _ when n <= 0 -> List.rev acc
    | x :: rest -> go (x :: acc) (n - 1) rest
  in
  go [] n xs

let starts_with prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let contains_sub haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else go (i + 1)
  in
  n = 0 || go 0

let replace_all ~pattern ~with_ s =
  if pattern = "" then s
  else
    let buf = Buffer.create (String.length s) in
    let rec go i =
      if i >= String.length s then ()
      else if
        i + String.length pattern <= String.length s
        && String.sub s i (String.length pattern) = pattern
      then begin
        Buffer.add_string buf with_;
        go (i + String.length pattern)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf

(* --- UTF-8 codepoints, graphemes, terminal width --- *)

(* Strict UTF-8 decode at [i]: (codepoint, byte length) for a
   well-formed sequence (no overlongs, no surrogates, nothing
   above U+10FFFF), or (U+FFFD, 1) for an invalid or truncated
   byte. Render lines can carry half a character when a byte
   budget cut streamed text mid-codepoint; the lax decoder this
   replaced passed the lone lead byte through graphemes and
   width truncation into Notty.I.string, which raises
   "malformed UTF-8" and kills the TUI. JS strings cannot hold
   half a character, so replacement is the original's shape. *)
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

let replacement = "\239\191\189" (* U+FFFD *)

(* Is the tail starting at [i] a truncated prefix of a well-formed
   sequence (lead byte plus only valid continuations, cut off by
   end of string)? Streaming renders drop it instead of flashing
   U+FFFD for a character whose remaining bytes arrive next frame. *)
let truncated_tail s i =
  let n = String.length s in
  let c = Char.code s.[i] in
  let need =
    if c >= 0xC2 && c < 0xE0 then 2
    else if c >= 0xE0 && c < 0xF0 then 3
    else if c >= 0xF0 && c <= 0xF4 then 4
    else 0
  in
  need > 0 && i + need > n
  &&
  let rec valid_prefix j =
    if j >= n then true
    else
      let b = Char.code s.[j] in
      b >= 0x80 && b < 0xC0
      && (j > i + 1
          ||
          match c with
          | 0xE0 -> b >= 0xA0
          | 0xED -> b < 0xA0
          | 0xF0 -> b >= 0x90
          | 0xF4 -> b < 0x90
          | _ -> true)
      && valid_prefix (j + 1)
  in
  valid_prefix (i + 1)

(* Well-formed copy of [s]: invalid bytes become U+FFFD (one per
   byte, TextDecoder shape), a truncated tail sequence is dropped. *)
let utf8_sanitize s =
  let n = String.length s in
  let buf = Buffer.create n in
  let rec go i =
    if i < n then begin
      let cp, step = decode s i in
      if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then begin
        if truncated_tail s i then
          (* drop the whole partial character, continuations too *)
          go n
        else begin
          Buffer.add_string buf replacement;
          go (i + 1)
        end
      end
      else begin
        Buffer.add_substring buf s i step;
        go (i + step)
      end
    end
  in
  go 0;
  Buffer.contents buf

(* First [count] code points (JS slice semantics for BMP text);
   never cuts a multi-byte character. Invalid bytes count as one
   U+FFFD each and are replaced in the output. *)
let utf8_prefix s count =
  if count <= 0 then ""
  else
    let n = String.length s in
    let buf = Buffer.create (min n (count * 2)) in
    let rec go i kept =
      if i < n && kept < count then begin
        let cp, step = decode s i in
        if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
          Buffer.add_string buf replacement
        else Buffer.add_substring buf s i step;
        go (i + step) (kept + 1)
      end
    in
    go 0 0;
    Buffer.contents buf

let utf8_length s =
  let n = String.length s in
  let rec go i count =
    if i >= n then count
    else
      let _, step = decode s i in
      go (i + step) (count + 1)
  in
  go 0 0

(* Longest well-formed prefix within [max] bytes (byte budgets:
   output caps); a character straddling the budget is dropped
   whole rather than cut. *)
let utf8_byte_prefix s max =
  if max <= 0 then ""
  else
    let n = min (String.length s) max in
    let buf = Buffer.create n in
    let rec go i =
      if i < n then begin
        let cp, step = decode s i in
        if i + step <= n then begin
          if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
            Buffer.add_string buf replacement
          else Buffer.add_substring buf s i step;
          go (i + step)
        end
      end
    in
    go 0;
    Buffer.contents buf

let codepoints s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let cp, step = decode s i in
      let text =
        if cp = 0xFFFD && step = 1 && Char.code s.[i] >= 0x80 then
          replacement
        else String.sub s i step
      in
      go (i + step) ((cp, text) :: acc)
  in
  go 0 []

(* Grapheme cluster segmentation: UAX #29 as Intl.Segmenter
   (granularity "grapheme") applies it, for the property ranges
   terminal text carries: GB1-GB5 (CR/LF/control), GB6-GB8 (Hangul
   Jamo), GB9/GB9a/GB9b (Extend, ZWJ, SpacingMark, Prepend),
   GB9c (Indic conjunct, virama-linked), GB11 (emoji ZWJ sequence),
   GB12/GB13 (regional indicator pairs). Extended_Pictographic and
   Indic_Conjunct_Break use the common ranges, not full tables. *)

(* Range tables are module-level sorted arrays searched by
   bisection: building the literal list on every call made
   [string_width] allocate hundreds of pairs per codepoint
   (54ms for one 257-byte line), which froze the TUI. *)
let in_ranges cp ranges =
  let lo = ref 0 and hi = ref (Array.length ranges - 1) in
  let found = ref false in
  while (not !found) && !lo <= !hi do
    let mid = (!lo + !hi) / 2 in
    let a, b = ranges.(mid) in
    if cp < a then hi := mid - 1
    else if cp > b then lo := mid + 1
    else found := true
  done;
  !found

let extend_ranges =
  [|
      (0x300, 0x36F);
      (0x483, 0x489);
      (0x591, 0x5BD);
      (0x5BF, 0x5BF);
      (0x5C1, 0x5C2);
      (0x5C4, 0x5C7);
      (0x610, 0x61A);
      (0x64B, 0x65F);
      (0x670, 0x670);
      (0x6D6, 0x6DC);
      (0x6DF, 0x6E4);
      (0x6E7, 0x6E8);
      (0x6EA, 0x6ED);
      (0x711, 0x711);
      (0x730, 0x74A);
      (0x7A6, 0x7B0);
      (0x7EB, 0x7F3);
      (0x816, 0x819);
      (0x81B, 0x823);
      (0x825, 0x827);
      (0x829, 0x82D);
      (0x859, 0x85B);
      (0x8D3, 0x902);
      (0x93A, 0x93A);
      (0x93C, 0x93C);
      (0x941, 0x948);
      (0x94D, 0x94D);
      (0x951, 0x957);
      (0x962, 0x963);
      (0x981, 0x981);
      (0x9BC, 0x9BC);
      (0x9C1, 0x9C4);
      (0x9CD, 0x9CD);
      (0x9E2, 0x9E3);
      (0xA01, 0xA02);
      (0xA3C, 0xA3C);
      (0xA41, 0xA42);
      (0xA47, 0xA48);
      (0xA4B, 0xA4D);
      (0xA51, 0xA51);
      (0xA70, 0xA71);
      (0xA75, 0xA75);
      (0xA81, 0xA82);
      (0xABC, 0xABC);
      (0xAC1, 0xAC5);
      (0xAC7, 0xAC8);
      (0xACD, 0xACD);
      (0xAE2, 0xAE3);
      (0xB01, 0xB01);
      (0xB3C, 0xB3C);
      (0xB3F, 0xB3F);
      (0xB41, 0xB44);
      (0xB4D, 0xB4D);
      (0xB56, 0xB56);
      (0xB62, 0xB63);
      (0xB82, 0xB82);
      (0xBC0, 0xBC0);
      (0xBCD, 0xBCD);
      (0xC00, 0xC00);
      (0xC3E, 0xC40);
      (0xC46, 0xC48);
      (0xC4A, 0xC4D);
      (0xC55, 0xC56);
      (0xC62, 0xC63);
      (0xC81, 0xC81);
      (0xCBC, 0xCBC);
      (0xCBF, 0xCBF);
      (0xCC6, 0xCC6);
      (0xCCC, 0xCCD);
      (0xCE2, 0xCE3);
      (0xD01, 0xD01);
      (0xD41, 0xD44);
      (0xD4D, 0xD4D);
      (0xD62, 0xD63);
      (0xDCA, 0xDCA);
      (0xDD2, 0xDD4);
      (0xDD6, 0xDD6);
      (0xE31, 0xE31);
      (0xE34, 0xE3A);
      (0xE47, 0xE4E);
      (0xEB1, 0xEB1);
      (0xEB4, 0xEB9);
      (0xEBB, 0xEBC);
      (0xEC8, 0xECD);
      (0xF18, 0xF19);
      (0xF35, 0xF35);
      (0xF37, 0xF37);
      (0xF39, 0xF39);
      (0xF71, 0xF7E);
      (0xF80, 0xF84);
      (0xF86, 0xF87);
      (0xF8D, 0xF97);
      (0xF99, 0xFBC);
      (0xFC6, 0xFC6);
      (0x102D, 0x1030);
      (0x1032, 0x1037);
      (0x1039, 0x103A);
      (0x103D, 0x103E);
      (0x1058, 0x1059);
      (0x105E, 0x1060);
      (0x1071, 0x1074);
      (0x1082, 0x1082);
      (0x1085, 0x1086);
      (0x108D, 0x108D);
      (0x109D, 0x109D);
      (0x1160, 0x11FF);
      (0x135D, 0x135F);
      (0x1712, 0x1714);
      (0x1732, 0x1734);
      (0x1752, 0x1753);
      (0x1772, 0x1773);
      (0x17B4, 0x17B5);
      (0x17B7, 0x17BD);
      (0x17C6, 0x17C6);
      (0x17C9, 0x17D3);
      (0x17DD, 0x17DD);
      (0x180B, 0x180E);
      (0x18A9, 0x18A9);
      (0x1920, 0x1922);
      (0x1927, 0x1928);
      (0x1932, 0x1932);
      (0x1939, 0x193B);
      (0x1A17, 0x1A18);
      (0x1A1B, 0x1A1B);
      (0x1A56, 0x1A56);
      (0x1A58, 0x1A5E);
      (0x1A60, 0x1A60);
      (0x1A62, 0x1A62);
      (0x1A65, 0x1A6C);
      (0x1A73, 0x1A7C);
      (0x1A7F, 0x1A7F);
      (0x1AB0, 0x1ABE);
      (0x1B00, 0x1B03);
      (0x1B34, 0x1B34);
      (0x1B36, 0x1B3A);
      (0x1B3C, 0x1B3C);
      (0x1B42, 0x1B42);
      (0x1B6B, 0x1B73);
      (0x1B80, 0x1B81);
      (0x1BA2, 0x1BA5);
      (0x1BA8, 0x1BA9);
      (0x1BAB, 0x1BAD);
      (0x1BE6, 0x1BE6);
      (0x1BE8, 0x1BE9);
      (0x1BED, 0x1BED);
      (0x1BEF, 0x1BF1);
      (0x1C2C, 0x1C33);
      (0x1C36, 0x1C37);
      (0x1CD0, 0x1CD2);
      (0x1CD4, 0x1CE0);
      (0x1CE2, 0x1CE8);
      (0x1CED, 0x1CED);
      (0x1CF4, 0x1CF4);
      (0x1CF8, 0x1CF9);
      (0x1DC0, 0x1DF5);
      (0x1DFC, 0x1DFF);
      (0x200C, 0x200C);
      (0x20D0, 0x20F0);
      (0x2CEF, 0x2CF1);
      (0x2D7F, 0x2D7F);
      (0x2DE0, 0x2DFF);
      (0x302A, 0x302F);
      (0x3099, 0x309A);
      (0xA66F, 0xA672);
      (0xA674, 0xA67D);
      (0xA69E, 0xA69F);
      (0xA6F0, 0xA6F1);
      (0xA802, 0xA802);
      (0xA806, 0xA806);
      (0xA80B, 0xA80B);
      (0xA825, 0xA826);
      (0xA8C4, 0xA8C4);
      (0xA8E0, 0xA8F1);
      (0xA926, 0xA92D);
      (0xA947, 0xA951);
      (0xA980, 0xA982);
      (0xA9B3, 0xA9B3);
      (0xA9B6, 0xA9B9);
      (0xA9BC, 0xA9BC);
      (0xA9E5, 0xA9E5);
      (0xAA29, 0xAA2E);
      (0xAA31, 0xAA32);
      (0xAA35, 0xAA36);
      (0xAA43, 0xAA43);
      (0xAA4C, 0xAA4C);
      (0xAA7C, 0xAA7C);
      (0xAAB0, 0xAAB0);
      (0xAAB2, 0xAAB4);
      (0xAAB7, 0xAAB8);
      (0xAABE, 0xAABF);
      (0xAAC1, 0xAAC1);
      (0xAAEC, 0xAAED);
      (0xAAF6, 0xAAF6);
      (0xABE5, 0xABE5);
      (0xABE8, 0xABE8);
      (0xABED, 0xABED);
      (0xFB1E, 0xFB1E);
      (0xFE00, 0xFE0F);
      (0xFE20, 0xFE2F);
      (0x101FD, 0x101FD);
      (0x102E0, 0x102E0);
      (0x10376, 0x1037A);
      (0x10A01, 0x10A03);
      (0x10A05, 0x10A06);
      (0x10A0C, 0x10A0F);
      (0x10A38, 0x10A3A);
      (0x10A3F, 0x10A3F);
      (0x10AE5, 0x10AE6);
      (0x11001, 0x11001);
      (0x11038, 0x11046);
      (0x11070, 0x11070);
      (0x11073, 0x11074);
      (0x1107F, 0x11081);
      (0x110B3, 0x110B6);
      (0x110B9, 0x110BA);
      (0x11100, 0x11102);
      (0x11127, 0x1112B);
      (0x1112D, 0x11134);
      (0x11173, 0x11173);
      (0x11180, 0x11181);
      (0x111B6, 0x111BE);
      (0x111CA, 0x111CC);
      (0x1122F, 0x11231);
      (0x11234, 0x11234);
      (0x11236, 0x11237);
      (0x112DF, 0x112DF);
      (0x112E3, 0x112EA);
      (0x11300, 0x11301);
      (0x1133C, 0x1133C);
      (0x11340, 0x11340);
      (0x11366, 0x1136C);
      (0x11370, 0x11374);
      (0x11438, 0x1143F);
      (0x11442, 0x11444);
      (0x11446, 0x11446);
      (0x114B3, 0x114B8);
      (0x114BA, 0x114BA);
      (0x114BF, 0x114C0);
      (0x114C2, 0x114C3);
      (0x115B2, 0x115B5);
      (0x115BC, 0x115BD);
      (0x115BF, 0x115C0);
      (0x115DC, 0x115DD);
      (0x11633, 0x1163A);
      (0x1163D, 0x1163D);
      (0x1163F, 0x11640);
      (0x116AB, 0x116AB);
      (0x116AD, 0x116AD);
      (0x116B0, 0x116B5);
      (0x116B7, 0x116B7);
      (0x1171D, 0x1171F);
      (0x11722, 0x11725);
      (0x11727, 0x1172B);
      (0x11A01, 0x11A0A);
      (0x11A33, 0x11A38);
      (0x11A3B, 0x11A3E);
      (0x11A47, 0x11A47);
      (0x11A51, 0x11A56);
      (0x11A59, 0x11A5B);
      (0x11A8A, 0x11A96);
      (0x11A98, 0x11A99);
      (0x11C30, 0x11C36);
      (0x11C38, 0x11C3D);
      (0x11C3F, 0x11C3F);
      (0x11C92, 0x11CA7);
      (0x11CAA, 0x11CB0);
      (0x11CB2, 0x11CB3);
      (0x11CB5, 0x11CB6);
      (0x16AF0, 0x16AF4);
      (0x16B30, 0x16B36);
      (0x16F4F, 0x16F4F);
      (0x16F8F, 0x16F92);
      (0x16FE4, 0x16FE4);
      (0x1BC9D, 0x1BC9E);
      (0x1D167, 0x1D169);
      (0x1D17B, 0x1D182);
      (0x1D185, 0x1D18B);
      (0x1D1AA, 0x1D1AD);
      (0x1D242, 0x1D244);
      (0x1DA00, 0x1DA36);
      (0x1DA3B, 0x1DA6C);
      (0x1DA75, 0x1DA75);
      (0x1DA84, 0x1DA84);
      (0x1DA9B, 0x1DA9F);
      (0x1DAA1, 0x1DAAF);
      (0x1E8D0, 0x1E8D6);
      (0xE0100, 0xE01EF);
    |]

let is_extend cp = in_ranges cp extend_ranges
  || (cp >= 0x1F3FB && cp <= 0x1F3FF)

let spacing_mark_ranges =
  [|
      (0x903, 0x903);
      (0x93B, 0x93B);
      (0x93E, 0x940);
      (0x949, 0x94C);
      (0x94E, 0x94F);
      (0x982, 0x983);
      (0x9BE, 0x9C0);
      (0x9C7, 0x9C8);
      (0x9CB, 0x9CC);
      (0x9D7, 0x9D7);
      (0xA03, 0xA03);
      (0xA3E, 0xA40);
      (0xA83, 0xA83);
      (0xABE, 0xAC0);
      (0xAC9, 0xAC9);
      (0xACB, 0xACC);
      (0xB02, 0xB03);
      (0xB3E, 0xB3E);
      (0xB40, 0xB40);
      (0xB47, 0xB48);
      (0xB4B, 0xB4C);
      (0xB57, 0xB57);
      (0xBBE, 0xBBF);
      (0xBC1, 0xBC2);
      (0xBC6, 0xBC8);
      (0xBCA, 0xBCC);
      (0xBD7, 0xBD7);
      (0xC01, 0xC03);
      (0xC41, 0xC44);
      (0xC82, 0xC83);
      (0xCBE, 0xCBE);
      (0xCC0, 0xCC4);
      (0xCC7, 0xCC8);
      (0xCCA, 0xCCB);
      (0xCD5, 0xCD6);
      (0xD02, 0xD03);
      (0xD3E, 0xD40);
      (0xD46, 0xD48);
      (0xD4A, 0xD4C);
      (0xD57, 0xD57);
      (0xD82, 0xD82);
      (0xDCA, 0xDCA);
      (0xDCF, 0xDD1);
      (0xDD8, 0xDDF);
      (0xDF2, 0xDF3);
      (0xE32, 0xE33);
      (0xE45, 0xE46);
      (0xEB2, 0xEB3);
      (0xEC5, 0xEC6);
      (0xF3E, 0xF3E);
      (0xF3F, 0xF3F);
      (0xF7F, 0xF7F);
      (0x102B, 0x102C);
      (0x1031, 0x1031);
      (0x1038, 0x1038);
      (0x103B, 0x103C);
      (0x1056, 0x1057);
      (0x1062, 0x1064);
      (0x1067, 0x106D);
      (0x1083, 0x1084);
      (0x1087, 0x108C);
      (0x108F, 0x108F);
      (0x109A, 0x109C);
      (0x17B6, 0x17B6);
      (0x17BE, 0x17C5);
      (0x17C7, 0x17C8);
      (0x1923, 0x1926);
      (0x1929, 0x192B);
      (0x1930, 0x1931);
      (0x1933, 0x1938);
      (0x19B0, 0x19C0);
      (0x19C8, 0x19C9);
      (0x1A19, 0x1A1A);
      (0x1A55, 0x1A55);
      (0x1A57, 0x1A57);
      (0x1A61, 0x1A61);
      (0x1A63, 0x1A64);
      (0x1A6D, 0x1A72);
      (0x1B04, 0x1B04);
      (0x1B35, 0x1B35);
      (0x1B3B, 0x1B3B);
      (0x1B3D, 0x1B41);
      (0x1B43, 0x1B44);
      (0x1B82, 0x1B82);
      (0x1BA1, 0x1BA1);
      (0x1BA6, 0x1BA7);
      (0x1BAA, 0x1BAA);
      (0x1BE7, 0x1BE7);
      (0x1BEA, 0x1BEC);
      (0x1BEE, 0x1BEE);
      (0x1BF2, 0x1BF3);
      (0x1C24, 0x1C2B);
      (0x1C34, 0x1C35);
      (0x1CE1, 0x1CE1);
      (0x1CF7, 0x1CF7);
      (0x302E, 0x302F);
      (0xA788, 0xA788);
      (0xA823, 0xA824);
      (0xA827, 0xA827);
      (0xA880, 0xA881);
      (0xA8B4, 0xA8C3);
      (0xA952, 0xA953);
      (0xA983, 0xA983);
      (0xA9B4, 0xA9B5);
      (0xA9BA, 0xA9BB);
      (0xA9BE, 0xA9C0);
      (0xA9E6, 0xA9E6);
      (0xAA2F, 0xAA30);
      (0xAA33, 0xAA34);
      (0xAA40, 0xAA42);
      (0xAA7B, 0xAA7B);
      (0xAAB1, 0xAAB1);
      (0xAAB5, 0xAAB6);
      (0xAAB9, 0xAABD);
      (0xAAC0, 0xAAC0);
      (0xAAC2, 0xAAC2);
      (0xAADB, 0xAADD);
      (0xABE3, 0xABE4);
      (0xABE6, 0xABE7);
      (0xABE9, 0xABEA);
      (0xABEC, 0xABEC);
      (0x11003, 0x11003);
      (0x11082, 0x11082);
      (0x110B0, 0x110B2);
      (0x110B7, 0x110B8);
      (0x11103, 0x11103);
      (0x11182, 0x11182);
      (0x111B3, 0x111B5);
      (0x111BF, 0x111C0);
      (0x111C2, 0x111C3);
      (0x111C9, 0x111C9);
      (0x111CE, 0x111CF);
      (0x1122C, 0x1122E);
      (0x11232, 0x11233);
      (0x11235, 0x11235);
      (0x112E0, 0x112E2);
      (0x11302, 0x11303);
      (0x1133D, 0x1133E);
      (0x1133F, 0x1133F);
      (0x11341, 0x11348);
      (0x1134B, 0x1134C);
      (0x11357, 0x11357);
      (0x1135D, 0x11361);
      (0x11435, 0x11437);
      (0x11440, 0x11441);
      (0x11445, 0x11445);
      (0x114B1, 0x114B2);
      (0x114B9, 0x114B9);
      (0x114BB, 0x114BE);
      (0x114C1, 0x114C1);
      (0x115AF, 0x115B1);
      (0x115B8, 0x115BB);
      (0x115BE, 0x115BE);
      (0x115C1, 0x115DB);
      (0x11630, 0x11632);
      (0x1163B, 0x1163C);
      (0x1163E, 0x1163E);
      (0x11643, 0x11643);
      (0x1164D, 0x1164D);
      (0x116B6, 0x116B6);
      (0x11700, 0x11701);
      (0x11704, 0x11704);
      (0x11720, 0x11721);
      (0x11726, 0x11726);
      (0x11A0B, 0x11A32);
      (0x11A39, 0x11A3A);
      (0x11A3F, 0x11A46);
      (0x11A48, 0x11A4A);
      (0x11A57, 0x11A58);
      (0x11A5C, 0x11A83);
      (0x11A86, 0x11A89);
      (0x11A97, 0x11A97);
      (0x11C2C, 0x11C2F);
      (0x11C3E, 0x11C3E);
      (0x11C40, 0x11C45);
      (0x11C50, 0x11C6C);
      (0x11C92, 0x11C92);
      (0x16B35, 0x16B35);
      (0x16F51, 0x16F7E);
      (0x16F93, 0x16F9F);
      (0x16FE3, 0x16FE3);
      (0x1BC9F, 0x1BC9F);
      (0x1D165, 0x1D166);
      (0x1D16D, 0x1D172);
    |]

let is_spacing_mark cp = in_ranges cp spacing_mark_ranges

let prepend_ranges =
  [|
      (0x600, 0x605);
      (0x6DD, 0x6DD);
      (0x70F, 0x70F);
      (0x890, 0x891);
      (0x8E2, 0x8E2);
      (0xD4E, 0xD4E);
      (0x10A06, 0x10A0B);
      (0x10A15, 0x10A15);
      (0x10A38, 0x10A3A);
      (0x10A3F, 0x10A3F);
      (0x10AE5, 0x10AE6);
      (0x110BD, 0x110BD);
      (0x110CD, 0x110CD);
      (0x111C0, 0x111C0);
      (0x111C2, 0x111C5);
      (0x111C9, 0x111C9);
      (0x111D0, 0x111D0);
      (0x1BCA0, 0x1BCA3);
      (0x1D173, 0x1D17A);
    |]

let is_prepend cp = in_ranges cp prepend_ranges

let is_control cp =
  (cp < 0x20 && cp <> 0x0D && cp <> 0x0A)
  || (cp >= 0x7F && cp <= 0x9F)
  || cp = 0xAD || cp = 0x61C || cp = 0x180E
  || cp = 0x200B || (cp >= 0x200E && cp <= 0x200F)
  || (cp >= 0x202A && cp <= 0x202E)
  || (cp >= 0x2060 && cp <= 0x2064)
  || (cp >= 0x2066 && cp <= 0x206F)
  || cp = 0xFEFF || (cp >= 0xFFF0 && cp <= 0xFFFB)

let extended_pictographic_ranges =
  [|
      (0xA9, 0xA9);
      (0xAE, 0xAE);
      (0x203C, 0x203C);
      (0x2049, 0x2049);
      (0x2122, 0x2122);
      (0x2139, 0x2139);
      (0x2194, 0x2199);
      (0x21A9, 0x21AA);
      (0x231A, 0x231B);
      (0x2328, 0x2328);
      (0x2388, 0x2388);
      (0x23CF, 0x23CF);
      (0x23E9, 0x23F3);
      (0x23F8, 0x23FA);
      (0x24C2, 0x24C2);
      (0x25AA, 0x25AB);
      (0x25B6, 0x25B6);
      (0x25C0, 0x25C0);
      (0x25FB, 0x25FE);
      (0x2600, 0x27BF);
      (0x2934, 0x2935);
      (0x2B05, 0x2B07);
      (0x2B1B, 0x2B1C);
      (0x2B50, 0x2B50);
      (0x2B55, 0x2B55);
      (0x3030, 0x3030);
      (0x303D, 0x303D);
      (0x3297, 0x3297);
      (0x3299, 0x3299);
      (0x1F000, 0x1FAFF);
    |]

let is_extended_pictographic cp = in_ranges cp extended_pictographic_ranges

let is_virama cp =
  List.mem cp
    [
      0x94D; 0x9CD; 0xA4D; 0xACD; 0xB4D; 0xBCD; 0xC4D; 0xCCD; 0xD4D;
      0xDCA; 0x1039; 0x17D1; 0x17D3; 0x1B45; 0xA98B; 0xA9C0; 0xAAF6;
      0xEB9; 0xEBA; 0x110B9; 0x11133; 0x111C0; 0x11241; 0x11722;
      0x11A47; 0x11C3F; 0x16AF5;
    ]

type jamo = L | V | T | LV | LVT | Other

let jamo_class cp =
  if (cp >= 0x1100 && cp <= 0x115F) || (cp >= 0xA960 && cp <= 0xA97C)
  then L
  else if (cp >= 0x1160 && cp <= 0x11FF) || (cp >= 0xD7B0 && cp <= 0xD7C6)
  then V
  else if (cp >= 0x11A8 && cp <= 0x11FF) || (cp >= 0xD7FB && cp <= 0xD7FF)
  then T
  else if cp >= 0xAC00 && cp <= 0xD7A3 then
    if (cp - 0xAC00) mod 28 = 0 then LV else LVT
  else Other

let graphemes s =
  let cps = Array.of_list (codepoints s) in
  let ri_run_before i =
    let rec go j count =
      if j < 0 then count
      else
        let cp = fst cps.(j) in
        if cp >= 0x1F1E6 && cp <= 0x1F1FF then go (j - 1) (count + 1)
        else count
    in
    go (i - 1) 0
  in
  (* GB11: Extended_Pictographic Extend* ZWJ x Extended_Pictographic *)
  let emoji_zwj_before i =
    (* cps.(i-1) is ZWJ; scan back over Extend for a pictograph *)
    let rec go j =
      if j < 0 then false
      else
        let cp = fst cps.(j) in
        if is_extend cp then go (j - 1)
        else is_extended_pictographic cp
    in
    i >= 2 && fst cps.(i - 1) = 0x200D && go (i - 2)
  in
  let break_before i =
    if i = 0 then true
    else begin
      let prev = fst cps.(i - 1) and cp = fst cps.(i) in
      if prev = 0x0D && cp = 0x0A then false (* GB3 *)
      else if prev = 0x0D || prev = 0x0A || is_control prev then true
      else if cp = 0x0D || cp = 0x0A || is_control cp then true
      else begin
        match (jamo_class prev, jamo_class cp) with
        | L, (L | V | LV | LVT) -> false
        | (LV | V), (V | T) -> false
        | (LVT | T), T -> false
        | _ ->
            if is_extend cp || cp = 0x200D then false (* GB9 *)
            else if is_spacing_mark cp then false (* GB9a *)
            else if is_prepend prev then false (* GB9b *)
            else if
              (* GB9c: Indic consonant [Extend|Link]* Link x consonant *)
              is_virama prev
              || (is_extend prev && i >= 2 && is_virama (fst cps.(i - 2)))
            then false
            else if emoji_zwj_before i && is_extended_pictographic cp
            then false (* GB11 *)
            else if
              cp >= 0x1F1E6 && cp <= 0x1F1FF
              && prev >= 0x1F1E6 && prev <= 0x1F1FF
              && ri_run_before i mod 2 = 1
            then false (* GB12/GB13 *)
            else true
      end
    end
  in
  let clusters = ref [] in
  let current = Buffer.create 8 in
  Array.iteri
    (fun i (_, text) ->
      if break_before i && Buffer.length current > 0 then begin
        clusters := Buffer.contents current :: !clusters;
        Buffer.clear current
      end;
      Buffer.add_string current text)
    cps;
  if Buffer.length current > 0 then
    clusters := Buffer.contents current :: !clusters;
  List.rev !clusters

(* Terminal cell width, string-width 7 / Bun.stringWidth semantics
   (util/string-width): ANSI escapes stripped, control and combining
   count 0, East Asian Wide/Fullwidth and emoji presentation count
   2, text-presentation emoji count 1 unless VS16/keycap/ZWJ joins
   them, regional indicator pair counts 2, ambiguous counts 1. *)
let wide_ranges =
  [|
      (0x1100, 0x115F);
      (0x231A, 0x231B);
      (0x2329, 0x232A);
      (0x23E9, 0x23EC);
      (0x23F0, 0x23F0);
      (0x23F3, 0x23F3);
      (0x25FD, 0x25FE);
      (0x2614, 0x2615);
      (0x2648, 0x2653);
      (0x267F, 0x267F);
      (0x2693, 0x2693);
      (0x26A1, 0x26A1);
      (0x26AA, 0x26AB);
      (0x26BD, 0x26BE);
      (0x26C4, 0x26C5);
      (0x26CE, 0x26CE);
      (0x26D4, 0x26D4);
      (0x26EA, 0x26EA);
      (0x26F2, 0x26F3);
      (0x26F5, 0x26F5);
      (0x26FA, 0x26FA);
      (0x26FD, 0x26FD);
      (0x2705, 0x2705);
      (0x270A, 0x270B);
      (0x2728, 0x2728);
      (0x274C, 0x274C);
      (0x274E, 0x274E);
      (0x2753, 0x2755);
      (0x2757, 0x2757);
      (0x2795, 0x2797);
      (0x27B0, 0x27B0);
      (0x27BF, 0x27BF);
      (0x2B1B, 0x2B1C);
      (0x2B50, 0x2B50);
      (0x2B55, 0x2B55);
      (0x2E80, 0x303E);
      (0x3041, 0x33FF);
      (0x3400, 0x4DBF);
      (0x4E00, 0x9FFF);
      (0xA000, 0xA4CF);
      (0xAC00, 0xD7A3);
      (0xF900, 0xFAFF);
      (0xFE10, 0xFE19);
      (0xFE30, 0xFE52);
      (0xFE54, 0xFE66);
      (0xFE68, 0xFE6B);
      (0xFF00, 0xFF60);
      (0xFFE0, 0xFFE6);
      (0x16FE0, 0x16FE4);
      (0x17000, 0x187F7);
      (0x18800, 0x18CD5);
      (0x18D00, 0x18D08);
      (0x1AFF0, 0x1AFF3);
      (0x1AFF5, 0x1AFFB);
      (0x1AFFD, 0x1AFFE);
      (0x1B000, 0x1B152);
      (0x1B164, 0x1B167);
      (0x1B170, 0x1B2FB);
      (0x1F004, 0x1F004);
      (0x1F0CF, 0x1F0CF);
      (0x1F18E, 0x1F18E);
      (0x1F191, 0x1F19A);
      (0x1F200, 0x1F202);
      (0x1F210, 0x1F23B);
      (0x1F240, 0x1F248);
      (0x1F250, 0x1F251);
      (0x1F260, 0x1F265);
      (0x1F300, 0x1F320);
      (0x1F32D, 0x1F335);
      (0x1F337, 0x1F37C);
      (0x1F37E, 0x1F393);
      (0x1F3A0, 0x1F3CA);
      (0x1F3CF, 0x1F3D3);
      (0x1F3E0, 0x1F3F0);
      (0x1F3F4, 0x1F3F4);
      (0x1F3F8, 0x1F43E);
      (0x1F440, 0x1F440);
      (0x1F442, 0x1F4FC);
      (0x1F4FF, 0x1F53D);
      (0x1F54B, 0x1F54E);
      (0x1F550, 0x1F567);
      (0x1F57A, 0x1F57A);
      (0x1F595, 0x1F596);
      (0x1F5A4, 0x1F5A4);
      (0x1F5FB, 0x1F64F);
      (0x1F680, 0x1F6C5);
      (0x1F6CC, 0x1F6CC);
      (0x1F6D0, 0x1F6D2);
      (0x1F6D5, 0x1F6D7);
      (0x1F6DC, 0x1F6DF);
      (0x1F6EB, 0x1F6EC);
      (0x1F6F4, 0x1F6FC);
      (0x1F7E0, 0x1F7EB);
      (0x1F7F0, 0x1F7F0);
      (0x1F90C, 0x1F93A);
      (0x1F93C, 0x1F945);
      (0x1F947, 0x1F9FF);
      (0x1FA70, 0x1FA74);
      (0x1FA78, 0x1FA7C);
      (0x1FA80, 0x1FA86);
      (0x1FA90, 0x1FAAC);
      (0x1FAB0, 0x1FABA);
      (0x1FAC0, 0x1FAC5);
      (0x1FAD0, 0x1FAD9);
      (0x1FAE0, 0x1FAE7);
      (0x1FAF0, 0x1FAF6);
      (0x20000, 0x2FFFD);
      (0x30000, 0x3FFFD);
    |]

let is_wide cp = in_ranges cp wide_ranges

let cp_width cp =
  (* fast paths: no extend below 0x300, no wide below 0x1100;
     the common CJK block is wide without a table search *)
  if cp < 0x300 then if cp = 0 || is_control cp then 0 else 1
  else if cp >= 0x4E00 && cp <= 0x9FFF then 2
  else if cp = 0x200D || cp = 0x200C || is_control cp then 0
  else if is_extend cp then 0
  else if cp >= 0x1160 && cp <= 0x11FF then 0 (* Hangul Jungseong/Jongseong *)
  else if is_wide cp then 2
  else if cp = 0x29C9 then 2
    (* U+29C9 copy glyph: terminals render it wide; width 1
       clipped its right half in the footer *)
  else 1

let grapheme_width g =
  let cps = List.map fst (codepoints g) in
  let has cp = List.mem cp cps in
  if has 0x200D then 2
  else if has 0x20E3 then 2 (* keycap *)
  else if has 0xFE0F then
    (* VS16: emoji presentation, unless the base is plain text *)
    if List.exists is_extended_pictographic cps then 2
    else List.fold_left (fun a cp -> a + cp_width cp) 0 cps
  else if
    List.exists (fun cp -> cp >= 0x1F1E6 && cp <= 0x1F1FF) cps
  then 2 (* regional indicator flag *)
  else List.fold_left (fun a cp -> a + cp_width cp) 0 cps

let strip_ansi s =
  let buf = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s then begin
      if s.[i] = '\027' && i + 1 < String.length s && s.[i + 1] = '[' then begin
        let rec skip j =
          if j < String.length s then
            let c = Char.code s.[j] in
            if c >= 0x40 && c <= 0x7E then go (j + 1) else skip (j + 1)
        in
        skip (i + 2)
      end
      else if s.[i] = '\027' && i + 1 < String.length s && s.[i + 1] = ']' then begin
        let rec skip j =
          if j < String.length s then
            if s.[j] = '\007' then go (j + 1)
            else if
              s.[j] = '\027' && j + 1 < String.length s && s.[j + 1] = '\\'
            then go (j + 2)
            else skip (j + 1)
        in
        skip (i + 2)
      end
      else begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    end
  in
  go 0;
  Buffer.contents buf

let string_width s =
  (* Fast scan: without ZWJ/keycap/VS16/regional-indicator
     clusters, grapheme width is exactly the sum of codepoint
     widths, so no cluster strings need allocating. ANSI CSI/OSC
     sequences are skipped inline (strip_ansi semantics). The
     rare special clusters fall back to the grapheme path. *)
  let n = String.length s in
  let rec go i acc =
    if i >= n then acc
    else if s.[i] = '\027' && i + 1 < n && s.[i + 1] = '[' then begin
      let rec skip j =
        if j < n then
          let c = Char.code s.[j] in
          if c >= 0x40 && c <= 0x7E then go (j + 1) acc else skip (j + 1)
        else acc
      in
      skip (i + 2)
    end
    else if s.[i] = '\027' && i + 1 < n && s.[i + 1] = ']' then begin
      let rec skip j =
        if j < n then
          if s.[j] = '\007' then go (j + 1) acc
          else if s.[j] = '\027' && j + 1 < n && s.[j + 1] = '\\' then
            go (j + 2) acc
          else skip (j + 1)
        else acc
      in
      skip (i + 2)
    end
    else begin
      let cp, step = decode s i in
      if
        cp = 0x200D || cp = 0x20E3 || cp = 0xFE0F
        || (cp >= 0x1F1E6 && cp <= 0x1F1FF)
      then
        List.fold_left (fun a g -> a + grapheme_width g) 0
          (graphemes (strip_ansi s))
      else go (i + step) (acc + cp_width cp)
    end
  in
  go 0 0

(* --- util/locale.ts --- *)

let titlecase s =
  let buf = Buffer.create (String.length s) in
  let word = ref false in
  String.iter
    (fun c ->
      let is_word =
        (c >= 'a' && c <= 'z')
        || (c >= 'A' && c <= 'Z')
        || (c >= '0' && c <= '9')
        || c = '_'
      in
      Buffer.add_char buf
        (if is_word && not !word then Char.uppercase_ascii c else c);
      word := is_word)
    s;
  Buffer.contents buf

let locale_number num =
  if num >= 999950. then Printf.sprintf "%.1fM" (num /. 1000000.)
  else if num >= 1000. then Printf.sprintf "%.1fK" (num /. 1000.)
  else if Float.is_integer num then string_of_int (int_of_float num)
  else string_of_float num

(* Truncate to [width] visible cells. Render lines carry ANSI
   SGR sequences (one per styled segment, e.g. each knight-rider
   spinner cell); those bytes are zero-width and must pass
   through untouched. The grapheme walk this replaces counted
   escape parameters as visible cells, so truncating a styled
   line cut it after a few cells -- at a point that moved with
   the byte length of the current frame's colors -- and could
   split an escape sequence in half. Anything composed after
   the truncated line (prompt footer slot inline, the sidebar
   path cell) then jumped left/right every animation frame.
   A cut inside a styled segment appends a reset so following
   text does not inherit the segment's colors. *)
let take_width s width =
  if width <= 0 then ""
  else if string_width s <= width then s
  else begin
    let n = String.length s in
    let buf = Buffer.create (min n (width * 4 + 32)) in
    let used = ref 0 in
    let saw_escape = ref false in
    let stopped = ref false in
    let i = ref 0 in
    while not !stopped && !i < n do
      if s.[!i] = '\027' && !i + 1 < n && s.[!i + 1] = '[' then begin
        (* CSI: copy through the final byte *)
        let j = ref (!i + 2) in
        while
          !j < n
          && not (Char.code s.[!j] >= 0x40 && Char.code s.[!j] <= 0x7E)
        do
          incr j
        done;
        let stop = min n (!j + 1) in
        Buffer.add_substring buf s !i (stop - !i);
        saw_escape := true;
        i := stop
      end
      else if s.[!i] = '\027' && !i + 1 < n && s.[!i + 1] = ']' then begin
        (* OSC: copy through BEL or ST *)
        let j = ref (!i + 2) in
        while
          !j < n && s.[!j] <> '\007'
          && not (s.[!j] = '\027' && !j + 1 < n && s.[!j + 1] = '\\')
        do
          incr j
        done;
        let stop =
          if !j < n && s.[!j] = '\027' then min n (!j + 2)
          else min n (!j + 1)
        in
        Buffer.add_substring buf s !i (stop - !i);
        saw_escape := true;
        i := stop
      end
      else begin
        (* plain run up to the next escape: grapheme by grapheme *)
        let j = ref !i in
        while !j < n && s.[!j] <> '\027' do
          incr j
        done;
        let run = String.sub s !i (!j - !i) in
        let rec go = function
          | [] -> ()
          | g :: rest ->
              let next = string_width g in
              if !used + next > width then stopped := true
              else begin
                Buffer.add_string buf g;
                used := !used + next;
                go rest
              end
        in
        go (graphemes run);
        i := !j
      end
    done;
    if !saw_escape then Buffer.add_string buf "\027[0m";
    Buffer.contents buf
  end

(* ui/file-path.tsx truncateFilePath: segment-aware compaction
   keeping root + ellipsis + as many trailing segments as fit
   (the sidebar footer path, maxWidth 38); a plain right
   truncate hid the basename ("/mnt/.../packages/c"). *)
let take_end_width s width =
  if width <= 0 then ""
  else if string_width s <= width then s
  else
    let rec go gs used acc =
      match gs with
      | [] -> String.concat "" acc
      | g :: rest ->
          let next = string_width g in
          if used + next > width then String.concat "" acc
          else go rest (used + next) (g :: acc)
    in
    go (List.rev (graphemes s)) 0 []

let truncate_basename value max_width =
  if string_width value <= max_width then value
  else if max_width <= 1 then take_width "…" max_width
  else
    let dot =
      match String.rindex_opt value '.' with
      | Some i when i > 0 -> Some i
      | _ -> None
    in
    let extension =
      match dot with
      | Some i -> String.sub value i (String.length value - i)
      | None -> ""
    in
    let extension_width = string_width extension in
    if extension_width >= max_width then
      "…" ^ take_end_width extension (max_width - 1)
    else
      let stem =
        match dot with
        | Some i -> String.sub value 0 i
        | None -> value
      in
      take_width stem (max_width - extension_width - 1)
      ^ "…" ^ extension

let truncate_file_path value max_width =
  if max_width <= 0 then ""
  else if string_width value <= max_width then value
  else begin
    let len = String.length value in
    let is_sep c = c = '/' || c = '\\' in
    let drive =
      if
        len >= 3
        && ((value.[0] >= 'A' && value.[0] <= 'Z')
           || (value.[0] >= 'a' && value.[0] <= 'z'))
        && value.[1] = ':' && is_sep value.[2]
      then Some (String.sub value 0 2, String.make 1 value.[2])
      else None
    in
    let unc =
      if len >= 2 && is_sep value.[0] && is_sep value.[1] then begin
        let rest = String.sub value 2 (len - 2) in
        match String.index_opt rest '/' , String.index_opt rest '\\' with
        | None, None -> None
        | _ ->
            let sep_at =
              let a = Option.value (String.index_opt rest '/') ~default:max_int in
              let b = Option.value (String.index_opt rest '\\') ~default:max_int in
              min a b
            in
            let host = String.sub rest 0 sep_at in
            let after =
              String.sub rest (sep_at + 1) (String.length rest - sep_at - 1)
            in
            let share_end =
              let a = Option.value (String.index_opt after '/') ~default:max_int in
              let b = Option.value (String.index_opt after '\\') ~default:max_int in
              min a b
            in
            if host = "" || share_end = 0 then None
            else
              let share =
                if share_end = max_int then after
                else String.sub after 0 share_end
              in
              if share = "" then None
              else
                Some
                  ( String.sub value 0 2,
                    host,
                    String.make 1 rest.[sep_at],
                    share )
      end
      else None
    in
    let windows =
      drive <> None || unc <> None
      || (not (String.contains value '/') && String.contains value '\\')
    in
    let separator =
      match drive with
      | Some (_, sep) -> sep
      | None -> (
          match unc with
          | Some (prefix, _, _, _) when prefix = "//" -> "/"
          | _ -> if windows then "\\" else "/")
    in
    let root, source =
      match drive with
      | Some (d, sep) ->
          (d ^ sep, String.sub value 3 (len - 3))
      | None -> (
          match unc with
          | Some (prefix, host, sep, share) ->
              let root = prefix ^ host ^ sep ^ share ^ sep in
              let consumed = min len (String.length root) in
              (root, String.sub value consumed (len - consumed))
          | None ->
              if len > 0 && value.[0] = '/' then
                ("/", String.sub value 1 (len - 1))
              else ("", value))
    in
    let segments =
      String.split_on_char separator.[0] source
      |> (if windows then
            List.concat_map (String.split_on_char
                               (if separator = "/" then '\\' else '/'))
          else fun xs -> xs)
      |> List.filter (fun s -> s <> "")
    in
    let basename =
      match List.rev segments with
      | last :: _ -> last
      | [] -> value
    in
    if List.length segments < 2 then begin
      let root_width = string_width root in
      if root_width >= max_width then take_width root max_width
      else root ^ truncate_basename basename (max_width - root_width)
    end
    else begin
      let prefix = root ^ "…" ^ separator in
      let basename_width = max_width - string_width prefix in
      if basename_width <= 0 then take_width prefix max_width
      else
        let compact = truncate_basename basename basename_width in
        if compact <> basename then prefix ^ compact
        else begin
          let separator_width = string_width separator in
          let selected = ref [ basename ] in
          let width = ref (string_width (prefix ^ basename)) in
          let rec go = function
            | [] -> ()
            | segment :: rest ->
                let next = string_width segment + separator_width in
                if !width + next > max_width then begin
                  let available = max_width - !width - separator_width in
                  if available > 1 then
                    selected :=
                      (take_width segment (available - 1) ^ "…")
                      :: !selected
                end
                else begin
                  selected := segment :: !selected;
                  width := !width + next;
                  go rest
                end
          in
          go (List.rev (List.filteri
                          (fun i _ -> i < List.length segments - 1)
                          segments));
          prefix ^ String.concat separator !selected
        end
    end
  end

(* Soft-wrap [text] into visual rows of at most [width] cells,
   textarea style: break at the last space that fits, hard-break
   over-long words (URLs) by grapheme, preserve explicit
   newlines. Returns (start, stop) byte ranges into [text];
   [stop] excludes the newline, a break space stays at the end
   of its row so ranges are contiguous and cursor mapping is
   exact. Wide (CJK) graphemes count 2 cells. *)
let wrap_rows width text =
  let width = max 1 width in
  let n = String.length text in
  let rows = ref [] in
  let emit start stop = rows := (start, stop) :: !rows in
  let wrap_line ls le =
    let gs =
      let rec go pos acc = function
        | [] -> List.rev acc
        | g :: rest -> go (pos + String.length g) ((pos, g) :: acc) rest
      in
      go ls [] (graphemes (String.sub text ls (le - ls)))
    in
    let row_start = ref ls in
    let row_w = ref 0 in
    let last_break = ref ls in
    let rec process = function
      | [] -> emit !row_start le
      | (pos, g) :: rest ->
          let w = grapheme_width g in
          if !row_w + w > width && pos > !row_start then
            if !last_break > !row_start && !last_break <= pos then begin
              emit !row_start !last_break;
              row_start := !last_break;
              row_w :=
                string_width (String.sub text !row_start (pos - !row_start));
              last_break := !row_start;
              process ((pos, g) :: rest)
            end
            else begin
              emit !row_start pos;
              row_start := pos;
              row_w := 0;
              last_break := pos;
              process ((pos, g) :: rest)
            end
          else begin
            row_w := !row_w + w;
            if g = " " then last_break := pos + 1;
            process rest
          end
    in
    process gs
  in
  let rec lines ls =
    if ls > n then ()
    else
      let le =
        match String.index_from_opt text ls '\n' with
        | Some i -> i
        | None -> n
      in
      wrap_line ls le;
      if le < n then lines (le + 1)
  in
  lines 0;
  List.rev !rows

(* Visual (row, col) of byte [cursor] under [wrap_rows]. A cursor
   at a soft-wrap boundary sits at the start of the next row; at
   end of text on an exactly-full row it stays at that row's end
   (col = width), as in the textarea. *)
let wrap_cursor width text cursor =
  let width = max 1 width in
  let cursor = max 0 (min cursor (String.length text)) in
  let rows = wrap_rows width text in
  let rec find index = function
    | [] -> (0, 0)
    | (start, stop) :: rest ->
        let next_start =
          match rest with (s, _) :: _ -> s | [] -> String.length text + 1
        in
        if cursor < next_start || rest = [] then
          let col =
            string_width
              (String.sub text start (min cursor stop - start))
          in
          (index, col)
        else find (index + 1) rest
  in
  find 0 rows

let truncate_width s width =
  if width <= 0 then ""
  else if string_width s <= width then s
  else if width = 1 then "…"
  else take_width s (width - 1) ^ "…"

(* JS string length/slice are UTF-16 units; codepoints match for the
   BMP text this is used on. *)
let truncate_middle s max_length =
  let chars = graphemes s in
  let len = List.length chars in
  if max_length <= 0 then ""
  else if len <= max_length then s
  else
    let keep_start = (max_length - 1 + 1) / 2 in
    let keep_end = (max_length - 1) / 2 in
    let take n = List.filteri (fun i _ -> i < n) chars in
    if keep_end <= 0 then String.concat "" (take keep_start) ^ "…"
    else
      String.concat "" (take keep_start)
      ^ "…"
      ^ String.concat ""
          (List.filteri (fun i _ -> i >= len - keep_end) chars)

(* --- util/path-format.ts --- *)

let windows_path s =
  (String.length s >= 3
   && ((s.[0] >= 'A' && s.[0] <= 'Z') || (s.[0] >= 'a' && s.[0] <= 'z'))
   && s.[1] = ':' && (s.[2] = '\\' || s.[2] = '/'))
  || starts_with "\\\\" s

(* Split on [sep], resolving "." and ".." lexically (path.resolve /
   path.relative semantics for the shapes the tests exercise). *)
let normalize_segments ~windows segments =
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with
        | _ :: tail -> go tail rest
        | [] -> go [] rest)
    | seg :: rest -> go (seg :: acc) rest
  in
  let _ = windows in
  go [] segments

let split_path ~windows s =
  let sep = if windows then '\\' else '/' in
  let s = if windows then replace_all ~pattern:"/" ~with_:"\\" s else s in
  String.split_on_char sep s

let join_path ~windows segments =
  String.concat (if windows then "\\" else "/") segments

(* Absolute form: root prefix + normalized segments. *)
let absolute_parts ~windows s =
  if windows then
    let drive =
      if String.length s >= 2 && s.[1] = ':' then String.sub s 0 2 else ""
    in
    let rest =
      if drive = "" then s
      else String.sub s 2 (String.length s - 2)
    in
    (drive, normalize_segments ~windows (split_path ~windows rest))
  else ("", normalize_segments ~windows (split_path ~windows s))

let is_absolute ~windows s =
  if windows then windows_path s || starts_with "\\" s
  else starts_with "/" s

let resolve_path ~windows ~base input =
  if is_absolute ~windows input then absolute_parts ~windows input
  else
    let root, base_segments = absolute_parts ~windows base in
    ( root,
      normalize_segments ~windows
        (base_segments @ split_path ~windows input) )

let relative_segments from_segments to_segments =
  let rec common a b =
    match (a, b) with
    | x :: xs, y :: ys when x = y -> common xs ys
    | _ -> (a, b)
  in
  let from_rest, to_rest = common from_segments to_segments in
  List.map (fun _ -> "..") from_rest @ to_rest

let abbreviate_home ~home input =
  if home = "" then input
  else
    let windows = windows_path home in
    let home_root, home_segments = absolute_parts ~windows home in
    let input_root, input_segments = absolute_parts ~windows input in
    if home_root <> input_root then input
    else
      let relative = relative_segments home_segments input_segments in
      match relative with
      | [] -> "~"
      | ".." :: _ -> input
      | _ -> "~/" ^ String.concat "/" relative

let format_path ?home ?(forward_slashes = false) ~base input =
  match input with
  | None | Some "" -> ""
  | Some input ->
      let windows = windows_path base in
      if (not windows) && windows_path input then
        if forward_slashes then replace_all ~pattern:"\\" ~with_:"/" input
        else input
      else
        let root, absolute = resolve_path ~windows ~base input in
        let _, base_segments = absolute_parts ~windows base in
        let relative = relative_segments base_segments absolute in
        let absolute_string =
          if windows then root ^ "\\" ^ join_path ~windows absolute
          else "/" ^ join_path ~windows absolute
        in
        let formatted =
          match relative with
          | [] -> "."
          | ".." :: _ -> (
              match home with
              | Some home -> abbreviate_home ~home absolute_string
              | None -> absolute_string)
          | _ -> join_path ~windows relative
        in
        if forward_slashes then
          replace_all ~pattern:"\\" ~with_:"/" formatted
        else formatted

(* --- util/filetype.ts (extension table transcribed) --- *)

let language_extensions =
  [
    (".abap", "abap"); (".bat", "bat"); (".bib", "bibtex");
    (".bibtex", "bibtex"); (".clj", "clojure"); (".cljs", "clojure");
    (".cljc", "clojure"); (".edn", "clojure");
    (".coffee", "coffeescript"); (".c", "c"); (".cpp", "cpp");
    (".cxx", "cpp"); (".cc", "cpp"); (".c++", "cpp"); (".cppm", "cpp");
    (".ccm", "cpp"); (".cxxm", "cpp"); (".c++m", "cpp");
    (".ixx", "cpp"); (".cs", "csharp"); (".csx", "csharp");
    (".css", "css"); (".d", "d"); (".pas", "pascal");
    (".pascal", "pascal"); (".diff", "diff"); (".patch", "diff");
    (".dart", "dart"); (".dockerfile", "dockerfile");
    (".ex", "elixir"); (".exs", "elixir"); (".erl", "erlang");
    (".ets", "typescript"); (".hrl", "erlang"); (".fs", "fsharp");
    (".fsi", "fsharp"); (".fsx", "fsharp"); (".fsscript", "fsharp");
    (".gitcommit", "git-commit"); (".gitrebase", "git-rebase");
    (".go", "go"); (".groovy", "groovy"); (".gleam", "gleam");
    (".hbs", "handlebars"); (".handlebars", "handlebars");
    (".hs", "haskell"); (".lhs", "haskell"); (".html", "html");
    (".htm", "html"); (".ini", "ini"); (".java", "java");
    (".jl", "julia"); (".js", "javascript"); (".kt", "kotlin");
    (".kts", "kotlin"); (".jsx", "javascriptreact"); (".json", "json");
    (".tex", "latex"); (".latex", "latex"); (".less", "less");
    (".lua", "lua"); (".makefile", "makefile");
    ("makefile", "makefile"); (".md", "markdown");
    (".markdown", "markdown"); (".m", "objective-c");
    (".mm", "objective-cpp"); (".pl", "perl"); (".pm", "perl");
    (".pm6", "perl6"); (".php", "php"); (".ps1", "powershell");
    (".psm1", "powershell"); (".pug", "jade"); (".jade", "jade");
    (".py", "python"); (".r", "r"); (".cshtml", "razor");
    (".razor", "razor"); (".rb", "ruby"); (".rake", "ruby");
    (".gemspec", "ruby"); (".ru", "ruby"); (".erb", "erb");
    (".html.erb", "erb"); (".js.erb", "erb"); (".css.erb", "erb");
    (".json.erb", "erb"); (".rs", "rust"); (".scss", "scss");
    (".sass", "sass"); (".scala", "scala"); (".shader", "shaderlab");
    (".sh", "bash"); (".bash", "bash"); (".zsh", "bash");
    (".ksh", "bash"); (".sql", "sql"); (".svelte", "svelte");
    (".swift", "swift"); (".ts", "typescript");
    (".tsx", "typescriptreact"); (".mts", "typescript");
    (".cts", "typescript"); (".mtsx", "typescriptreact");
    (".ctsx", "typescriptreact"); (".xml", "xml"); (".xsl", "xsl");
    (".yaml", "yaml"); (".yml", "yaml"); (".mjs", "javascript");
    (".cjs", "javascript"); (".vue", "vue"); (".zig", "zig");
    (".zon", "zig"); (".astro", "astro"); (".ml", "ocaml");
    (".mli", "ocaml"); (".tf", "terraform");
    (".tfvars", "terraform-vars"); (".hcl", "hcl"); (".nix", "nix");
    (".typ", "typst"); (".typc", "typst");
  ]

let filetype = function
  | None | Some "" -> Some "none"
  | Some input ->
      let base =
        match String.rindex_opt input '/' with
        | Some i -> String.sub input (i + 1) (String.length input - i - 1)
        | None -> input
      in
      (* path.extname: last dot, not at position 0 *)
      let ext =
        match String.rindex_opt base '.' with
        | Some i when i > 0 ->
            String.sub base i (String.length base - i)
        | _ -> base
      in
      (match List.assoc_opt ext language_extensions with
       | Some ("typescriptreact" | "javascriptreact" | "javascript") ->
           Some "typescript"
       | other -> other)

(* --- util/marquee.ts --- *)

let marquee_gap = " · "
let marquee_cycle_width value = string_width (value ^ marquee_gap)
let marquee_overflows value width = string_width value > width

type marquee_part = { value : string; separator : bool }

let marquee_text_parts value width offset =
  if width <= 0 then []
  else if string_width value <= width || offset <= 0 then
    List.map
      (fun value -> { value; separator = false })
      (graphemes (take_width value width))
  else
    let loop =
      List.map (fun value -> { value; separator = false }) (graphemes value)
      @ List.map
          (fun value -> { value; separator = value = "·" })
          (graphemes marquee_gap)
    in
    let cursor = offset mod marquee_cycle_width value in
    let parts = loop @ loop in
    let start =
      let rec go index width = function
        | [] -> index
        | part :: rest ->
            if width >= cursor then index
            else go (index + 1) (width + string_width part.value) rest
      in
      go 0 0 parts
    in
    let rec visible count used = function
      | [] -> count
      | part :: rest ->
          let next = string_width part.value in
          if used + next > width then count
          else visible (count + 1) (used + next) rest
    in
    let rest = List.filteri (fun i _ -> i >= start) parts in
    let count = visible 0 0 rest in
    List.filteri (fun i _ -> i < count) rest

let marquee_text value width offset =
  String.concat ""
    (List.map (fun part -> part.value) (marquee_text_parts value width offset))

(* --- util/connected-provider.ts --- *)

let has_connected_provider ~integration_connection_counts ~provider_ids
    ~models =
  List.exists (fun count -> count > 0) integration_connection_counts
  || List.exists
       (fun (provider_id, status) ->
         provider_id <> "opencode" && status <> Some "deprecated"
         && List.mem provider_id provider_ids)
       models

(* --- util/model.ts --- *)

type model_ref = {
  provider_id : string;
  model_id : string;
  variant : string option;
}

let parse_model value =
  match String.split_on_char '/' value with
  | [] -> { provider_id = ""; model_id = ""; variant = None }
  | provider_id :: rest ->
      { provider_id; model_id = String.concat "/" rest; variant = None }

let format_model_ref model =
  String.concat "/"
    (model.provider_id :: model.model_id
    :: (match model.variant with Some v -> [ v ] | None -> []))

let switch_label ?models ?previous model =
  match previous with
  | Some prev
    when prev.provider_id = model.provider_id
         && prev.model_id = model.model_id ->
      "Switched variant to " ^ Option.value model.variant ~default:"default"
  | _ -> (
      let display =
        match models with
        | None -> None
        | Some models ->
            List.find_map
              (fun (provider_id, id, name) ->
                if provider_id = model.provider_id && id = model.model_id
                then Some name
                else None)
              models
      in
      match display with
      | None -> "Switched model to " ^ format_model_ref model
      | Some name ->
          let variant =
            match model.variant with
            | Some v when v <> "default" -> " (" ^ v ^ ")"
            | _ -> ""
          in
          "Switched model to " ^ name ^ variant)

(* --- util/session.ts --- *)

type session_node = { id : string; parent_id : string option }

let session_family sessions session_id =
  let by_id id = List.find_opt (fun s -> s.id = id) sessions in
  match by_id session_id with
  | None -> []
  | Some current ->
      let children parent_id =
        List.filter (fun s -> s.parent_id = Some parent_id) sessions
      in
      let rec root session =
        match session.parent_id with
        | Some parent -> (
            match by_id parent with
            | Some parent -> root parent
            | None -> session)
        | None -> session
      in
      let rec walk parent_id ancestors =
        let group = children parent_id in
        let total = List.length group in
        List.concat
          (List.mapi
             (fun index session ->
               let last = index = total - 1 in
               let prefix =
                 match ancestors with
                 | [] -> ""
                 | _ :: rest ->
                     String.concat ""
                       (List.map
                          (fun ancestor -> if ancestor then "   " else "│  ")
                          rest)
                     ^ if last then "└─ " else "├─ "
               in
               (session, prefix) :: walk session.id (ancestors @ [ last ]))
             group)
      in
      walk (root current).id []

type job = {
  kind : string;
  job_id : string;
  session_id : string;
  child_session_id : string option;
  title : string option;
}

let owned_jobs jobs session_id parent_id =
  List.filter
    (fun job ->
      let start =
        if job.kind = "subagent" then job.child_session_id
        else Some job.session_id
      in
      let rec go seen current =
        match current with
        | None -> false
        | Some current ->
            if current = session_id then true
            else if List.mem current seen then false
            else
              let next =
                match parent_id current with
                | Some _ as parent -> parent
                | None ->
                    if
                      job.kind = "subagent"
                      && Some current = job.child_session_id
                    then Some job.session_id
                    else None
              in
              go (current :: seen) next
      in
      go [] start)
    jobs

(* [codes] are the completed execute-tool code inputs whose metadata
   jobID matches, in message order (scriptLabel takes the last). *)
let script_label codes job =
  let line =
    match List.rev codes with
    | [] -> None
    | code :: _ ->
        String.split_on_char '\n' code
        |> List.map String.trim
        |> List.find_opt (fun item -> item <> "")
  in
  match line with
  | Some line -> line
  | None -> Option.value job.title ~default:"Script"

let format_context_usage tokens percent =
  let value = locale_number (float_of_int tokens) in
  match percent with
  | None -> value
  | Some percent -> Printf.sprintf "%s (%d%%)" value percent

(* --- util/diff.ts splitAddedPatch --- *)

type added_patch_chunk = {
  patch : string;
  lines : string list;
  rows : int;
}

let split_added_patch patch size =
  (* find "@@ -0,0 +1,N @@" header line *)
  let lines_all = String.split_on_char '\n' patch in
  let rec find_header index = function
    | [] -> None
    | line :: rest ->
        if starts_with "@@ -0,0 +1," line then
          let after = String.sub line 11 (String.length line - 11) in
          match String.index_opt after ' ' with
          | Some i -> (
              match int_of_string_opt (String.sub after 0 i) with
              | Some count -> Some (index, count)
              | None -> find_header (index + 1) rest)
          | None -> find_header (index + 1) rest
        else find_header (index + 1) rest
  in
  match find_header 0 lines_all with
  | None -> None
  | Some (header_index, count) ->
      let body =
        List.filteri (fun i _ -> i > header_index) lines_all
      in
      let body =
        match List.rev body with
        | "" :: rest -> List.rev rest
        | _ -> body
      in
      let marker, body =
        match List.rev body with
        | last :: rest when starts_with "\\ No newline at end of file" last
          ->
            (Some last, List.rev rest)
        | _ -> (None, body)
      in
      if
        List.length body <> count
        || List.exists (fun line -> not (starts_with "+" line)) body
      then None
      else
        let prefix_lines =
          List.filteri (fun i _ -> i < header_index) lines_all
        in
        let prefix =
          match prefix_lines with
          | [] -> ""
          | _ -> String.concat "\n" prefix_lines ^ "\n"
        in
        let chunks = (count + size - 1) / size in
        Some
          (List.init chunks (fun index ->
               let start = index * size in
               let slice =
                 List.filteri
                   (fun i _ -> i >= start && i < start + size)
                   body
               in
               {
                 patch =
                   prefix
                   ^ Printf.sprintf "@@ -0,0 +%d,%d @@\n" (start + 1)
                       (List.length slice)
                   ^ String.concat "\n" slice
                   ^
                   (match marker with
                    | Some marker when start + size >= count ->
                        "\n" ^ marker
                    | _ -> "");
                 lines = slice;
                 rows = List.length slice;
               }))

(* --- util/permission.ts (presentation subset) --- *)

type permission_presentation = {
  icon : string;
  title : string;
  lines : string list;
}

let wildcard_directory value =
  match String.index_opt value '*' with
  | None -> value
  | Some wildcard ->
      let prefix = String.sub value 0 wildcard in
      let all_slashes =
        prefix <> ""
        && String.for_all (fun c -> c = '\\' || c = '/') prefix
      in
      let drive_root =
        String.length prefix = 3
        && prefix.[1] = ':'
        && (prefix.[2] = '\\' || prefix.[2] = '/')
      in
      if all_slashes || drive_root then prefix
      else
        let len = ref (String.length prefix) in
        while
          !len > 0 && (prefix.[!len - 1] = '\\' || prefix.[!len - 1] = '/')
        do
          decr len
        done;
        String.sub prefix 0 !len

let permission_presentation ~action ~resources ~metadata =
  let meta key = Option.value (List.assoc_opt key metadata) ~default:"" in
  match action with
  | "external_directory" ->
      let raw =
        match (meta "parentDir", meta "filepath", resources) with
        | "", "", first :: _ -> first
        | "", filepath, _ when filepath <> "" -> filepath
        | parent_dir, _, _ -> parent_dir
      in
      {
        icon = "←";
        title = "Access external directory " ^ wildcard_directory raw;
        lines = List.map (fun item -> "- " ^ item) resources;
      }
  | "webfetch" ->
      let url = meta "url" in
      {
        icon = "%";
        title = "WebFetch " ^ url;
        lines = (if url = "" then [] else [ "URL: " ^ url ]);
      }
  | "websearch" ->
      let query = meta "query" in
      {
        icon = "◈";
        title =
          (if query = "" then "Web Search"
           else "Web Search \"" ^ query ^ "\"");
        lines = (if query = "" then [] else [ "Query: " ^ query ]);
      }
  | "artifact_publish" ->
      {
        icon = "↑";
        title =
          Printf.sprintf "Publish \"%s\" to %s (%s)" (meta "title")
            (meta "destination") (meta "visibility");
        lines = [];
      }
  | "doom_loop" ->
      {
        icon = "⟳";
        title = "Continue after repeated failures";
        lines = [ "This keeps the session running despite repeated failures." ];
      }
  | "shell" ->
      {
        icon = "#";
        title = "Shell command";
        lines = List.map (fun item -> "- " ^ item) resources;
      }
  | _ ->
      {
        icon = "⚙";
        title = "Call tool " ^ action;
        lines = [ "Tool: " ^ action ];
      }

let permission_always_lines ~action ~save =
  match save with
  | [ "*" ] ->
      [ Printf.sprintf "This will always allow %s for this project." action ]
  | _ ->
      "This will always allow the following patterns for this project."
      :: List.map (fun item -> "- " ^ item) save

let permission_option_label = function
  | "once" -> "Allow once"
  | "always" -> "Always allow"
  | "reject" -> "Reject"
  | "confirm" -> "Confirm"
  | _ -> "Cancel"

(* routes/session/permission.ts permissionSemanticLabel *)
let permission_semantic_label action title =
  "Permission required: "
  ^ (match title with Some title when title <> "" -> title | _ -> action)

(* --- util/error-details.ts --- *)

let error_details ~title ~error ?context ?diagnostic_ref () =
  let text =
    String.concat "\n"
      ([ title ]
      @ (match context with Some context -> [ context ] | None -> [])
      @ [ "Error: " ^ error ]
      @ (match diagnostic_ref with
         | Some ref_ -> [ "Reference: " ^ ref_ ]
         | None -> []))
  in
  let prompt =
    String.concat "\n\n"
      ([
         "Investigate why this OpenCode component failed in the current \
          project.";
         text;
       ]
      @ (match diagnostic_ref with
         | Some ref_ ->
             [
               Printf.sprintf
                 "Find the server log entry matching reference %s and \
                  inspect its original cause. If the server logs are not \
                  accessible from this session, say so and ask for the \
                  matching log entry; do not infer the cause from the \
                  reference alone."
                 ref_;
             ]
         | None -> [])
      @ [
          "Inspect the relevant project and global OpenCode \
           configuration, startup or loading behavior, required \
           environment variables or credentials, dependencies, and logs. \
           Identify the root cause and recommend a fix. Do not expose \
           credentials.";
        ])
  in
  (text, prompt)

(* --- util/presentation.ts epilogue rows (wordmark omitted) --- *)

let epilogue_rows ?session ?updated_version () =
  match (session, updated_version) with
  | None, None -> None
  | _ ->
      let update =
        match updated_version with
        | Some version -> [ "  Run opencode to use " ^ version ]
        | None -> []
      in
      let session_rows =
        match session with
        | Some (title, session_id) ->
            [
              "  Session   " ^ title;
              "  Continue  opencode -s " ^ session_id;
            ]
        | None -> []
      in
      Some (update @ session_rows)

(* --- util/collapse-tool-output.ts collapseToolOutput --- *)

let collapse_tool_output output max_lines max_chars =
  let lines = String.split_on_char '\n' output in
  let char_count = List.length (codepoints output) in
  if List.length lines <= max_lines && char_count <= max_chars then
    (output, false)
  else
    let visible = List.filteri (fun i _ -> i < max_lines) lines in
    let visible =
      if List.length lines > max_lines && visible <> [] then
        List.mapi
          (fun i line ->
            if i = List.length visible - 1 then line ^ "…" else line)
          visible
      else visible
    in
    let preview = String.concat "\n" visible in
    let preview_chars = codepoints preview in
    if List.length preview_chars > max_chars then
      ( String.concat ""
          (List.filteri
             (fun i _ -> i < max 0 (max_chars - 1))
             (List.map snd preview_chars))
        ^ "…",
        true )
    else (preview, true)

(* --- prompt/parse.ts --- *)

type file_line_range = {
  base : string;
  line_range : (int * int option) option;
}

let parse_file_line_range input =
  match String.rindex_opt input '#' with
  | None -> { base = input; line_range = None }
  | Some hash when hash <= 0 -> { base = input; line_range = None }
  | Some hash ->
      let tail =
        String.sub input (hash + 1) (String.length input - hash - 1)
      in
      let digits s =
        s <> ""
        && String.for_all (fun c -> c >= '0' && c <= '9') s
      in
      let parsed =
        match String.split_on_char '-' tail with
        | [ start ] when digits start ->
            let start = int_of_string start in
            Some (start, Some start)
        | [ start; "" ] when digits start ->
            Some (int_of_string start, None)
        | [ start; end_ ] when digits start && digits end_ ->
            let start = int_of_string start in
            let end_ = int_of_string end_ in
            Some (start, if end_ >= start then Some end_ else None)
        | _ -> None
      in
      (match parsed with
       | None -> { base = input; line_range = None }
       | Some range ->
           {
             base = String.sub input 0 hash;
             line_range = Some range;
           })

let strip_file_line_range input = (parse_file_line_range input).base

(* Default separator is space/tab/newline; [any_whitespace] widens it
   to all \s (the frontend-specific separator argument). *)
let parse_slash_head ?(any_whitespace = false) text =
  if not (starts_with "/" text) then None
  else
    let is_sep c =
      c = ' ' || c = '\t' || c = '\n'
      || (any_whitespace && (c = '\r' || c = '\x0B' || c = '\x0C'))
    in
    let rec find i =
      if i >= String.length text then None
      else if is_sep text.[i] then Some i
      else find (i + 1)
    in
    match find 1 with
    | None ->
        Some
          ( String.sub text 1 (String.length text - 1),
            "",
            String.length text )
    | Some split ->
        Some
          ( String.sub text 1 (split - 1),
            String.sub text (split + 1) (String.length text - split - 1),
            split )

(* --- prompt/traits.ts --- *)

let prompt_traits ~mode ~autocomplete_visible =
  let capture =
    if mode = "normal" then
      Some
        (if autocomplete_visible then
           [ "escape"; "navigate"; "submit"; "tab" ]
         else [ "tab" ])
    else None
  in
  let status = if mode = "shell" then Some "SHELL" else None in
  (capture, status)
