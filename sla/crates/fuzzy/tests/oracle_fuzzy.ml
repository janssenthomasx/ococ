(* Differential oracle for the fuzzy crate: runs the real
   lib/fuzzy.ml (oracle_src/, with verbatim Fuzzy_accents
   and the Tui_util.decode extract) over the shared corpus
   and dumps every observable result. fuzzy_harness.sla
   mirrors this file case for case. Floats print as signed
   i64 bit patterns (NaN canonicalized to "nan"). *)

let bits f =
  if Float.is_nan f then "nan"
  else Int64.to_string (Int64.bits_of_float f)

let ints xs = String.concat "," (List.map string_of_int xs)
let iarr a = ints (Array.to_list a)
let bytes s =
  ints (List.init (String.length s) (fun i -> Char.code s.[i]))
let strs xs = String.concat ";" (List.map (fun s -> "[" ^ bytes s ^ "]") xs)
let bools xs =
  String.concat "," (List.map (fun b -> if b then "1" else "0") xs)

(* Normalized/denormalized scores go through libm exp/log/pow
   here and x87 sa_math_* in SLA; the two can differ by a few
   ulp (see GAPS AE4-fuzzy-2), so those values print quantized
   to 1e-12 (raw algorithm scores print exact bits). *)
let bits_norm f =
  if Float.is_nan f then "nan"
  else if Float.abs f <= 10.0 then
    "q" ^ Int64.to_string (Int64.of_float (Float.round (f *. 1e12)))
  else if Float.is_infinite f then bits f
  else
    let frac, e = Float.frexp (Float.abs f) in
    Printf.sprintf "q%s%Lde%d" (if f < 0.0 then "-" else "")
      (Int64.of_float (Float.round (frac *. 2.0 *. 1e12))) (e - 1)

let of_bytes bs =
  let b = Bytes.create (List.length bs) in
  List.iteri (fun i v -> Bytes.set b i (Char.chr v)) bs;
  Bytes.to_string b

(* Shared corpus; index order mirrors the SLA harness. *)
let corpus =
  [ ""; "a"; "A"; "abc"; "ABC"; "AbC"; "fooBar"; "FooBarBaz";
    "foo bar baz"; "foo  bar"; " foo bar "; "foobar"; "fbr";
    "src/main.ml"; "src/lib/fuzzy.ml"; "README.md"; "read-me";
    "read_me"; "ReadMe"; "a b c"; "aa bb aa"; "hello world";
    "HelloWorld"; "hello-world"; "h"; "xyz"; "0123456789";
    "a1b2c3"; "1a"; "_private"; ".hidden"; "a.b.c.d";
    "camelCaseString"; "PascalCaseString"; "snake_case_string";
    "kebab-case-string"; "UPPER_SNAKE"; "mixedCASE123";
    "caf\195\169"; "na\195\175ve"; "r\195\169sum\195\169";
    "\195\134sop"; "\197\147uvre"; "\197\129\195\179d\197\186";
    "\196\176stanbul"; "\206\145\206\146\206\147";
    "\206\177\206\178\206\179";
    "\208\159\208\160\208\152\208\146\208\149\208\162";
    "\208\191\209\128\208\184\208\178\208\181\209\130";
    "\239\188\161\239\188\162\239\188\163";
    "\239\189\129\239\189\130\239\189\131";
    "\239\188\145\239\188\146\239\188\147";
    "\197\184"; "\226\132\170"; "\226\132\171"; "\195\159";
    "\240\159\152\128"; "a\240\159\152\128b";
    "\240\159\135\186\240\159\135\184";
    "abcdefghijklmnopqrstuvwxyz0123456789";
    "AaBbCcDdEeFfGgHhIiJjKkLlMmNnOoPpQqRrSsTtUuVvWwXxYyZz";
    "a b c d e f g h i j k l m n o p q r s t u v w x y z aa";
    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaab";
    "xabc abc"; "zabcYabc"; "foobar foo bar"; "foo bar foo";
    "the quick brown fox jumps over the lazy dog";
    "TheQuickBrownFox"; "test"; "testing"; "tester"; "contest";
    "attest"; "a\tb\nc"; "\t abc \n"; "a\194\160b";
    "\239\187\191abc"; "a\227\128\128b"; "a\226\128\168b";
    "   "; "\t\n"; "a a a"; "ab ab ab"; "zz top"; "top zz";
    "file.txt"; "file1.txt"; "file10.txt"; "file2.txt";
    "index.html"; "index.js"; "main.rs"; "main.ml"; "lib.rs";
    "src/index.ts"; "src/lib/index.ts"; "package.json";
    "tsconfig.json"; "node_modules"; ".gitignore"; "LICENSE";
    "Cargo.toml"; "dune-project"; "opam"; "Makefile";
    "foo/bar/baz/qux"; "aXbXcXdXe"; "ace"; "abcde";
    "edcba"; "zyxwv"; "qwerty"; "asdfgh"; "zxcvbn";
    of_bytes [ 99; 97; 102; 101; 204; 129 ];
    of_bytes [ 255; 97; 128; 98 ];
    of_bytes [ 97; 195 ];
    of_bytes [ 192; 175; 97 ];
    of_bytes [ 237; 160; 128; 97 ];
    of_bytes [ 0; 97; 0; 98 ];
    of_bytes [ 240; 159; 152 ];
    of_bytes [ 244; 144; 128; 128 ];
    of_bytes [ 224; 128; 128 ];
    of_bytes [ 226; 130 ];
    "e\204\129e\204\128"; "\204\128\204\129\204\130";
    "Ångström"; "Zürich"; "München"; "São Paulo";
    "Æthel"; "Œuvre"; "ﬁle"; "ﬀ";
    "ﬀﬀ"; "ＡＢＣ"; "ｱｲｳ"; "ｶﾀｶﾅ";
    "don't"; "it's"; "\"quoted\""; "(paren)"; "[bracket]";
    "{brace}"; "a+b"; "a=b"; "a<b>c"; "a|b"; "a~b"; "a$b";
    "a#b"; "a@b"; "a%b"; "a^b"; "a&b"; "a*b"; "a(b)c";
    "a,b;c:d"; "a?b!c"; "a'b"; "a`b"; "a\\b"; "a/b";
    " space"; "space "; "  both  "; "-dash"; "_under";
    ".dot"; "9lives"; "42"; "3.14"; "v1.2.3"; "1.0.0-alpha" ]

let searches =
  [ ""; "a"; "abc"; "ABC"; "fb"; "fbr"; "foo"; "foo bar";
    "bar foo"; "foo foo"; "hello"; "hw"; "h w"; "src"; "main";
    "ml"; "read"; "rm"; "test"; "tst"; "xyz"; "z"; "aa"; "aaa";
    "a b"; "b a"; "a b c"; "c b a"; "quick fox"; "the fox";
    "caf\195\169"; "cafe"; "resume"; "aesop"; "oeuvre";
    "\206\177\206\178"; "\208\191\209\128"; "istanbul";
    "\196\176"; "file"; "file.txt"; "index"; "json"; "toml";
    "camel"; "ccs"; "snake"; "kebab"; "upper"; "123"; "a1";
    "1"; "ace"; "abcde"; "edc"; "qwerty"; "asdf"; "top";
    "zz"; "  foo   bar  "; "\tfoo\tbar\n"; "foo\tbar";
    "a\194\160b"; "\240\159\152\128"; "angstrom"; "zurich";
    "munchen"; "sao"; "don't"; "quoted"; "paren"; "a+b";
    "v1"; "3.14"; "9"; "lives"; "space"; "dash"; "under";
    "dot"; "git"; "license"; "cargo"; "dune"; "make";
    "node"; "modules"; "tsconfig"; "package"; "lib";
    "fuzzy"; "fzy"; "qux"; "baz"; "over lazy"; "dog";
    "AaBb"; "abcdefghijklmnopqrstuvwxyz"; "aaaaab";
    "a a"; "ab ab"; "e"; "\195\169"; "ss"; "\195\159" ]

let () =
  let corpus_a = Array.of_list corpus in
  let searches_a = Array.of_list searches in
  Printf.printf "corpus %d searches %d\n" (Array.length corpus_a)
    (Array.length searches_a);
  (* Per-string leaf surfaces. *)
  Array.iteri
    (fun i s ->
      Printf.printf "s%d bytes [%s]\n" i (bytes s);
      Printf.printf "s%d codepoints [%s]\n" i (ints (Fuzzy.codepoints s));
      Printf.printf "s%d remove_accents [%s]\n" i
        (bytes (Fuzzy.remove_accents s));
      Printf.printf "s%d lower_units [%s]\n" i (iarr (Fuzzy.lower_units s));
      let lower, bitflags, space = Fuzzy.lower_info s in
      Printf.printf "s%d lower_info [%s] %d %d\n" i (iarr lower) bitflags
        (if space then 1 else 0);
      Printf.printf "s%d trim [%s]\n" i (bytes (Fuzzy.trim_js s));
      Printf.printf "s%d split %s\n" i (strs (Fuzzy.split_js_whitespace s));
      let search = Fuzzy.prepare_search s in
      Printf.printf "s%d prep_search [%s] %d %d spaces %s\n" i
        (iarr search.Fuzzy.lower) search.Fuzzy.bitflags
        (if search.Fuzzy.contains_space then 1 else 0)
        (String.concat ";"
           (List.map
              (fun (w : Fuzzy.search) -> "[" ^ iarr w.Fuzzy.lower ^ "]")
              search.Fuzzy.spaces));
      let prepared = Fuzzy.prepare s in
      Printf.printf "s%d prepare [%s] %d next [%s]\n" i
        (iarr prepared.Fuzzy.lower) prepared.Fuzzy.bitflags
        (iarr prepared.Fuzzy.next);
      Printf.printf "s%d next_beginnings [%s]\n" i
        (iarr (Fuzzy.next_beginnings s));
      (* decode at every byte offset *)
      let decodes =
        List.init (String.length s) (fun j ->
            let cp, step = Fuzzy.decode s j in
            Printf.sprintf "%d+%d" cp step)
      in
      Printf.printf "s%d decode %s\n" i (String.concat "," decodes))
    corpus_a;
  (* lowercase_cp sweeps. *)
  let sweep label ranges =
    List.iter
      (fun (lo, hi) ->
        for cp = lo to hi do
          Printf.printf "%s %d [%s]\n" label cp (ints (Fuzzy.lowercase_cp cp))
        done)
      ranges
  in
  sweep "lower"
    [ (0, 600); (880, 1024); (1024, 1152); (7680, 7936);
      (8448, 8528); (65280, 65408); (131072, 131080) ];
  (* is_js_whitespace / is_uppercase_cp over the whole range:
     only the true codepoints print. *)
  let collect f =
    let acc = ref [] in
    for cp = 0 to 0x10FFFF do
      if f cp then acc := cp :: !acc
    done;
    ints (List.rev !acc)
  in
  Printf.printf "js_whitespace [%s]\n" (collect Fuzzy.is_js_whitespace);
  Printf.printf "uppercase [%s]\n" (collect Fuzzy.is_uppercase_cp);
  (* locale_primary sweep. *)
  for cp = 0 to 300 do
    let g, v = Fuzzy.locale_primary cp in
    Printf.printf "primary %d %d %d\n" cp g v
  done;
  List.iter
    (fun cp ->
      let g, v = Fuzzy.locale_primary cp in
      Printf.printf "primary %d %d %d\n" cp g v)
    [ 0x391; 0x3B1; 0x410; 0x430; 0xFF21; 0xFF41; 0x1F600; 0x10FFFF;
      -1; 0xD800 ];
  Printf.printf "locale_symbols [%s]\n" (bytes Fuzzy.locale_symbols);
  (* encode_cp boundaries. *)
  List.iter
    (fun cp ->
      let buf = Buffer.create 8 in
      Fuzzy.encode_cp buf cp;
      Printf.printf "encode %d [%s]\n" cp (bytes (Buffer.contents buf)))
    [ 0; 1; 31; 32; 65; 127; 128; 255; 256; 2047; 2048; 4095;
      65535; 65536; 131072; 0x10FFFF; 0xD800; 0xDFFF; 0xFFFD;
      0x10000; 0x1F600 ];
  (* utf16_units. *)
  List.iter
    (fun cps ->
      Printf.printf "utf16 [%s] -> [%s]\n" (ints cps)
        (iarr (Fuzzy.utf16_units cps)))
    [ []; [ 97 ]; [ 0xFFFF ]; [ 0x10000 ]; [ 0x10FFFF ];
      [ 97; 0x1F600; 98 ]; [ 0xD800; 0xDC00 ]; [ 0; 0; 0 ] ];
  (* find_sub. *)
  let find_cases =
    [ ([| 97; 98; 99; 97; 98; 99 |], [| 98; 99 |], 0);
      ([| 97; 98; 99; 97; 98; 99 |], [| 98; 99 |], 2);
      ([| 97; 98; 99 |], [||], 0);
      ([| 97; 98; 99 |], [||], 5);
      ([| 97; 98; 99 |], [||], 3);
      ([||], [| 97 |], 0);
      ([| 97 |], [| 97; 98 |], 0);
      ([| 97; 98; 99 |], [| 99 |], 3);
      ([| 97; 98; 99 |], [| 97 |], 1);
      ([| 0; 0; 0 |], [| 0; 0 |], 1) ]
  in
  List.iteri
    (fun i (h, n, from) ->
      Printf.printf "find_sub %d %s\n" i
        (match Fuzzy.find_sub h n from with
         | Some v -> "some " ^ string_of_int v
         | None -> "none"))
    find_cases;
  (* normalize / denormalize values. *)
  let values =
    [ 0.0; -0.0; 1.0; 0.5; 0.25; 0.1; 0.9; 0.99; 0.999; 0.001;
      1e-9; 2.0; 100.0; -0.5; -1.0; -2.5; -10.0; -100.0;
      -1000.0; -12345.678; -1e6; -1e100; Float.infinity;
      Float.neg_infinity; Float.nan; 0.04307; 1.0 /. 0.04307;
      5e-324; 1.7976931348623157e308 ]
  in
  List.iteri
    (fun i v ->
      Printf.printf "norm %d %s -> %s\n" i (bits v) (bits_norm (Fuzzy.normalize v));
      Printf.printf "denorm %d %s -> %s\n" i (bits v)
        (bits_norm (Fuzzy.denormalize v));
      Printf.printf "roundtrip %d %s\n" i
        (bits_norm (Fuzzy.denormalize (Fuzzy.normalize v))))
    values;
  for k = 0 to 2000 do
    Printf.printf "norm_int %d %s\n" k
      (bits_norm (Fuzzy.normalize (float_of_int (-k))))
  done;
  for k = 1 to 999 do
    let p = float_of_int k /. 1000.0 in
    Printf.printf "denorm_sweep %d %s %s\n" k
      (bits_norm (Fuzzy.denormalize p))
      (bits_norm (Fuzzy.normalize (Fuzzy.denormalize p)))
  done;
  (* single_score: searches x corpus. *)
  Array.iteri
    (fun si search ->
      Array.iteri
        (fun ti target ->
          Printf.printf "single_score %d %d %s\n" si ti
            (match Fuzzy.single_score search target with
             | Some v -> "some " ^ bits_norm v
             | None -> "none"))
        corpus_a)
    searches_a;
  (* single direct: prepared searches (first 40) x prepared
     corpus (first 60), raw score + indexes. *)
  for si = 0 to 39 do
    let search = Fuzzy.prepare_search searches_a.(si) in
    for ti = 0 to 59 do
      let target = Fuzzy.prepare corpus_a.(ti) in
      Printf.printf "single %d %d %s\n" si ti
        (match Fuzzy.single search.Fuzzy.lower target.Fuzzy.lower target.Fuzzy.next with
         | Some (score, indexes) ->
             Printf.sprintf "some %s [%s]" (bits score) (iarr indexes)
         | None -> "none")
    done
  done;
  (* single on raw unit arrays (edge shapes). *)
  let raw_cases =
    [ ([| 97; 98 |], [| 97; 120; 98 |], [| 3; 3; 3 |]);
      ([| 97; 98 |], [| 120; 97; 98 |], [| 1; 3; 3 |]);
      ([| 97 |], [| 97 |], [| 1 |]);
      ([| 97 |], [| 98; 97 |], [| 2; 2 |]);
      ([||], [| 97 |], [| 1 |]);
      ([| 97 |], [||], [||]);
      ([| 97; 97; 97; 98 |],
       Array.make 40 97,
       Array.init 40 (fun i -> i + 1));
      ([| 97; 98; 99 |],
       [| 120; 97; 98; 99; 32; 97; 98; 99 |],
       [| 1; 5; 5; 5; 5; 8; 8; 8 |]);
      ([| 97; 98 |],
       Array.init 60 (fun i -> if i mod 2 = 0 then 97 else 120),
       Array.init 60 (fun i -> i + 1)) ]
  in
  List.iteri
    (fun i (search, codes, next) ->
      Printf.printf "single_raw %d %s\n" i
        (match Fuzzy.single search codes next with
         | Some (score, indexes) ->
             Printf.sprintf "some %s [%s]" (bits score) (iarr indexes)
         | None -> "none"))
    raw_cases;
  (* spaces / algorithm direct, sentinel partials. *)
  let space_searches =
    [ "foo bar"; "bar foo"; "a b c"; "quick fox"; "foo foo";
      "over lazy"; "a a"; "ab ab"; "the fox"; "h w" ]
  in
  List.iteri
    (fun si search_text ->
      let search = Fuzzy.prepare_search search_text in
      Array.iteri
        (fun ti target_text ->
          let target = Fuzzy.prepare target_text in
          List.iter
            (fun partial_match ->
              let partial =
                Array.init (List.length search.Fuzzy.spaces)
                  (fun j -> 0.25 +. float_of_int j)
              in
              let result =
                Fuzzy.spaces search target partial_match partial
              in
              Printf.printf "spaces %d %d %d %s partial [%s]\n" si ti
                (if partial_match then 1 else 0)
                (match result with
                 | Some v -> "some " ^ bits v
                 | None -> "none")
                (String.concat ","
                   (List.map bits (Array.to_list partial))))
            [ false; true ];
          List.iter
            (fun allow_spaces ->
              List.iter
                (fun partial_match ->
                  let partial =
                    Array.make (List.length search.Fuzzy.spaces) (-7.5)
                  in
                  let result =
                    Fuzzy.algorithm search target allow_spaces
                      partial_match partial
                  in
                  Printf.printf "algorithm %d %d %d %d %s partial [%s]\n"
                    si ti
                    (if allow_spaces then 1 else 0)
                    (if partial_match then 1 else 0)
                    (match result with
                     | Some v -> "some " ^ bits v
                     | None -> "none")
                    (String.concat ","
                       (List.map bits (Array.to_list partial))))
                [ false; true ])
            [ false; true ])
        corpus_a)
    space_searches;
  (* Heap: scripted adds/polls with ties and growth. *)
  let heap_dump label heap =
    let items =
      List.init heap.Fuzzy.len (fun i ->
          let score, index = heap.Fuzzy.items.(i) in
          Printf.sprintf "%s:%d" (bits score) index)
    in
    Printf.printf "heap %s len %d cap %d [%s]\n" label heap.Fuzzy.len
      (Array.length heap.Fuzzy.items) (String.concat "," items)
  in
  let heap = Fuzzy.heap_create () in
  heap_dump "create" heap;
  Printf.printf "heap poll-empty %s\n"
    (match Fuzzy.heap_poll heap with
     | Some _ -> "some"
     | None -> "none");
  for i = 0 to 49 do
    let score = float_of_int ((i * 37) mod 23) -. 11.0 in
    Fuzzy.heap_add heap (score, i);
    if i mod 7 = 3 then begin
      match Fuzzy.heap_poll heap with
      | Some (score, index) ->
          Printf.printf "heap poll %d %s %d\n" i (bits score) index
      | None -> Printf.printf "heap poll %d none\n" i
    end;
    if i mod 10 = 9 then heap_dump (Printf.sprintf "after%d" i) heap
  done;
  heap_dump "filled" heap;
  let draining = ref true in
  while !draining do
    match Fuzzy.heap_poll heap with
    | Some (score, index) ->
        Printf.printf "heap drain %s %d len %d\n" (bits score) index
          heap.Fuzzy.len
    | None ->
        Printf.printf "heap drain none\n";
        draining := false
  done;
  heap_dump "drained" heap;
  (* heap_sift direct: replace root then sift, equal scores. *)
  let heap2 = Fuzzy.heap_create () in
  List.iteri
    (fun i score -> Fuzzy.heap_add heap2 (score, i))
    [ 5.0; 5.0; 5.0; 1.0; 9.0; 5.0; 1.0; 9.0; 5.0 ];
  heap_dump "ties" heap2;
  heap2.Fuzzy.items.(0) <- (7.0, 99);
  Fuzzy.heap_sift heap2;
  heap_dump "sifted" heap2;
  heap2.Fuzzy.items.(0) <- (-100.0, 98);
  Fuzzy.heap_sift heap2;
  heap_dump "sifted2" heap2;
  (* locale_compare / base: all corpus pairs. *)
  Array.iteri
    (fun i a ->
      Array.iteri
        (fun j b ->
          Printf.printf "locale %d %d %d %d\n" i j
            (Fuzzy.locale_compare a b) (Fuzzy.locale_compare_base a b))
        corpus_a)
    corpus_a;
  (* Sorts (stable List.sort vs harness stable insertion). *)
  let indexed = List.mapi (fun i s -> (i, s)) corpus in
  let sorted =
    List.sort (fun (_, a) (_, b) -> Fuzzy.locale_compare a b) indexed
  in
  Printf.printf "locale_sort %s\n" (ints (List.map fst sorted));
  let sorted_base =
    List.sort (fun (_, a) (_, b) -> Fuzzy.locale_compare_base a b) indexed
  in
  Printf.printf "locale_sort_base %s\n" (ints (List.map fst sorted_base));
  (* compare_lists direct. *)
  Printf.printf "compare_lists %d %d %d %d\n"
    (Fuzzy.compare_lists compare [ 1; 2 ] [ 1; 3 ])
    (Fuzzy.compare_lists compare [ 1 ] [ 1; 0 ])
    (Fuzzy.compare_lists compare [] [])
    (Fuzzy.compare_lists compare [ false; true ] [ false; false ]);
  (* go scenarios. *)
  let keysets_a =
    Array.init 40 (fun i -> [ Some corpus_a.(i) ])
  in
  let keysets_b =
    Array.init 20 (fun i ->
        [ Some corpus_a.(i); None; Some corpus_a.(i + 20); Some "" ])
  in
  let keysets_c =
    [| []; [ None ]; [ Some "" ]; [ None; None ]; [ Some "abc" ];
       [ Some ""; Some "abc" ]; [ None; Some "xyz" ]; [];
       [ Some "foo bar" ]; [ Some "a"; Some "b"; Some "c" ] |]
  in
  let keysets_d =
    Array.init 60 (fun i ->
        [ Some (Printf.sprintf "file%d.txt" (i mod 17));
          Some (Printf.sprintf "dir%d" (i mod 5)) ])
  in
  let keysets_e =
    Array.of_list
      (List.map (fun s -> [ Some s ])
         [ "foo bar"; "bar foo"; "foo baz bar"; "quick brown fox";
           "the lazy dog"; "hello world"; "world hello";
           "a b c"; "c b a"; "foo foo foo"; "over the lazy";
           "brown fox jumps" ])
  in
  let score_fn kind param calls scores combined index =
    calls := (scores, combined, index) :: !calls;
    match kind with
    | 0 -> combined
    | 1 -> (match scores with [] -> 0.0 | s :: _ -> s)
    | 2 -> List.fold_left ( +. ) 0.0 scores
    | 3 -> combined *. param
    | 4 -> 0.0
    | 5 -> Float.nan
    | 6 -> if index mod 2 = 0 then combined else 0.0
    | 7 -> param
    | 8 ->
        List.fold_left max Float.neg_infinity scores
    | 9 ->
        (match scores with
         | [] -> Float.neg_infinity
         | s :: rest -> List.fold_left min s rest)
    | 10 -> combined +. param
    | 11 ->
        (match List.rev scores with [] -> 0.0 | s :: _ -> s)
    | _ -> combined
  in
  let run_go label keysets search threshold limit kind param =
    let calls = ref [] in
    let targets = List.init (Array.length keysets) (fun i -> i) in
    let result =
      Fuzzy.go ~threshold ~limit
        ~keys:(fun i -> keysets.(i))
        ~score_fn:(score_fn kind param calls)
        search targets
    in
    Printf.printf "go %s search [%s] threshold %s limit %d kind %d param %s -> [%s] calls %d\n"
      label (bytes search) (bits threshold) limit kind (bits param)
      (ints result) (List.length !calls);
    List.iteri
      (fun i (scores, combined, index) ->
        Printf.printf "go %s call %d index %d combined %s scores [%s]\n"
          label i index (bits_norm combined)
          (String.concat "," (List.map bits_norm scores)))
      (List.rev !calls)
  in
  let go_searches =
    [ "abc"; "foo"; "foo bar"; "bar"; "test"; "a"; ""; "xyz";
      "hello"; "file"; "index"; "quick fox"; "the"; "e" ]
  in
  let thresholds = [ 0.0; 0.5; 0.9; 1.0; 2.0; -1.0; Float.nan;
                     Float.infinity; 0.99; 1e-9 ] in
  let limits = [ 0; 1; 2; 3; 5; 10; -1; max_int; 100 ] in
  let params = [ 0.0; 0.5; 2.0; -1.0; 1.0; Float.nan;
                 Float.infinity; 0.25 ] in
  let sets =
    [ ("a", keysets_a); ("b", keysets_b); ("c", keysets_c);
      ("d", keysets_d); ("e", keysets_e) ]
  in
  List.iteri
    (fun set_i (label, keysets) ->
      List.iteri
        (fun search_i search ->
          let n = set_i * 14 + search_i in
          run_go
            (Printf.sprintf "%s-%d" label search_i)
            keysets search
            (List.nth thresholds (n mod List.length thresholds))
            (List.nth limits ((n / 3) mod List.length limits))
            (n mod 12)
            (List.nth params ((n / 5) mod List.length params)))
        go_searches)
    sets;
  (* go defaults + focused edges. *)
  let calls = ref [] in
  let result =
    Fuzzy.go ~keys:(fun i -> keysets_a.(i))
      ~score_fn:(score_fn 0 0.0 calls) "abc"
      (List.init 40 (fun i -> i))
  in
  Printf.printf "go default -> [%s] calls %d\n" (ints result)
    (List.length !calls);
  run_go "edge-empty-targets" [||] "abc" 0.0 10 0 0.0;
  run_go "edge-empty-search" keysets_a "" 0.0 10 0 0.0;
  run_go "edge-space-search" keysets_e "foo bar" 0.0 2 0 0.0;
  run_go "edge-space-dup" keysets_e "foo foo" 0.0 10 2 0.0;
  run_go "edge-threshold-exact" keysets_c "abc" 1.0 10 0 0.0;
  run_go "edge-limit1-ties" keysets_d "file" 0.0 1 0 0.0;
  run_go "edge-limit3-ties" keysets_d "file" 0.0 3 0 0.0;
  run_go "edge-kind7-inf" keysets_c "abc" 0.0 10 7 Float.infinity;
  run_go "edge-kind7-neg" keysets_c "abc" 0.0 10 7 (-0.5);
  run_go "edge-kind3-zero" keysets_a "abc" 0.0 10 3 0.0;
  Printf.printf "done\n"
