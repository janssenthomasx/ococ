(* wrap_styled segment representation regression.
   Golden outputs captured from the per-character atom
   implementation before the rewrite: rendering must stay
   byte-identical while a 2MB paragraph/single word no
   longer allocates ~885MB / peaks at 275MB RSS. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_wrapmem: " ^ name)

let cases =
  [
    (10, "hello world foo bar baz", [ "hello"; "world foo"; "bar baz" ]);
    (10, "abcdefghijklmnop rest", [ "abcdefghij"; "klmnop"; "rest" ]);
    (10, "\027[31mabcdefghijklmnop\027[0m rest here", [ "\027[31mabcdefghij\027[0m"; "\027[31mklmnop\027[0m"; "rest here" ]);
    (10, "\027[31mhello\027[0m world foo", [ "\027[31mhello\027[0m"; "world foo" ]);
    (10, "  leading  and   trailing  ", [ "leading"; "and"; "trailing" ]);
    (10, "", [ "" ]);
    (10, "     ", [ "" ]);
    (10, "\027[31m\027[0m", [ "\027[31m\027[0m" ]);
    (10, "\027[31m \027[0m x", [ "\027[31m \027[0m x" ]);
    (20, "see https://example.com/some/very/long/path here ok", [ "see https://example."; "com/some/very/long/p"; "ath here ok" ]);
    (10, "\228\189\160\229\165\189\228\184\150\231\149\140\228\189\160\229\165\189\228\184\150\231\149\140\228\189\160\229\165\189", [ "\228\189\160\229\165\189\228\184\150\231\149\140\228\189\160"; "\229\165\189\228\184\150\231\149\140\228\189\160\229\165\189" ]);
    (10, "e\204\129e\204\129e\204\129e\204\129e\204\129e\204\129 word", [ "e\204\129e\204\129e\204\129e\204\129e\204\129e\204\129"; "word" ]);
    (5, "a\240\159\145\168\226\128\141\240\159\145\169b c", [ "a\240\159\145\168\226\128\141"; "\240\159\145\169b c" ]);
    (5, "\240\159\135\186\240\159\135\184\240\159\135\186\240\159\135\184 x", [ "\240\159\135\186\240\159\135\184"; "\240\159\135\186\240\159\135\184 x" ]);
    (5, "1\239\184\143\226\131\1632\239\184\143\226\131\1633 x", [ "1\239\184\143\226\131\1632\239\184\143"; "\226\131\1633 x" ]);
    (10, "a\tb c\td e", [ "a\tb c\td e" ]);
    (10, "0123456789 0123456789", [ "0123456789"; "0123456789" ]);
    (1, "\228\189\160\229\165\189a", [ "\228\189\160"; "\229\165\189"; "a" ]);
    (10, "ab\027[31mcd\027[0mef gh ij", [ "ab\027[31mcd\027[0mef gh"; "ij" ]);
    (10, "ab\027[31m\027[1mcd efgh ijkl", [ "ab\027[31m\027[1mcd efgh"; "ijkl" ]);
    (10, "abc\027[31", [ "abc\027[31" ]);
    (10, "abc\255\254def ghi", [ "abc\255\254def"; "ghi" ]);
    (10, "line1\nline2 more words here", [ "line1\nline"; "2 more"; "words here" ]);
    (3, "\027[31mabcdef\027[0m", [ "\027[31mabc\027[0m"; "\027[31mdef\027[0m" ]);
    (10, "word \027[31m\027[0m word2", [ "word \027[31m\027[0m"; "word2" ]);
    (7, "aaa bbb ccc ddd", [ "aaa bbb"; "ccc ddd" ]);
    (10, "https://x.co/a", [ "https://x."; "co/a" ]);
    (10, "go https://x.co/abcdefghij end", [ "go https:/"; "/x.co/abcd"; "efghij end" ]);
  ]

let () =
  List.iteri
    (fun i (w, s, expected) ->
      check
        (Printf.sprintf "golden case %d" i)
        (Tui_message.wrap_styled w s = expected))
    cases;
  let para =
    let buf = Buffer.create (2 * 1024 * 1024) in
    while Buffer.length buf < 2 * 1024 * 1024 do
      Buffer.add_string buf "the quick brown fox jumps over the lazy dog. "
    done;
    Buffer.contents buf
  in
  Gc.compact ();
  let before = Gc.allocated_bytes () in
  let lines = Tui_message.wrap_styled 100 para in
  let alloc = Gc.allocated_bytes () -. before in
  check "para line count" (List.length lines = 21184);
  check "para alloc bound" (alloc < 60. *. 1048576.);
  let word = String.make (2 * 1024 * 1024) 'x' in
  Gc.compact ();
  let before = Gc.allocated_bytes () in
  let lines = Tui_message.wrap_styled 100 word in
  let alloc = Gc.allocated_bytes () -. before in
  check "word line count" (List.length lines = 20972);
  check "word alloc bound" (alloc < 20. *. 1048576.);
  check "word chunk width"
    (List.for_all (fun l -> String.length l <= 100) lines);
  print_endline "test_wrapmem ok"
