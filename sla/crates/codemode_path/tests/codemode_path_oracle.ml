(* Differential oracle for the codemode_path crate: runs the
   original lib/codemode_path.ml over the same vectors as
   codemode_path_harness.sla. *)

open Codemode_path

let rec render = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> "i:" ^ string_of_int i
  | Message.Float _ -> "f"
  | Message.String s -> "[" ^ s ^ "]"
  | Message.Array items -> "[" ^ String.concat "," (List.map render items) ^ "]"
  | Message.Object fields ->
      "{" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ render v) fields) ^ "}"

let res = function Ok v -> render v | Error e -> "ERR " ^ e
let b = function true -> "true" | false -> "false"

let norm name fl p = Printf.printf "%s [%s]\n" name (normalize fl p)
let join' name fl parts = Printf.printf "%s [%s]\n" name (join fl parts)
let resv name fl base parts = Printf.printf "%s [%s]\n" name (resolve fl ~base parts)
let rel name fl base f t = Printf.printf "%s [%s]\n" name (relative fl ~base f t)
let abs name fl p = Printf.printf "%s %s\n" name (b (is_absolute fl p))
let base' name fl p = Printf.printf "%s [%s]\n" name (basename fl p)
let bases name fl p s = Printf.printf "%s [%s]\n" name (basename fl ~suffix:s p)
let dir name fl p = Printf.printf "%s [%s]\n" name (dirname fl p)
let ext name fl p = Printf.printf "%s [%s]\n" name (extname fl p)
let parse' name fl p = Printf.printf "%s %s\n" name (render (parse fl p))
let fmt name fl fields = Printf.printf "%s [%s]\n" name (format fl fields)
let ns name fl p = Printf.printf "%s [%s]\n" name (to_namespaced fl p)
let glob name fl p pat = Printf.printf "%s %s\n" name (b (matches_glob fl p pat))
let call' name fl base fn arg = Printf.printf "%s %s\n" name (res (call fl ~base fn arg))

let s x = Message.String x
let arr xs = Message.Array xs
let obj fs = Message.Object fs

let () =
  (* posix normalize *)
  norm "pn1" Posix "/a/b/../c";
  norm "pn2" Posix "a/./b//c/";
  norm "pn3" Posix "";
  norm "pn4" Posix "/";
  norm "pn5" Posix "..";
  norm "pn6" Posix "../..";
  norm "pn7" Posix "/..";
  norm "pn8" Posix "a/../../b";
  norm "pn9" Posix "./";
  norm "pn10" Posix ".";
  norm "pn11" Posix "a/b/";
  norm "pn12" Posix "//a///b";
  norm "pn13" Posix "a/b/../../../c";
  norm "pn14" Posix "..a/..b";
  norm "pn15" Posix "a//";
  (* win32 normalize *)
  norm "wn1" Win32 "C:\\a\\b\\..\\c";
  norm "wn2" Win32 "C:a\\b";
  norm "wn3" Win32 "\\a\\b";
  norm "wn4" Win32 "\\\\server\\share\\a\\..\\b";
  norm "wn5" Win32 "\\\\server\\share";
  norm "wn6" Win32 "\\\\server";
  norm "wn7" Win32 "a/b\\c";
  norm "wn8" Win32 "C:/a/b";
  norm "wn9" Win32 "..\\..";
  norm "wn10" Win32 "C:\\";
  norm "wn11" Win32 "";
  norm "wn12" Win32 "\\\\srv/share\\x";
  norm "wn13" Win32 "\\\\srv\\share/x";
  norm "wn14" Win32 "//srv/share/x";
  norm "wn15" Win32 "c:\\A\\B\\";
  norm "wn16" Win32 "1:\\a";
  (* join *)
  join' "pj1" Posix [ "a"; "b" ];
  join' "pj2" Posix [ "/a"; "b" ];
  join' "pj3" Posix [ "a"; "/b" ];
  join' "pj4" Posix [];
  join' "pj5" Posix [ ""; "" ];
  join' "pj6" Posix [ "a/"; "/b/" ];
  join' "wj1" Win32 [ "C:\\a"; "b" ];
  join' "wj2" Win32 [ "a"; "b" ];
  join' "wj3" Win32 [ "\\\\srv\\sh"; "x" ];
  (* resolve *)
  resv "pr1" Posix "/base" [ "a"; "b" ];
  resv "pr2" Posix "/base" [ "/x"; "y" ];
  resv "pr3" Posix "/base" [];
  resv "pr4" Posix "/base" [ "" ];
  resv "pr5" Posix "rel" [ "a" ];
  resv "pr6" Posix "/base/" [ "a/" ];
  resv "pr7" Posix "/" [ "a" ];
  resv "wr1" Win32 "C:\\base" [ "a" ];
  resv "wr2" Win32 "C:\\base" [ "\\x" ];
  resv "wr3" Win32 "C:\\base" [ "D:\\x" ];
  resv "wr4" Win32 "C:\\base" [ "c:rel" ];
  resv "wr5" Win32 "C:\\base" [ "D:rel" ];
  resv "wr6" Win32 "C:\\base" [ "\\\\srv\\sh\\x" ];
  resv "wr7" Win32 "\\" [ "a" ];
  resv "wr8" Win32 "C:\\base\\" [ "a\\" ];
  (* relative *)
  rel "prel1" Posix "/base" "a/b" "a/c";
  rel "prel2" Posix "/base" "/x/y" "/x/z/w";
  rel "prel3" Posix "/base" "a" "a";
  rel "prel4" Posix "/base" "/a/b/c" "/d";
  rel "prel5" Posix "/base" "/" "/a";
  rel "wrel1" Win32 "C:\\base" "C:\\a\\b" "C:\\a\\c";
  rel "wrel2" Win32 "C:\\base" "C:\\a" "D:\\a";
  rel "wrel3" Win32 "C:\\base" "c:\\A\\B" "C:\\a\\c";
  rel "wrel4" Win32 "C:\\base" "\\\\srv\\sh\\a" "\\\\srv\\sh\\b";
  (* is_absolute *)
  abs "pa1" Posix "/a";
  abs "pa2" Posix "a";
  abs "pa3" Posix "";
  abs "wa1" Win32 "C:\\a";
  abs "wa2" Win32 "C:a";
  abs "wa3" Win32 "\\a";
  abs "wa4" Win32 "\\\\srv\\sh";
  abs "wa5" Win32 "a";
  abs "wa6" Win32 "/a";
  (* basename / dirname / extname *)
  base' "pb1" Posix "/a/b/c.txt";
  base' "pb2" Posix "/a/b/";
  base' "pb3" Posix "/";
  base' "pb4" Posix "";
  base' "pb5" Posix "a";
  bases "pbs1" Posix "/a/b/c.txt" ".txt";
  bases "pbs2" Posix "/a/b/c.txt" "c.txt";
  bases "pbs3" Posix "/a/b/c.txt" ".md";
  bases "pbs4" Posix "/a/b/c.txt" "";
  bases "pbs5" Posix "/a/.txt" ".txt";
  base' "wb1" Win32 "C:\\a\\b.txt";
  base' "wb2" Win32 "\\\\srv\\sh\\f.txt";
  dir "pd1" Posix "/a/b/c";
  dir "pd2" Posix "/a";
  dir "pd3" Posix "/";
  dir "pd4" Posix "a";
  dir "pd5" Posix "";
  dir "pd6" Posix "a/b";
  dir "pd7" Posix "/a/b/";
  dir "wd1" Win32 "C:\\a\\b";
  dir "wd2" Win32 "C:\\a";
  dir "wd3" Win32 "C:a";
  dir "wd4" Win32 "\\\\srv\\sh\\a";
  dir "wd5" Win32 "\\a";
  ext "pe1" Posix "a.txt";
  ext "pe2" Posix "a.tar.gz";
  ext "pe3" Posix ".hidden";
  ext "pe4" Posix "a.";
  ext "pe5" Posix "a";
  ext "pe6" Posix "/x.y/z";
  ext "we1" Win32 "C:\\a\\b.TXT";
  (* parse / format *)
  parse' "pp1" Posix "/a/b/c.txt";
  parse' "pp2" Posix "c.txt";
  parse' "pp3" Posix "/c.txt";
  parse' "pp4" Posix "/";
  parse' "pp5" Posix "";
  parse' "pp6" Posix "a/b";
  parse' "pp7" Posix ".hidden";
  parse' "wp1" Win32 "C:\\a\\b.txt";
  parse' "wp2" Win32 "\\\\srv\\sh\\b.txt";
  parse' "wp3" Win32 "b.txt";
  parse' "wp4" Win32 "C:b.txt";
  fmt "pf1" Posix [ ("dir", s "/a/b"); ("base", s "c.txt") ];
  fmt "pf2" Posix [ ("root", s "/"); ("name", s "c"); ("ext", s ".txt") ];
  fmt "pf3" Posix [ ("dir", s "/a/b/"); ("base", s "c") ];
  fmt "pf4" Posix [];
  fmt "pf5" Posix [ ("dir", s "/a") ];
  fmt "pf6" Posix [ ("base", s ""); ("name", s "n"); ("ext", s ".e"); ("dir", s "d") ];
  fmt "wf1" Win32 [ ("dir", s "C:\\a"); ("base", s "b") ];
  fmt "wf2" Win32 [ ("root", s "C:\\"); ("base", s "b") ];
  (* to_namespaced *)
  ns "ns1" Posix "/a/b";
  ns "ns2" Win32 "C:\\a\\b";
  ns "ns3" Win32 "\\\\srv\\sh\\x";
  ns "ns4" Win32 "rel\\path";
  ns "ns5" Win32 "\\abs";
  (* matches_glob *)
  glob "g1" Posix "a/b/c.txt" "*.txt";
  glob "g2" Posix "a/b/c.txt" "**/*.txt";
  glob "g3" Posix "c.txt" "**/*.txt";
  glob "g4" Posix "a/b" "a/*";
  glob "g5" Posix "a/b/c" "a/*";
  glob "g6" Posix "a/b/c" "a/**";
  glob "g7" Posix "abc" "a?c";
  glob "g8" Posix "a/c" "a?c";
  glob "g9" Posix "file.md" "*.{md,txt}";
  glob "g10" Posix "file.txt" "*.{md,txt}";
  glob "g11" Posix "file.png" "*.{md,txt}";
  glob "g12" Posix "a1" "[a-z][0-9]";
  glob "g13" Posix "A1" "[a-z][0-9]";
  glob "g14" Posix "b" "[!a]";
  glob "g15" Posix "a" "[!a]";
  glob "g16" Posix "]" "[]a]";
  glob "g17" Posix "a" "[]a]";
  glob "g18" Posix "a*b" "a\\*b";
  glob "g19" Posix "axb" "a\\*b";
  glob "g20" Posix "a/b" "a**b";
  glob "g21" Posix "ab" "a**b";
  glob "g22" Posix "src/x/y.ts" "src/**/*.ts";
  glob "g23" Posix "src/y.ts" "src/**/*.ts";
  glob "g24" Posix "a" "{a,b}";
  glob "g25" Posix "c" "{a,b}";
  glob "g26" Posix "a{b" "a{b";
  glob "g27" Posix "a[b" "a[b";
  glob "g28" Posix "" "";
  glob "g29" Posix "a" "";
  glob "g30" Posix "" "*";
  glob "g31" Posix "x" "[^x]";
  glob "g32" Posix "y" "[^x]";
  glob "g33" Posix "ab" "a[b-]";
  glob "g34" Posix "a-" "a[b-]";
  glob "gw1" Win32 "a\\b\\c.txt" "**\\*.txt";
  glob "gw2" Win32 "a/b/c.txt" "**/*.txt";
  glob "gw3" Win32 "a\\b" "a/*";
  glob "gw4" Win32 "a\\b" "a\\*";
  (* call dispatch *)
  call' "c_sep" Posix "/base" "sep" Message.Null;
  call' "c_sep_w" Win32 "C:\\base" "sep" Message.Null;
  call' "c_delim" Win32 "C:\\base" "delimiter" Message.Null;
  call' "c_join" Posix "/base" "join" (arr [ s "a"; s "b" ]);
  call' "c_join_str" Posix "/base" "join" (s "a");
  call' "c_join_bad" Posix "/base" "join" (arr [ s "a"; Message.Int 3 ]);
  call' "c_join_num" Posix "/base" "join" (Message.Int 3);
  call' "c_resolve" Posix "/base" "resolve" (arr [ s "a" ]);
  call' "c_norm" Posix "/base" "normalize" (s "a/../b");
  call' "c_norm_bad" Posix "/base" "normalize" (Message.Bool true);
  call' "c_abs" Posix "/base" "isAbsolute" (s "/a");
  call' "c_dir" Posix "/base" "dirname" (s "/a/b");
  call' "c_ext" Posix "/base" "extname" (s "a.txt");
  call' "c_base1" Posix "/base" "basename" (s "/a/b.txt");
  call' "c_base2" Posix "/base" "basename" (arr [ s "/a/b.txt"; s ".txt" ]);
  call' "c_base3" Posix "/base" "basename" (arr [ s "/a/b.txt"; s ".txt"; s "x" ]);
  call' "c_base_bad" Posix "/base" "basename" (arr [ Message.Int 1; s ".txt" ]);
  call' "c_rel" Posix "/base" "relative" (arr [ s "a"; s "b/c" ]);
  call' "c_rel_bad" Posix "/base" "relative" (s "a");
  call' "c_rel_bad2" Posix "/base" "relative" (arr [ s "a" ]);
  call' "c_parse" Posix "/base" "parse" (s "/a/b.txt");
  call' "c_format" Posix "/base" "format" (obj [ ("dir", s "/a"); ("base", s "b") ]);
  call' "c_format_bad" Posix "/base" "format" (s "x");
  call' "c_ns" Win32 "C:\\base" "toNamespacedPath" (s "C:\\a");
  call' "c_makelong" Win32 "C:\\base" "_makeLong" (s "C:\\a");
  call' "c_glob" Posix "/base" "matchesGlob" (arr [ s "a.txt"; s "*.txt" ]);
  call' "c_glob_bad" Posix "/base" "matchesGlob" (arr [ s "a.txt" ]);
  call' "c_unknown" Posix "/base" "frobnicate" Message.Null;
  call' "c_float" Posix "/base" "normalize" (Message.Float 1.5);
  call' "c_null" Posix "/base" "normalize" Message.Null;
  call' "c_obj" Posix "/base" "normalize" (obj [])
