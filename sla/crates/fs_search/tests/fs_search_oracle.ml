(* Differential oracle for fs_search: runs the real lib/fs_search.ml
   (+ lib/fuzzy.ml) over scripted rg outcomes and real temp trees. *)

let line label value = Printf.printf "%s=%s\n%!" label value

let score_line label query path =
  match Fs_search.fff_score query path with
  | Some score -> line label (string_of_int score)
  | None -> line label "none"

let sorted_join items =
  String.concat ";" (List.sort String.compare items)

let entries_s entries =
  String.concat ";"
    (List.map (fun e -> e.Fs_search.path ^ "|" ^ e.Fs_search.kind) entries)

let mkdir_p path =
  let rec go p =
    if p <> "" && p <> "/" && not (Sys.file_exists p) then begin
      go (Filename.dirname p);
      Unix.mkdir p 0o755
    end
  in
  go path

let write_file path =
  let oc = open_out path in
  output_string oc "x";
  close_out oc

let rg_lines =
  [
    "src/main.ml";
    "src/util.ml";
    "README.md";
    "src/foo/bar.ml";
    "test/test_main.ml";
    ".gitignore";
    "a/b/c/deep.txt";
  ]

let set_rg ~present ~error ~code ~lines =
  Tool_glob.script_present := present;
  Tool_glob.script_error := error;
  Tool_glob.script_code := code;
  Tool_glob.script_lines := lines

let () =
  let base =
    Filename.concat (Filename.get_temp_dir_name ())
      ("fs_search_oracle_" ^ string_of_int (Unix.getpid ()))
  in
  Unix.mkdir base 0o755;
  (* cwd carries a .git so the env4 (directory="") case sees it *)
  mkdir_p (base ^ "/.git");
  Unix.chdir base;
  (* --- fff_score --- *)
  score_line "sc01" "main" "src/main.ml";
  score_line "sc02" "main" ".gitignore";
  score_line "sc03" "mn" "src/main.ml";
  score_line "sc04" "Main" "src/Main.ml";
  score_line "sc05" "MAIN" "src/main.ml";
  score_line "sc06" "foo" "src/foo/bar.ml";
  score_line "sc07" "bar" "src/foo/bar.ml";
  score_line "sc08" "fb" "foo/bar";
  score_line "sc09" "" "a/b/c";
  score_line "sc10" "xyz" "abc";
  score_line "sc11" "abc" "a/b/c";
  score_line "sc12" "abc" "xabc";
  score_line "sc13" "test" "test";
  score_line "sc14" "test" "tests/test_main.ml";
  score_line "sc15" "a" "A";
  score_line "sc16" "z" "src/zoo.ml";
  score_line "sc17" "oo" "src/zoo.ml";
  score_line "sc18" "sml" "src/main.ml";
  score_line "sc19" "ml" "src/main.ml";
  score_line "sc20" "src" "src/main.ml";
  score_line "sc21" "aaaa" "aa";
  score_line "sc22" "ab" "ba";
  score_line "sc23" "ab" "aab";
  score_line "sc24" "camel" "camelCase";
  score_line "sc25" "cc" "camelCase";
  score_line "sc26" "CC" "camelCase";
  score_line "sc27" "longquery" "short";
  score_line "sc28" "q" "a/q";
  score_line "sc29" "deep" "a/b/c/d/deep.txt";
  score_line "sc30" "txt" "a/b/c/d/deep.txt";
  score_line "sc31" "main" "a/very/long/path/to/main.ml";
  score_line "sc32" "i" ".gitignore";
  score_line "sc33" "git" ".gitignore";
  score_line "sc34" "ign" ".gitignore";
  score_line "sc35" "e" "README";
  score_line "sc36" "readme" "README.md";
  score_line "sc37" "md" "README.md";
  score_line "sc38" "x" "";
  score_line "sc39" "" "";
  score_line "sc40" "ab" "ab";
  score_line "sc41" "ba" "ab";
  score_line "sc42" "aaa" "aaaa";
  score_line "sc43" "abc" "acb";
  score_line "sc44" "acb" "abc";
  score_line "sc45" "mian" "main";
  score_line "sc46" "mian" "src/main.ml";
  score_line "sc47" "tset" "test";
  score_line "sc48" "usr" "usr/bin";
  score_line "sc49" "bin" "usr/bin";
  score_line "sc50" "ub" "usr/bin";
  score_line "sc51" "util" "src/util.ml";
  score_line "sc52" "utl" "src/util.ml";
  score_line "sc53" "zzz" "src/main.ml";
  score_line "sc54" "s" "s";
  score_line "sc55" "ss" "s";
  score_line "sc56" "-" "a-b";
  score_line "sc57" "_" "a_b";
  score_line "sc58" "." "a.b";
  score_line "sc59" "/" "a/b";
  (* --- directories_of --- *)
  line "dirs1"
    (sorted_join (Fs_search.directories_of [ "a/b/c.ml"; "a/d.ml"; "e.ml" ]));
  line "dirs2"
    (sorted_join (Fs_search.directories_of [ "/abs/x"; "a//b"; "/" ]));
  line "dirs3" (sorted_join (Fs_search.directories_of []));
  line "dirs4"
    (sorted_join (Fs_search.directories_of [ "x/y/z/w"; "x/y/q"; "x/r" ]));
  (* --- trim --- *)
  line "trim1" ("[" ^ Fs_search.trim "  hi  " ^ "]");
  line "trim2" ("[" ^ Fs_search.trim "\t\tx\t" ^ "]");
  line "trim3" ("[" ^ Fs_search.trim "   " ^ "]");
  line "trim4" ("[" ^ Fs_search.trim "" ^ "]");
  line "trim5" ("[" ^ Fs_search.trim "a b" ^ "]");
  line "trim6" ("[" ^ Fs_search.trim " x" ^ "]");
  (* --- fff_enabled (OPENCODE_DISABLE_FFF and HOME start unset) --- *)
  let proj = base ^ "/proj" in
  mkdir_p (proj ^ "/.git");
  let nogit = base ^ "/nogit" in
  mkdir_p nogit;
  let homeu = base ^ "/homeu" in
  mkdir_p (homeu ^ "/.git");
  let bool_s b = if b then "true" else "false" in
  line "env4" (bool_s (Fs_search.fff_enabled ~directory:""));
  Unix.putenv "HOME" "/home/u";
  line "env1" (bool_s (Fs_search.fff_enabled ~directory:proj));
  line "env2" (bool_s (Fs_search.fff_enabled ~directory:nogit));
  Unix.putenv "HOME" homeu;
  line "env3" (bool_s (Fs_search.fff_enabled ~directory:homeu));
  Unix.putenv "HOME" "/home/u";
  Unix.putenv "OPENCODE_DISABLE_FFF" "1";
  line "env5" (bool_s (Fs_search.fff_enabled ~directory:proj));
  Unix.putenv "OPENCODE_DISABLE_FFF" "true";
  line "env6" (bool_s (Fs_search.fff_enabled ~directory:proj));
  Unix.putenv "OPENCODE_DISABLE_FFF" "TRUE";
  line "env7" (bool_s (Fs_search.fff_enabled ~directory:proj));
  Unix.putenv "OPENCODE_DISABLE_FFF" "0";
  line "env8" (bool_s (Fs_search.fff_enabled ~directory:proj));
  Unix.putenv "OPENCODE_DISABLE_FFF" "yes";
  line "env9" (bool_s (Fs_search.fff_enabled ~directory:proj));
  Unix.putenv "OPENCODE_DISABLE_FFF" "0";
  Unix.putenv "HOME" "/nonexistent-home";
  (* --- walk tree --- *)
  let tree = base ^ "/tree" in
  mkdir_p tree;
  write_file (tree ^ "/a.ml");
  mkdir_p (tree ^ "/sub");
  write_file (tree ^ "/sub/b.ml");
  mkdir_p (tree ^ "/.git");
  write_file (tree ^ "/.git/config");
  Unix.symlink "a.ml" (tree ^ "/link");
  let chain = ref tree in
  for d = 1 to 33 do
    chain := !chain ^ "/d" ^ string_of_int d;
    mkdir_p !chain;
    if d = 32 then write_file (!chain ^ "/f32.txt");
    if d = 33 then write_file (!chain ^ "/f33.txt")
  done;
  line "walk1" (sorted_join (Fs_search.walk_files tree));
  (* --- index / cache --- *)
  let p1 = base ^ "/p1" in
  mkdir_p p1;
  set_rg ~present:true ~error:false ~code:0
    ~lines:[ "a.ml"; "b/c.ml"; "d.ml" ];
  line "idx1" (String.concat ";" (Fs_search.index p1));
  set_rg ~present:true ~error:false ~code:0
    ~lines:[ "z.ml"; "y.ml"; "x.ml" ];
  line "idx2" (String.concat ";" (Fs_search.index p1));
  Unix.sleepf 10.2;
  line "idx3" (String.concat ";" (Fs_search.index p1));
  let p2 = base ^ "/p2" in
  mkdir_p p2;
  set_rg ~present:true ~error:false ~code:2
    ~lines:[ "only.ml"; "two.ml"; "three.ml" ];
  line "idx4" (String.concat ";" (Fs_search.index p2));
  set_rg ~present:true ~error:false ~code:2 ~lines:[];
  line "idx5" (sorted_join (Fs_search.index tree));
  let p4 = base ^ "/p4" in
  mkdir_p p4;
  (* p4 shares the tree shape via a symlink-free copy: reuse tree
     under a fresh cache key by copying the walk-visible files *)
  mkdir_p (p4 ^ "/sub");
  write_file (p4 ^ "/a.ml");
  write_file (p4 ^ "/sub/b.ml");
  mkdir_p (p4 ^ "/.git");
  write_file (p4 ^ "/.git/config");
  Unix.symlink "a.ml" (p4 ^ "/link");
  let chain4 = ref p4 in
  for d = 1 to 33 do
    chain4 := !chain4 ^ "/d" ^ string_of_int d;
    mkdir_p !chain4;
    if d = 32 then write_file (!chain4 ^ "/f32.txt");
    if d = 33 then write_file (!chain4 ^ "/f33.txt")
  done;
  set_rg ~present:true ~error:true ~code:0
    ~lines:[ "e.ml"; "f.ml"; "g.ml" ];
  line "idx6" (sorted_join (Fs_search.index p4));
  let p5 = base ^ "/p5" in
  mkdir_p p5;
  mkdir_p (p5 ^ "/sub");
  write_file (p5 ^ "/a.ml");
  write_file (p5 ^ "/sub/b.ml");
  mkdir_p (p5 ^ "/.git");
  write_file (p5 ^ "/.git/config");
  Unix.symlink "a.ml" (p5 ^ "/link");
  let chain5 = ref p5 in
  for d = 1 to 33 do
    chain5 := !chain5 ^ "/d" ^ string_of_int d;
    mkdir_p !chain5;
    if d = 32 then write_file (!chain5 ^ "/f32.txt");
    if d = 33 then write_file (!chain5 ^ "/f33.txt")
  done;
  set_rg ~present:false ~error:false ~code:0 ~lines:[];
  line "idx7" (sorted_join (Fs_search.index p5));
  (* --- find, fff branch --- *)
  set_rg ~present:true ~error:false ~code:0 ~lines:rg_lines;
  let find_line label ~directory ~query ~kind ~limit =
    line label
      (entries_s (Fs_search.find ~directory ~query ~kind ~limit))
  in
  find_line "find1" ~directory:proj ~query:"" ~kind:None ~limit:100;
  find_line "find2" ~directory:proj ~query:"" ~kind:(Some "file") ~limit:3;
  find_line "find3" ~directory:proj ~query:"" ~kind:(Some "directory")
    ~limit:100;
  find_line "find4" ~directory:proj ~query:"" ~kind:(Some "other") ~limit:2;
  find_line "find5" ~directory:proj ~query:"main" ~kind:None ~limit:10;
  find_line "find6" ~directory:proj ~query:"  main  " ~kind:None ~limit:10;
  find_line "find7" ~directory:proj ~query:"ml" ~kind:None ~limit:3;
  find_line "find8" ~directory:proj ~query:"zzz" ~kind:None ~limit:10;
  find_line "find9" ~directory:proj ~query:"test" ~kind:(Some "file")
    ~limit:10;
  find_line "find10" ~directory:proj ~query:"src" ~kind:(Some "directory")
    ~limit:10;
  find_line "find11" ~directory:proj ~query:"a" ~kind:None ~limit:0;
  find_line "find12" ~directory:proj ~query:"a" ~kind:None ~limit:(-1);
  find_line "find13" ~directory:proj ~query:"   " ~kind:None ~limit:4;
  (* --- find, ripgrep branch --- *)
  find_line "find14" ~directory:nogit ~query:"" ~kind:None ~limit:10;
  find_line "find15" ~directory:nogit ~query:"main" ~kind:None ~limit:3;
  find_line "find16" ~directory:nogit ~query:"util" ~kind:None ~limit:2;
  find_line "find17" ~directory:nogit ~query:"zzz" ~kind:None ~limit:10;
  (* fuzzy ranks for the SLA side: replicate find's item construction *)
  let files = Fs_search.index nogit in
  let directories = Fs_search.directories_of files in
  let items =
    List.map (fun path -> { Fs_search.path; kind = "file" }) files
    @ List.map (fun path -> { Fs_search.path; kind = "directory" }) directories
  in
  let paths = List.map (fun e -> e.Fs_search.path) items in
  let rank_line query limit =
    let idxs =
      Fuzzy.go ~limit ~keys:(fun item -> [ Some item ])
        ~score_fn:(fun _scores combined _index -> combined)
        query paths
    in
    Printf.printf "fuzzy|%s|%d|%s\n%!" query limit
      (String.concat "," (List.map string_of_int idxs))
  in
  rank_line "main" 3;
  rank_line "util" 2;
  rank_line "zzz" 10;
  (* --- find over the walk index (rg absent) --- *)
  set_rg ~present:false ~error:false ~code:0 ~lines:[];
  find_line "find18" ~directory:tree ~query:"" ~kind:None ~limit:100
