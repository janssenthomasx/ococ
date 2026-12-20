(* Differential oracle for the snapshot SLA port.
   Runs the real lib/snapshot.ml (oracle_src/snapshot.ml,
   verbatim) plus the Tool_edit type extract, against a
   real temp filesystem under /tmp/snap_oracle and a fake
   `git` first on PATH (tests/fake_git.ml) implementing
   scripted rules. The SLA harness mirrors every case with
   the same filesystem facts and git rules on SnWorld.
   Each case prints its result, the fake-git call log, the
   filesystem tree under the root and Snapshot.counter. *)

let root = "/tmp/snap_oracle"
let repo = root ^ "/repo"
let sub = repo ^ "/sub"
let home_dir = root ^ "/home"
let data = root ^ "/data"
let proj = "proj1"
let md5 s = Digest.to_hex (Digest.string s)
let store = data ^ "/snapshot/" ^ proj ^ "/" ^ md5 repo
let idx_placeholder = store ^ "/index.opencode-0-0"
let scenario_path = "/tmp/snap_oracle_scenario"
let log_path = "/tmp/snap_oracle_gitlog"

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\t' -> Buffer.add_string buf "\\t"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\x00' -> Buffer.add_string buf "\\0"
      | c when Char.code c < 32 || Char.code c > 126 ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let p label value = Printf.printf "%s=%s\n" label (esc value)
let praw label value = Printf.printf "%s=%s\n" label value
let pint label value = Printf.printf "%s=%d\n" label value
let pbool label value = Printf.printf "%s=%d\n" label (if value then 1 else 0)

let fnv s =
  let h = ref 0xcbf29ce484222325L in
  String.iter
    (fun c ->
      h := Int64.mul (Int64.logxor !h (Int64.of_int (Char.code c)))
             0x100000001b3L)
    s;
  Printf.sprintf "%016Lx" !h

let patch_repr s =
  if String.length s <= 300 then esc s
  else Printf.sprintf "len%d:%s" (String.length s) (fnv s)

(* ---------- filesystem setup ---------- *)

let rec remove_recursive path =
  match (try Some (Unix.lstat path) with _ -> None) with
  | None -> ()
  | Some stat ->
      if stat.Unix.st_kind = Unix.S_DIR then (
        Array.iter
          (fun name ->
            if name <> "." && name <> ".." then
              remove_recursive (Filename.concat path name))
          (try Sys.readdir path with _ -> [||]);
        try Unix.rmdir path with _ -> ())
      else try Unix.unlink path with _ -> ()

let rec mkdir_p path =
  if path = "" || path = "/" then ()
  else
    let is_dir =
      try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false
    in
    if is_dir then ()
    else (
      mkdir_p (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ())

let fixed_mtime = 1500000000.

let add_dir path = mkdir_p path

let add_file ?(mtime = fixed_mtime) path content =
  mkdir_p (Filename.dirname path);
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc;
  Unix.utimes path mtime mtime

let add_sparse ?(mtime = fixed_mtime) path size =
  mkdir_p (Filename.dirname path);
  let fd = Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o644 in
  Unix.ftruncate fd size;
  Unix.close fd;
  Unix.utimes path mtime mtime

let add_link path target =
  mkdir_p (Filename.dirname path);
  Unix.symlink target path

(* ---------- git rules ---------- *)

type effect = int * string * string

let w_effect path content : effect = (0, path, content)
let m_effect path : effect = (1, path, "")
let r_effect path : effect = (2, path, "")
let a_effect path content : effect = (3, path, content)

let rules : (string * int * string * string * effect list) list ref =
  ref []

let normalize_index text =
  let needle = "index.opencode-" in
  let n = String.length text and m = String.length needle in
  let buf = Buffer.create n in
  let is_digit c = c >= '0' && c <= '9' in
  let i = ref 0 in
  while !i < n do
    if !i + m <= n && String.sub text !i m = needle then (
      let j = ref (!i + m) in
      while !j < n && is_digit text.[!j] do
        incr j
      done;
      if !j > !i + m && !j < n && text.[!j] = '-' then (
        let k = ref (!j + 1) in
        while !k < n && is_digit text.[!k] do
          incr k
        done;
        if !k > !j + 1 then (
          Buffer.add_string buf "index.opencode-TS-N";
          i := !k)
        else (
          Buffer.add_char buf text.[!i];
          incr i))
      else (
        Buffer.add_char buf text.[!i];
        incr i))
    else (
      Buffer.add_char buf text.[!i];
      incr i)
  done;
  Buffer.contents buf

let git_key ~cwd ?env_index ?(stdin = "") args =
  let env_part =
    match env_index with
    | Some value -> normalize_index value
    | None -> "-"
  in
  cwd ^ "|" ^ env_part ^ "|" ^ String.concat " " args ^ "|" ^ stdin

let flush_scenario () =
  let oc = open_out_bin scenario_path in
  List.iter
    (fun (key, code, out, err, effects) ->
      let effects_text =
        String.concat "\x01"
          (List.map
             (fun (kind, path, content) ->
               string_of_int kind ^ "\x02" ^ path ^ "\x02" ^ content)
             effects)
      in
      output_string oc
        (esc key ^ "\t" ^ string_of_int code ^ "\t" ^ esc out ^ "\t"
         ^ esc err ^ "\t" ^ esc effects_text ^ "\n"))
    !rules;
  close_out oc

let rule ~cwd ?env_index ?stdin ?(code = 0) ?(out = "") ?(err = "")
    ?(effects = []) args =
  let key = git_key ~cwd ?env_index ?stdin args in
  rules :=
    (key, code, out, err, effects)
    :: List.filter (fun (k, _, _, _, _) -> k <> key) !rules;
  flush_scenario ()

let store_args args =
  [ "--git-dir"; store; "--work-tree"; repo ] @ args

let r_discover ?(dir = repo) ?(code = 0)
    ?(out = repo ^ "\n.git\n.git\n") ?(err = "") () =
  rule ~cwd:root ~code ~out ~err
    [ "-C"; dir; "rev-parse"; "--show-toplevel"; "--git-dir";
      "--git-common-dir" ]

let default_init_effects =
  [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
    w_effect (store ^ "/config")
      "[core]\n\trepositoryformatversion = 0\n" ]

let r_init ?(code = 0) ?(effects = default_init_effects)
    ?(err = "") () =
  rule ~cwd:root ~code ~err ~effects (store_args [ "init"; "--quiet" ])

(* args are the full argv, usually built with store_args *)
let r_store ?stdin ?env_index ?(code = 0) ?(out = "") ?(err = "")
    ?(effects = []) args =
  rule ~cwd:repo ?stdin ?env_index ~code ~out ~err ~effects args

let r_capture ?stdin ?(code = 0) ?(out = "") ?(err = "")
    ?(effects = []) args =
  rule ~cwd:repo ~env_index:idx_placeholder ?stdin ~code ~out ~err
    ~effects args

let r_check_ignore ?(code = 0) ?(out = "") stdin =
  rule ~cwd:repo ~stdin ~code ~out
    [ "check-ignore"; "--no-index"; "--stdin"; "-z" ]

let nul_join items = String.concat "\x00" items ^ "\x00"

(* ---------- dump ---------- *)

let read_file path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  with _ -> ""

let dump_fs () =
  let entries = ref [] in
  let rec walk path =
    match (try Some (Unix.lstat path) with _ -> None) with
    | None -> ()
    | Some stat ->
        entries := (path, stat) :: !entries;
        if stat.Unix.st_kind = Unix.S_DIR then
          Array.iter
            (fun name ->
              if name <> "." && name <> ".." then
                walk (Filename.concat path name))
            (try Sys.readdir path with _ -> [||])
  in
  walk root;
  let sorted =
    List.sort (fun (a, _) (b, _) -> String.compare a b) !entries
  in
  List.iter
    (fun (path, stat) ->
      let rel =
        if path = root then "."
        else String.sub path (String.length root + 1)
               (String.length path - String.length root - 1)
      in
      let rel = normalize_index rel in
      match stat.Unix.st_kind with
      | Unix.S_DIR -> Printf.printf "fs %s dir - - -\n" (esc rel)
      | Unix.S_LNK ->
          let target = Unix.readlink path in
          Printf.printf "fs %s link %d - %s\n" (esc rel)
            (String.length target) (esc target)
      | Unix.S_REG ->
          let size = stat.Unix.st_size in
          let mtime = int_of_float stat.Unix.st_mtime in
          let bucket =
            if mtime > 1600000000 then "now" else string_of_int mtime
          in
          let content =
            if size > 100000 then "big" else esc (read_file path)
          in
          Printf.printf "fs %s reg %d %s %s\n" (esc rel) size bucket
            content
      | _ -> Printf.printf "fs %s other - - -\n" (esc rel))
    sorted

let dump_log () =
  let text = read_file log_path in
  let lines =
    List.filter (fun line -> line <> "")
      (String.split_on_char '\n' text)
  in
  List.iter (fun line -> Printf.printf "git %s\n" line) lines;
  let oc = open_out_bin log_path in
  close_out oc

let dump_all () =
  dump_log ();
  dump_fs ();
  pint "counter" !Snapshot.counter

let fake_bin = ref ""

let reset () =
  remove_recursive root;
  mkdir_p root;
  rules := [];
  flush_scenario ();
  let oc = open_out_bin log_path in
  close_out oc;
  Unix.putenv "HOME" "";
  Unix.putenv "PATH" (!fake_bin ^ ":/usr/bin:/bin");
  Unix.chdir root

let case name =
  reset ();
  Printf.printf "case %s\n" name

(* ---------- result printers ---------- *)

let show_opt label = function
  | None -> praw label "-"
  | Some value -> p label value

let show_files label = function
  | Error e ->
      Printf.printf "%s error %s|%s\n" label (esc e.Snapshot.operation)
        (esc e.Snapshot.message)
  | Ok files ->
      Printf.printf "%s ok %d\n" label (List.length files);
      List.iter (fun file -> p "file" file) files

let status_name = function
  | Tool_edit.Added -> "added"
  | Tool_edit.Deleted -> "deleted"
  | Tool_edit.Modified -> "modified"

let show_diff label = function
  | Error e ->
      Printf.printf "%s error %s|%s\n" label (esc e.Snapshot.operation)
        (esc e.Snapshot.message)
  | Ok diffs ->
      Printf.printf "%s ok %d\n" label (List.length diffs);
      List.iter
        (fun (d : Tool_edit.file_diff) ->
          Printf.printf "diff %s|%s|%d|%d|%s\n" (esc d.file)
            (status_name d.status) d.additions d.deletions
            (patch_repr d.patch))
        diffs

let show_unit label = function
  | Error e ->
      Printf.printf "%s error %s|%s\n" label (esc e.Snapshot.operation)
        (esc e.Snapshot.message)
  | Ok () -> Printf.printf "%s ok\n" label

let mk ?(directory = repo) ?(project_directory = repo) ?(data = data)
    ?(project_id = proj) ?(vcs_git = true) ?(local = true) () =
  Snapshot.create ~directory ~project_directory ~data ~project_id
    ~vcs_git ~local ()

let transform_code t = function
  | 0 -> Snapshot.transform t (fun set -> set false)
  | 1 -> Snapshot.transform t (fun set -> set true)
  | 3 ->
      Snapshot.transform t (fun set ->
          set false;
          set true)
  | 4 ->
      Snapshot.transform t (fun set ->
          set true;
          set false)
  | _ -> Snapshot.transform t (fun _ -> ())

let tree40 = "0123456789abcdef0123456789abcdef01234567"

(* ---------- cases ---------- *)

let probes () =
  case "probes";
  let contains_cases =
    [ ("/a/b", "/a/b"); ("/a/b", "/a/b/c"); ("/a/b", "/a/bc");
      ("/", "/etc"); ("/", "/"); ("/a", "/"); ("", "/a");
      ("", ""); ("/a/b/", "/a/b/c"); ("/a/b", "/a/b/") ]
  in
  List.iter
    (fun (root_, path) ->
      pbool
        (Printf.sprintf "contains %s %s" (esc root_) (esc path))
        (Snapshot.contains ~root:root_ path))
    contains_cases;
  let show_list label items =
    Printf.printf "%s %d %s\n" label (List.length items)
      (String.concat "," (List.map esc items))
  in
  show_list "nuls-empty" (Snapshot.nuls "");
  show_list "nuls-one" (Snapshot.nuls "a");
  show_list "nuls-mix" (Snapshot.nuls "\x00a\x00\x00b\x00");
  p "trim" (Snapshot.trim " \t\n\r\x0chello world \n");
  p "trim-empty" (Snapshot.trim "   ");
  p "empty-patch" (Snapshot.empty_patch "src/a.txt");
  p "config" Snapshot.snapshot_config;
  let t = mk () in
  p "git-dir" (Snapshot.git_directory t repo);
  p "git-dir-empty-worktree" (Snapshot.git_directory t "");
  p "git-dir-long"
    (Snapshot.git_directory t
       "/tmp/snap_oracle/a/very/long/worktree/path/that/exceeds/fifty/five/bytes/for/md5");
  let t2 = mk ~project_id:"a/b" () in
  p "git-dir-slash-proj" (Snapshot.git_directory t2 repo);
  let t3 = mk ~project_id:"" () in
  p "git-dir-empty-proj" (Snapshot.git_directory t3 repo);
  let t4 = mk ~data:"relative-data" () in
  p "git-dir-relative-data" (Snapshot.git_directory t4 repo);
  let chunks =
    Snapshot.chunks_by_file
      "preamble\ndiff --git a/x b/x\nbody x\ndiff --git a/y b/y\nbody y\n"
  in
  show_list "chunks" chunks;
  show_list "chunks-none" (Snapshot.chunks_by_file "no diff here\n");
  show_list "chunks-midline"
    (Snapshot.chunks_by_file "xxdiff --git a/x b/x\nbody\n");
  show_list "chunks-start"
    (Snapshot.chunks_by_file "diff --git a/x b/x\n");
  let chunk_cases =
    [ "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@\n";
      "diff --git a/x b/x\n--- a/x\n+++ /dev/null\n";
      "diff --git a/x b/x\n--- /dev/null\n+++ b/x\n";
      "diff --git a/x b/x\n--- a/x\n+++ b/x\t2026-01-01\n";
      "diff --git a/x b/x\n--- old\n+++ new\n";
      "diff --git a/x b/x\nBinary files differ\n";
      "diff --git a/x b/x\n+++ b/dir with space/f.txt\n";
      "diff --git a/x b/x\n+++ b/\n";
      "diff --git a/x b/x\n+++ \n";
      "diff --git a/x b/x\n--- a/only-del.txt\n+++ /dev/null\n" ]
  in
  List.iter
    (fun chunk -> show_opt "file-of-chunk" (Snapshot.file_of_chunk chunk))
    chunk_cases;
  add_dir repo;
  add_file (repo ^ "/a.txt") "hello";
  add_link (root ^ "/link") repo;
  p "realpath-repo" (Snapshot.real_path repo);
  p "realpath-link" (Snapshot.real_path (root ^ "/link"));
  p "realpath-link-file" (Snapshot.real_path (root ^ "/link/a.txt"));
  p "realpath-missing" (Snapshot.real_path (root ^ "/nope"));
  p "realpath-empty" (Snapshot.real_path "");
  p "realpath-dotdot" (Snapshot.real_path (repo ^ "/../repo"));
  show_opt "read-file" (Snapshot.read_file (repo ^ "/a.txt"));
  show_opt "read-dir" (Snapshot.read_file repo);
  show_opt "read-missing" (Snapshot.read_file (repo ^ "/nope"));
  pbool "copy-ok"
    (Snapshot.copy_file (repo ^ "/a.txt") (repo ^ "/b.txt"));
  pbool "copy-missing-src"
    (Snapshot.copy_file (repo ^ "/nope") (repo ^ "/c.txt"));
  pbool "copy-dir-src" (Snapshot.copy_file repo (repo ^ "/d.txt"));
  pbool "copy-bad-parent"
    (Snapshot.copy_file (repo ^ "/a.txt") (repo ^ "/no-dir/e.txt"));
  pbool "copy-onto-dir" (Snapshot.copy_file (repo ^ "/a.txt") repo);
  Snapshot.ensure_dir (root ^ "/deep/nested/dir");
  Snapshot.ensure_dir (repo ^ "/a.txt");
  Snapshot.ensure_dir (repo ^ "/a.txt/sub");
  Snapshot.ensure_dir "";
  Snapshot.ensure_dir "/";
  dump_all ()

let enabled_cases () =
  case "enabled";
  let combos =
    [ (true, true, []); (false, true, []); (true, false, []);
      (false, false, []); (true, true, [ 0 ]); (true, true, [ 1 ]);
      (true, true, [ 2 ]); (true, true, [ 3 ]); (true, true, [ 4 ]);
      (true, true, [ 0; 1 ]); (true, true, [ 1; 0 ]);
      (true, true, [ 0; 2 ]); (true, true, [ 2; 0; 2 ]);
      (false, true, [ 1 ]) ]
  in
  List.iter
    (fun (local, vcs, codes) ->
      let t = mk ~local ~vcs_git:vcs () in
      List.iter (transform_code t) codes;
      Printf.printf "enabled local=%d vcs=%d codes=%s -> %d flag=%d\n"
        (if local then 1 else 0) (if vcs then 1 else 0)
        (String.concat "," (List.map string_of_int codes))
        (if Snapshot.enabled t then 1 else 0)
        (if t.Snapshot.enabled then 1 else 0))
    combos;
  let t = mk () in
  transform_code t 0;
  pbool "after-off" (Snapshot.enabled t);
  Snapshot.reload t;
  pbool "after-reload" (Snapshot.enabled t);
  transform_code t 1;
  pbool "after-on" (Snapshot.enabled t);
  dump_all ()

let too_broad_cases () =
  case "too-broad";
  add_dir repo;
  add_dir home_dir;
  add_dir data;
  let probe label ?home ~directory ~data () =
    (match home with
     | Some value -> Unix.putenv "HOME" value
     | None -> Unix.putenv "HOME" "");
    let t = mk ~directory ~data () in
    pbool label (Snapshot.too_broad t)
  in
  probe "tb-root" ~directory:"/" ~data ();
  probe "tb-home" ~home:home_dir ~directory:home_dir ~data ();
  probe "tb-home-unset-empty-dir" ~directory:"" ~data ();
  probe "tb-home-missing" ~home:(root ^ "/ghost-home")
    ~directory:(root ^ "/ghost-home") ~data ();
  probe "tb-data-inside" ~directory:repo ~data:(repo ^ "/data") ();
  probe "tb-data-equal" ~directory:repo ~data:repo ();
  probe "tb-data-sibling-prefix" ~directory:repo
    ~data:(root ^ "/repo2/data") ();
  probe "tb-normal" ~home:home_dir ~directory:repo ~data ();
  probe "tb-data-parent" ~directory:sub ~data:repo ();
  Unix.putenv "HOME" home_dir;
  add_link (root ^ "/homelink") repo;
  Unix.putenv "HOME" (root ^ "/homelink");
  let t = mk () in
  pbool "tb-home-symlink" (Snapshot.too_broad t);
  show_opt "capture-too-broad" (Snapshot.capture t);
  Unix.putenv "HOME" "";
  let t2 = mk ~directory:"/" () in
  show_opt "capture-root" (Snapshot.capture t2);
  dump_all ()

let discover_cases () =
  case "discover";
  add_dir repo;
  add_dir (repo ^ "/.git");
  r_discover ();
  let t = mk () in
  (match Snapshot.discover t with
   | Some (worktree, git_dir, common) ->
       p "disc-worktree" worktree;
       p "disc-git-dir" git_dir;
       p "disc-common" common
   | None -> praw "disc" "-");
  (* cached: no second git call *)
  ignore (Snapshot.discover t);
  ignore (Snapshot.store_of t);
  dump_log ();
  reset ();
  add_dir repo;
  r_discover ~out:(repo ^ "\n" ^ repo ^ "/.git\n" ^ repo ^ "/.git\n") ();
  let t = mk () in
  (match Snapshot.discover t with
   | Some (_, git_dir, _) -> p "disc-abs-git-dir" git_dir
   | None -> praw "disc" "-");
  reset ();
  add_dir sub;
  r_discover ~dir:sub
    ~out:("  " ^ repo ^ "  \n../.git\n../.git\nextra line\n") ();
  let t = mk ~directory:sub () in
  (match Snapshot.discover t with
   | Some (worktree, git_dir, common) ->
       p "disc-sub-worktree" worktree;
       p "disc-sub-git-dir" git_dir;
       p "disc-sub-common" common
   | None -> praw "disc" "-");
  reset ();
  add_dir repo;
  r_discover ~out:(repo ^ "\n.git\n") ();
  let t = mk () in
  pbool "disc-two-lines" (Snapshot.discover t <> None);
  pbool "disc-two-lines-cached" (Snapshot.discover t <> None);
  reset ();
  add_dir repo;
  r_discover ~code:128 ~out:"" ~err:"fatal: not a git repository\n" ();
  let t = mk () in
  pbool "disc-code128" (Snapshot.discover t <> None);
  ignore (Snapshot.discover t);
  reset ();
  add_dir repo;
  r_discover ~out:"\n" ();
  let t = mk () in
  pbool "disc-blank" (Snapshot.discover t <> None);
  dump_all ()

let std_repo_files () =
  add_dir (repo ^ "/.git");
  add_file (repo ^ "/a.txt") "alpha\n";
  add_file (repo ^ "/.git/index") "SRCIDX" ~mtime:1400000000.

let capture_happy () =
  case "capture-happy";
  std_repo_files ();
  add_file (repo ^ "/b.txt") "beta\n";
  add_file (repo ^ "/c.log") "log\n";
  add_file (repo ^ "/.git/info/exclude") "*.log\n";
  r_discover ();
  r_init
    ~effects:
      [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
        w_effect (store ^ "/config")
          "[core]\n\trepositoryformatversion = 0" ]
    ();
  r_capture ~out:(nul_join [ "a.txt" ])
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:(nul_join [ "b.txt"; "c.log" ])
    (store_args
       [ "ls-files"; "--others";
         "--exclude-from=" ^ repo ^ "/.git/info/exclude";
         "--exclude-standard"; "-z"; "--"; ":(literal)." ]);
  r_check_ignore ~out:(nul_join [ "c.log" ])
    (nul_join [ "a.txt"; "b.txt"; "c.log" ]);
  r_capture ~stdin:(nul_join [ "a.txt"; "b.txt" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "NEWIDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_nonfresh () =
  case "capture-nonfresh";
  std_repo_files ();
  add_dir store;
  add_file (store ^ "/HEAD") "ref: refs/heads/main\n";
  add_file (store ^ "/config")
    "[core]\n[include]\n\tpath = opencode.gitconfig\n";
  add_file (store ^ "/index") "OLDIDX" ~mtime:1400000000.;
  add_file (store ^ "/objects/info/alternates") "PREEXISTING\n";
  r_discover ();
  r_init ();
  r_capture ~out:""
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_subdir () =
  case "capture-subdir";
  std_repo_files ();
  add_file (sub ^ "/s.txt") "sub\n";
  r_discover ~dir:sub ();
  r_init ();
  r_capture ~out:(nul_join [ "sub/s.txt" ])
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)sub" ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)sub" ]);
  r_check_ignore ~out:"" (nul_join [ "sub/s.txt" ]);
  r_capture ~stdin:(nul_join [ "sub/s.txt" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "SUBIDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk ~directory:sub () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_outside () =
  case "capture-outside";
  add_dir (root ^ "/other");
  add_dir repo;
  r_discover ~dir:(root ^ "/other") ();
  let t = mk ~directory:(root ^ "/other") () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_disabled () =
  case "capture-disabled";
  std_repo_files ();
  let t = mk ~local:false () in
  show_opt "capture-local" (Snapshot.capture t);
  let t = mk ~vcs_git:false () in
  show_opt "capture-vcs" (Snapshot.capture t);
  let t = mk () in
  transform_code t 0;
  show_opt "capture-transform" (Snapshot.capture t);
  dump_all ()

let capture_init_fail () =
  case "capture-init-fail";
  std_repo_files ();
  r_discover ();
  r_init ~code:1 ~effects:[] ~err:"fatal: cannot init\n" ();
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_config_variants () =
  case "capture-config-variants";
  let run label init_effects =
    reset ();
    std_repo_files ();
    r_discover ();
    r_init ~effects:init_effects ();
    r_capture ~out:""
      (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                    ":(literal)." ]);
    r_capture ~out:""
      (store_args
         [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
           ":(literal)." ]);
    r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
    let t = mk () in
    show_opt label (Snapshot.capture t);
    dump_all ()
  in
  run "config-missing"
    [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n" ];
  run "config-empty"
    [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
      w_effect (store ^ "/config") "" ];
  run "config-trailing-nl"
    [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
      w_effect (store ^ "/config") "[core]\n" ];
  run "config-has-include"
    [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
      w_effect (store ^ "/config")
        "[include]\n\tpath = opencode.gitconfig\n" ];
  run "config-is-dir"
    [ w_effect (store ^ "/HEAD") "ref: refs/heads/main\n";
      m_effect (store ^ "/config") ]

let capture_list_failures () =
  case "capture-list-failures";
  let run label diff_code ls_code =
    reset ();
    std_repo_files ();
    add_file (store ^ "/index") "OLDIDX" ~mtime:1400000000.;
    r_discover ();
    r_init ();
    r_capture ~code:diff_code ~out:(nul_join [ "a.txt" ])
      (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                    ":(literal)." ]);
    r_capture ~code:ls_code ~out:""
      (store_args
         [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
           ":(literal)." ]);
    let t = mk () in
    show_opt label (Snapshot.capture t);
    dump_all ()
  in
  run "diff-files-fail" 1 0;
  run "ls-files-fail" 0 1

let capture_filtering () =
  case "capture-filtering";
  std_repo_files ();
  add_file (repo ^ "/keep.txt") "keep\n";
  add_file (repo ^ "/ignored.txt") "ignored\n";
  add_dir (repo ^ "/embed/.git");
  add_file (repo ^ "/embed/inner.txt") "inner\n";
  add_sparse (repo ^ "/big-tracked.bin") (3 * 1024 * 1024);
  add_file (repo ^ "/new.txt") "new\n";
  add_sparse (repo ^ "/big.bin") (2 * 1024 * 1024 + 1);
  add_sparse (repo ^ "/exact.bin") (2 * 1024 * 1024);
  add_sparse (repo ^ "/huge-ignored.bin") (3 * 1024 * 1024);
  add_file (repo ^ "/ignored2.log") "log\n";
  add_dir (repo ^ "/plaindir");
  add_link (repo ^ "/biglink") "big.bin";
  r_discover ();
  r_init ();
  let tracked =
    [ "keep.txt"; "ignored.txt"; "embed/"; "big-tracked.bin" ]
  in
  let untracked =
    [ "new.txt"; "big.bin"; "exact.bin"; "huge-ignored.bin";
      "ignored2.log"; "plaindir/"; "biglink" ]
  in
  r_capture ~out:(nul_join tracked)
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:(nul_join untracked)
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  let candidates =
    [ "keep.txt"; "ignored.txt"; "embed"; "big-tracked.bin";
      "new.txt"; "big.bin"; "exact.bin"; "huge-ignored.bin";
      "ignored2.log"; "plaindir"; "biglink" ]
  in
  r_check_ignore
    ~out:(nul_join [ "ignored.txt"; "huge-ignored.bin";
                     "ignored2.log" ])
    (nul_join candidates);
  r_capture ~stdin:(nul_join [ "ignored.txt" ])
    (store_args
       [ "update-index"; "--force-remove"; "-z"; "--stdin" ]);
  r_capture
    ~stdin:
      (nul_join
         [ "keep.txt"; "embed"; "big-tracked.bin"; "new.txt";
           "exact.bin"; "plaindir"; "embed" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "FILTIDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_embedded_excluded () =
  case "capture-embedded-excluded";
  std_repo_files ();
  add_dir (repo ^ "/embed/.git");
  r_discover ();
  r_init ();
  r_capture ~out:(nul_join [ "embed"; "a.txt" ])
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_check_ignore ~out:(nul_join [ "embed" ])
    (nul_join [ "embed"; "a.txt" ]);
  r_capture ~stdin:(nul_join [ "embed" ])
    (store_args
       [ "update-index"; "--force-remove"; "-z"; "--stdin" ]);
  r_capture ~stdin:(nul_join [ "a.txt" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "IDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_update_failures () =
  case "capture-update-failures";
  let run label remove_code add_code =
    reset ();
    std_repo_files ();
    r_discover ();
    r_init ();
    r_capture ~out:(nul_join [ "a.txt"; "gone.txt" ])
      (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                    ":(literal)." ]);
    r_capture ~out:""
      (store_args
         [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
           ":(literal)." ]);
    r_check_ignore ~out:(nul_join [ "gone.txt" ])
      (nul_join [ "a.txt"; "gone.txt" ]);
    r_capture ~code:remove_code ~stdin:(nul_join [ "gone.txt" ])
      (store_args
         [ "update-index"; "--force-remove"; "-z"; "--stdin" ]);
    r_capture ~code:add_code ~stdin:(nul_join [ "a.txt" ])
      ~effects:[ w_effect "$GIT_INDEX_FILE" "PARTIDX" ]
      (store_args
         [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
           "--stdin" ]);
    r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
    let t = mk () in
    show_opt label (Snapshot.capture t);
    dump_all ()
  in
  run "force-remove-fail" 1 0;
  run "add-fail" 0 1

let capture_write_tree () =
  case "capture-write-tree";
  let run label code out =
    reset ();
    std_repo_files ();
    r_discover ();
    r_init ();
    r_capture ~out:""
      (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                    ":(literal)." ]);
    r_capture ~out:""
      (store_args
         [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
           ":(literal)." ]);
    r_capture ~code ~out (store_args [ "write-tree" ]);
    let t = mk () in
    show_opt label (Snapshot.capture t);
    dump_all ()
  in
  run "write-tree-fail" 1 (tree40 ^ "\n");
  run "write-tree-short" 0
    (String.sub tree40 0 39 ^ "\n");
  run "write-tree-spaces" 0 ("  " ^ tree40 ^ "  \n");
  run "write-tree-64" 0 (tree40 ^ tree40 ^ "\n");
  run "write-tree-empty" 0 "\n"

let capture_check_ignore_code2 () =
  case "capture-check-ignore-code2";
  std_repo_files ();
  r_discover ();
  r_init ();
  r_capture ~out:(nul_join [ "a.txt" ])
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:(nul_join [ "b.txt" ])
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_check_ignore ~code:2 ~out:(nul_join [ "a.txt" ])
    (nul_join [ "a.txt"; "b.txt" ]);
  r_capture ~stdin:(nul_join [ "a.txt"; "b.txt" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "IDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_store_index_dir () =
  case "capture-store-index-dir";
  std_repo_files ();
  add_dir (store ^ "/index");
  add_file (store ^ "/HEAD") "ref: refs/heads/main\n";
  r_discover ();
  r_init ();
  r_capture ~out:(nul_join [ "a.txt" ])
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_check_ignore ~out:"" (nul_join [ "a.txt" ]);
  r_capture ~stdin:(nul_join [ "a.txt" ])
    ~effects:[ w_effect "$GIT_INDEX_FILE" "IDX" ]
    (store_args
       [ "update-index"; "--add"; "--remove"; "--replace"; "-z";
         "--stdin" ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_write_failures () =
  case "capture-write-failures";
  add_dir (repo ^ "/.git");
  add_file (repo ^ "/a.txt") "alpha\n";
  (* no .git/index to seed from; gitconfig is a directory;
     objects/info is a file so alternates cannot be written *)
  add_dir (store ^ "/opencode.gitconfig");
  add_file (store ^ "/objects/info") "not a dir";
  r_discover ();
  r_init ();
  r_capture ~out:""
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_relative_data () =
  case "capture-relative-data";
  std_repo_files ();
  let rel_store = "data-rel/snapshot/" ^ proj ^ "/" ^ md5 repo in
  let rel_args args =
    [ "--git-dir"; rel_store; "--work-tree"; repo ] @ args
  in
  r_discover ();
  rule ~cwd:root
    ~effects:
      [ w_effect (root ^ "/" ^ rel_store ^ "/HEAD")
          "ref: refs/heads/main\n";
        w_effect (root ^ "/" ^ rel_store ^ "/config") "[core]\n" ]
    (rel_args [ "init"; "--quiet" ]);
  let rel_idx = rel_store ^ "/index.opencode-0-0" in
  rule ~cwd:repo ~env_index:rel_idx ~out:""
    (rel_args [ "diff-files"; "--name-only"; "-z"; "--";
                ":(literal)." ]);
  rule ~cwd:repo ~env_index:rel_idx ~out:""
    (rel_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  rule ~cwd:repo ~env_index:rel_idx ~out:(tree40 ^ "\n")
    (rel_args [ "write-tree" ]);
  let t = mk ~data:"data-rel" () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_symlink_directory () =
  case "capture-symlink-directory";
  std_repo_files ();
  add_link (root ^ "/link") repo;
  r_discover ~dir:(root ^ "/link") ();
  r_init ();
  r_capture ~out:""
    (store_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  r_capture ~out:""
    (store_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  r_capture ~out:(tree40 ^ "\n") (store_args [ "write-tree" ]);
  let t = mk ~directory:(root ^ "/link") () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let capture_project_slash () =
  case "capture-project-slash";
  std_repo_files ();
  let slash_store = data ^ "/snapshot/a/b/" ^ md5 repo in
  let slash_args args =
    [ "--git-dir"; slash_store; "--work-tree"; repo ] @ args
  in
  r_discover ();
  rule ~cwd:root
    ~effects:
      [ w_effect (slash_store ^ "/HEAD") "ref: refs/heads/main\n";
        w_effect (slash_store ^ "/config") "[core]\n" ]
    (slash_args [ "init"; "--quiet" ]);
  let slash_idx = slash_store ^ "/index.opencode-0-0" in
  rule ~cwd:repo ~env_index:slash_idx ~out:""
    (slash_args [ "diff-files"; "--name-only"; "-z"; "--";
                  ":(literal)." ]);
  rule ~cwd:repo ~env_index:slash_idx ~out:""
    (slash_args
       [ "ls-files"; "--others"; "--exclude-standard"; "-z"; "--";
         ":(literal)." ]);
  rule ~cwd:repo ~env_index:slash_idx ~out:(tree40 ^ "\n")
    (slash_args [ "write-tree" ]);
  let t = mk ~project_id:"a/b" () in
  show_opt "capture" (Snapshot.capture t);
  dump_all ()

let files_cases () =
  case "files";
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "a.txt"; "b.log"; "c.txt" ])
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  r_check_ignore ~out:(nul_join [ "b.log" ])
    (nul_join [ "a.txt"; "b.log"; "c.txt" ]);
  let t = mk () in
  show_files "files" (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ();
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:""
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  let t = mk () in
  show_files "files-empty"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ();
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:128 ~err:"fatal: bad object treeX\n"
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "treeX";
         "tree2" ]);
  let t = mk () in
  show_files "files-error" (Snapshot.files t ~from:"treeX" ~to_:"tree2");
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:1 ~err:"  \n"
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  let t = mk () in
  show_files "files-error-empty"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  reset ();
  add_dir repo;
  r_discover ~code:128 ~err:"fatal: not a git repository\n" ();
  let t = mk () in
  show_files "files-not-git"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "a.txt"; "b.txt" ])
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  r_check_ignore ~code:2 ~out:(nul_join [ "a.txt" ])
    (nul_join [ "a.txt"; "b.txt" ]);
  let t = mk () in
  show_files "files-ignore-code2"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ()

let diff_args ?(context = 3) ?(paths = []) subcommand =
  [ "--literal-pathspecs"; "--git-dir"; store; "--work-tree"; repo;
    "diff" ]
  @ subcommand
  @ [ "--no-renames"; "tree1"; "tree2"; "--" ]
  @ paths

let patch_args ?(context = 3) ?(paths = []) () =
  [ "--literal-pathspecs"; "-c"; "core.quotepath=false"; "--git-dir";
    store; "--work-tree"; repo; "diff"; "--no-ext-diff";
    Printf.sprintf "--unified=%d" context; "--no-renames"; "tree1";
    "tree2"; "--" ]
  @ paths

let diff_happy () =
  case "diff-happy";
  std_repo_files ();
  r_discover ();
  r_store
    ~out:
      (nul_join
         [ "A"; "added.txt"; "D"; "deleted.txt"; "M"; "mod.txt";
           "R100"; "renamed.txt"; "T"; "type.txt"; "M"; "bin.dat";
           "M"; "tab\tname.txt"; "M"; "ignored.log"; "M";
           "nochunk.txt" ])
    (diff_args [ "--name-status"; "-z" ]);
  r_store
    ~out:
      (nul_join
         [ "5\t0\tadded.txt"; "0\t7\tdeleted.txt"; "3\t2\tmod.txt";
           "1\t1\trenamed.txt"; "-\t-\tbin.dat";
           "4\t4\ttab\tname.txt"; "2\t2\tignored.log";
           "9\t9\tnochunk.txt"; "badline"; "1\t2" ])
    (diff_args [ "--numstat"; "-z" ]);
  let chunk file body =
    "diff --git a/" ^ file ^ " b/" ^ file ^ "\n" ^ body
  in
  let patch_text =
    chunk "added.txt" "--- /dev/null\n+++ b/added.txt\n@@ -0,0 +1 @@\n+new\n"
    ^ chunk "deleted.txt" "--- a/deleted.txt\n+++ /dev/null\n@@ -1 +0,0 @@\n-old\n"
    ^ chunk "mod.txt" "--- a/mod.txt\n+++ b/mod.txt\n@@ -1 +1 @@\n-a\n+b\n"
    ^ chunk "renamed.txt" "--- a/renamed.txt\n+++ b/renamed.txt\t2026\n@@\n"
    ^ chunk "type.txt" "--- oldname\n+++ newname\n@@\n"
    ^ chunk "bin.dat" "Binary files a/bin.dat and b/bin.dat differ\n"
    ^ chunk "tab\tname.txt" "--- a/tab\tname.txt\n+++ b/tab\tname.txt\n@@\n"
    ^ chunk "ignored.log" "--- a/ignored.log\n+++ b/ignored.log\n@@\n"
    ^ chunk "orphan.txt" "Binary files differ\n"
  in
  r_store ~out:patch_text (patch_args ());
  r_check_ignore ~out:(nul_join [ "ignored.log" ])
    (nul_join
       [ "added.txt"; "deleted.txt"; "mod.txt"; "renamed.txt";
         "type.txt"; "bin.dat"; "tab\tname.txt"; "ignored.log";
         "nochunk.txt" ]);
  let t = mk () in
  show_diff "diff" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  dump_all ()

let diff_numstat_parse () =
  case "diff-numstat-parse";
  std_repo_files ();
  r_discover ();
  let files =
    [ "f1"; "f2"; "f3"; "f4"; "f5"; "f6"; "f7"; "f8"; "f9"; "f10" ]
  in
  r_store
    ~out:
      (nul_join
         (List.concat_map (fun f -> [ "M"; f ]) files))
    (diff_args [ "--name-status"; "-z" ]);
  r_store
    ~out:
      (nul_join
         [ "0x10\t0b101\tf1"; "1_0\t+5\tf2"; "-3\t010\tf3";
           " 5\t5 \tf4"; "4611686018427387904\t1\tf5";
           "-4611686018427387904\t0x_1\tf6"; "-\t5\tf7";
           "5\t-\tf8"; "0o17\t1__2\tf9"; "abc\t\tf10" ])
    (diff_args [ "--numstat"; "-z" ]);
  r_store ~out:"" (patch_args ());
  r_check_ignore ~out:"" (nul_join files);
  let t = mk () in
  show_diff "diff" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  dump_all ()

let diff_variants () =
  case "diff-variants";
  std_repo_files ();
  let t = mk () in
  show_diff "diff-paths-empty"
    (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ~paths:[] ());
  dump_log ();
  reset ();
  add_dir repo;
  r_discover ~code:128 ~err:"fatal: not a git repository\n" ();
  let t = mk () in
  show_diff "diff-not-git" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:128 ~err:"fatal: bad tree\n"
    (diff_args [ "--name-status"; "-z" ]);
  let t = mk () in
  show_diff "diff-error" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:1 ~err:""
    (diff_args [ "--name-status"; "-z" ]);
  let t = mk () in
  show_diff "diff-error-empty"
    (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:"" (diff_args [ "--name-status"; "-z" ]);
  let t = mk () in
  show_diff "diff-empty" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "M"; "a.txt"; "Dangling" ])
    (diff_args [ "--name-status"; "-z" ]);
  r_store ~code:1 ~out:"" (diff_args [ "--numstat"; "-z" ]);
  r_store ~code:1 ~out:"" (patch_args ());
  r_check_ignore ~out:"" (nul_join [ "a.txt" ]);
  let t = mk () in
  show_diff "diff-odd-parts"
    (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  dump_all ();
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "M"; "x.txt" ])
    (diff_args ~paths:[ "x.txt"; "a b.txt" ] [ "--name-status"; "-z" ]);
  r_store ~out:(nul_join [ "1\t1\tx.txt" ])
    (diff_args ~paths:[ "x.txt"; "a b.txt" ] [ "--numstat"; "-z" ]);
  r_store
    ~out:"diff --git a/x.txt b/x.txt\n--- a/x.txt\n+++ b/x.txt\n@@\n"
    (patch_args ~context:0 ~paths:[ "x.txt"; "a b.txt" ] ());
  r_check_ignore ~out:"" (nul_join [ "x.txt" ]);
  let t = mk () in
  show_diff "diff-paths-context0"
    (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ~context:0
       ~paths:[ "x.txt"; "a b.txt" ] ());
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "M"; "x.txt" ])
    (diff_args [ "--name-status"; "-z" ]);
  r_store ~out:(nul_join [ "1\t1\tx.txt" ])
    (diff_args [ "--numstat"; "-z" ]);
  r_store
    ~out:"diff --git a/x.txt b/x.txt\n--- a/x.txt\n+++ b/x.txt\n@@\n"
    (patch_args ~context:7 ());
  r_check_ignore ~out:"" (nul_join [ "x.txt" ]);
  let t = mk () in
  show_diff "diff-context7"
    (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ~context:7 ());
  dump_all ()

let big_chunk file total =
  let header =
    "diff --git a/" ^ file ^ " b/" ^ file ^ "\n--- a/" ^ file
    ^ "\n+++ b/" ^ file ^ "\n"
  in
  header ^ String.make (total - String.length header - 1) 'x' ^ "\n"

let diff_budget () =
  case "diff-budget";
  std_repo_files ();
  r_discover ();
  r_store
    ~out:(nul_join [ "M"; "big1"; "M"; "big2"; "M"; "small" ])
    (diff_args [ "--name-status"; "-z" ]);
  r_store
    ~out:(nul_join [ "1\t1\tbig1"; "1\t1\tbig2"; "1\t1\tsmall" ])
    (diff_args [ "--numstat"; "-z" ]);
  r_store
    ~out:
      (big_chunk "big1" 6000000 ^ big_chunk "big2" 6000000
       ^ big_chunk "small" 100)
    (patch_args ());
  r_check_ignore ~out:"" (nul_join [ "big1"; "big2"; "small" ]);
  let t = mk () in
  show_diff "diff" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  dump_log ();
  pint "counter" !Snapshot.counter;
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~out:(nul_join [ "M"; "exact"; "M"; "tiny" ])
    (diff_args [ "--name-status"; "-z" ]);
  r_store ~out:(nul_join [ "1\t1\texact"; "1\t1\ttiny" ])
    (diff_args [ "--numstat"; "-z" ]);
  r_store
    ~out:(big_chunk "exact" 10000000 ^ big_chunk "tiny" 60)
    (patch_args ());
  r_check_ignore ~out:"" (nul_join [ "exact"; "tiny" ]);
  let t = mk () in
  show_diff "diff-exact" (Snapshot.diff t ~from:"tree1" ~to_:"tree2" ());
  dump_log ();
  pint "counter" !Snapshot.counter

let restore_happy () =
  case "restore-happy";
  std_repo_files ();
  add_file (repo ^ "/keep.txt") "current keep\n";
  add_file (repo ^ "/gone.txt") "to remove\n";
  add_dir (repo ^ "/dirtree/nested");
  add_file (repo ^ "/dirtree/nested/deep.txt") "deep\n";
  add_link (repo ^ "/linkgone") "keep.txt";
  add_file (repo ^ "/other.txt") "current other\n";
  r_discover ();
  (* files_map order: keep(treeA), other(treeB), gone(treeA),
     dirtree(treeA), linkgone(treeB). Groups fold to
     treeB:[linkgone;other] then treeA:[dirtree;gone;keep],
     and treeB is processed first. *)
  r_store
    ~out:
      (nul_join
         [ "100644 blob aaa\tother.txt"; "record-without-tab" ])
    (store_args
       [ "ls-tree"; "-z"; "treeB"; "--"; ":(literal)linkgone";
         ":(literal)other.txt" ]);
  r_store ~env_index:idx_placeholder
    ~stdin:(nul_join [ ":(literal)other.txt" ])
    ~effects:[ w_effect (repo ^ "/other.txt") "restored other\n" ]
    (store_args
       [ "checkout"; "treeB"; "--pathspec-from-file=-";
         "--pathspec-file-nul" ]);
  r_store
    ~out:(nul_join [ "100644 blob bbb\tkeep.txt" ])
    (store_args
       [ "ls-tree"; "-z"; "treeA"; "--"; ":(literal)dirtree";
         ":(literal)gone.txt"; ":(literal)keep.txt" ]);
  r_store ~env_index:idx_placeholder
    ~stdin:(nul_join [ ":(literal)keep.txt" ])
    ~effects:[ w_effect (repo ^ "/keep.txt") "restored keep\n" ]
    (store_args
       [ "checkout"; "treeA"; "--pathspec-from-file=-";
         "--pathspec-file-nul" ]);
  let t = mk () in
  show_unit "restore"
    (Snapshot.restore t
       [ ("keep.txt", "treeA"); ("other.txt", "treeB");
         ("gone.txt", "treeA"); ("dirtree", "treeA");
         ("linkgone", "treeB") ]);
  dump_all ()

let restore_escape () =
  case "restore-escape";
  std_repo_files ();
  r_discover ();
  let t = mk () in
  let probe label path =
    show_unit label (Snapshot.restore t [ (path, "treeA") ])
  in
  probe "escape-dotdot" "../evil.txt";
  probe "escape-absolute" "/etc/passwd";
  probe "escape-nested" "a/../../evil.txt";
  probe "escape-sub" "sub/../../evil.txt";
  probe "escape-sibling" (root ^ "/repo2/evil.txt");
  probe "escape-weird" ("/../" ^ String.sub repo 1 (String.length repo - 1) ^ "/x.txt");
  dump_log ();
  reset ();
  std_repo_files ();
  add_file (repo ^ "/b.txt") "bee\n";
  r_discover ();
  r_store ~out:""
    (store_args
       [ "ls-tree"; "-z"; "treeA"; "--"; ":(literal)a/../b.txt" ]);
  let t = mk () in
  show_unit "restore-normalized-inside"
    (Snapshot.restore t [ ("a/../b.txt", "treeA") ]);
  dump_all ();
  reset ();
  std_repo_files ();
  add_file (repo ^ "/abs.txt") "abs\n";
  r_discover ();
  r_store ~out:""
    (store_args
       [ "ls-tree"; "-z"; "treeA"; "--";
         ":(literal)" ^ repo ^ "/abs.txt" ]);
  let t = mk () in
  show_unit "restore-absolute-inside"
    (Snapshot.restore t [ (repo ^ "/abs.txt", "treeA") ]);
  dump_all ()

let restore_empty_path () =
  case "restore-empty-path";
  std_repo_files ();
  r_discover ();
  r_store ~out:""
    (store_args [ "ls-tree"; "-z"; "treeA"; "--"; ":(literal)" ]);
  let t = mk () in
  show_unit "restore" (Snapshot.restore t [ ("", "treeA") ]);
  dump_all ()

let restore_dot_paths () =
  case "restore-dot-paths";
  std_repo_files ();
  add_file (repo ^ "/keep.txt") "keep\n";
  r_discover ();
  r_store ~out:""
    (store_args [ "ls-tree"; "-z"; "treeA"; "--"; ":(literal)." ]);
  let t = mk () in
  show_unit "restore-dot" (Snapshot.restore t [ (".", "treeA") ]);
  dump_all ()

let restore_failures () =
  case "restore-failures";
  std_repo_files ();
  let t = mk ~local:false () in
  show_unit "restore-disabled" (Snapshot.restore t [ ("a.txt", "treeA") ]);
  let t = mk () in
  transform_code t 0;
  show_unit "restore-transform-off"
    (Snapshot.restore t [ ("a.txt", "treeA") ]);
  reset ();
  add_dir repo;
  r_discover ~code:128 ~err:"fatal: not a git repository\n" ();
  let t = mk () in
  show_unit "restore-not-git" (Snapshot.restore t [ ("a.txt", "treeA") ]);
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:128 ~err:"fatal: bad tree\n"
    (store_args
       [ "ls-tree"; "-z"; "treeX"; "--"; ":(literal)a.txt" ]);
  let t = mk () in
  show_unit "restore-ls-tree-error"
    (Snapshot.restore t [ ("a.txt", "treeX") ]);
  reset ();
  std_repo_files ();
  r_discover ();
  r_store ~code:1 ~err:""
    (store_args
       [ "ls-tree"; "-z"; "treeX"; "--"; ":(literal)a.txt" ]);
  let t = mk () in
  show_unit "restore-ls-tree-empty"
    (Snapshot.restore t [ ("a.txt", "treeX") ]);
  reset ();
  std_repo_files ();
  add_file (repo ^ "/gone.txt") "still here\n";
  r_discover ();
  (* two groups: treeB processed first (fold order), its
     checkout fails; treeA must not run and gone.txt (absent
     in treeB) must not be removed *)
  r_store
    ~out:(nul_join [ "100644 blob aaa\tkeep.txt" ])
    (store_args
       [ "ls-tree"; "-z"; "treeB"; "--"; ":(literal)gone.txt";
         ":(literal)keep.txt" ]);
  r_store ~env_index:idx_placeholder ~code:1
    ~err:"error: checkout failed\n"
    ~stdin:(nul_join [ ":(literal)keep.txt" ])
    (store_args
       [ "checkout"; "treeB"; "--pathspec-from-file=-";
         "--pathspec-file-nul" ]);
  let t = mk () in
  show_unit "restore-checkout-error"
    (Snapshot.restore t
       [ ("a.txt", "treeA"); ("keep.txt", "treeB");
         ("gone.txt", "treeB") ]);
  dump_all ();
  reset ();
  std_repo_files ();
  r_discover ();
  r_store
    ~out:(nul_join [ "100644 blob aaa\ta.txt" ])
    (store_args
       [ "ls-tree"; "-z"; "treeA"; "--"; ":(literal)a.txt" ]);
  r_store ~env_index:idx_placeholder ~code:1 ~err:""
    ~stdin:(nul_join [ ":(literal)a.txt" ])
    (store_args
       [ "checkout"; "treeA"; "--pathspec-from-file=-";
         "--pathspec-file-nul" ]);
  let t = mk () in
  show_unit "restore-checkout-empty"
    (Snapshot.restore t [ ("a.txt", "treeA") ]);
  dump_all ()

let restore_tab_path () =
  case "restore-tab-path";
  std_repo_files ();
  add_file (repo ^ "/tab\tname.txt") "current\n";
  r_discover ();
  r_store
    ~out:(nul_join [ "100644 blob aaa\ttab\tname.txt" ])
    (store_args
       [ "ls-tree"; "-z"; "treeA"; "--";
         ":(literal)tab\tname.txt" ]);
  r_store ~env_index:idx_placeholder
    ~stdin:(nul_join [ ":(literal)tab\tname.txt" ])
    ~effects:[ w_effect (repo ^ "/tab\tname.txt") "restored\n" ]
    (store_args
       [ "checkout"; "treeA"; "--pathspec-from-file=-";
         "--pathspec-file-nul" ]);
  let t = mk () in
  show_unit "restore"
    (Snapshot.restore t [ ("tab\tname.txt", "treeA") ]);
  dump_all ()

let host_failures () =
  case "host-git-missing";
  std_repo_files ();
  Unix.putenv "PATH" "/tmp/snap_oracle_emptybin";
  mkdir_p "/tmp/snap_oracle_emptybin";
  let t = mk () in
  show_opt "capture-git-missing" (Snapshot.capture t);
  let t = mk () in
  show_files "files-git-missing"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ();
  reset ();
  std_repo_files ();
  r_discover ();
  Unix.putenv "PATH" "/tmp/snap_oracle_emptybin";
  let t = mk () in
  (* discover is cached after files? No: fresh t, discover
     runs without cwd and fails to spawn; use a t whose
     discover already succeeded via a first files call with
     git present, then remove git for the cwd branch. *)
  Unix.putenv "PATH" (!fake_bin ^ ":/usr/bin:/bin");
  r_store ~out:""
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  show_files "files-before" (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  Unix.putenv "PATH" "/tmp/snap_oracle_emptybin";
  show_files "files-cwd-git-missing"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ()

let host_cwd_missing () =
  case "host-cwd-missing";
  add_dir repo;
  let ghost = root ^ "/ghost" in
  r_discover ~out:(ghost ^ "\n.git\n.git\n") ();
  let t = mk () in
  show_files "files-ghost" (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ();
  reset ();
  (* directory and worktree both nonexistent: real_path
     falls back to the string, containment holds, init
     (no cwd) succeeds, then the capture list calls fail
     to chdir into the ghost worktree and exit 127 *)
  let ghost = root ^ "/ghost" in
  let ghost_store = data ^ "/snapshot/" ^ proj ^ "/" ^ md5 ghost in
  r_discover ~dir:(ghost ^ "/sub")
    ~out:(ghost ^ "\n.git\n.git\n") ();
  rule ~cwd:root
    ~effects:
      [ w_effect (ghost_store ^ "/HEAD") "ref: refs/heads/main\n";
        w_effect (ghost_store ^ "/config") "[core]\n" ]
    [ "--git-dir"; ghost_store; "--work-tree"; ghost; "init";
      "--quiet" ];
  let t = mk ~directory:(ghost ^ "/sub") () in
  show_opt "capture-ghost-sub" (Snapshot.capture t);
  dump_all ()

let host_signal () =
  case "host-signal";
  add_dir repo;
  rule ~cwd:root ~code:(-15) ~err:"terminated\n"
    [ "-C"; repo; "rev-parse"; "--show-toplevel"; "--git-dir";
      "--git-common-dir" ];
  let t = mk () in
  show_files "files-signal" (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  reset ();
  std_repo_files ();
  r_discover ();
  rule ~cwd:repo ~code:(-9) ~err:"killed\n"
    (store_args
       [ "diff"; "--name-only"; "--no-renames"; "-z"; "tree1";
         "tree2" ]);
  let t = mk () in
  show_files "files-diff-signal"
    (Snapshot.files t ~from:"tree1" ~to_:"tree2");
  dump_all ()

let () =
  fake_bin := Sys.argv.(1);
  Unix.putenv "FAKE_GIT_SCENARIO" scenario_path;
  Unix.putenv "FAKE_GIT_LOG" log_path;
  Unix.putenv "LC_ALL" "C";
  probes ();
  enabled_cases ();
  too_broad_cases ();
  discover_cases ();
  capture_happy ();
  capture_nonfresh ();
  capture_subdir ();
  capture_outside ();
  capture_disabled ();
  capture_init_fail ();
  capture_config_variants ();
  capture_list_failures ();
  capture_filtering ();
  capture_embedded_excluded ();
  capture_update_failures ();
  capture_write_failures ();
  capture_write_tree ();
  capture_check_ignore_code2 ();
  capture_store_index_dir ();
  capture_relative_data ();
  capture_symlink_directory ();
  capture_project_slash ();
  files_cases ();
  diff_happy ();
  diff_numstat_parse ();
  diff_variants ();
  diff_budget ();
  restore_happy ();
  restore_escape ();
  restore_empty_path ();
  restore_dot_paths ();
  restore_failures ();
  restore_tab_path ();
  host_failures ();
  host_cwd_missing ();
  host_signal ()
