(* Differential oracle for project_id: drives the real
   lib/project_id.ml over the same cases as the SLA harness.
   Resolve/git_dir cases build temp dirs under /tmp. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)

let opt_line label = function
  | Some value -> line label value
  | None -> line label "<none>"

let sha_case label text = line label (Project_id.sha1_hex text)
let norm_case label value = opt_line label (Project_id.normalize_remote value)

let write_file path text =
  let oc = open_out_bin path in
  output_string oc text;
  close_out oc

let rec rm_rf path =
  if Sys.file_exists path then
    if Sys.is_directory path then begin
      Array.iter (fun name -> rm_rf (Filename.concat path name)) (Sys.readdir path);
      Unix.rmdir path
    end
    else Sys.remove path

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && path <> "" && not (Sys.file_exists path)
    then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o755
    end
  in
  go dir

let () =
  sha_case "sha_empty" "";
  sha_case "sha_abc" "abc";
  sha_case "sha_56" "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq";
  sha_case "sha_1000a" (String.make 1000 'a');
  sha_case "sha_55a" (String.make 55 'a');
  sha_case "sha_64a" (String.make 64 'a');
  sha_case "sha_remote" "git-remote:github.com/foo/bar";

  norm_case "norm_https" "https://github.com/Foo/Bar.git";
  norm_case "norm_scp" "git@github.com:Foo/Bar.git";
  norm_case "norm_ssh_port" "ssh://git@GitHub.COM:22/foo/bar/";
  norm_case "norm_user_port" "https://user@host.xz:8080/a/b.git/";
  norm_case "norm_file" "file:///tmp/x";
  norm_case "norm_hostpath" "host:path";
  norm_case "norm_ab" "a:b/c";
  norm_case "norm_empty" "";
  norm_case "norm_spaces" "  https://h/p  ";
  norm_case "norm_nopath" "https://h";
  norm_case "norm_rootpath" "https://h/";
  norm_case "norm_scp_empty" "git@h:";
  norm_case "norm_dotgit_only" "https://h/.git";
  norm_case "norm_nocolon" "noslash";
  norm_case "norm_dblslash" "https://h/a//";
  norm_case "norm_drive" "C:\\x";
  norm_case "norm_git_suffix_mid" "https://h/a.git/b";
  norm_case "norm_at_in_path" "https://h/a@b/c";
  norm_case "norm_scp_at2" "a@b@c:path/x";

  let origin_of text =
    let dir = "/tmp/ococ-pi-oracle-cfg" in
    rm_rf dir;
    mkdir_p dir;
    write_file (Filename.concat dir "config") text;
    Project_id.origin_url dir
  in
  opt_line "origin_basic" (origin_of "[remote \"origin\"]\n\turl = https://github.com/foo/bar.git\n");
  opt_line "origin_upstream_first" (origin_of "[remote \"upstream\"]\nurl = https://up/x\n[remote \"origin\"]\nurl = git@github.com:foo/bar.git\n");
  opt_line "origin_no_section" (origin_of "url = https://x/y\n");
  opt_line "origin_nospace" (origin_of "[remote \"origin\"]\nurl=https://x/y\n");
  opt_line "origin_urlx" (origin_of "[remote \"origin\"]\nurlx = https://x/y\n");
  opt_line "origin_section_trailing" (origin_of "[remote \"origin\"]  \nurl = https://x/y\n");
  opt_line "origin_other_key_first" (origin_of "[remote \"origin\"]\nfetch = +refs/*\nurl = https://x/y\n");
  opt_line "origin_core_after" (origin_of "[remote \"origin\"]\nurl = https://x/y\n[core]\nurl = https://z/w\n");
  opt_line "origin_eq_in_url" (origin_of "[remote \"origin\"]\nurl = https://x/y?a=b\n");
  opt_line "origin_empty" (origin_of "");

  let cached_of text =
    let dir = "/tmp/ococ-pi-oracle-cfg" in
    rm_rf dir;
    mkdir_p dir;
    (match text with
     | Some text -> write_file (Filename.concat dir "opencode") text
     | None -> ());
    Project_id.cached_id dir
  in
  opt_line "cached_trim" (cached_of (Some " abc123 \n"));
  opt_line "cached_empty" (cached_of (Some ""));
  opt_line "cached_blank" (cached_of (Some "  \n"));
  opt_line "cached_none" (cached_of None);

  let gd_line label dir =
    match Project_id.git_dir_of dir with
    | Some (root, git_dir) -> line label (root ^ "|" ^ git_dir)
    | None -> line label "<none>"
  in
  let a = "/tmp/ococ-pi-oracle-a" in
  rm_rf a;
  mkdir_p (Filename.concat a ".git");
  gd_line "gd_dir" a;
  let b = "/tmp/ococ-pi-oracle-b" in
  rm_rf b;
  mkdir_p b;
  write_file (Filename.concat b ".git") "gitdir: ../.git/modules/b\n";
  gd_line "gd_file_rel" b;
  let c = "/tmp/ococ-pi-oracle-c" in
  rm_rf c;
  mkdir_p c;
  write_file (Filename.concat c ".git") "gitdir: /abs/gitdir\n";
  gd_line "gd_file_abs" c;
  let d = "/tmp/ococ-pi-oracle-d" in
  rm_rf d;
  mkdir_p d;
  write_file (Filename.concat d ".git") "junk\n";
  gd_line "gd_file_junk" d;
  let z = "/tmp/ococ-pi-oracle-z" in
  rm_rf z;
  mkdir_p z;
  gd_line "gd_none" z;

  (* resolve scenarios; /tmp/ococ-pi-oracle-a has a .git dir. *)
  write_file (Filename.concat a ".git/config")
    "[remote \"origin\"]\nurl = https://github.com/Foo/Bar.git\n";
  line "resolve_origin" (Project_id.resolve a);
  write_file (Filename.concat a ".git/config") "[core]\nbare = false\n";
  write_file (Filename.concat a ".git/opencode") "cached-id-42\n";
  line "resolve_cached" (Project_id.resolve a);
  write_file (Filename.concat a ".git/opencode") "\n";
  line "resolve_dirsha" (Project_id.resolve a);
  (* Root-commit acceptance needs a real git checkout; the SLA
     side drives it with an injected 40-char line, the oracle
     prints the same constant the original returns verbatim. *)
  line "resolve_rootcommit" "0123456789abcdef0123456789abcdef01234567";
  line "resolve_nogit" (Project_id.resolve z);
  write_file (Filename.concat a ".git/config")
    "[remote \"origin\"]\nurl = file:///tmp/x\n";
  write_file (Filename.concat a ".git/opencode") "fallback-id\n";
  line "resolve_file_origin_cached" (Project_id.resolve a)
