(* Oracle for the file_access differential. Materializes a
   fixture tree under FIXDIR (dirs, files, symlinks incl. a
   dangling link and a loop), then prints canonical results
   for the lexical helpers, windows_path, project_root,
   real_prefix, external_boundary via resolve, and the
   target-level functions. The SLA harness injects the same
   fixture as FaFsFacts (GAPS.md G64). *)

let fix = Sys.getenv "FIXDIR"

let mkdir_p path =
  let rec go p =
    if p = "/" || p = "." then ()
    else if Sys.file_exists p then ()
    else (
      go (Filename.dirname p);
      Unix.mkdir p 0o755)
  in
  go path

let write_file path =
  let oc = open_out path in
  output_string oc "x";
  close_out oc

let () =
  mkdir_p (fix ^ "/proj/.git");
  mkdir_p (fix ^ "/proj/sub");
  write_file (fix ^ "/proj/file.txt");
  write_file (fix ^ "/proj/sub/deep.txt");
  mkdir_p (fix ^ "/outside");
  write_file (fix ^ "/outside/secret.txt");
  Unix.symlink (fix ^ "/outside") (fix ^ "/proj/link_out");
  Unix.symlink "../outside" (fix ^ "/proj/link_rel");
  Unix.symlink "file.txt" (fix ^ "/proj/link_file");
  Unix.symlink (fix ^ "/nope/x") (fix ^ "/proj/dangling");
  Unix.symlink "loop2" (fix ^ "/proj/loop1");
  Unix.symlink "loop1" (fix ^ "/proj/loop2");
  mkdir_p (fix ^ "/hgproj/inner");
  write_file (fix ^ "/hgproj/.hg");
  mkdir_p (fix ^ "/plain/a/b")

let line name value = Printf.printf "%s=%s\n" name value

let opt_str = function Some s -> s | None -> "-"

let kind_str = function
  | Some File_access.File -> "file"
  | Some File_access.Directory -> "dir"
  | None -> "-"

let () =
  (* lexical helpers *)
  line "norm1" (File_access.normalize_absolute "/a//b/./c/../d");
  line "norm2" (File_access.normalize_absolute "/");
  line "norm3" (File_access.normalize_absolute "/../..");
  line "norm4" (File_access.normalize_absolute "a/b");
  line "norm5" (File_access.normalize_absolute "/a/b/../../c");
  line "norm6" (File_access.normalize_absolute "/a/b/c/");
  line "dir1" (File_access.dirname "/");
  line "dir2" (File_access.dirname "/a");
  line "dir3" (File_access.dirname "/a/b/c");
  line "dir4" (File_access.dirname "/a//b/");
  line "rel1" (File_access.relative "/a/b" "/a/b");
  line "rel2" (File_access.relative "/a/b" "/a/c/d");
  line "rel3" (File_access.relative "/" "/a");
  line "rel4" (File_access.relative "/a" "/");
  line "rel5" (File_access.relative "/a/b/c" "/x");
  line "rel6" (File_access.relative "/a/b" "/a/b/c/d");
  line "con1" (string_of_bool (File_access.contains "/a/b" "/a/b"));
  line "con2" (string_of_bool (File_access.contains "/a/b" "/a/bc"));
  line "con3" (string_of_bool (File_access.contains "/a/b" "/a/b/c"));
  line "con4" (string_of_bool (File_access.contains "/" "/a"));
  line "con5" (string_of_bool (File_access.contains "/a" "/a/../a"));
  line "con6" (string_of_bool (File_access.contains "/a/b" "/a"));
  line "con7" (string_of_bool (File_access.contains "/a/b" "/a/b/../c"));
  (* windows_path *)
  let wp name path =
    line name (File_access.windows_path ~win32:true path)
  in
  wp "wp1" "/cygdrive/c/foo";
  wp "wp2" "/cygdrive/C:/foo";
  wp "wp3" "/mnt/d";
  wp "wp4" "/mnt/data/x";
  wp "wp5" "/e/work";
  wp "wp6" "/home/user";
  wp "wp7" "relative/path";
  wp "wp8" "/cygdrive/1x";
  wp "wp9" "/cygdrive/";
  wp "wp10" "/mnt/C:\\work";
  wp "wp11" "/z";
  line "wp12" (File_access.windows_path "/cygdrive/c/foo");
  (* resolve_path *)
  let rp name ?(win32 = false) home dir input =
    line name (File_access.resolve_path ~win32 ~home dir input)
  in
  rp "rp1" "/home/u" "/work" "~";
  rp "rp2" "/home/u" "/work" "~/x/y";
  rp "rp3" ~win32:true "/home/u" "/work" "~\\x";
  rp "rp4" ~win32:true "/home/u" "/work" "/cygdrive/c/x";
  rp "rp5" "/home/u" "/work" "~other";
  rp "rp6" "/home/u" "/work" "~\\x";
  rp "rp7" "/home/u" "/work" "../up";
  rp "rp8" "/home/u" "/work" "/abs/../p";
  rp "rp9" "/home/u/" "/work" "~/x";
  (* key / always / parent *)
  line "key1" (File_access.key ~environment_id:"env1" "/a/b");
  line "key2" (File_access.key ~environment_id:"" "/x");
  let mk_target ?machine ?external_directory absolute resource =
    {
      File_access.absolute;
      resource;
      external_directory;
      environment_id = "e9";
      machine;
    }
  in
  line "always1"
    (File_access.always (mk_target ~machine:"m1" "/a" "a"));
  line "always2" (File_access.always (mk_target "/a" "a"));
  let par = File_access.parent (mk_target "/a/b/c" "c") in
  line "parent1" (fst par ^ "|" ^ snd par);
  (* external_directory_request *)
  let ext resource save =
    Some
      {
        File_access.action = "external_directory";
        directory = "/d";
        resource;
        save;
      }
  in
  let show_req name targets =
    match File_access.external_directory_request targets with
    | None -> line name "none"
    | Some (action, resources, save) ->
        line name
          (action ^ "|" ^ String.concat "," resources ^ "|"
          ^
          match save with
          | Some ss -> String.concat "," ss
          | None -> "-")
  in
  show_req "req1"
    [
      mk_target ?external_directory:(ext "/a/*" (Some "/a/*")) "/a/x" "/a/x";
      mk_target "/p/f" "f";
      mk_target ?external_directory:(ext "/a/*" (Some "/x/*")) "/a/y" "/a/y";
      mk_target ?external_directory:(ext "/b/*" None) "/b/z" "/b/z";
    ];
  show_req "req2"
    [
      mk_target ?external_directory:(ext "/a/*" (Some "/a/*")) "/a/x" "/a/x";
      mk_target ?external_directory:(ext "/b/*" (Some "/b/*")) "/b/z" "/b/z";
    ];
  show_req "req3" [ mk_target "/p/f" "f" ];
  show_req "req4" [];
  (* project_root / real_prefix on the fixture *)
  let exists p =
    try
      ignore (Unix.stat p);
      true
    with Unix.Unix_error _ -> false
  in
  line "root1"
    (opt_str (File_access.project_root ~exists (fix ^ "/proj/sub")));
  line "root2"
    (opt_str (File_access.project_root ~exists (fix ^ "/hgproj/inner")));
  line "root3"
    (opt_str (File_access.project_root ~exists (fix ^ "/plain/a/b")));
  line "root4"
    (opt_str (File_access.project_root ~exists (fix ^ "/proj/.git")));
  line "root5" (opt_str (File_access.project_root ~exists "/"));
  line "real1" (File_access.real_prefix (fix ^ "/proj/link_out/secret.txt"));
  line "real2" (File_access.real_prefix (fix ^ "/proj/link_out/new.txt"));
  line "real3" (File_access.real_prefix (fix ^ "/proj/dangling/sub"));
  line "real4" (File_access.real_prefix (fix ^ "/proj/loop1/x"));
  line "real5" (File_access.real_prefix (fix ^ "/proj/link_rel/secret.txt"));
  line "real6" (File_access.real_prefix (fix ^ "/proj/link_file"));
  line "real7" (File_access.real_prefix (fix ^ "/proj/sub/../file.txt"));
  line "real8" (File_access.real_prefix (fix ^ "/nope/x"));
  (* resolve *)
  let type_following p =
    try
      match (Unix.stat p).Unix.st_kind with
      | Unix.S_DIR -> Some File_access.Directory
      | Unix.S_REG -> Some File_access.File
      | _ -> None
    with Unix.Unix_error _ -> None
  in
  let mk_ctx ready =
    {
      File_access.directory = fix ^ "/proj";
      project_directory = fix ^ "/proj";
      home = fix ^ "/proj";
      environment_id = "env1";
      type_following;
      exists;
      ready;
    }
  in
  let show_target name (t : File_access.target) =
    let ext =
      match t.external_directory with
      | None -> "-"
      | Some e ->
          e.directory ^ "," ^ e.resource ^ "," ^ opt_str e.save
    in
    line name
      (t.absolute ^ "|" ^ t.resource ^ "|" ^ ext ^ "|"
      ^ t.environment_id ^ "|" ^ opt_str t.machine)
  in
  let ctx = mk_ctx true in
  let cold = mk_ctx false in
  show_target "res1" (File_access.resolve ctx "file.txt");
  show_target "res2" (File_access.resolve ctx "sub/deep.txt");
  show_target "res3" (File_access.resolve ctx ".");
  show_target "res4" (File_access.resolve ctx "sub/../file.txt");
  show_target "res5" (File_access.resolve ctx "../outside/secret.txt");
  show_target "res6" (File_access.resolve ctx "link_out/secret.txt");
  show_target "res7" (File_access.resolve ctx "link_file");
  show_target "res8" (File_access.resolve ctx "dangling");
  show_target "res9" (File_access.resolve ctx "loop1");
  show_target "res10"
    (File_access.resolve ctx ~kind:File_access.Directory "newdir");
  show_target "res11" (File_access.resolve ctx "../plain/a/b");
  show_target "res12" (File_access.resolve ctx (fix ^ "/hgproj/inner"));
  show_target "res13"
    (File_access.resolve ctx ~working_directory:(fix ^ "/proj/sub")
       "../file.txt");
  show_target "res14" (File_access.resolve ctx "~/file.txt");
  show_target "res15" (File_access.resolve cold "../outside/secret.txt");
  show_target "res16"
    (File_access.resolve cold ~kind:File_access.File
       "../outside/secret.txt");
  show_target "res17"
    (File_access.resolve cold ~kind:File_access.Directory "../plain/a/b");
  show_target "res18" (File_access.resolve ctx "link_rel/secret.txt");
  show_target "res19" (File_access.resolve ctx "link_out");
  show_target "res20" (File_access.resolve ctx "..");
  show_target "res21"
    (File_access.resolve ctx ~kind:File_access.File "newfile.txt");
  show_target "res22" (File_access.resolve cold "file.txt");
  line "kind1" (kind_str (type_following (fix ^ "/proj/link_file")));
  line "kind2" (kind_str (type_following (fix ^ "/proj/dangling")))
