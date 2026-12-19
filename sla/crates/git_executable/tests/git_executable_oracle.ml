(* Differential oracle for git_executable. Runs in /tmp/gcwd
   (created by the runner) so host_resolve is deterministic. *)

open Git_executable

let () =
  let paths =
    [
      ""; "."; ".."; "/"; "//"; "a"; "a/b"; "a/./b"; "a/../b"; "../a";
      "../../a"; "/a/b/../../c"; "/../a"; "a//b///c"; "./a"; "a/.";
      "a/.."; "/a/.."; "a/b/c/../../../d"; "a/b/../../../../d";
      "/usr/bin/git"; "usr/bin/git"; "/Applications/Xcode.app/Contents/Developer";
      "a/./././b"; "..a"; "a.."; "..."; "a/.../b";
    ]
  in
  List.iteri
    (fun i p ->
      Printf.printf "norm %d [%s]\n" i (posix_normalize p);
      Printf.printf "abs %d %s\n" i (if posix_is_absolute p then "true" else "false");
      Printf.printf "resolve %d [%s]\n" i (host_resolve p))
    paths;
  List.iteri
    (fun i (d, f) -> Printf.printf "join %d [%s]\n" i (posix_join d f))
    [
      ("/a", "usr/bin/git"); ("/a/", "b"); ("a", "b"); ("/", "b");
      ("", "b"); ("/a/b", "../c"); ("/a", "/b");
    ];
  (* darwin_developer_dirs via injected read_link + env control *)
  let no_link _ = None in
  let some_link _ = Some "/opt/dev" in
  let show_dirs label dirs =
    Printf.printf "dirs %s [%s]\n" label (String.concat ";" dirs)
  in
  Unix.putenv "DEVELOPER_DIR" "  /env/dir  ";
  show_dirs "env" (darwin_developer_dirs ~read_link:no_link ());
  show_dirs "explicit" (darwin_developer_dirs ~developer_dir:"/explicit" ~read_link:some_link ());
  show_dirs "explicit-empty" (darwin_developer_dirs ~developer_dir:"" ~read_link:some_link ());
  show_dirs "explicit-spaces" (darwin_developer_dirs ~developer_dir:"  " ~read_link:no_link ());
  Unix.putenv "DEVELOPER_DIR" "   ";
  show_dirs "env-blank-link" (darwin_developer_dirs ~read_link:some_link ());
  show_dirs "env-blank-nolink" (darwin_developer_dirs ~read_link:no_link ());
  (* resolve_git_executable with injected exists/developer_dirs *)
  let exists_in set p = List.mem p set in
  let cases =
    [
      ("win32", Some "C:\\git\\git.exe", [], []);
      ("win32", Some "git.exe", [], []);
      ("win32", None, [], []);
      ("linux", Some "/usr/bin/git", [], []);
      ("linux", None, [], []);
      ("darwin", None, [], []);
      ("darwin", Some "/opt/homebrew/bin/git", [], []);
      ("darwin", Some "/usr/bin/git", [ "/Library/Developer/CommandLineTools/usr/bin/git" ], []);
      ("darwin", Some "/usr/bin/git", [], []);
      ("darwin", Some "/usr/bin/git", [ "/Applications/Xcode.app/Contents/Developer/usr/bin/git" ], []);
      ("darwin", Some "git", [], []);
      ("darwin", Some "/usr/bin/../bin/git", [ "/Library/Developer/CommandLineTools/usr/bin/git" ], []);
    ]
  in
  List.iteri
    (fun i (platform, resolved, existing, _dirs) ->
      Printf.printf "resolve-git %d [%s]\n" i
        (resolve_git_executable ~exists:(exists_in existing) platform resolved))
    cases;
  (* explicit developer_dirs *)
  Printf.printf "resolve-git-dirs [%s]\n"
    (resolve_git_executable
       ~developer_dirs:[ ""; "relative"; "/custom/dev" ]
       ~exists:(exists_in [ "/custom/dev/usr/bin/git" ]) "darwin"
       (Some "/usr/bin/git"));
  Printf.printf "resolve-git-dirs-shim [%s]\n"
    (resolve_git_executable ~developer_dirs:[ "/usr" ]
       ~exists:(exists_in [ "/usr/bin/git" ]) "darwin" (Some "/usr/bin/git"));
  (* git_executable dispatch: which_git consulted only win32/darwin *)
  Printf.printf "git-exe linux [%s]\n" (git_executable "linux" (fun () -> Some "/x/git"));
  Printf.printf "git-exe win32 [%s]\n" (git_executable "win32" (fun () -> Some "git.exe"));
  Printf.printf "git-exe darwin-none [%s]\n" (git_executable "darwin" (fun () -> None))
