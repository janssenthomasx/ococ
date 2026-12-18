(* par90b (security review 2026-12-19, item 2): file-tool
   isolation. A symlink inside the workspace landing outside is
   judged by where it actually lands, including dangling links
   (realpath fails, but a write through the link still lands at
   its target) and chains ending in one. Shell workdir resolves
   through the same FileAccess boundary as the file tools. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par90b: " ^ name)

let temp_dir () =
  let dir = Filename.temp_file "par90b" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  Unix.realpath dir

let external_of ~cwd path =
  (Tool_read.resolve_target ~cwd path).File_access.external_directory

let () =
  let base = temp_dir () in
  let workspace = Filename.concat base "workspace" in
  let outside = Filename.concat base "outside" in
  Unix.mkdir workspace 0o755;
  Unix.mkdir outside 0o755;
  (* plain internal file: no external request *)
  check "internal plain"
    (external_of ~cwd:workspace (Filename.concat workspace "a.txt") = None);
  (* live symlink to outside: external *)
  Unix.symlink outside (Filename.concat workspace "live-out");
  check "live symlink out is external"
    (external_of ~cwd:workspace (Filename.concat workspace "live-out/x.txt")
    <> None);
  (* dangling symlink to a nonexistent outside target: a write
     through it lands outside, so it must ask external *)
  Unix.symlink
    (Filename.concat outside "not-yet.txt")
    (Filename.concat workspace "dangling-out");
  check "dangling symlink out is external"
    (external_of ~cwd:workspace (Filename.concat workspace "dangling-out")
    <> None);
  (* chain: link -> link -> dangling outside *)
  Unix.symlink "dangling-out" (Filename.concat workspace "chain");
  check "chain to dangling out is external"
    (external_of ~cwd:workspace (Filename.concat workspace "chain") <> None);
  (* dangling symlink staying inside: internal *)
  Unix.symlink
    (Filename.concat workspace "later.txt")
    (Filename.concat workspace "dangling-in");
  check "dangling symlink in is internal"
    (external_of ~cwd:workspace (Filename.concat workspace "dangling-in")
    = None);
  (* relative dangling target escaping via .. *)
  Unix.symlink "../outside/rel.txt" (Filename.concat workspace "rel-out");
  check "relative dangling escape is external"
    (external_of ~cwd:workspace (Filename.concat workspace "rel-out") <> None);
  (* symlink loop: terminates, judged internal lexically (the
     eventual open fails with ELOOP either way) *)
  Unix.symlink "loop-b" (Filename.concat workspace "loop-a");
  Unix.symlink "loop-a" (Filename.concat workspace "loop-b");
  check "loop terminates"
    (external_of ~cwd:workspace (Filename.concat workspace "loop-a") = None);
  (* shell workdir through a symlink landing outside asks
     external_directory; internal workdir does not *)
  let requests workdir =
    Tool_bash.permission_requests ~cwd:workspace
      {
        Tool_bash.command = "ls";
        workdir = Some workdir;
        timeout = None;
        background = None;
      }
  in
  check "shell workdir symlink out asks external"
    (List.exists
       (fun (request : Tool_bash.permission_request) ->
         request.action = "external_directory")
       (requests (Filename.concat workspace "live-out")));
  check "shell workdir internal no external"
    (not
       (List.exists
          (fun (request : Tool_bash.permission_request) ->
            request.action = "external_directory")
          (requests workspace)));
  print_endline "test_par90b ok"
