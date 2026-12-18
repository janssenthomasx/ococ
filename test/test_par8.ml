(* par8: first-start global dirs + log file, deps gate scope. *)
open Ocaml_opencode_lib

let () =
  let root = Filename.temp_file "par8" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let paths =
    Global_paths.of_env (function
      | "HOME" -> Some root
      | "TMPDIR" -> Some (Filename.concat root "tmp")
      | _ -> None)
  in
  Global_paths.ensure_dirs paths;
  List.iter
    (fun dir ->
      if not (Sys.file_exists dir) then failwith ("missing dir " ^ dir))
    [
      paths.Global_paths.data;
      paths.config;
      paths.state;
      paths.log;
      paths.bin;
      paths.repos;
      paths.tmp;
    ];
  (* idempotent *)
  Global_paths.ensure_dirs paths;
  print_endline "test_par8 ok"
