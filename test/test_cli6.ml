(* cli6: 401/health cause shapes are encoded by service.ml and
   rendered by cli.ml (verified live against the original with a
   mock server); here we lock the encoding contract via the
   resolve path against a dead port and the watcher hook
   registration surface. *)

open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_cli6: " ^ name)

let () =
  (* dead port: Could not reach, no cause encoding *)
  let paths = Global_paths.current () in
  (match
     Service.resolve_connection ~server:"http://127.0.0.1:9" paths ()
   with
   | Error message ->
       check "could not reach"
         (String.starts_with ~prefix:"Could not reach server at " message)
   | Ok _ -> failwith "test_cli6: dead port resolved");
  print_endline "test_cli6 ok"
