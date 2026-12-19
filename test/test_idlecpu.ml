(* Idle/startup CPU: catalog get is single-flight under
   concurrent callers (one decode, shared result), and sqrequest
   discovery is memoized (repeat finds return the same path
   without rescanning). *)

open Ocaml_opencode_lib

let () =
  let dir = Filename.temp_file "idlecpu" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let options =
    {
      (Catalog_fetch.default_options ~app_version:"2.5.1"
         ~user_agent:"opencode/2.5.1" ~cache_dir:dir)
      with
      fetch_enabled = false;
    }
  in
  let t = Catalog_fetch.create options in
  let results = Array.make 8 None in
  let threads =
    Array.init 8 (fun i ->
        Thread.create
          (fun () -> results.(i) <- Some (Catalog_fetch.get t))
          ())
  in
  Array.iter Thread.join threads;
  let first =
    match results.(0) with
    | Some (Ok catalog) -> catalog
    | _ -> failwith "catalog get failed"
  in
  if first = [] then failwith "bundled catalog empty";
  Array.iter
    (function
      | Some (Ok catalog) ->
          if catalog != first then
            failwith "concurrent get decoded separate catalogs"
      | _ -> failwith "concurrent get failed")
    results;
  (* Discovery memo: same result twice, no crash either way. *)
  let a = Sqrequest.find () in
  let b = Sqrequest.find () in
  if a <> b then failwith "sqrequest find not stable";
  print_endline "test_idlecpu ok"
