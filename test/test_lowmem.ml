open Ocaml_opencode_lib
let () =
  Gc.set {(Gc.get()) with Gc.space_overhead=40; Gc.max_overhead=500};
  let opts = Catalog_fetch.default_options ~app_version:"2.5.1" ~user_agent:"x" ~cache_dir:"/tmp/lm-cache-none" in
  match Catalog_fetch.get (Catalog_fetch.create opts) with
  | Error e -> failwith e.Catalog_fetch.message
  | Ok cat ->
    assert (List.length cat > 100);
    let heap_mb = (Gc.stat ()).Gc.heap_words * 8 / 1048576 in
    Printf.printf "catalog providers=%d heap=%dMiB\n" (List.length cat) heap_mb;
    assert (heap_mb < 32)
