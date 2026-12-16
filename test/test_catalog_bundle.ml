open Ocaml_opencode_lib

(* Bundled catalog snapshot: embedded snapshot.txt (gzip+base64)
   decodes offline and populate precedence is
   file > pending > KV > bundled > fetch, as in models-dev.ts. *)

let check name cond = if not cond then failwith ("check failed: " ^ name)

let temp_dir () =
  let path = Filename.temp_file "catalog-bundle-cache" "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  path

let provider_ids catalog =
  List.map (fun (s : Models_catalog.snapshot) -> s.provider.id) catalog

let () =
  check "raw length" (Catalog_snapshot.raw_length = 10989488);
  check "embedded is compressed"
    (String.length Catalog_snapshot.gzip_base64 < Catalog_snapshot.raw_length / 4);
  let cache_dir = temp_dir () in
  let opts =
    {
      (Catalog_fetch.default_options ~app_version:"2.5.1"
         ~user_agent:"opencode/latest/2.5.1/cli" ~cache_dir) with
      Catalog_fetch.fetch_enabled = false;
    }
  in
  check "default bundled present" (opts.bundled <> None);
  let t = Catalog_fetch.create opts in
  (match Catalog_fetch.get t with
   | Ok catalog ->
       let ids = provider_ids catalog in
       check "bundled providers many" (List.length ids > 50);
       check "bundled has opencode" (List.mem "opencode" ids);
       check "bundled has anthropic" (List.mem "anthropic" ids);
       let models =
         List.fold_left
           (fun acc (s : Models_catalog.snapshot) ->
             acc + List.length s.models)
           0 catalog
       in
       check "bundled models many" (models > 1000);
       Printf.printf "bundled providers=%d models=%d\n" (List.length ids)
         models
   | Error e -> failwith ("bundled get: " ^ e.Catalog_fetch.message));
  (* snapshot disabled + fetch disabled + no cache = empty *)
  let opts_off =
    { opts with Catalog_fetch.snapshot_enabled = false }
  in
  (match Catalog_fetch.get (Catalog_fetch.create opts_off) with
   | Ok [] -> ()
   | Ok _ -> failwith "snapshot off should be empty"
   | Error e -> failwith e.message);
  (* file beats bundled *)
  let file = Filename.concat cache_dir "catalog.json" in
  let channel = open_out_bin file in
  output_string channel
    {|{"onlyfile": {"id": "onlyfile", "name": "Only", "env": ["ONLYFILE_API_KEY"], "models": {"m1": {"id": "m1", "type": "chat", "name": "M1", "release_date": "2026-01-01", "modalities": {"input": ["text"], "output": ["text"]}, "capabilities": {"tools": {"supported": true}, "reasoning": {"supported": false}}, "limit": {"context": 1000, "output": 100}, "api": {"chat": {"base_url": "https://example.invalid/v1", "sdk": {"opencodeai": "@opencode/ai/providers/openai/chat"}}}}}}}|};
  close_out channel;
  let opts_file = { opts with Catalog_fetch.file = Some file } in
  (match Catalog_fetch.get (Catalog_fetch.create opts_file) with
   | Ok catalog -> check "file beats bundled" (provider_ids catalog = [ "onlyfile" ])
   | Error e -> failwith e.message);
  print_endline "test_catalog_bundle ok"
