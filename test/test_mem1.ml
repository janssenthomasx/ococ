open Ocaml_opencode_lib

(* mem1: catalog decode RSS. Cold bundled decode must not churn a
   full 11MB JSON tree at once; sharded per-provider decode keeps
   peak heap close to the live catalog. *)

let check name cond = if not cond then failwith ("check failed: " ^ name)

let rss_kb () =
  let channel = open_in "/proc/self/status" in
  Fun.protect
    ~finally:(fun () -> close_in_noerr channel)
    (fun () ->
      let rec loop () =
        match input_line channel with
        | line ->
            if String.length line > 6 && String.sub line 0 6 = "VmHWM:" then
              Scanf.sscanf line "VmHWM: %d kB" Fun.id
            else loop ()
        | exception End_of_file -> 0
      in
      loop ())

let report label =
  let stat = Gc.stat () in
  Printf.printf "%s hwm=%dMB heap=%dMB live=%dMB top_heap=%dMB\n%!" label
    (rss_kb () / 1024)
    (stat.Gc.heap_words * 8 / 1048576)
    (stat.Gc.live_words * 8 / 1048576)
    (stat.Gc.top_heap_words * 8 / 1048576)

let temp_dir () =
  let path = Filename.temp_file "mem1-cache" "" in
  Sys.remove path;
  Unix.mkdir path 0o700;
  path

let () =
  Gc.set
    {
      (Gc.get ()) with
      Gc.space_overhead = 80;
      Gc.max_overhead = 200;
    };
  report "start";
  let cache_dir = temp_dir () in
  let opts =
    {
      (Catalog_fetch.default_options ~app_version:"2.5.1"
         ~user_agent:"opencode/latest/2.5.1/cli" ~cache_dir) with
      Catalog_fetch.fetch_enabled = false;
    }
  in
  let catalog =
    match Catalog_fetch.get (Catalog_fetch.create opts) with
    | Ok catalog -> catalog
    | Error e -> failwith e.Catalog_fetch.message
  in
  report "cold decode";
  let providers = List.length catalog in
  let models =
    List.fold_left
      (fun acc (s : Models_catalog.snapshot) -> acc + List.length s.models)
      0 catalog
  in
  Printf.printf "providers=%d models=%d\n%!" providers models;
  check "providers many" (providers > 50);
  check "cold decode hwm budget" (rss_kb () < 90 * 1024);
  check "models many" (models > 1000);

  (* distinct-value census for interning candidates *)
  let census name values =
    let tbl = Hashtbl.create 1024 in
    List.iter
      (fun v ->
        let n = Option.value (Hashtbl.find_opt tbl v) ~default:0 in
        Hashtbl.replace tbl v (n + 1))
      values;
    let total_bytes =
      List.fold_left (fun acc v -> acc + String.length v + 16) 0 values
    in
    let distinct_bytes =
      Hashtbl.fold (fun v _ acc -> acc + String.length v + 16) tbl 0
    in
    Printf.printf "census %-12s n=%d distinct=%d bytes=%dKB distinct=%dKB\n%!"
      name (List.length values) (Hashtbl.length tbl) (total_bytes / 1024)
      (distinct_bytes / 1024)
  in
  let models =
    List.concat_map (fun (s : Models_catalog.snapshot) -> s.models) catalog
  in
  census "type" (List.map (fun (m : Models_catalog.model_info) -> m.type_) models);
  census "status" (List.map (fun (m : Models_catalog.model_info) -> m.status) models);
  census "family"
    (List.filter_map (fun (m : Models_catalog.model_info) -> m.family) models);
  census "package"
    (List.filter_map (fun (m : Models_catalog.model_info) -> m.package) models);
  census "name" (List.map (fun (m : Models_catalog.model_info) -> m.name) models);
  census "id" (List.map (fun (m : Models_catalog.model_info) -> m.id) models);
  (* warm: marshal cache hit in a fresh instance *)
  let catalog2 =
    match Catalog_fetch.get (Catalog_fetch.create opts) with
    | Ok catalog -> catalog
    | Error e -> failwith e.Catalog_fetch.message
  in
  report "warm decode (both catalogs live)";
  check "warm same providers" (List.length catalog2 = providers);
  Gc.full_major ();
  report "after full_major";
  (* sharded text decode equals whole-tree decode on a sample *)
  let provider id =
    Printf.sprintf
      {|"%s":{"id":"%s","name":"%s \"x\" } ]","env":["%s_KEY"],"models":{"m1":{"id":"m1","type":"chat","name":"M1","release_date":"2026-01-01","modalities":{"input":["text"],"output":["text"]},"capabilities":{"tools":{"supported":true},"reasoning":{"supported":false}},"limit":{"context":1000,"output":100},"api":{"chat":{"base_url":"https://example.invalid/v1","sdk":{"opencodeai":"@opencode/ai/providers/openai/chat"}}}}}}|}
      id id id id
  in
  let sample = "{" ^ provider "a" ^ "," ^ provider "b" ^ "}" in
  (match Models_catalog.decode_catalog_text sample with
   | Ok catalog ->
       check "sample providers"
         (List.map
            (fun (s : Models_catalog.snapshot) -> s.provider.id)
            catalog
         = [ "a"; "b" ])
   | Error e -> failwith (Json.error_to_string e));

  (* sharded decode equivalence: JSONC comments/trailing commas,
     malformed input, empty and non-object top levels *)
  let ids catalog =
    List.map (fun (s : Models_catalog.snapshot) -> s.provider.id) catalog
  in
  let jsonc =
    "{// comment\n" ^ provider "a" ^ ",/*x*/" ^ provider "b" ^ ",}"
  in
  (match Models_catalog.decode_catalog_text jsonc with
   | Ok catalog -> check "jsonc providers" (ids catalog = [ "a"; "b" ])
   | Error e -> failwith (Json.error_to_string e));
  (match Models_catalog.decode_catalog_text "{\"a\": }" with
   | Error _ -> ()
   | Ok _ -> failwith "malformed should error");
  (match
     Models_catalog.decode_catalog_text_collect ~collect:true "{}"
   with
   | Ok ([], [], 0) -> ()
   | _ -> failwith "empty object");
  (match Models_catalog.decode_catalog_text "[1,2]" with
   | Ok [] -> ()
   | _ -> failwith "non-object catalog");
  check "array text invalid"
    (Models_catalog.catalog_of_json_text "[{\"info\":{}}]" = None);
  check "array text empty"
    (Models_catalog.catalog_of_json_text "[]" = Some []);
  print_endline "test_mem1 ok"
