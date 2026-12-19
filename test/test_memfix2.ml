open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

(* Pre-par66 capabilities record shape (8 fields, no
   tools_updates/system_updates). A decoded-catalog marshal cache
   written by <=0.1.25 must never be read back as the current
   catalog type: field access past the old block segfaulted in
   List.mem "add" capabilities.tools_updates (provider_responses)
   on the first TUI send after upgrading. *)
type old_capabilities = {
  tools : bool;
  input : string list;
  output : string list;
  temperature : bool option;
  reasoning_updates : bool option;
  reasoning_block_binding : bool option;
  tools_async : bool option;
  tools_freeform : string list option;
}

let () =
  let dir = Filename.temp_file "memfix2-cache" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let options =
    Catalog_fetch.default_options ~app_version:"2.5.1"
      ~user_agent:"test" ~cache_dir:dir
  in
  let payload = "payload-under-test" in
  let path = Catalog_fetch.decoded_cache_path options payload in
  (* 1. Old magic (v1) file at the current path: rejected. *)
  let channel = open_out_bin path in
  output_string channel "ocaml-opencode-catalog-v1\n";
  Marshal.to_channel channel ([] : Models_catalog.catalog) [];
  close_out channel;
  check "old magic rejected"
    (Catalog_fetch.decoded_cache_read options payload = None);
  (* 2. Current magic but old-shape records inside: the shape
     walk must reject instead of returning shifted fields. Build
     a fake catalog whose model block has the current size but
     whose capabilities block is the old 8-field shape. *)
  let old_cap =
    {
      tools = true;
      input = [ "text" ];
      output = [ "text" ];
      temperature = None;
      reasoning_updates = None;
      reasoning_block_binding = None;
      tools_async = None;
      tools_freeform = None;
    }
  in
  let model = Models_catalog.empty_model "opencode" "iceman-free" in
  let fake_model =
    Obj.obj
      (let block = Obj.dup (Obj.repr model) in
       Obj.set_field block 11 (Obj.repr old_cap);
       block)
  in
  let fake_catalog : Models_catalog.catalog =
    [
      {
        Models_catalog.provider = Models_catalog.empty_provider "opencode";
        models = [ fake_model ];
        environment = [];
      };
    ]
  in
  check "shape walk rejects old capabilities"
    (not (Catalog_fetch.decoded_cache_shape_ok fake_catalog));
  let channel = open_out_bin path in
  output_string channel (Catalog_fetch.decoded_cache_schema ^ "\n");
  Marshal.to_channel channel fake_catalog [];
  close_out channel;
  check "old-shape marshal rejected, no segfault"
    (Catalog_fetch.decoded_cache_read options payload = None);
  (* 3. Valid current-shape catalog round-trips. *)
  let catalog : Models_catalog.catalog =
    [
      {
        Models_catalog.provider = Models_catalog.empty_provider "opencode";
        models = [ model ];
        environment = [];
      };
    ]
  in
  check "shape walk accepts current" (Catalog_fetch.decoded_cache_shape_ok catalog);
  Catalog_fetch.decoded_cache_write options payload catalog;
  (match Catalog_fetch.decoded_cache_read options payload with
   | Some read ->
       check "roundtrip models"
         (match read with
          | [ snapshot ] ->
              List.map
                (fun (m : Models_catalog.model_info) -> m.id)
                snapshot.models
              = [ "iceman-free" ]
              && List.mem "add"
                   (List.hd snapshot.models).capabilities.tools_updates
                   = false
          | _ -> false)
   | None -> check "roundtrip present" false);
  print_endline "test_memfix2 ok"
