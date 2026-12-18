(* sdks/: ten language SDKs (ocaml/py/c/cpp/rust/zig/go/sa/
   js/ts), each with README + example server/tui speaking the
   NDJSON plugin protocol of lib/plugin_sdk.ml. *)

let contains needle haystack =
  let n = String.length needle and len = String.length haystack in
  let rec go i =
    i + n <= len && (String.sub haystack i n = needle || go (i + 1))
  in
  n = 0 || go 0

let read_file path =
  let ic = open_in_bin path in
  let len = in_channel_length ic in
  let text = really_input_string ic len in
  close_in ic;
  text

let rec find_root dir depth =
  if Sys.file_exists (Filename.concat dir "sdks/README.md") then dir
  else if depth = 0 then failwith "repo root with sdks/ not found"
  else find_root (Filename.dirname dir) (depth - 1)

let () =
  let root = find_root (Sys.getcwd ()) 6 in
  let sdks = Filename.concat root "sdks" in
  let languages =
    [ ("ocaml", "plugin_sdk.ml", "server.ml", "tui.ml");
      ("python", "opencode_plugin.py", "server.py", "tui.py");
      ("c", "opencode_plugin.h", "server.c", "tui.c");
      ("cpp", "opencode_plugin.hpp", "server.cpp", "tui.cpp");
      ("rust", "opencode_plugin.rs", "server.rs", "tui.rs");
      ("zig", "opencode_plugin.zig", "server.zig", "tui.zig");
      ("go", "opencode_plugin.go", "server.go", "tui.go");
      ("sa", "opencode_plugin.sai", "server.sa", "tui.sa");
      ("js", "opencode_plugin.js", "server.js", "tui.js");
      ("ts", "opencode_plugin.ts", "server.ts", "tui.ts") ]
  in
  List.iter
    (fun (lang, sdk, server, tui) ->
      let dir = Filename.concat sdks lang in
      let check path =
        if not (Sys.file_exists path) then
          failwith ("missing " ^ path)
      in
      check (Filename.concat dir "README.md");
      check (Filename.concat dir sdk);
      check (Filename.concat (Filename.concat dir "example") server);
      check (Filename.concat (Filename.concat dir "example") tui);
      let text = read_file (Filename.concat dir sdk) in
      (* protocol surface present in every SDK *)
      List.iter
        (fun needle ->
          if not (contains needle text) then
            failwith (lang ^ " SDK missing " ^ needle))
        [ "load"; "hook"; "tool"; "rpc"; "dispose"; "dispatch" ])
    languages;
  (* top-level README documents the wire protocol *)
  let readme = read_file (Filename.concat sdks "README.md") in
  List.iter
    (fun needle ->
      if not (contains needle readme) then
        failwith ("sdks/README.md missing " ^ needle))
    [ "NDJSON"; "command_execute"; "artifact_call"; "reverse_id";
      "rpc.event"; "dispatch_result"; "snapshot_of_seed" ];
  (* ocaml SDK copy stays in sync with lib/ *)
  let lib_sdk = read_file (Filename.concat root "lib/plugin_sdk.ml") in
  let copy_sdk =
    read_file (Filename.concat (Filename.concat sdks "ocaml") "plugin_sdk.ml")
  in
  if lib_sdk <> copy_sdk then
    failwith "sdks/ocaml/plugin_sdk.ml out of sync with lib/plugin_sdk.ml";
  let lib_json = read_file (Filename.concat root "lib/json.ml") in
  let copy_json =
    read_file (Filename.concat (Filename.concat sdks "ocaml") "json.ml")
  in
  if lib_json <> copy_json then
    failwith "sdks/ocaml/json.ml out of sync with lib/json.ml";
  print_endline "test_sdks ok"
