open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("par6: " ^ name)

let env_of pairs name = List.assoc_opt name pairs

let () =
  (* OPENCODE_CONFIG_DIR="" falls back to the XDG config root. *)
  let paths =
    Global_paths.of_env
      (env_of [ ("HOME", "/home/u"); ("OPENCODE_CONFIG_DIR", "") ])
  in
  check "config dir empty falls back"
    (paths.config = "/home/u/.config/opencode");
  (* OPENCODE_DB="" is kept (??) and resolves to the data dir. *)
  let paths =
    Global_paths.of_env (env_of [ ("HOME", "/home/u"); ("OPENCODE_DB", "") ])
  in
  check "db empty is data dir" (paths.db = "/home/u/.local/share/opencode");
  (* Relative OPENCODE_DB resolves against data, collapsing .. *)
  let paths =
    Global_paths.of_env
      (env_of [ ("HOME", "/home/u"); ("OPENCODE_DB", "../custom/./my.db") ])
  in
  check "db relative resolves"
    (paths.db = "/home/u/.local/share/custom/my.db");
  (* Relative XDG data: db resolves against the cwd. *)
  let paths =
    Global_paths.of_env
      (env_of [ ("HOME", "/home/u"); ("XDG_DATA_HOME", "reldata") ])
  in
  check "db relative xdg absolute"
    (paths.db = Sys.getcwd () ^ "/reldata/opencode/opencode.db");
  (* OPENCODE_TEST_HOME only overrides the reported home. *)
  let paths =
    Global_paths.of_env
      (env_of
         [ ("HOME", "/real/home"); ("OPENCODE_TEST_HOME", "/tmp/testhome") ])
  in
  check "test home reported" (paths.home = "/tmp/testhome");
  check "test home data real"
    (paths.data = "/real/home/.local/share/opencode");
  (* BOM-prefixed JSONC parses. *)
  (match Json.parse "\xef\xbb\xbf{\"model\":\"a/a\"}" with
   | Ok value ->
       check "bom parses" (Json.find "model" value = Some (Json.String "a/a"))
   | Error _ -> check "bom parses" false);
  (* Duplicate keys: first position, last value. *)
  (match Json.parse "{\"a\":1,\"b\":2,\"a\":3}" with
   | Ok (Json.Object fields) ->
       check "dup key last wins"
         (fields = [ ("a", Json.Number "3"); ("b", Json.Number "2") ])
   | _ -> check "dup key last wins" false);
  (* Non-object config root: no document entry. *)
  let info, diagnostics, _ =
    Config_load.parse_document ~home:"/home/u" ~dir:"/proj"
      ~source:"/proj/opencode.json" "[1,2]"
  in
  check "array root dropped" (info = None);
  check "array root diagnostic" (diagnostics <> []);
  let info, _, _ =
    Config_load.parse_document ~home:"/home/u" ~dir:"/proj"
      ~source:"/proj/opencode.json" "{}"
  in
  check "empty object kept" (info <> None);
  (* ensure_directories creates the global layout. *)
  let root = Filename.temp_file "par6" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let paths = Global_paths.of_env (env_of [ ("HOME", root) ]) in
  Global_paths.ensure_directories paths;
  List.iter
    (fun dir -> check ("dir " ^ dir) (Sys.is_directory dir))
    [ paths.data; paths.config; paths.state; paths.log; paths.bin;
      paths.repos ];
  print_endline "test_par6 ok"
