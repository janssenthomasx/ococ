open Ocaml_opencode_lib

let env_of pairs name = List.assoc_opt name pairs

let () =
  (* Default XDG layout matches opencode debug paths. *)
  let paths = Global_paths.of_env (env_of [ ("HOME", "/home/u") ]) in
  assert (paths.home = "/home/u");
  assert (paths.data = "/home/u/.local/share/opencode");
  assert (paths.cache = "/home/u/.cache/opencode");
  assert (paths.config = "/home/u/.config/opencode");
  assert (paths.state = "/home/u/.local/state/opencode");
  assert (paths.tmp = "/tmp/opencode");
  assert (paths.bin = "/home/u/.cache/opencode/bin");
  assert (paths.log = "/home/u/.local/share/opencode/log");
  assert (paths.repos = "/home/u/.local/share/opencode/repos");
  assert (paths.db = "/home/u/.local/share/opencode/opencode.db");
  assert (
    List.map fst (Global_paths.entries paths)
    = [ "home"; "data"; "cache"; "config"; "state"; "tmp"; "bin"; "log";
        "repos"; "db" ]);
  (* XDG overrides and OPENCODE_CONFIG_DIR. *)
  let paths =
    Global_paths.of_env
      (env_of
         [
           ("HOME", "/home/u");
           ("XDG_DATA_HOME", "/x/data");
           ("XDG_CACHE_HOME", "/x/cache");
           ("XDG_CONFIG_HOME", "/x/config");
           ("XDG_STATE_HOME", "/x/state");
           ("OPENCODE_CONFIG_DIR", "/custom/config");
           ("TMPDIR", "/x/tmp");
         ])
  in
  assert (paths.data = "/x/data/opencode");
  assert (paths.cache = "/x/cache/opencode");
  assert (paths.config = "/custom/config");
  assert (paths.state = "/x/state/opencode");
  assert (paths.tmp = "/x/tmp/opencode");
  assert (paths.db = "/x/data/opencode/opencode.db");
  (* Empty XDG values fall back, like JavaScript ||. *)
  let paths =
    Global_paths.of_env
      (env_of [ ("HOME", "/home/u"); ("XDG_CONFIG_HOME", "") ])
  in
  assert (paths.config = "/home/u/.config/opencode");
  (* OPENCODE_DB and :memory:. *)
  let paths =
    Global_paths.of_env
      (env_of [ ("HOME", "/home/u"); ("OPENCODE_DB", ":memory:") ])
  in
  assert (paths.db = ":memory:");
  (* Config discovery order: ancestors first, nearest last. *)
  let root = Filename.temp_file "ocaml_opencode_paths" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let project = Filename.concat root "project" in
  Unix.mkdir project 0o755;
  let nested = Filename.concat project "nested" in
  Unix.mkdir nested 0o755;
  Unix.mkdir (Filename.concat project ".opencode") 0o755;
  let oc = open_out (Filename.concat project "opencode.json") in
  output_string oc "{}";
  close_out oc;
  let paths = Global_paths.of_env (env_of [ ("HOME", root) ]) in
  let sources = Config_discovery.discover ~paths ~start:nested () in
  assert (sources.global = Some (Filename.concat root ".config/opencode"));
  assert (List.mem (Filename.concat project "opencode.json") sources.direct);
  assert (
    List.mem (Filename.concat project ".opencode", true) sources.project);
  assert (List.hd sources.claude = Filename.concat root ".claude");
  assert (List.hd sources.agents = Filename.concat root ".agents");
  (* direct is reversed walk order: root candidates before project ones. *)
  let index_of item list =
    let rec go i = function
      | [] -> -1
      | x :: rest -> if x = item then i else go (i + 1) rest
    in
    go 0 list
  in
  assert (
    index_of (Filename.concat root "opencode.json") sources.direct
    < index_of (Filename.concat project "opencode.json") sources.direct);
  assert (
    Config_discovery.global_files paths
    = [
        Filename.concat root ".config/opencode/opencode.json";
        Filename.concat root ".config/opencode/opencode.jsonc";
      ]);
  print_endline "test_paths ok"
