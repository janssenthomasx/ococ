(* Oracle for global_paths: lib/global_paths.ml. Runner chdirs
   into $FIXDIR/cwd so resolve_path's Sys.getcwd matches the
   cwd the SLA harness passes explicitly; PASSWD_HOME carries
   the real passwd home for the SLA pure core. *)
let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "-"
let fixdir = Sys.getenv "FIXDIR"

let entries_canon paths =
  String.concat ";"
    (List.map (fun (k, v) -> k ^ "=" ^ esc v) (Global_paths.entries paths))

let of_env_case env tag =
  let paths = Global_paths.of_env (fun n -> List.assoc_opt n env) in
  Printf.printf "of_env[%s]=%s\n" tag (entries_canon paths)

let () =
  let join_case d n tag =
    Printf.printf "join[%s]=%s\n" tag (esc (Global_paths.join d n))
  in
  join_case "" "x" "empty-dir";
  join_case "/" "x" "root";
  join_case "/a/" "x" "trailing";
  join_case "/a" "x" "plain";
  join_case "/a" "" "empty-name";
  join_case "rel" "x" "relative";
  Printf.printf "join_all=%s\n"
    (esc (Global_paths.join_all "/h" [ ".local"; "share" ]));
  Printf.printf "join_all_empty=%s\n" (esc (Global_paths.join_all "/h" []));
  let env_or_case env name fb tag =
    Printf.printf "env_or[%s]=%s\n" tag
      (esc (Global_paths.env_or (fun n -> List.assoc_opt n env) name fb))
  in
  env_or_case [ ("X", "v") ] "X" "fb" "set";
  env_or_case [ ("X", "") ] "X" "fb" "empty";
  env_or_case [] "X" "fb" "unset";
  let resolve_case base name tag =
    Printf.printf "resolve[%s]=%s\n" tag
      (esc (Global_paths.resolve_path base name))
  in
  resolve_case "/data" "f.db" "abs-rel";
  resolve_case "/data" "/abs/f.db" "abs-abs";
  resolve_case "relbase" "f.db" "rel-rel";
  resolve_case "/data" "" "empty-name";
  resolve_case "/data" "../up.db" "dotdot";
  resolve_case "/a/b" "../../x" "dotdot-overflow";
  resolve_case "/a//b/" "./c/./d" "dots";
  resolve_case "/" "x" "root-base";
  resolve_case "" "x" "empty-base";
  resolve_case "/data" "a/b/../../c" "collapse";
  let db_case env data tag =
    Printf.printf "db[%s]=%s\n" tag
      (esc (Global_paths.database_path (fun n -> List.assoc_opt n env) data))
  in
  db_case [] "/data" "default";
  db_case [ ("OPENCODE_DB", ":memory:") ] "/data" "memory";
  db_case [ ("OPENCODE_DB", "") ] "/data" "empty";
  db_case [ ("OPENCODE_DB", "rel.db") ] "/data" "rel";
  db_case [ ("OPENCODE_DB", "/abs/x.db") ] "/data" "abs";
  db_case [ ("OPENCODE_DB", "../up.db") ] "/data" "dotdot";
  db_case [ ("OPENCODE_DB", "a/./b/../c.db") ] "/data" "dots";
  db_case [ ("OPENCODE_DB", "rel.db") ] "reldata" "rel-data";
  let os_home_case env tag =
    Printf.printf "os_home[%s]=%s\n" tag
      (esc (Global_paths.os_home (fun n -> List.assoc_opt n env)))
  in
  os_home_case [ ("HOME", "/home/u") ] "set";
  os_home_case [ ("HOME", "") ] "empty-passwd";
  os_home_case [] "unset-passwd";
  of_env_case [ ("HOME", "/home/u") ] "plain";
  of_env_case
    [
      ("HOME", "/home/u");
      ("XDG_DATA_HOME", "/xdg/data");
      ("XDG_CACHE_HOME", "/xdg/cache");
      ("XDG_CONFIG_HOME", "/xdg/config");
      ("XDG_STATE_HOME", "/xdg/state");
      ("TMPDIR", "/scratch");
    ]
    "xdg";
  of_env_case
    [
      ("HOME", "/home/u");
      ("XDG_DATA_HOME", "");
      ("XDG_CACHE_HOME", "");
      ("XDG_CONFIG_HOME", "");
      ("XDG_STATE_HOME", "");
      ("TMPDIR", "");
    ]
    "xdg-empty";
  of_env_case
    [ ("HOME", "/home/u"); ("OPENCODE_TEST_HOME", "/test/home") ]
    "test-home";
  of_env_case [ ("HOME", "/home/u"); ("OPENCODE_TEST_HOME", "") ] "test-home-empty";
  of_env_case
    [ ("HOME", "/home/u"); ("OPENCODE_CONFIG_DIR", "/cfg/dir") ]
    "config-dir";
  of_env_case
    [ ("HOME", "/home/u"); ("OPENCODE_CONFIG_DIR", "") ]
    "config-dir-empty";
  of_env_case [] "passwd";
  of_env_case [ ("HOME", "") ] "passwd-empty-home";
  of_env_case [ ("HOME", "/") ] "root-home";
  of_env_case
    [ ("HOME", "/home/u"); ("XDG_DATA_HOME", "relxdg") ]
    "rel-xdg";
  of_env_case
    [ ("HOME", "/home/u/"); ("TMPDIR", "/tmp/") ]
    "trailing-slashes";
  of_env_case
    [ ("HOME", "/home/u"); ("OPENCODE_DB", ":memory:") ]
    "db-memory";
  of_env_case [ ("HOME", "/home/u"); ("OPENCODE_DB", "") ] "db-empty";
  Printf.printf "names=%s\n" (String.concat "," Global_paths.names);
  let paths = Global_paths.of_env (fun n -> List.assoc_opt n [ ("HOME", "/home/u") ]) in
  List.iter
    (fun name ->
      Printf.printf "get[%s]=%s\n" name (opt_esc (Global_paths.get paths name)))
    [ "home"; "db"; "log"; "nope"; ""; "HOME" ];
  (* ensure_directories / ensure_dirs on a fixture tree. *)
  let root = Filename.concat fixdir "gp_ocaml" in
  let env = [ ("HOME", Filename.concat root "home") ] in
  let paths = Global_paths.of_env (fun n -> List.assoc_opt n env) in
  Global_paths.ensure_directories paths;
  Global_paths.ensure_dirs paths;
  let rec walk dir prefix acc =
    match Sys.readdir dir with
    | entries ->
        Array.fold_left
          (fun acc name ->
            let path = Filename.concat dir name in
            let rel = if prefix = "" then name else prefix ^ "/" ^ name in
            if Sys.is_directory path then walk path rel (rel :: acc) else acc)
          acc entries
    | exception Sys_error _ -> acc
  in
  let dirs = List.sort String.compare (walk root "" []) in
  Printf.printf "ensure_dirs=%s\n" (String.concat ";" dirs)
