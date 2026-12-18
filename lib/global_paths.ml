(* Global paths mirror opencode packages/util/src/global.ts and
   global-roots.ts, and the [debug paths] output order. *)

type t = {
  home : string;
  data : string;
  cache : string;
  config : string;
  state : string;
  tmp : string;
  bin : string;
  log : string;
  repos : string;
  db : string;
}

let join dir name =
  if dir = "" then name
  else if dir.[String.length dir - 1] = '/' then dir ^ name
  else dir ^ "/" ^ name

let join_all dir parts = List.fold_left join dir parts

(* JavaScript [process.env.X || fallback]: empty string falls back. *)
let env_or env name fallback =
  match env name with Some value when value <> "" -> value | _ -> fallback

let database_path env data =
  let filename = env_or env "OPENCODE_DB" "opencode.db" in
  if filename = ":memory:" then filename
  else if String.length filename > 0 && filename.[0] = '/' then filename
  else join data filename

let of_env env =
  let os_home = env_or env "HOME" "" in
  let home = env_or env "OPENCODE_TEST_HOME" os_home in
  (* preload.ts isolation: with OPENCODE_TEST_HOME set, XDG roots
     default under the test home, never the real home. *)
  let root_home = if env "OPENCODE_TEST_HOME" <> None then home else os_home in
  let data =
    join (env_or env "XDG_DATA_HOME" (join_all root_home [ ".local"; "share" ]))
      "opencode"
  in
  let cache =
    join (env_or env "XDG_CACHE_HOME" (join root_home ".cache")) "opencode"
  in
  let config_root =
    join (env_or env "XDG_CONFIG_HOME" (join root_home ".config")) "opencode"
  in
  (* OPENCODE_CONFIG_DIR uses [??] in the original: only unset falls back. *)
  let config =
    match env "OPENCODE_CONFIG_DIR" with
    | Some value -> value
    | None -> config_root
  in
  let state =
    join (env_or env "XDG_STATE_HOME" (join_all root_home [ ".local"; "state" ]))
      "opencode"
  in
  let tmp = join (env_or env "TMPDIR" "/tmp") "opencode" in
  {
    home;
    data;
    cache;
    config;
    state;
    tmp;
    bin = join cache "bin";
    log = join data "log";
    repos = join data "repos";
    db = database_path env data;
  }

let current () = of_env Sys.getenv_opt

(* Same order as [opencode debug paths]. *)
let entries paths =
  [
    ("home", paths.home);
    ("data", paths.data);
    ("cache", paths.cache);
    ("config", paths.config);
    ("state", paths.state);
    ("tmp", paths.tmp);
    ("bin", paths.bin);
    ("log", paths.log);
    ("repos", paths.repos);
    ("db", paths.db);
  ]

let names =
  [ "db"; "home"; "data"; "config"; "cache"; "state"; "tmp"; "bin"; "log";
    "repos" ]

let get paths name = List.assoc_opt name (entries paths)

(* global.ts acquire: data/config/state/log/bin/repos/tmp are
   created recursively on every CLI start (even --help). *)
let ensure_dirs paths =
  let rec mkdir_p dir =
    if dir <> "" && dir <> "." && dir <> "/" then begin
      if not (Sys.file_exists dir) then begin
        mkdir_p (Filename.dirname dir);
        try Unix.mkdir dir 0o755
        with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
      end
    end
  in
  List.iter
    (fun dir -> try mkdir_p dir with _ -> ())
    [ paths.data; paths.config; paths.state; paths.log; paths.bin;
      paths.repos; paths.tmp ]
