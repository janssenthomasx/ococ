(* Verbatim copy of lib/global_paths.ml. *)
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

(* Node path.resolve(data, filename): an absolute filename wins,
   a relative one resolves against [data], and a relative [data]
   resolves against the cwd; "." and ".." segments collapse.
   OPENCODE_DB uses [??] in the original, so an empty value is
   kept and resolves to the data directory itself. *)
let resolve_path base name =
  let path =
    if String.length name > 0 && name.[0] = '/' then name
    else if String.length base > 0 && base.[0] = '/' then join base name
    else join (join (Sys.getcwd ()) base) name
  in
  let parts = String.split_on_char '/' path in
  let rec go acc = function
    | [] -> List.rev acc
    | "" :: rest | "." :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  "/" ^ String.concat "/" (go [] parts)

let database_path env data =
  let filename =
    match env "OPENCODE_DB" with Some value -> value | None -> "opencode.db"
  in
  if filename = ":memory:" then filename else resolve_path data filename

(* os.homedir(): $HOME when set and non-empty, else the passwd
   entry for the current uid. *)
let os_home env =
  match env "HOME" with
  | Some value when value <> "" -> value
  | _ -> (
      try (Unix.getpwuid (Unix.getuid ())).Unix.pw_dir
      with Not_found | Unix.Unix_error _ -> "")

let mkdir_p dir =
  let rec go path =
    if path = "" || path = "/" || path = "." then ()
    else if Sys.file_exists path then ()
    else begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error _ -> ()
    end
  in
  go dir

(* Global.acquire in the original creates every global directory
   before any command runs (even --help/--version). *)
let ensure_directories paths =
  List.iter mkdir_p
    [ paths.data; paths.config; paths.state; paths.log; paths.bin;
      paths.repos; paths.tmp ]

let of_env env =
  let os_home = os_home env in
  (* OPENCODE_TEST_HOME only overrides the reported home
     (global.ts Path.home); the XDG roots still resolve from
     os.homedir(). *)
  let home =
    match env "OPENCODE_TEST_HOME" with Some value -> value | None -> os_home
  in
  let root_home = os_home in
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
  (* cli/index.ts passes OPENCODE_CONFIG_DIR only when truthy,
     so an empty value falls back to the XDG config root. *)
  let config =
    match env "OPENCODE_CONFIG_DIR" with
    | Some value when value <> "" -> value
    | _ -> config_root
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
