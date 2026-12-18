(* Worktree/workspace subsystem aligned with opencode:
   - packages/schema/src/worktree.ts (inputs, Info, Directory, ListEntry,
     OperationError, Event.Updated/Resolved, adopt)
   - packages/schema/src/worktree-event.ts (Ready/Failed)
   - packages/schema/src/config/worktree.ts (directory-only config)
   - packages/core/src/worktree.ts (Service list/create/remove/refresh,
     stored-row claim semantics, start command, discard path)
   - packages/core/src/worktree/{directory,git,strategies,sql}.ts
   - packages/core/src/git.ts worktree create/remove/list + WorktreeError
   - packages/core/src/util/slug.ts, session/move.ts (session binding)
   - packages/protocol/src/groups/worktree.ts + server handlers/worktree.ts
     (error message mapping, forceRequired)
   - packages/tui dialog-workspaces.tsx / dialog-worktree-name.tsx /
     prompt/move.tsx / config/keybind.ts (/worktrees dialog semantics)
   No invented names, texts, or behavior; gaps are noted at the end. *)

(* ---------- schema types ---------- *)

type create_input = {
  project_id : string;
  from : string option;
  branch : string option;
  directory : string option;
  name : string option;
}

type remove_input = { project_id : string; directory : string; force : bool }
type info = { directory : string }
type directory_entry = { directory : string; strategy : string option }
type list_entry = { directory : string; kind : [ `Root | `Worktree ] }

type error =
  | Project_not_found of string
  | Source_directory_not_found of { project_id : string; directory : string option }
  | Destination_exists of string
  | Directory_unavailable of string
  | Invalid_directory of string
  | Strategy_unavailable of string
  | Operation of { message : string; force_required : bool option }
  | Git_worktree of {
      operation : [ `Create | `Remove | `List ];
      directory : string option;
      message : string;
      force_required : bool;
    }

let error_tag = function
  | Project_not_found _ -> "Project.NotFoundError"
  | Source_directory_not_found _ -> "Worktree.SourceDirectoryNotFoundError"
  | Destination_exists _ -> "Worktree.DestinationExistsError"
  | Directory_unavailable _ -> "Worktree.DirectoryUnavailableError"
  | Invalid_directory _ -> "Worktree.InvalidDirectoryError"
  | Strategy_unavailable _ -> "Worktree.StrategyUnavailableError"
  | Operation _ -> "Worktree.OperationError"
  | Git_worktree _ -> "Git.WorktreeError"

(* server/src/handlers/worktree.ts message() + forceRequired extraction *)
let error_message = function
  | Project_not_found project_id -> "Project not found: " ^ project_id
  | Source_directory_not_found { directory = Some directory; _ } ->
      "Cannot create a worktree from " ^ directory
      ^ ": it is not a checkout of this project that supports worktrees, \
         such as a git repository"
  | Source_directory_not_found { project_id; directory = None } ->
      "Worktree source not found for project: " ^ project_id
  | Destination_exists directory ->
      "Worktree destination already exists: " ^ directory
  | Directory_unavailable directory ->
      "Worktree directory unavailable: " ^ directory
  | Invalid_directory directory -> "Invalid worktree directory: " ^ directory
  | Strategy_unavailable strategy ->
      "Worktree strategy unavailable: " ^ strategy
  | Operation { message; _ } -> message
  | Git_worktree { message; _ } -> message

let error_force_required = function
  | Operation { force_required; _ } -> force_required
  | Git_worktree { force_required; _ } -> Some force_required
  | _ -> None

(* protocol WorktreeError envelope: name/data, httpApiStatus 400 *)
let error_to_json error =
  let data =
    [ ("message", Json.String (error_message error)) ]
    @ (match error_force_required error with
       | Some value -> [ ("forceRequired", Json.Bool value) ]
       | None -> [])
  in
  Json.Object
    [ ("name", Json.String "WorktreeError"); ("data", Json.Object data) ]

let trim s =
  let n = String.length s in
  let i = ref 0 and j = ref n in
  while !i < n && (s.[!i] = ' ' || s.[!i] = '\t' || s.[!i] = '\n' || s.[!i] = '\r') do
    incr i
  done;
  while !j > !i && (s.[!j - 1] = ' ' || s.[!j - 1] = '\t' || s.[!j - 1] = '\n' || s.[!j - 1] = '\r') do
    decr j
  done;
  String.sub s !i (!j - !i)

let is_absolute path =
  String.length path > 0
  && (path.[0] = '/'
      || (String.length path >= 3
          && path.[1] = ':'
          && (path.[2] = '/' || path.[2] = '\\')))

(* StrategyID: Schema.Trim + non-empty *)
let strategy_id_of_string s =
  let s = trim s in
  if s = "" then None else Some s

let create_input_of_json json =
  match Json.find "projectID" json with
  | Some (Json.String project_id) ->
      let opt_string key =
        match Json.find key json with
        | Some (Json.String value) -> Some value
        | _ -> None
      in
      let branch =
        match opt_string "branch" with
        | Some value ->
            let value = trim value in
            if value = "" then None else Some value
        | None -> None
      in
      Ok
        {
          project_id;
          from = opt_string "from";
          branch;
          directory = opt_string "directory";
          name = opt_string "name";
        }
  | _ -> Error "worktree create requires projectID"

let remove_input_of_json json =
  match (Json.find "projectID" json, Json.find "directory" json) with
  | Some (Json.String project_id), Some (Json.String directory) ->
      let force =
        match Json.find "force" json with Some (Json.Bool b) -> b | _ -> false
      in
      Ok { project_id; directory; force }
  | _ -> Error "worktree remove requires projectID and directory"

let info_to_json (info : info) =
  Json.Object [ ("directory", Json.String info.directory) ]

let directory_entry_to_json (entry : directory_entry) =
  Json.Object
    ([ ("directory", Json.String entry.directory) ]
    @ (match entry.strategy with
       | Some strategy -> [ ("strategy", Json.String strategy) ]
       | None -> []))

let list_to_json entries = Json.Array (List.map directory_entry_to_json entries)

(* events: worktree.updated (ephemeral), worktree.resolved (durable v1),
   worktree.ready / worktree.failed (worktree-event.ts) *)
let event_updated_json ~project_id =
  Json.Object
    [
      ("type", Json.String "worktree.updated");
      ("data", Json.Object [ ("projectID", Json.String project_id) ]);
    ]

let event_resolved_json ~project_id ~directory ~previous ?adopted () =
  Json.Object
    [
      ("type", Json.String "worktree.resolved");
      ( "data",
        Json.Object
          ([
             ("projectID", Json.String project_id);
             ("directory", Json.String directory);
             ("previous", Json.String previous);
           ]
          @ (match adopted with
             | Some ids ->
                 [ ("adopted", Json.Array (List.map (fun id -> Json.String id) ids)) ]
             | None -> [])) );
    ]

let event_ready_json ~name ?branch () =
  Json.Object
    [
      ("type", Json.String "worktree.ready");
      ( "data",
        Json.Object
          ([ ("name", Json.String name) ]
          @ (match branch with
             | Some branch -> [ ("branch", Json.String branch) ]
             | None -> [])) );
    ]

let event_failed_json ~message =
  Json.Object
    [
      ("type", Json.String "worktree.failed");
      ("data", Json.Object [ ("message", Json.String message) ]);
    ]

(* config/worktree.ts: directory only, trimmed non-empty; relative to the
   project's primary checkout when not absolute *)
let config_directory ~primary_checkout json =
  match Json.find "directory" json with
  | Some (Json.String value) ->
      let value = trim value in
      if value = "" then None
      else if is_absolute value then Some value
      else Some (Filename.concat primary_checkout value)
  | _ -> None

(* ---------- slug (core/src/util/slug.ts + dialog slugify) ---------- *)

let slug_adjectives =
  [|
    "brave"; "calm"; "clever"; "cosmic"; "crisp"; "curious"; "eager";
    "gentle"; "glowing"; "happy"; "hidden"; "jolly"; "kind"; "lucky";
    "mighty"; "misty"; "neon"; "nimble"; "playful"; "proud"; "quick";
    "quiet"; "shiny"; "silent"; "stellar"; "sunny"; "swift"; "tidy";
    "witty";
  |]

let slug_nouns =
  [|
    "cabin"; "cactus"; "canyon"; "circuit"; "comet"; "eagle"; "engine";
    "falcon"; "forest"; "garden"; "harbor"; "island"; "knight"; "lagoon";
    "meadow"; "moon"; "mountain"; "nebula"; "orchid"; "otter"; "panda";
    "pixel"; "planet"; "river"; "rocket"; "sailor"; "squid"; "star";
    "tiger"; "wizard"; "wolf";
  |]

let slug_create () =
  slug_adjectives.(Random.int (Array.length slug_adjectives))
  ^ "-"
  ^ slug_nouns.(Random.int (Array.length slug_nouns))

(* dialog-worktree-name.tsx slugify *)
let slugify input =
  let input = String.lowercase_ascii (trim input) in
  let buffer = Buffer.create (String.length input) in
  let dash = ref true (* leading dashes are stripped *) in
  String.iter
    (fun c ->
      if (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') then (
        Buffer.add_char buffer c;
        dash := false)
      else if not !dash then (
        Buffer.add_char buffer '-';
        dash := true))
    input;
  let result = Buffer.contents buffer in
  let n = String.length result in
  if n > 0 && result.[n - 1] = '-' then String.sub result 0 (n - 1) else result

let worktree_name_of_input value =
  let slug = slugify value in
  if slug = "" then slug_create () else slug

(* ---------- filesystem helpers ---------- *)

let is_dir path =
  try (Unix.stat path).Unix.st_kind = Unix.S_DIR with _ -> false

let exists path = try ignore (Unix.lstat path); true with _ -> false

(* worktree/directory.ts canonical: resolve, must be a directory; the error
   carries the original input *)
let canonical input =
  let resolved = try Unix.realpath input with _ -> input in
  if is_dir resolved then Ok resolved else Error (Directory_unavailable input)

let mkdir_p path =
  let rec go path =
    if path = "" || path = "/" || is_dir path then ()
    else (
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ())
  in
  go path

let rec remove_recursive path =
  match (try Some (Unix.lstat path) with _ -> None) with
  | None -> ()
  | Some stat ->
      if stat.Unix.st_kind = Unix.S_DIR then (
        Array.iter
          (fun name -> remove_recursive (Filename.concat path name))
          (try Sys.readdir path with _ -> [||]);
        try Unix.rmdir path with _ -> ())
      else try Unix.unlink path with _ -> ()

(* ---------- stored rows (worktree/sql.ts + ops in worktree.ts) ---------- *)

type row = {
  project_id : string;
  directory : string;
  strategy : string option;
  time_created : int64;
}

(* Two backends, one ops surface: in-memory rows (the original
   construction, kept for existing callers and tests) or the sqlite
   worktree table (the Sqlite_store worktree ops). The original ops pipe
   every database failure through Effect.orDie, so the sqlite
   backend raises Failure with the store's error text instead of
   widening these signatures. *)
type memory = { mutable rows : row list; mutable clock : int64 }
type backend = Memory of memory | Sqlite of Sqlite_store.t
type store = { backend : backend }

let store_create () = { backend = Memory { rows = []; clock = 0L } }

(* Persistent backend over an open database. Rows reference
   project(id) with ON DELETE CASCADE, so the project row must exist
   before the first create (as it always does in the original). *)
let store_create_sqlite db = { backend = Sqlite db }

let or_die = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let entry_of_sqlite (entry : Sqlite_store.worktree_entry) : directory_entry =
  { directory = entry.directory; strategy = entry.strategy }

(* ops.list: orderBy desc(time_created), asc(directory) *)
let store_list store ~project_id =
  match store.backend with
  | Sqlite db ->
      or_die (Sqlite_store.worktree_list db ~project_id)
      |> List.map entry_of_sqlite
  | Memory memory ->
      memory.rows
      |> List.filter (fun row -> row.project_id = project_id)
      |> List.sort (fun a b ->
             let by_time = Int64.compare b.time_created a.time_created in
             if by_time <> 0 then by_time
             else String.compare a.directory b.directory)
      |> List.map (fun row ->
             { directory = row.directory; strategy = row.strategy })

let store_find store ~project_id ~directory =
  match store.backend with
  | Sqlite db ->
      or_die (Sqlite_store.worktree_find db ~project_id ~directory)
      |> Option.map entry_of_sqlite
  | Memory memory ->
      List.find_opt
        (fun row -> row.project_id = project_id && row.directory = directory)
        memory.rows
      |> Option.map (fun row ->
             { directory = row.directory; strategy = row.strategy })

(* ops.create onConflictDoUpdate: discovery may claim an unowned row, but
   never replace another strategy's ownership; replace=true always writes
   (including clearing the strategy). Returns whether a row was returned
   (inserted or updated). *)
let store_create_row store ~project_id ~directory ?strategy ?(replace = false)
    () =
  match store.backend with
  | Sqlite db ->
      or_die
        (Sqlite_store.worktree_create db ~project_id ~directory ?strategy
           ~replace ())
  | Memory memory -> (
      match
        List.find_opt
          (fun row -> row.project_id = project_id && row.directory = directory)
          memory.rows
      with
      | None ->
          memory.clock <- Int64.succ memory.clock;
          memory.rows <-
            { project_id; directory; strategy; time_created = memory.clock }
            :: memory.rows;
          true
      | Some existing ->
          let allowed =
            replace
            ||
            match strategy with
            | Some _ -> existing.strategy = None
            | None -> false
          in
          if not allowed then false
          else (
            memory.rows <-
              List.map
                (fun row ->
                  if row.project_id = project_id && row.directory = directory
                  then { row with strategy }
                  else row)
                memory.rows;
            true))

let store_remove_row store ~project_id ~directory =
  match store.backend with
  | Sqlite db ->
      or_die (Sqlite_store.worktree_remove db ~project_id ~directory)
  | Memory memory ->
      let before = List.length memory.rows in
      memory.rows <-
        List.filter
          (fun row ->
            not (row.project_id = project_id && row.directory = directory))
          memory.rows;
      List.length memory.rows <> before

(* refresh wraps its discovered/removed writes in db.transaction;
   the memory backend has nothing to roll back. *)
let store_transaction store f =
  match store.backend with
  | Memory _ -> f ()
  | Sqlite db -> or_die (Sqlite_store.transaction db f)

(* ---------- strategies (worktree/strategies.ts) ---------- *)

type strategy = {
  id : string;
  create :
    source_directory:string -> directory:string -> branch:string option ->
    (info, error) result;
  remove : directory:string -> force:bool -> (unit, error) result;
  list : string -> (list_entry list, error) result;
}

type settings = {
  directory : string;
  strategies : (string * strategy) list; (* insertion-ordered map *)
  selected : string;
}

(* Editor.add: delete + set (moves to end), becomes selected.
   Editor.configure: sets the parent directory. *)
let settings_add settings strategy =
  {
    settings with
    strategies =
      List.filter (fun (id, _) -> id <> strategy.id) settings.strategies
      @ [ (strategy.id, strategy) ];
    selected = strategy.id;
  }

let settings_configure settings ~directory = { settings with directory }

let settings_get settings id = List.assoc_opt id settings.strategies

(* default parent: <data>/worktree/<first six project ID characters> *)
let default_directory ~data_dir ~project_id =
  let prefix =
    if String.length project_id <= 6 then project_id
    else String.sub project_id 0 6
  in
  Filename.concat (Filename.concat data_dir "worktree") prefix

(* ---------- git strategy (worktree/git.ts + git.ts worktree ops) ---------- *)

let run_capture ~cwd argv =
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let err_r, err_w = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process_env argv.(0) argv (Unix.environment ()) Unix.stdin
      out_w err_w
  in
  Unix.close out_w;
  Unix.close err_w;
  let read_all fd =
    let buffer = Buffer.create 4096 in
    let chunk = Bytes.create 4096 in
    let rec loop () =
      match Unix.read fd chunk 0 (Bytes.length chunk) with
      | 0 -> ()
      | n ->
          Buffer.add_subbytes buffer chunk 0 n;
          loop ()
    in
    (try loop () with _ -> ());
    Unix.close fd;
    Buffer.contents buffer
  in
  (* drain stderr concurrently: a chatty git must not deadlock on a
     full pipe while stdout is being read *)
  let stderr_ref = ref "" in
  let err_thread =
    Thread.create (fun () -> stderr_ref := read_all err_r) ()
  in
  let stdout = read_all out_r in
  Thread.join err_thread;
  let stderr = !stderr_ref in
  (* ECHILD: the child was already reaped (e.g. SIGCHLD ignored by
     some other subsystem); its output is complete once both pipes
     hit EOF, so treat the exit status as unknown-but-finished
     instead of crashing the caller. *)
  let exit_code =
    match Unix.waitpid [] pid with
    | _, Unix.WEXITED code -> code
    | _, _ -> 1
    | exception Unix.Unix_error (Unix.ECHILD, _, _) -> 0
  in
  ignore cwd;
  (exit_code, stdout, stderr)

let git_run ~cwd args =
  (* cwd is applied by the caller through [git -C]; argv[0] is git *)
  run_capture ~cwd (Array.of_list ("git" :: "-C" :: cwd :: args))

let contains_sub haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    if i + m > n then false
    else if String.sub haystack i m = needle then true
    else go (i + 1)
  in
  m = 0 || go 0

(* git.ts worktreeRun: message = stderr || stdout || "Git failed";
   forceRequired only for remove + dirty wording *)
let git_worktree_error ~operation ~directory ~stdout ~stderr =
  let message =
    let stderr = trim stderr and stdout = trim stdout in
    if stderr <> "" then stderr else if stdout <> "" then stdout else "Git failed"
  in
  let lower = String.lowercase_ascii message in
  Git_worktree
    {
      operation;
      directory;
      message;
      force_required =
        operation = `Remove
        && (contains_sub lower "contains modified or untracked files"
            || contains_sub lower "is dirty");
    }

(* repo.discover approximation: a directory inside a git work tree.
   Returns (worktree top level, common directory). *)
let git_discover directory =
  let code, stdout, _ =
    git_run ~cwd:directory
      [ "rev-parse"; "--show-toplevel"; "--git-common-dir" ]
  in
  if code <> 0 then None
  else
    match String.split_on_char '\n' (trim stdout) with
    | top :: common :: _ ->
        let common =
          if is_absolute common then common else Filename.concat directory common
        in
        Some (trim top, common)
    | _ -> None

let git_strategy =
  {
    id = "git";
    create =
      (fun ~source_directory ~directory ~branch ->
        match git_discover source_directory with
        | None -> Error (Directory_unavailable source_directory)
        | Some (top, _) -> (
            let ref = Option.value branch ~default:"HEAD" in
            let code, stdout, stderr =
              git_run ~cwd:top
                [ "worktree"; "add"; "--detach"; "--"; directory; ref ]
            in
            if code <> 0 then
              Error
                (git_worktree_error ~operation:`Create
                   ~directory:(Some directory) ~stdout ~stderr)
            else
              match git_discover directory with
              | None ->
                  Error
                    (Git_worktree
                       {
                         operation = `Create;
                         directory = Some directory;
                         message = "Created worktree could not be opened";
                         force_required = false;
                       })
              | Some _ -> canonical directory |> Result.map (fun d -> { directory = d })));
    remove =
      (fun ~directory ~force ->
        match git_discover directory with
        | None -> Error (Directory_unavailable directory)
        | Some (_, common) ->
            let args =
              [ "worktree"; "remove" ]
              @ (if force then [ "--force" ] else [])
              @ [ directory ]
            in
            let code, stdout, stderr = git_run ~cwd:common args in
            if code = 0 then Ok ()
            else
              Error
                (git_worktree_error ~operation:`Remove
                   ~directory:(Some directory) ~stdout ~stderr));
    list =
      (fun directory ->
        match git_discover directory with
        | None -> Error (Directory_unavailable directory)
        | Some (top, _) ->
            let code, stdout, stderr =
              git_run ~cwd:top [ "worktree"; "list"; "--porcelain" ]
            in
            if code <> 0 then
              Error
                (git_worktree_error ~operation:`List ~directory:None ~stdout
                   ~stderr)
            else
              let entries =
                String.split_on_char '\n' stdout
                |> List.filter (fun line ->
                       String.length line > 9
                       && String.sub line 0 9 = "worktree ")
                |> List.mapi (fun index line ->
                       let path =
                         trim (String.sub line 9 (String.length line - 9))
                       in
                       let path =
                         if is_absolute path then path
                         else Filename.concat top path
                       in
                       (path, if index = 0 then `Root else `Worktree))
              in
              Ok
                (List.filter_map
                   (fun (path, kind) ->
                     match canonical path with
                     | Ok directory -> Some { directory; kind }
                     | Error _ -> None)
                   entries));
  }

let default_settings ~data_dir ~project_id =
  {
    directory = default_directory ~data_dir ~project_id;
    strategies = [ (git_strategy.id, git_strategy) ];
    selected = git_strategy.id;
  }

(* operationError: Git/DirectoryUnavailable/Operation pass through *)
let operation_error ~strategy ~operation = function
  | (Git_worktree _ | Directory_unavailable _ | Operation _) as error -> error
  | error ->
      Operation
        {
          message =
            "Worktree strategy " ^ strategy ^ " failed to " ^ operation ^ ": "
            ^ error_message error;
          force_required = None;
        }

(* ---------- service (core/src/worktree.ts) ---------- *)

type project = {
  id : string;
  worktree : string; (* canonical checkout *)
  start_command : string option; (* row.commands?.start *)
}

type service = {
  store : store;
  local : bool; (* EnvironmentHost.available *)
  load_settings : string -> (settings, error) result;
  on_updated : string -> unit; (* bus publish worktree.updated *)
}

let unavailable () =
  Operation { message = "Worktrees require a local environment"; force_required = None }

let changed service ~project_id update =
  if update then service.on_updated project_id

let list service (project : project) = store_list service.store ~project_id:project.id

let source service ~project_id source_directory =
  match canonical source_directory with
  | Error _ as e -> e
  | Ok resolved ->
      if store_find service.store ~project_id ~directory:resolved = None then
        Error
          (Source_directory_not_found
             { project_id; directory = Some resolved })
      else Ok resolved

let get_strategy settings id =
  match settings_get settings id with
  | Some strategy -> Ok strategy
  | None -> Error (Strategy_unavailable id)

let run_start_command_in ~command ~cwd ~source_directory ~directory =
  match Unix.fork () with
  | 0 ->
      (try Unix.chdir cwd with _ -> ());
      Unix.putenv "OPENCODE_WORKTREE_BASE" source_directory;
      Unix.putenv "OPENCODE_WORKTREE_PATH" directory;
      (try Unix.execvp "bash" [| "bash"; "-lc"; command |]
       with _ -> Unix._exit 127)
  | pid -> (
      match Unix.waitpid [] pid with
      | _, Unix.WEXITED 0 -> Ok ()
      | _, Unix.WEXITED code ->
          Error
            (Operation
               {
                 message = "Worktree start command failed with exit code " ^ string_of_int code;
                 force_required = None;
               })
      | _ ->
          Error
            (Operation
               { message = "Worktree start command failed"; force_required = None }))

let create service (project : project) (input : create_input) =
  if not service.local then Error (unavailable ())
  else
    match service.load_settings project.worktree with
    | Error _ as e -> e
    | Ok settings -> (
        match get_strategy settings settings.selected with
        | Error _ as e -> e
        | Ok selected -> (
            let directory = Option.value input.directory ~default:settings.directory in
            match
              source service ~project_id:project.id
                (Option.value input.from ~default:project.worktree)
            with
            | Error _ as e -> e
            | Ok source_directory ->
                mkdir_p directory;
                let name = Option.value input.name ~default:(slug_create ()) in
                let rec pick suffix =
                  let candidate =
                    Filename.concat directory
                      (if suffix = 1 then name
                       else name ^ "-" ^ string_of_int suffix)
                  in
                  if not (exists candidate) then Ok candidate
                  else if suffix + 1 > 10 then
                    Error (Destination_exists candidate)
                  else pick (suffix + 1)
                in
                match pick 1 with
                | Error _ as e -> e
                | Ok worktree_directory -> (
                    match
                      selected.create ~source_directory
                        ~directory:worktree_directory ~branch:input.branch
                    with
                    | Error error ->
                        Error
                          (operation_error ~strategy:selected.id
                             ~operation:"create" error)
                    | Ok created -> (
                        match canonical created.directory with
                        | Error _ as e -> e
                        | Ok result_directory ->
                            changed service ~project_id:project.id
                              (store_create_row service.store
                                 ~project_id:project.id
                                 ~directory:result_directory
                                 ~strategy:selected.id ~replace:true ());
                            let command =
                              Option.map trim project.start_command
                              |> Option.fold ~none:None ~some:(fun c ->
                                     if c = "" then None else Some c)
                            in
                            match command with
                            | None -> Ok { directory = result_directory }
                            | Some command -> (
                                match
                                  run_start_command_in ~command
                                    ~cwd:result_directory ~source_directory
                                    ~directory:result_directory
                                with
                                | Ok () -> Ok { directory = result_directory }
                                | Error _ as e ->
                                    ignore
                                      (selected.remove
                                         ~directory:result_directory
                                         ~force:true);
                                    changed service ~project_id:project.id
                                      (store_remove_row service.store
                                         ~project_id:project.id
                                         ~directory:result_directory);
                                    e)))))

let remove service (project : project) (input : remove_input) =
  if not service.local then Error (unavailable ())
  else
    match canonical input.directory with
    | Error _ as e -> e
    | Ok worktree_directory -> (
        match
          store_find service.store ~project_id:project.id
            ~directory:worktree_directory
        with
        | Some { strategy = Some strategy_id; _ } ->
            let discard () =
              if not input.force then
                Error
                  (Operation
                     {
                       message =
                         "Cannot check " ^ worktree_directory
                         ^ " for changes because its repository is missing";
                       force_required = Some true;
                     })
              else (
                remove_recursive worktree_directory;
                changed service ~project_id:project.id
                  (store_remove_row service.store ~project_id:project.id
                     ~directory:worktree_directory);
                Ok ())
            in
            if not (is_dir project.worktree) then discard ()
            else
              (match service.load_settings project.worktree with
               | Error _ as e -> e
               | Ok settings -> (
                   match get_strategy settings strategy_id with
                   | Error _ as e -> e
                   | Ok strategy -> (
                       match
                         strategy.remove ~directory:worktree_directory
                           ~force:input.force
                       with
                       | Ok () ->
                           changed service ~project_id:project.id
                             (store_remove_row service.store
                                ~project_id:project.id
                                ~directory:worktree_directory);
                           Ok ()
                       | Error (Directory_unavailable _) -> discard ()
                       | Error error ->
                           Error
                             (operation_error ~strategy:strategy.id
                                ~operation:"remove" error))))
        | _ -> Error (Invalid_directory worktree_directory))

let refresh service (project : project) =
  if not service.local then Error (unavailable ())
  else
    let settings =
      if is_dir project.worktree then
        match service.load_settings project.worktree with
        | Ok settings -> Some settings
        | Error _ -> None
      else None
    in
    let stored = store_list service.store ~project_id:project.id in
    let checked =
      List.map
        (fun (entry : directory_entry) -> (entry, is_dir entry.directory))
        stored
    in
    let strategies =
      match settings with
      | Some settings -> List.rev (List.map snd settings.strategies)
      | None -> []
    in
    let roots =
      project.worktree
      :: (checked
          |> List.filter (fun ((entry : directory_entry), exists) -> exists && entry.strategy = None)
          |> List.map (fun ((entry : directory_entry), _) -> entry.directory))
      |> List.sort_uniq String.compare
    in
    let discovered = ref [] in
    List.iter
      (fun root ->
        if is_dir root then
          List.iter
            (fun strategy ->
              match strategy.list root with
              | Error _ -> () (* logWarning + [] *)
              | Ok entries ->
                  List.iter
                    (fun (entry : list_entry) ->
                      match canonical entry.directory with
                      | Error _ -> ()
                      | Ok directory ->
                          if
                            not
                              (List.exists
                                 (fun (d, _) -> d = directory)
                                 !discovered)
                          then
                            discovered :=
                              ( directory,
                                if entry.kind = `Worktree then Some strategy.id
                                else None )
                              :: !discovered)
                    entries)
            strategies)
      roots;
    let removed =
      checked
      |> List.filter (fun (_, exists) -> not exists)
      |> List.map (fun ((entry : directory_entry), _) -> entry.directory)
    in
    (* db.transaction around the discovered/removed writes *)
    let updated, removed_done =
      store_transaction service.store (fun () ->
          let updated =
            List.filter
              (fun (directory, strategy) ->
                store_create_row service.store ~project_id:project.id
                  ~directory ?strategy ())
              (List.rev !discovered)
          in
          let removed_done =
            List.filter
              (fun directory ->
                store_remove_row service.store ~project_id:project.id
                  ~directory)
              removed
          in
          (updated, removed_done))
    in
    changed service ~project_id:project.id
      (updated <> [] || removed_done <> []);
    Ok ()

(* ---------- session binding: adopt (schema worktree.ts) ---------- *)

type session_binding = {
  session_id : string;
  parent_id : string option;
  project_id : string;
  directory : string;
  workspace_id : string option;
  subpath : string option;
}

let global_project_id = "global"

let normalize_path value =
  let value =
    String.map (fun c -> if c = '\\' then '/' else c) value
  in
  String.split_on_char '/' value
  |> List.fold_left
       (fun result segment ->
         if segment = "" || segment = "." then result
         else if segment = ".." then
           match String.rindex_opt result '/' with
           | Some index -> String.sub result 0 index
           | None -> ""
         else result ^ "/" ^ segment)
       ""

let is_windows_root root =
  String.length root >= 3
  && root.[0] = '/'
  && ((root.[1] >= 'a' && root.[1] <= 'z')
      || (root.[1] >= 'A' && root.[1] <= 'Z'))
  && root.[2] = ':'

(* adopt(session, event): None = keep binding; Some (projectID, subpath) *)
let adopt ~session_project_id ~session_directory ~session_workspace_id
    ~event_project_id ~event_directory ~event_previous ?event_adopted () =
  if session_workspace_id <> None then None
  else if
    session_project_id <> event_previous
    && session_project_id <> global_project_id
    && not
         (match event_adopted with
          | Some ids -> List.mem session_project_id ids
          | None -> false)
  then None
  else if session_project_id = event_project_id then None
  else
    let directory = normalize_path session_directory in
    let root = normalize_path event_directory in
    let windows = is_windows_root root in
    let key = if windows then String.lowercase_ascii directory else directory in
    let parent = if windows then String.lowercase_ascii root else root in
    let inside =
      key = parent
      || (String.length key > String.length parent
          && String.sub key 0 (String.length parent + 1) = parent ^ "/")
    in
    if not inside then None
    else
      Some
        ( event_project_id,
          if key = parent then None
          else
            Some
              (String.sub directory (String.length root + 1)
                 (String.length directory - String.length root - 1)) )

(* ---------- session move (core/src/session/move.ts) ---------- *)

type move_destination = {
  directory : string;
  workspace_id : string option;
  project_id : string;
  move_subpath : string;
}

type move_error =
  | Destination_not_found of string
  | Destination_not_directory of string
  | Destination_unavailable of string

(* FileAccess.resolvePath: ~, ~/ (and ~\ on Windows) expand to home;
   relative resolves against the session directory *)
let resolve_move_directory ~session_directory ~home input =
  let input = trim input in
  if input = "~" then home
  else if String.length input >= 2 && String.sub input 0 2 = "~/" then
    Filename.concat home (String.sub input 2 (String.length input - 2))
  else if is_absolute input then input
  else Filename.concat session_directory input

let relative_subpath ~project_directory ~directory =
  let project = normalize_path project_directory in
  let directory = normalize_path directory in
  if directory = project then ""
  else if
    String.length directory > String.length project
    && String.sub directory 0 (String.length project + 1) = project ^ "/"
  then
    String.sub directory (String.length project + 1)
      (String.length directory - String.length project - 1)
  else directory

let resolve_destination ~session_directory ~home ~input_directory
    ?workspace_id ~resolve_project () =
  let directory =
    resolve_move_directory ~session_directory ~home input_directory
  in
  if not (exists directory) then Error (Destination_not_found directory)
  else if not (is_dir directory) then
    Error (Destination_not_directory directory)
  else
    let project_id, project_directory = resolve_project directory in
    Ok
      {
        directory;
        workspace_id;
        project_id;
        move_subpath = relative_subpath ~project_directory ~directory;
      }

(* idle or source-unavailable sessions apply directly; active executions
   take the inbox handoff (delivery default "steer") *)
type move_plan = Apply_directly | Admit_to_inbox of string

let move_plan ~active ~source_unavailable ?delivery () =
  if source_unavailable || not active then Apply_directly
  else Admit_to_inbox (Option.value delivery ~default:"steer")

(* children in the same directory + workspace follow the move *)
let move_children ~parent ~children =
  List.filter
    (fun child ->
      child.parent_id = Some parent.session_id
      && child.directory = parent.directory
      && child.workspace_id = parent.workspace_id)
    children

(* ---------- /worktrees dialog (dialog-workspaces.tsx) ---------- *)

type selection =
  | Directory of { directory : string; subdirectory : bool }
  | New of string

type dialog_option = {
  title : string;
  title_view : string option;
  deleting : bool;
  removing : bool;
  value : selection;
  category : string; (* "Current" | "Other" *)
}

let dialog_title = "Worktrees"
let dialog_empty_loading = "Loading worktrees…"
let dialog_empty_none = "No worktrees available"
let dialog_no_match = "No worktrees found"
let dialog_error_title = "Could not load worktrees"
let dialog_error_hint = "Close and reopen Worktrees to try again."

(* keybind.ts dialog.move_session.* *)
let dialog_actions ~in_session =
  (if in_session then [ ("dialog.move_session.move", "move", "ctrl+m") ] else [])
  @ [
      ("dialog.move_session.new", "new", "ctrl+a");
      ("dialog.move_session.delete", "delete", "ctrl+d");
      ("dialog.move_session.refresh", "refresh", "ctrl+r");
    ]

let dialog_height ~terminal_height =
  max 8 (min 16 (terminal_height - terminal_height / 4 - 2))

let contains ~root ~directory =
  if root = directory then true
  else
    let root = normalize_path root and directory = normalize_path directory in
    String.length directory > String.length root
    && String.sub directory 0 (String.length root + 1) = root ^ "/"

let abbreviate_home ~home path =
  if path = home then "~"
  else if
    String.length path > String.length home
    && String.sub path 0 (String.length home + 1) = home ^ "/"
  then
    "~" ^ String.sub path (String.length home) (String.length path - String.length home)
  else path

(* options(): roots sorted current-first, unowned before managed, shorter
   unowned first; session subdirectories grouped under their root *)
let dialog_options ~(roots : directory_entry list) ~current_directory ~(sessions : session_binding list) ~project_id ~home
    ~to_delete ~removing ~delete_shortcut =
  let current_root =
    match current_directory with
    | None -> None
    | Some directory ->
        roots
        |> List.filter (fun (root : directory_entry) -> contains ~root:root.directory ~directory)
        |> List.sort (fun (a : directory_entry) (b : directory_entry) ->
               compare (String.length b.directory) (String.length a.directory))
        |> (function [] -> None | root :: _ -> Some root.directory)
  in
  let sorted_roots : directory_entry list =
    List.stable_sort
      (fun (a : directory_entry) (b : directory_entry) ->
        if Some a.directory = current_root then -1
        else if Some b.directory = current_root then 1
        else if (a.strategy <> None) <> (b.strategy <> None) then
          if a.strategy <> None then 1 else -1
        else if a.strategy = None && b.strategy = None then
          compare (String.length a.directory) (String.length b.directory)
        else 0)
      roots
  in
  if sorted_roots = [] then []
  else
    let subdirectories =
      sessions
      |> List.filter (fun (session : session_binding) ->
             session.project_id = project_id
             &&
             match session.subpath with
             | Some subpath -> subpath <> "." && subpath <> "/"
             | None -> false)
      |> List.map (fun (session : session_binding) -> session.directory)
      |> List.filter (fun directory ->
             current_root <> None || Some directory <> current_directory)
      |> List.filter (fun directory ->
             not (List.exists (fun (root : directory_entry) -> root.directory = directory) sorted_roots))
      |> List.sort_uniq String.compare
      |> List.filter_map (fun location ->
             let root =
               sorted_roots
               |> List.filter (fun (root : directory_entry) -> contains ~root:root.directory ~directory:location)
               |> List.sort (fun (a : directory_entry) (b : directory_entry) ->
                      compare (String.length b.directory)
                        (String.length a.directory))
               |> (function [] -> None | root :: _ -> Some root)
             in
             Option.map (fun root -> (location, root)) root)
    in
    let items =
      (List.map (fun (root : directory_entry) -> (root.directory, root)) sorted_roots
      @ subdirectories)
      |> List.stable_sort (fun (a_location, a_root) (b_location, b_root) ->
             let root_index (root : directory_entry) =
               let rec go index = function
                 | [] -> index
                 | (r : directory_entry) :: _ when r.directory = root.directory -> index
                 | _ :: rest -> go (index + 1) rest
               in
               go 0 sorted_roots
             in
             let by_root = compare (root_index a_root) (root_index b_root) in
             if by_root <> 0 then by_root
             else if a_location = a_root.directory then -1
             else if b_location = b_root.directory then 1
             else String.compare a_location b_location)
    in
    List.map
      (fun (location, (root : directory_entry)) ->
        let deleting = to_delete = Some location in
        let is_removing = removing = Some location in
        {
          title = abbreviate_home ~home location;
          title_view =
            (if is_removing then Some ("Deleting " ^ location)
             else if deleting then
               Some ("Press " ^ delete_shortcut ^ " again to confirm")
             else None);
          deleting;
          removing = is_removing;
          value =
            Directory
              { directory = location; subdirectory = location <> root.directory };
          category =
            (if Some root.directory = current_root then "Current" else "Other");
        })
      items

(* delete action disabled unless a managed root row is selected *)
let dialog_delete_disabled ~(roots : directory_entry list) = function
  | Directory { directory; subdirectory = false } ->
      (match List.find_opt (fun (root : directory_entry) -> root.directory = directory) roots with
       | Some { strategy = Some _; _ } -> false
       | _ -> true)
  | _ -> true

(* remove(): first press arms confirmation, second removes force=false;
   forceRequired opens the file-changes confirm, then force=true *)
type remove_step =
  | Arm_confirmation of string
  | Remove_now of { directory : string; force : bool }
  | Ignore

let dialog_remove_step ~roots ~to_delete ~removing selection =
  match selection with
  | Directory { directory; subdirectory = false } ->
      if removing <> None then Ignore
      else if dialog_delete_disabled ~roots selection then Ignore
      else if to_delete <> Some directory then Arm_confirmation directory
      else Remove_now { directory; force = false }
  | _ -> Ignore

let dialog_force_confirm_title = "Delete worktree?"
let dialog_force_confirm_message =
  "This worktree has file changes. Do you want to delete it anyway?"

let dialog_force_confirm_action = ("delete", "d")
let dialog_delete_failed_title = "Failed to delete worktree"

(* removedCurrent fallback: last unowned directory *)
let dialog_fallback_current ~(roots : directory_entry list) =
  roots
  |> List.filter (fun (root : directory_entry) -> root.strategy = None)
  |> List.rev
  |> (function [] -> None | root :: _ -> Some root.directory)

(* dialog-worktree-name.tsx *)
let name_dialog_title = "Name worktree"
let name_dialog_placeholder = "Worktree name"
let name_dialog_generate_title ~new_designs =
  if new_designs then "generate name" else "generate one"

let name_dialog_generate_command = "dialog.worktree.generate"
let name_dialog_generate_command_title = "Generate worktree name"

(* prompt/move.tsx progress + errors *)
let move_progress_creating_worktree = "Creating worktree"
let move_progress_creating_session = "Creating session"
let move_progress_submitting = "Submitting prompt"
let move_error_session_location = "Unable to determine current session location"
let move_error_project = "Unable to determine current project"
let move_error_no_directory = "No worktree directory returned"
let move_error_create_title = "Creating workspace failed"

(* creating dots cycle 3 -> 1 -> 2 -> 3 every second *)
let creating_dots_next dots = dots mod 3 + 1

(* Gaps: plugin-registered strategies load through the location/plugin
   activation path (load_settings is the seam); git repo discovery is
   rev-parse based, not the original fingerprint/discover walk; the start
   command failure message is the process layer's, approximated here;
   dialog rendering (DialogSelect layout, spinner, toasts) stays with
   the TUI layer — this module carries its semantics/texts, and
   Worktree_wire.filtered carries the DialogSelect fuzzy scoring. *)
