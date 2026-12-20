(* Worktree stub: the subset of lib/worktree.ml that
   lib/worktree_wire.ml touches, extracted verbatim, with host
   boundaries scripted (filesystem table, git subprocess results,
   start-command exit codes, slug randomness). Everything else --
   error texts, store claim semantics, create/remove/refresh,
   dialog options -- is the original code. *)

module Script = struct
  let fs_dirs = ref []
  let fs_files = ref []
  let realpaths = ref []
  let discovers = ref []
  let git_adds = ref []
  let git_removes = ref []
  let git_lists = ref []
  let starts = ref []
  let slugs = ref []
  let slug_counter = ref 0
  let log = ref []
  let add_log s = log := !log @ [ s ]
end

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

let config_directory ~primary_checkout json =
  match Json.find "directory" json with
  | Some (Json.String value) ->
      let value = trim value in
      if value = "" then None
      else if is_absolute value then Some value
      else Some (Filename.concat primary_checkout value)
  | _ -> None

(* ---------- slug ---------- *)

let slug_create () =
  match !Script.slugs with
  | slug :: rest ->
      Script.slugs := rest;
      slug
  | [] ->
      incr Script.slug_counter;
      "slug-" ^ string_of_int !Script.slug_counter

let slugify input =
  let input = String.lowercase_ascii (trim input) in
  let buffer = Buffer.create (String.length input) in
  let dash = ref true in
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

(* ---------- filesystem helpers (scripted table) ---------- *)

let strip_trailing_slashes path =
  let n = ref (String.length path) in
  while !n > 1 && path.[!n - 1] = '/' do
    decr n
  done;
  String.sub path 0 !n

let is_dir path =
  let path = strip_trailing_slashes path in
  path = "/" || path = "." || List.mem path !Script.fs_dirs

let exists path =
  let path = strip_trailing_slashes path in
  is_dir path || List.mem path !Script.fs_files

let canonical input =
  let resolved =
    match List.assoc_opt input !Script.realpaths with
    | Some resolved -> resolved
    | None -> strip_trailing_slashes input
  in
  if is_dir resolved then Ok resolved else Error (Directory_unavailable input)

let mkdir_p path =
  let rec go path =
    if path = "" || path = "/" || is_dir path then ()
    else (
      go (Filename.dirname path);
      Script.add_log ("mkdir " ^ path);
      if not (List.mem path !Script.fs_dirs) then
        Script.fs_dirs := path :: !Script.fs_dirs)
  in
  go path

let rec remove_recursive path =
  if List.mem path !Script.fs_files then (
    Script.add_log ("rmrf " ^ path);
    Script.fs_files := List.filter (fun f -> f <> path) !Script.fs_files)
  else if is_dir path && path <> "/" && path <> "." then (
    Script.add_log ("rmrf " ^ path);
    let children =
      List.filter
        (fun p -> Filename.dirname p = path)
        (!Script.fs_dirs @ !Script.fs_files)
    in
    List.iter remove_recursive children;
    Script.fs_dirs := List.filter (fun d -> d <> path) !Script.fs_dirs)

(* ---------- stored rows ---------- *)

type row = {
  project_id : string;
  directory : string;
  strategy : string option;
  time_created : int64;
}

type memory = { mutable rows : row list; mutable clock : int64 }
type backend = Memory of memory | Sqlite of Sqlite_store.t
type store = { backend : backend }

let store_create () = { backend = Memory { rows = []; clock = 0L } }

let store_create_sqlite db = { backend = Sqlite db }

let or_die = function
  | Ok value -> value
  | Error error -> failwith (Sqlite_store.error_to_string error)

let entry_of_sqlite (entry : Sqlite_store.worktree_entry) : directory_entry =
  { directory = entry.directory; strategy = entry.strategy }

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

let store_transaction store f =
  match store.backend with
  | Memory _ -> f ()
  | Sqlite db -> or_die (Sqlite_store.transaction db f)

(* test-only: rows for the differential canon *)
let debug_rows store =
  match store.backend with
  | Memory memory ->
      List.map
        (fun row -> (row.project_id, row.directory, row.strategy, row.time_created))
        memory.rows
  | Sqlite db ->
      List.map
        (fun (row : Sqlite_store.row) ->
          (row.project_id, row.directory, row.strategy, row.time_created))
        db.rows

(* ---------- strategies ---------- *)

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
  strategies : (string * strategy) list;
  selected : string;
}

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

let default_directory ~data_dir ~project_id =
  let prefix =
    if String.length project_id <= 6 then project_id
    else String.sub project_id 0 6
  in
  Filename.concat (Filename.concat data_dir "worktree") prefix

(* ---------- git strategy (subprocess scripted) ---------- *)

let contains_sub haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    if i + m > n then false
    else if String.sub haystack i m = needle then true
    else go (i + 1)
  in
  m = 0 || go 0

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

let git_discover directory =
  match List.find_opt (fun (d, _, _) -> d = directory) !Script.discovers with
  | Some (_, top, common) -> Some (top, common)
  | None -> None

let git_strategy =
  {
    id = "git";
    create =
      (fun ~source_directory ~directory ~branch ->
        match git_discover source_directory with
        | None -> Error (Directory_unavailable source_directory)
        | Some (top, common) -> (
            let ref = Option.value branch ~default:"HEAD" in
            Script.add_log
              ("git-add " ^ top ^ " " ^ directory ^ " " ^ ref);
            let code, stdout, stderr =
              match
                List.find_opt
                  (fun (t, d, r, _, _, _) -> t = top && d = directory && r = ref)
                  !Script.git_adds
              with
              | Some (_, _, _, code, stdout, stderr) -> (code, stdout, stderr)
              | None -> (0, "", "")
            in
            if code <> 0 then
              Error
                (git_worktree_error ~operation:`Create
                   ~directory:(Some directory) ~stdout ~stderr)
            else (
              if not (List.mem directory !Script.fs_dirs) then
                Script.fs_dirs := directory :: !Script.fs_dirs;
              Script.discovers :=
                (directory, directory, common)
                :: List.filter (fun (d, _, _) -> d <> directory) !Script.discovers;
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
              | Some _ -> canonical directory |> Result.map (fun d -> { directory = d }))));
    remove =
      (fun ~directory ~force ->
        match git_discover directory with
        | None -> Error (Directory_unavailable directory)
        | Some (_, common) ->
            Script.add_log
              ("git-remove " ^ common ^ " " ^ directory ^ " "
              ^ if force then "1" else "0");
            let code, stdout, stderr =
              match
                List.find_opt
                  (fun (c, d, f, _, _, _) -> c = common && d = directory && f = force)
                  !Script.git_removes
              with
              | Some (_, _, _, code, stdout, stderr) -> (code, stdout, stderr)
              | None -> (0, "", "")
            in
            if code = 0 then (
              Script.fs_dirs :=
                List.filter (fun d -> d <> directory) !Script.fs_dirs;
              Script.discovers :=
                List.filter (fun (d, _, _) -> d <> directory) !Script.discovers;
              Ok ())
            else
              Error
                (git_worktree_error ~operation:`Remove
                   ~directory:(Some directory) ~stdout ~stderr));
    list =
      (fun directory ->
        match git_discover directory with
        | None -> Error (Directory_unavailable directory)
        | Some (top, _) ->
            Script.add_log ("git-list " ^ top);
            let code, stdout, stderr =
              match
                List.find_opt (fun (t, _, _, _) -> t = top) !Script.git_lists
              with
              | Some (_, code, stdout, stderr) -> (code, stdout, stderr)
              | None -> (0, "", "")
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

(* ---------- service ---------- *)

type project = {
  id : string;
  worktree : string;
  start_command : string option;
}

type service = {
  store : store;
  local : bool;
  load_settings : string -> (settings, error) result;
  on_updated : string -> unit;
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

let run_start_command_in ~command ~cwd ~source_directory:_ ~directory:_ =
  Script.add_log ("start " ^ command ^ " " ^ cwd);
  match List.assoc_opt command !Script.starts with
  | Some 0 -> Ok ()
  | Some (-1) ->
      Error
        (Operation
           { message = "Worktree start command failed"; force_required = None })
  | Some code ->
      Error
        (Operation
           {
             message = "Worktree start command failed with exit code " ^ string_of_int code;
             force_required = None;
           })
  | None -> Ok ()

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
              | Error _ -> ()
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

(* ---------- session binding ---------- *)

type session_binding = {
  session_id : string;
  parent_id : string option;
  project_id : string;
  directory : string;
  workspace_id : string option;
  subpath : string option;
}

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

(* ---------- /worktrees dialog ---------- *)

type selection =
  | Directory of { directory : string; subdirectory : bool }
  | New of string

type dialog_option = {
  title : string;
  title_view : string option;
  deleting : bool;
  removing : bool;
  value : selection;
  category : string;
}

let dialog_title = "Worktrees"
let dialog_empty_loading = "Loading worktrees…"
let dialog_empty_none = "No worktrees available"
let dialog_no_match = "No worktrees found"
let dialog_error_title = "Could not load worktrees"
let dialog_error_hint = "Close and reopen Worktrees to try again."

let dialog_actions ~in_session =
  (if in_session then [ ("dialog.move_session.move", "move", "ctrl+m") ] else [])
  @ [
      ("dialog.move_session.new", "new", "ctrl+a");
      ("dialog.move_session.delete", "delete", "ctrl+d");
      ("dialog.move_session.refresh", "refresh", "ctrl+r");
    ]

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

let dialog_delete_disabled ~(roots : directory_entry list) = function
  | Directory { directory; subdirectory = false } ->
      (match List.find_opt (fun (root : directory_entry) -> root.directory = directory) roots with
       | Some { strategy = Some _; _ } -> false
       | _ -> true)
  | _ -> true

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

let name_dialog_title = "Name worktree"
let name_dialog_placeholder = "Worktree name"
let name_dialog_generate_title ~new_designs =
  if new_designs then "generate name" else "generate one"
