(* Worktree wiring: connects Worktree core semantics to the CLI,
   server handlers, TUI dialog, and plugin strategy loading.
   Mirrors:
   - packages/server/src/handlers/worktree.ts (list/create/remove/
     refresh, ProjectNotFoundError vs WorktreeError mapping)
   - packages/cli/src/session-target.ts createWorktreeLocation +
     run/run.ts --worktree (dim "worktree <root>" line, subfolder kept)
   - packages/core/src/plugin/host.ts worktree.transform editor
     (add strategy -> selected) + worktree/strategies.ts settings
   - packages/core/src/worktree.ts loadSettings: config worktree
     directory overrides the default parent directory
   - packages/tui dialog-workspaces.tsx / dialog-worktree-name.tsx
     rendering over Worktree.dialog_options semantics
   No invented names, texts, or behavior. *)

(* ---------- plugin strategy loading (host.ts transform) ---------- *)

(* A plugin-registered strategy definition, as host.ts wraps it:
   id through StrategyID.make (trim + non-empty), create/remove/list
   decoded to Worktree.Info / ListEntry shapes. *)
type strategy_definition = {
  id : string;
  create :
    source_directory:string -> directory:string -> branch:string option ->
    (Worktree.info, Worktree.error) result;
  remove : directory:string -> force:bool -> (unit, Worktree.error) result;
  list : string -> (Worktree.list_entry list, Worktree.error) result;
}

let strategy_of_definition definition =
  match Worktree.strategy_id_of_string definition.id with
  | None -> None
  | Some id ->
      Some
        {
          Worktree.id;
          create = definition.create;
          remove = definition.remove;
          list = definition.list;
        }

(* transform(editor): each add moves the strategy to the end of the
   map and makes it selected (strategies.ts Editor.add). Invalid
   strategy ids are dropped, as StrategyID.make would reject them. *)
let apply_plugin_strategies settings definitions =
  List.fold_left
    (fun settings definition ->
      match strategy_of_definition definition with
      | None -> settings
      | Some strategy -> Worktree.settings_add settings strategy)
    settings definitions

(* ---------- settings loading (worktree.ts loadSettings) ---------- *)

(* Config worktree.directory (config/worktree.ts, directory only)
   overrides the default <data>/worktree/<project prefix> parent;
   relative values resolve against the primary checkout. Plugin
   strategies then transform over the result. *)
let load_settings ~data_dir ~project_id ~primary_checkout ?config
    ?(plugins = []) () =
  let settings = Worktree.default_settings ~data_dir ~project_id in
  let settings =
    match config with
    | Some json -> (
        match Worktree.config_directory ~primary_checkout json with
        | Some directory -> Worktree.settings_configure settings ~directory
        | None -> settings)
    | None -> settings
  in
  apply_plugin_strategies settings plugins

let config_of (config : Config.t) = List.assoc_opt "worktree" config.extra

(* ---------- service construction ---------- *)

type wiring = {
  service : Worktree.service;
  resolve_project : string -> Worktree.project option;
}

(* Stored-row backend for cli wiring: the sqlite worktree table over
   an open database (Store_wiring.db). The project row must exist
   before seed_root/create write rows (worktree.project_id cascades
   from project); without [~store], make keeps the in-memory rows. *)
let sqlite_store db = Worktree.store_create_sqlite db

let make ~data_dir ~resolve_project ?config ?plugins ?(local = true)
    ?(on_updated = fun _ -> ()) ?store () =
  let store = Option.value store ~default:(Worktree.store_create ()) in
  let service =
    {
      Worktree.store;
      local;
      load_settings =
        (fun primary_checkout ->
          (* project id is recovered from the checkout the same way
             the CLI derives it; settings are per-location *)
          let project_id = Project_id.resolve primary_checkout in
          Ok
            (load_settings ~data_dir ~project_id ~primary_checkout ?config
               ?plugins ()));
      on_updated;
    }
  in
  { service; resolve_project }

(* make over the persistent sqlite worktree table; the cli passes
   its wired database here instead of the in-memory default. *)
let make_sqlite ~db ~data_dir ~resolve_project ?config ?plugins ?local
    ?on_updated () =
  make ~data_dir ~resolve_project ?config ?plugins ?local ?on_updated
    ~store:(sqlite_store db) ()

(* Seed the stored inventory with the project's own checkout as an
   unowned root, as refresh discovery records it; create() requires
   the source to be a known checkout row. *)
let seed_root wiring (project : Worktree.project) =
  ignore
    (Worktree.store_create_row wiring.service.store
       ~project_id:project.id ~directory:project.worktree ())

(* ---------- server handlers (handlers/worktree.ts) ---------- *)

let project_not_found project_id =
  Http_server.json_response ~status:404
    (Json.Object
       [
         ("_tag", Json.String "ProjectNotFoundError");
         ("projectID", Json.String project_id);
         ("message", Json.String ("Project not found: " ^ project_id));
       ])

let worktree_error error =
  match error with
  | Worktree.Project_not_found project_id -> project_not_found project_id
  | _ -> Http_server.json_response ~status:400 (Worktree.error_to_json error)

let no_content = { Http_server.status = 204; headers = []; body = "" }

let with_project wiring project_id f =
  match wiring.resolve_project project_id with
  | None -> project_not_found project_id
  | Some project -> f project

let parse_body (request : Http_server.request) =
  match Json.parse request.body with Ok json -> Some json | Error _ -> None

(* worktree.list: query projectID, saved inventory only *)
let handle_list wiring (request : Http_server.request) =
  match List.assoc_opt "projectID" request.query with
  | None -> project_not_found ""
  | Some project_id ->
      with_project wiring project_id (fun project ->
          Http_server.json_response
            (Worktree.list_to_json (Worktree.list wiring.service project)))

let handle_create wiring (request : Http_server.request) =
  match parse_body request with
  | None -> worktree_error (Worktree.Operation { message = "Invalid worktree create payload"; force_required = None })
  | Some json -> (
      match Worktree.create_input_of_json json with
      | Error message ->
          worktree_error
            (Worktree.Operation { message; force_required = None })
      | Ok input ->
          with_project wiring input.project_id (fun project ->
              match Worktree.create wiring.service project input with
              | Ok info ->
                  Http_server.json_response (Worktree.info_to_json info)
              | Error error -> worktree_error error))

let handle_remove wiring (request : Http_server.request) =
  match parse_body request with
  | None -> worktree_error (Worktree.Operation { message = "Invalid worktree remove payload"; force_required = None })
  | Some json -> (
      match Worktree.remove_input_of_json json with
      | Error message ->
          worktree_error
            (Worktree.Operation { message; force_required = None })
      | Ok input ->
          with_project wiring input.project_id (fun project ->
              match Worktree.remove wiring.service project input with
              | Ok () -> no_content
              | Error error -> worktree_error error))

let handle_refresh wiring (request : Http_server.request) =
  match parse_body request with
  | None -> project_not_found ""
  | Some json -> (
      match Json.find "projectID" json with
      | Some (Json.String project_id) ->
          with_project wiring project_id (fun project ->
              match Worktree.refresh wiring.service project with
              | Ok () -> no_content
              | Error error -> worktree_error error)
      | _ -> project_not_found "")

(* Dispatch for the four protocol operations; None = not ours. *)
let handle wiring (request : Http_server.request)
    (route : Protocol.route) =
  match route.operation with
  | "worktree.list" -> Some (handle_list wiring request)
  | "worktree.create" -> Some (handle_create wiring request)
  | "worktree.remove" -> Some (handle_remove wiring request)
  | "worktree.refresh" -> Some (handle_refresh wiring request)
  | _ -> None

(* ---------- CLI location (session-target.ts) ---------- *)

type location = { root : string; directory : string }

(* createWorktreeLocation: create from the project checkout, keep
   the caller's subfolder when the worktree has it, else the root. *)
let create_location wiring ~(project : Worktree.project) ~directory ?name () =
  let input =
    {
      Worktree.project_id = project.id;
      from = Some project.worktree;
      branch = None;
      directory = None;
      name;
    }
  in
  match Worktree.create wiring.service project input with
  | Error _ as e -> e
  | Ok created ->
      let root = created.Worktree.directory in
      let subfolder =
        if directory = project.worktree then ""
        else
          Worktree.relative_subpath ~project_directory:project.worktree
            ~directory
      in
      if
        subfolder = "" || subfolder = directory
        || (String.length subfolder >= 2
            && String.sub subfolder 0 2 = "..")
      then Ok { root; directory = root }
      else
        let candidate = Filename.concat root subfolder in
        if Worktree.is_dir candidate then Ok { root; directory = candidate }
        else Ok { root; directory = root }

(* run.ts: UI.println(dim + "worktree " + root + normal) *)
let run_line root = "\x1b[90mworktree " ^ root ^ "\x1b[0m"

(* ---------- TUI dialog (dialog-workspaces.tsx) ---------- *)

type dialog_state = {
  options : Worktree.dialog_option list;
  selected : int;
  to_delete : string option;
  removing : string option;
  loading : bool;
  error : bool;
  query : string;
}

let dialog_open ~roots ~current_directory ~sessions ~project_id ~home =
  {
    options =
      Worktree.dialog_options ~roots ~current_directory ~sessions
        ~project_id ~home ~to_delete:None ~removing:None
        ~delete_shortcut:"ctrl+d";
    selected = 0;
    to_delete = None;
    removing = None;
    loading = false;
    error = false;
    query = "";
  }

let dialog_loading =
  {
    options = [];
    selected = 0;
    to_delete = None;
    removing = None;
    loading = true;
    error = false;
    query = "";
  }

let dialog_failed state = { state with loading = false; error = true }

(* DialogSelect filtered (ui/dialog-select.tsx): no needle keeps the
   option order; otherwise fuzzysort.go over title/category/searchText
   with scoreFn title*2 + category + searchText and no filterThreshold
   (dialog-workspaces.tsx passes none, and its options carry no
   searchText), best score first. The needle is lowercased first, as
   store.filter.toLowerCase() does (ASCII here, as in Tui_dialog). *)
let filtered state =
  if state.query = "" then state.options
  else
    let options = Array.of_list state.options in
    Fuzzy.go
      ~keys:(fun (option : Worktree.dialog_option) ->
        [ Some option.title; Some option.category; None ])
      ~score_fn:(fun scores _combined _index ->
        match scores with
        | [ title; category; search_text ] ->
            (title *. 2.0) +. category +. search_text
        | _ -> 0.0)
      (String.lowercase_ascii state.query)
      state.options
    |> List.map (fun index -> options.(index))

let selected_option state =
  match filtered state with
  | [] -> None
  | options ->
      Some
        (List.nth options
           (max 0 (min state.selected (List.length options - 1))))

type dialog_action =
  | Dialog_continue
  | Dialog_move of string (* ctrl+m: move session to directory *)
  | Dialog_new (* ctrl+a: open name dialog *)
  | Dialog_remove of { directory : string; force : bool }
  | Dialog_refresh (* ctrl+r *)
  | Dialog_close

(* Key actions from keybind.ts dialog.move_session.* *)
let dialog_key ~roots state key =
  match key with
  | "ctrl+m" -> (
      match selected_option state with
      | Some { Worktree.value = Worktree.Directory { directory; _ }; _ } ->
          (state, Dialog_move directory)
      | _ -> (state, Dialog_continue))
  | "ctrl+a" -> (state, Dialog_new)
  | "ctrl+r" -> ({ state with loading = true }, Dialog_refresh)
  | "ctrl+d" -> (
      match selected_option state with
      | None -> (state, Dialog_continue)
      | Some option -> (
          match
            Worktree.dialog_remove_step ~roots ~to_delete:state.to_delete
              ~removing:state.removing option.value
          with
          | Worktree.Arm_confirmation directory ->
              ({ state with to_delete = Some directory }, Dialog_continue)
          | Worktree.Remove_now { directory; force } ->
              ( { state with removing = Some directory; to_delete = None },
                Dialog_remove { directory; force } )
          | Worktree.Ignore -> (state, Dialog_continue)))
  | "up" ->
      ({ state with selected = max 0 (state.selected - 1) }, Dialog_continue)
  | "down" ->
      let count = List.length (filtered state) in
      ( { state with selected = min (max 0 (count - 1)) (state.selected + 1) },
        Dialog_continue )
  | "escape" -> (state, Dialog_close)
  | _ -> (state, Dialog_continue)

(* Render: title, category groups (Current/Other), option rows with
   deleting/removing title views, empty/loading/error texts, and the
   action footer. Plain lines; the TUI layer styles them. *)
let dialog_render ~in_session state =
  let header = [ Worktree.dialog_title ] in
  let body =
    if state.loading then [ Worktree.dialog_empty_loading ]
    else if state.error then
      [ Worktree.dialog_error_title; Worktree.dialog_error_hint ]
    else
      match filtered state with
      | [] ->
          [
            (if state.query = "" then Worktree.dialog_empty_none
             else Worktree.dialog_no_match);
          ]
      | options ->
          let _, lines =
            List.fold_left
              (fun (index, lines) (option : Worktree.dialog_option) ->
                (* flat={true}: a non-empty filter flattens the list,
                   so category headers only show unfiltered *)
                let category_line =
                  if state.query <> "" then []
                  else if
                    index = 0
                    || (List.nth options (index - 1)).category
                       <> option.category
                  then [ option.category ]
                  else []
                in
                let title =
                  Option.value option.title_view ~default:option.title
                in
                let marker = if index = state.selected then "> " else "  " in
                (index + 1, lines @ category_line @ [ marker ^ title ]))
              (0, []) options
          in
          lines
  in
  let footer =
    Worktree.dialog_actions ~in_session
    |> List.map (fun (_, label, shortcut) -> shortcut ^ " " ^ label)
    |> String.concat "  "
  in
  header @ body @ [ footer ]

(* Name dialog (dialog-worktree-name.tsx): slugified input, empty
   generates a slug; generate action fills a fresh slug. *)
type name_state = { input : string }

let name_submit state = Worktree.worktree_name_of_input state.input
let name_generate _state = { input = Worktree.slug_create () }

let name_render ~new_designs state =
  [
    Worktree.name_dialog_title;
    (if state.input = "" then Worktree.name_dialog_placeholder
     else state.input);
    Worktree.name_dialog_generate_title ~new_designs;
  ]

(* Gaps: plugin strategies arrive as already-loaded definitions (the
   JS plugin host does not yet expose worktree.transform callbacks);
   make still defaults to in-memory stored rows until the cli passes
   make_sqlite/sqlite_store with its wired database (and ensures the
   project row exists for the worktree foreign key); the TUI dialog
   renders plain lines for the TUI layer to style. *)
