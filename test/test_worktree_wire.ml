(* Worktree wiring: server handlers, CLI location, plugin strategy
   loading, TUI dialog state/render over Worktree semantics. *)

open Ocaml_opencode_lib

let assert_contains haystack needle =
  assert (Worktree.contains_sub haystack needle)

let sh command =
  let code = Sys.command command in
  assert (code = 0)

let temp_dir () =
  let dir = Filename.temp_file "worktree-wire" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  dir

let request ?(query = []) ?(body = "") method_ path : Http_server.request =
  { method_; path; query; headers = []; body }

let route operation =
  match
    List.find_opt
      (fun (r : Protocol.route) -> r.operation = operation)
      Protocol.routes
  with
  | Some route -> route
  | None -> assert false

let () =
  Random.init 42;
  let root = temp_dir () in
  let repo = Filename.concat root "repo" in
  Unix.mkdir repo 0o755;
  sh
    (Printf.sprintf
       "cd %s && git init -q && git config user.email t@t && git config \
        user.name t && echo hi > f.txt && git add . && git commit -qm init"
       repo);
  let repo = Unix.realpath repo in
  let project =
    { Worktree.id = "proj_wire"; worktree = repo; start_command = None }
  in
  let wiring =
    Worktree_wire.make ~data_dir:root
      ~resolve_project:(fun id ->
        if id = "proj_wire" then Some project else None)
      ()
  in
  Worktree_wire.seed_root wiring project;
  (* list: saved inventory, root seeded *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request ~query:[ ("projectID", "proj_wire") ] "GET" "/api/worktree")
         (route "worktree.list"))
  in
  assert (response.status = 200);
  assert_contains response.body repo;
  (* list: unknown project -> ProjectNotFoundError *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request ~query:[ ("projectID", "nope") ] "GET" "/api/worktree")
         (route "worktree.list"))
  in
  assert (response.status = 404);
  assert_contains response.body "Project not found: nope";
  (* create via handler *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request
            ~body:
              (Json.to_string
                 (Json.Object
                    [
                      ("projectID", Json.String "proj_wire");
                      ("name", Json.String "feature-x");
                    ]))
            "POST" "/api/worktree")
         (route "worktree.create"))
  in
  assert (response.status = 200);
  assert_contains response.body "feature-x";
  let created =
    match Json.parse response.body with
    | Ok json -> (
        match Json.find "directory" json with
        | Some (Json.String directory) -> directory
        | _ -> assert false)
    | Error _ -> assert false
  in
  assert (Worktree.is_dir created);
  (* refresh: 204, inventory reconciled *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request
            ~body:
              (Json.to_string
                 (Json.Object [ ("projectID", Json.String "proj_wire") ]))
            "POST" "/api/worktree/refresh")
         (route "worktree.refresh"))
  in
  assert (response.status = 204);
  (* remove via handler *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request
            ~body:
              (Json.to_string
                 (Json.Object
                    [
                      ("projectID", Json.String "proj_wire");
                      ("directory", Json.String created);
                    ]))
            "DELETE" "/api/worktree")
         (route "worktree.remove"))
  in
  assert (response.status = 204);
  assert (not (Worktree.is_dir created));
  (* remove unknown directory -> WorktreeError 400 *)
  let response =
    Option.get
      (Worktree_wire.handle wiring
         (request
            ~body:
              (Json.to_string
                 (Json.Object
                    [
                      ("projectID", Json.String "proj_wire");
                      ("directory", Json.String repo);
                    ]))
            "DELETE" "/api/worktree")
         (route "worktree.remove"))
  in
  assert (response.status = 400);
  assert_contains response.body "WorktreeError";
  (* CLI location: subfolder kept when present in the worktree *)
  let sub = Filename.concat repo "sub" in
  Unix.mkdir sub 0o755;
  sh (Printf.sprintf "cd %s && echo x > sub/g.txt && git add . && git commit -qm sub" repo);
  (match
     Worktree_wire.create_location wiring ~project ~directory:sub
       ~name:"cli-wt" ()
   with
   | Ok location ->
       assert_contains location.root "cli-wt";
       assert (location.directory = Filename.concat location.root "sub");
       assert_contains (Worktree_wire.run_line location.root) "worktree "
   | Error error -> failwith (Worktree.error_message error));
  (* plugin strategy loading: add selects, invalid id dropped *)
  let custom : Worktree_wire.strategy_definition =
    {
      id = " custom ";
      create =
        (fun ~source_directory:_ ~directory ~branch:_ ->
          Worktree.mkdir_p directory;
          Ok { Worktree.directory });
      remove =
        (fun ~directory ~force:_ ->
          Worktree.remove_recursive directory;
          Ok ());
      list = (fun _ -> Ok []);
    }
  in
  let settings =
    Worktree_wire.load_settings ~data_dir:root ~project_id:"proj_wire"
      ~primary_checkout:repo
      ~config:
        (Json.Object [ ("directory", Json.String "wt-parent") ])
      ~plugins:[ custom; { custom with id = "  " } ]
      ()
  in
  assert (settings.selected = "custom");
  assert (settings.directory = Filename.concat repo "wt-parent");
  assert (List.length settings.strategies = 2);
  (* TUI dialog: options, render, delete arm/remove, move, new *)
  let roots : Worktree.directory_entry list =
    [
      { directory = repo; strategy = None };
      { directory = created; strategy = Some "git" };
    ]
  in
  let state =
    Worktree_wire.dialog_open ~roots ~current_directory:(Some repo)
      ~sessions:[] ~project_id:"proj_wire" ~home:root
  in
  let lines = Worktree_wire.dialog_render ~in_session:true state in
  assert (List.hd lines = "Worktrees");
  assert (List.exists (fun line -> line = "Current") lines);
  assert (List.exists (fun line -> Worktree.contains_sub line "ctrl+d delete") lines);
  let state, action = Worktree_wire.dialog_key ~roots state "down" in
  assert (action = Worktree_wire.Dialog_continue);
  let state, action = Worktree_wire.dialog_key ~roots state "ctrl+d" in
  assert (action = Worktree_wire.Dialog_continue);
  assert (state.to_delete = Some created);
  let _state, action = Worktree_wire.dialog_key ~roots state "ctrl+d" in
  (match action with
   | Worktree_wire.Dialog_remove { directory; force = false } ->
       assert (directory = created)
   | _ -> assert false);
  let _state, action = Worktree_wire.dialog_key ~roots state "ctrl+a" in
  assert (action = Worktree_wire.Dialog_new);
  let _state, action = Worktree_wire.dialog_key ~roots state "ctrl+r" in
  assert (action = Worktree_wire.Dialog_refresh);
  let lines =
    Worktree_wire.dialog_render ~in_session:false
      Worktree_wire.dialog_loading
  in
  assert (List.exists (fun l -> l = "Loading worktrees…") lines);
  (* name dialog *)
  assert (Worktree_wire.name_submit { input = "My Feature!" } = "my-feature");
  assert (Worktree_wire.name_submit { input = "" } <> "");
  print_endline "test_worktree_wire ok"
