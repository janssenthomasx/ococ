(* Worktree/workspace vs original schema/worktree.ts, core/worktree.ts,
   worktree/{git,strategies,directory}.ts, git.ts worktree ops,
   session/move.ts, dialog-workspaces.tsx, dialog-worktree-name.tsx,
   prompt/move.tsx. *)

open Ocaml_opencode_lib

let sh ~cwd command =
  let pid =
    Unix.create_process_env "bash" [| "bash"; "-lc"; command |]
      (Unix.environment ()) Unix.stdin Unix.stdout Unix.stderr
  in
  ignore cwd;
  match Unix.waitpid [] pid with
  | _, Unix.WEXITED 0 -> ()
  | _ -> failwith ("command failed: " ^ command)

let () =
  Random.init 42;
  (* slugify / name dialog *)
  assert (Worktree.slugify "  My Feature Branch! " = "my-feature-branch");
  assert (Worktree.slugify "--a__b--" = "a-b");
  assert (Worktree.slugify "!!!" = "");
  assert (Worktree.worktree_name_of_input "Hello World" = "hello-world");
  let generated = Worktree.worktree_name_of_input "" in
  assert (String.contains generated '-');
  assert (Worktree.name_dialog_title = "Name worktree");
  assert (Worktree.name_dialog_generate_title ~new_designs:true = "generate name");
  assert (Worktree.name_dialog_generate_title ~new_designs:false = "generate one");

  (* error messages (server handlers/worktree.ts) *)
  assert (
    Worktree.error_message (Worktree.Project_not_found "p1")
    = "Project not found: p1");
  assert (
    Worktree.error_message
      (Worktree.Source_directory_not_found
         { project_id = "p1"; directory = Some "/x" })
    = "Cannot create a worktree from /x: it is not a checkout of this \
       project that supports worktrees, such as a git repository");
  assert (
    Worktree.error_message (Worktree.Destination_exists "/x")
    = "Worktree destination already exists: /x");
  assert (
    Worktree.error_message (Worktree.Strategy_unavailable "hg")
    = "Worktree strategy unavailable: hg");
  assert (
    Worktree.error_force_required
      (Worktree.Operation { message = "m"; force_required = Some true })
    = Some true);

  (* inputs *)
  (match
     Worktree.create_input_of_json
       (Json.Object
          [
            ("projectID", Json.String "p1");
            ("branch", Json.String "  feature ");
            ("name", Json.String "n");
          ])
   with
   | Ok input ->
       assert (input.project_id = "p1" && input.branch = Some "feature")
   | Error _ -> assert false);
  assert (Worktree.strategy_id_of_string " git " = Some "git");
  assert (Worktree.strategy_id_of_string "  " = None);
  assert (
    Worktree.default_directory ~data_dir:"/data" ~project_id:"abcdef1234"
    = "/data/worktree/abcdef");
  assert (
    Worktree.config_directory ~primary_checkout:"/repo"
      (Json.Object [ ("directory", Json.String " ../wt ") ])
    = Some "/repo/../wt");

  (* store claim semantics *)
  let store = Worktree.store_create () in
  assert (Worktree.store_create_row store ~project_id:"p" ~directory:"/a" ());
  (* discovery cannot replace ownership, can claim unowned *)
  assert (
    Worktree.store_create_row store ~project_id:"p" ~directory:"/a"
      ~strategy:"git" ());
  assert (
    not
      (Worktree.store_create_row store ~project_id:"p" ~directory:"/a"
         ~strategy:"hg" ()));
  assert (
    not (Worktree.store_create_row store ~project_id:"p" ~directory:"/a" ()));
  assert (
    Worktree.store_create_row store ~project_id:"p" ~directory:"/a"
      ~strategy:"hg" ~replace:true ());
  assert (
    (Worktree.store_find store ~project_id:"p" ~directory:"/a")
    = Some { Worktree.directory = "/a"; strategy = Some "hg" });

  (* adopt (schema worktree.ts) *)
  assert (
    Worktree.adopt ~session_project_id:"old" ~session_directory:"/repo/sub"
      ~session_workspace_id:None ~event_project_id:"new"
      ~event_directory:"/repo" ~event_previous:"old" ()
    = Some ("new", Some "sub"));
  assert (
    Worktree.adopt ~session_project_id:"global" ~session_directory:"/repo"
      ~session_workspace_id:None ~event_project_id:"new"
      ~event_directory:"/repo" ~event_previous:"old" ()
    = Some ("new", None));
  assert (
    Worktree.adopt ~session_project_id:"other" ~session_directory:"/repo"
      ~session_workspace_id:None ~event_project_id:"new"
      ~event_directory:"/repo" ~event_previous:"old" ()
    = None);
  assert (
    Worktree.adopt ~session_project_id:"old" ~session_directory:"/repo"
      ~session_workspace_id:(Some "ws") ~event_project_id:"new"
      ~event_directory:"/repo" ~event_previous:"old" ()
    = None);
  assert (
    Worktree.adopt ~session_project_id:"old" ~session_directory:"/elsewhere"
      ~session_workspace_id:None ~event_project_id:"new"
      ~event_directory:"/repo" ~event_previous:"old" ()
    = None);

  (* dialog options/actions/remove flow *)
  let roots : Worktree.directory_entry list =
    [
      { directory = "/repo"; strategy = None };
      { directory = "/wt/feature"; strategy = Some "git" };
    ]
  in
  let sessions : Worktree.session_binding list =
    [
      {
        session_id = "s1";
        parent_id = None;
        project_id = "p";
        directory = "/repo/sub";
        workspace_id = None;
        subpath = Some "sub";
      };
    ]
  in
  let options =
    Worktree.dialog_options ~roots ~current_directory:(Some "/repo/sub")
      ~sessions ~project_id:"p" ~home:"/home/u" ~to_delete:None
      ~removing:None ~delete_shortcut:"ctrl+d"
  in
  assert (List.length options = 3);
  assert ((List.hd options).category = "Current");
  assert (
    List.exists
      (fun (o : Worktree.dialog_option) ->
        o.value
        = Worktree.Directory { directory = "/repo/sub"; subdirectory = true })
      options);
  assert (
    Worktree.dialog_actions ~in_session:true
    = [
        ("dialog.move_session.move", "move", "ctrl+m");
        ("dialog.move_session.new", "new", "ctrl+a");
        ("dialog.move_session.delete", "delete", "ctrl+d");
        ("dialog.move_session.refresh", "refresh", "ctrl+r");
      ]);
  assert (
    Worktree.dialog_remove_step ~roots ~to_delete:None ~removing:None
      (Worktree.Directory { directory = "/wt/feature"; subdirectory = false })
    = Worktree.Arm_confirmation "/wt/feature");
  assert (
    Worktree.dialog_remove_step ~roots ~to_delete:(Some "/wt/feature")
      ~removing:None
      (Worktree.Directory { directory = "/wt/feature"; subdirectory = false })
    = Worktree.Remove_now { directory = "/wt/feature"; force = false });
  (* unowned root cannot be deleted *)
  assert (
    Worktree.dialog_remove_step ~roots ~to_delete:None ~removing:None
      (Worktree.Directory { directory = "/repo"; subdirectory = false })
    = Worktree.Ignore);
  assert (Worktree.dialog_fallback_current ~roots = Some "/repo");
  assert (Worktree.dialog_height ~terminal_height:40 = 16);
  assert (Worktree.creating_dots_next 3 = 1);

  (* session move *)
  assert (
    Worktree.resolve_move_directory ~session_directory:"/repo" ~home:"/home/u"
      " ~/wt "
    = "/home/u/wt");
  assert (
    Worktree.move_plan ~active:true ~source_unavailable:false ()
    = Worktree.Admit_to_inbox "steer");
  assert (
    Worktree.move_plan ~active:false ~source_unavailable:false ()
    = Worktree.Apply_directly);

  (* real git worktree lifecycle *)
  let base = Filename.temp_file "oc-worktree" "" in
  Unix.unlink base;
  Unix.mkdir base 0o755;
  let repo = Filename.concat base "repo" in
  Unix.mkdir repo 0o755;
  sh ~cwd:repo
    (Printf.sprintf
       "cd %s && git init -q && git config user.email t@t && git config \
        user.name t && echo hi > f.txt && git add . && git commit -qm init"
       repo);
  let repo = Unix.realpath repo in
  let store = Worktree.store_create () in
  ignore (Worktree.store_create_row store ~project_id:"p1" ~directory:repo ());
  let updated = ref [] in
  let service : Worktree.service =
    {
      store;
      local = true;
      load_settings =
        (fun _ ->
          Ok (Worktree.default_settings ~data_dir:base ~project_id:"p1"));
      on_updated = (fun project_id -> updated := project_id :: !updated);
    }
  in
  let project : Worktree.project =
    { id = "p1"; worktree = repo; start_command = None }
  in
  let created =
    match
      Worktree.create service project
        {
          project_id = "p1";
          from = None;
          branch = None;
          directory = Some (Filename.concat base "wts");
          name = Some "feature";
        }
    with
    | Ok info -> info.directory
    | Error e -> failwith (Worktree.error_message e)
  in
  assert (Worktree.is_dir created);
  assert (!updated = [ "p1" ]);
  let listed = Worktree.list service project in
  assert (List.length listed = 2);
  assert (
    List.exists
      (fun (e : Worktree.directory_entry) ->
        e.directory = created && e.strategy = Some "git")
      listed);
  (* refresh discovers and prunes *)
  (match Worktree.refresh service project with
   | Ok () -> ()
   | Error e -> failwith (Worktree.error_message e));
  (* dirty worktree: remove without force -> forceRequired *)
  let oc = open_out (Filename.concat created "f.txt") in
  output_string oc "changed";
  close_out oc;
  (match
     Worktree.remove service project
       { project_id = "p1"; directory = created; force = false }
   with
   | Error e -> assert (Worktree.error_force_required e = Some true)
   | Ok () -> assert false);
  (match
     Worktree.remove service project
       { project_id = "p1"; directory = created; force = true }
   with
   | Ok () -> ()
   | Error e -> failwith (Worktree.error_message e));
  assert (not (Worktree.exists created));
  assert (List.length (Worktree.list service project) = 1);
  (* unowned root removal is invalid *)
  (match
     Worktree.remove service project
       { project_id = "p1"; directory = repo; force = true }
   with
   | Error (Worktree.Invalid_directory _) -> ()
   | _ -> assert false);
  (* source must be a stored checkout *)
  (match
     Worktree.create service project
       {
         project_id = "p1";
         from = Some base;
         branch = None;
         directory = None;
         name = Some "x";
       }
   with
   | Error (Worktree.Source_directory_not_found _) -> ()
   | _ -> assert false);
  Worktree.remove_recursive base;
  print_endline "test_worktree ok"
