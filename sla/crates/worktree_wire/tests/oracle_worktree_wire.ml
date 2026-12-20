(* Oracle for worktree_wire: real lib/worktree_wire.ml over the
   Worktree/Http_server/Protocol/Config/Project_id/Tui_util stubs and
   real lib/fuzzy.ml + lib/json.ml. Canonical lines mirror
   worktree_wire_harness.sla exactly. *)

let print_line s =
  print_string s;
  print_char '\n'

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      if c = '\x1b' then Buffer.add_string buf "<ESC>"
      else Buffer.add_char buf c)
    s;
  Buffer.contents buf

let opt_str = function Some s -> s | None -> "-"

let bool01 b = if b then "1" else "0"

let error_canon (error : Worktree.error) =
  match error with
  | Worktree.Project_not_found id -> "Project_not_found(" ^ id ^ ")"
  | Worktree.Source_directory_not_found { project_id; directory } ->
      "Source_directory_not_found(" ^ project_id ^ "," ^ opt_str directory ^ ")"
  | Worktree.Destination_exists d -> "Destination_exists(" ^ d ^ ")"
  | Worktree.Directory_unavailable d -> "Directory_unavailable(" ^ d ^ ")"
  | Worktree.Invalid_directory d -> "Invalid_directory(" ^ d ^ ")"
  | Worktree.Strategy_unavailable s -> "Strategy_unavailable(" ^ s ^ ")"
  | Worktree.Operation { message; force_required } ->
      "Operation(" ^ message ^ ","
      ^ (match force_required with
         | None -> "-"
         | Some b -> bool01 b)
      ^ ")"
  | Worktree.Git_worktree { operation; directory; message; force_required } ->
      let op =
        match operation with `Create -> "create" | `Remove -> "remove" | `List -> "list"
      in
      "Git_worktree(" ^ op ^ "," ^ opt_str directory ^ "," ^ message ^ ","
      ^ bool01 force_required ^ ")"

let resp_canon label (response : Http_server.response) =
  let headers =
    String.concat ";"
      (List.map (fun (k, v) -> k ^ "=" ^ v) response.headers)
  in
  print_line
    ("R " ^ label ^ " " ^ string_of_int response.status ^ " [" ^ headers
   ^ "] " ^ response.body)

let state_canon label (wiring : Worktree_wire.wiring) =
  let rows =
    Worktree.debug_rows wiring.service.store
    |> List.sort (fun (p1, d1, _, _) (p2, d2, _, _) ->
           let c = String.compare p1 p2 in
           if c <> 0 then c else String.compare d1 d2)
    |> List.map (fun (pid, dir, strategy, time) ->
           pid ^ "|" ^ dir ^ "|" ^ opt_str strategy ^ "|"
           ^ Int64.to_string time)
    |> String.concat ";"
  in
  print_line
    ("S " ^ label ^ " rows=[" ^ rows ^ "] log=["
    ^ String.concat ";" !Worktree.Script.log
    ^ "]")

let settings_canon label (settings : Worktree.settings) =
  print_line
    ("SET " ^ label ^ " dir=" ^ settings.directory ^ " sel="
    ^ settings.selected ^ " strats=["
    ^ String.concat "," (List.map fst settings.strategies)
    ^ "]")

let reset () =
  Worktree.Script.fs_dirs := [ "/proj"; "/proj/sub"; "/data"; "/other" ];
  Worktree.Script.fs_files := [];
  Worktree.Script.realpaths := [];
  Worktree.Script.discovers := [ ("/proj", "/proj", "/proj/.git") ];
  Worktree.Script.git_adds := [];
  Worktree.Script.git_removes := [];
  Worktree.Script.git_lists := [];
  Worktree.Script.starts := [];
  Worktree.Script.slugs := [];
  Worktree.Script.slug_counter := 0;
  Worktree.Script.log := [];
  Project_id.table := [ ("/proj", "proj1") ]

let project1 : Worktree.project =
  { id = "proj1"; worktree = "/proj"; start_command = None }

let resolve_project id = if id = "proj1" then Some project1 else None

let on_updated id = Worktree.Script.add_log ("updated:" ^ id)

let make_wiring ?config ?plugins ?local ?store () =
  Worktree_wire.make ~data_dir:"/data" ~resolve_project ?config ?plugins
    ?local ~on_updated ?store ()

let request ?(query = []) body : Http_server.request =
  { method_ = "POST"; path = "/"; query; headers = []; body }

let route operation : Protocol.route =
  { group = "worktree"; method_ = "POST"; operation; path = "/"; experimental = false }

let plugin_def id creates removes lists : Worktree_wire.strategy_definition =
  {
    id;
    create =
      (fun ~source_directory ~directory ~branch ->
        Worktree.Script.add_log
          ("plugin-create " ^ id ^ " " ^ source_directory ^ " " ^ directory
         ^ " " ^ opt_str branch);
        match
          List.find_opt
            (fun (s, d, b, _) -> s = source_directory && d = directory && b = branch)
            creates
        with
        | Some (_, _, _, result) -> result
        | None -> Ok { Worktree.directory });
    remove =
      (fun ~directory ~force ->
        Worktree.Script.add_log
          ("plugin-remove " ^ id ^ " " ^ directory ^ " " ^ bool01 force);
        match List.find_opt (fun (d, f, _) -> d = directory && f = force) removes with
        | Some (_, _, result) -> result
        | None -> Ok ());
    list =
      (fun directory ->
        Worktree.Script.add_log ("plugin-list " ^ id ^ " " ^ directory);
        match List.find_opt (fun (d, _) -> d = directory) lists with
        | Some (_, result) -> result
        | None -> Ok []);
  }

(* ---------- settings ---------- *)

let settings_scenarios () =
  let def id = plugin_def id [] [] [] in
  (match Worktree_wire.strategy_of_definition (def "  git-x ") with
   | Some s -> print_line ("D trim Some " ^ s.Worktree.id)
   | None -> print_line "D trim None");
  (match Worktree_wire.strategy_of_definition (def "   ") with
   | Some s -> print_line ("D blank Some " ^ s.Worktree.id)
   | None -> print_line "D blank None");
  (match Worktree_wire.strategy_of_definition (def "") with
   | Some s -> print_line ("D empty Some " ^ s.Worktree.id)
   | None -> print_line "D empty None");
  let base = Worktree.default_settings ~data_dir:"/data" ~project_id:"proj1" in
  settings_canon "default" base;
  let settings =
    Worktree_wire.apply_plugin_strategies base [ def "plug-a"; def "plug-b"; def "plug-a"; def " " ]
  in
  settings_canon "plugins" settings;
  settings_canon "load-plain"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"abcdefgh"
       ~primary_checkout:"/proj" ());
  settings_canon "load-config-abs"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.String "/abs/wt") ]) ());
  settings_canon "load-config-rel"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.String "rel/wt") ]) ());
  settings_canon "load-config-blank"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.String "  ") ]) ());
  settings_canon "load-config-nonstring"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.Number "42") ]) ());
  settings_canon "load-config-winabs"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.String "C:/wt") ]) ());
  settings_canon "load-plugins"
    (Worktree_wire.load_settings ~data_dir:"/data" ~project_id:"proj1"
       ~primary_checkout:"/proj"
       ~config:(Json.Object [ ("directory", Json.String "/abs/wt") ])
       ~plugins:[ def "plug-a" ] ());
  let cfg : Config.t =
    {
      extra =
        [
          ("other", Json.String "x");
          ("worktree", Json.Object [ ("directory", Json.String "/cfg/wt") ]);
          ("worktree", Json.String "second");
        ];
    }
  in
  (match Worktree_wire.config_of cfg with
   | Some json -> print_line ("C config-of " ^ Json.to_string json)
   | None -> print_line "C config-of None");
  (match Worktree_wire.config_of { Config.extra = [] } with
   | Some json -> print_line ("C config-of-empty " ^ Json.to_string json)
   | None -> print_line "C config-of-empty None")

(* ---------- handlers: list/create ---------- *)

let list_scenarios () =
  reset ();
  let wiring = make_wiring () in
  resp_canon "list-noquery" (Worktree_wire.handle_list wiring (request ""));
  resp_canon "list-unknown"
    (Worktree_wire.handle_list wiring
       (request ~query:[ ("projectID", "nope") ] ""));
  resp_canon "list-empty"
    (Worktree_wire.handle_list wiring
       (request ~query:[ ("projectID", "proj1") ] ""));
  Worktree_wire.seed_root wiring project1;
  resp_canon "list-seeded"
    (Worktree_wire.handle_list wiring
       (request ~query:[ ("projectID", "proj1") ] ""));
  state_canon "list-seeded" wiring

let create_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  resp_canon "create-badjson"
    (Worktree_wire.handle_create wiring (request "not json"));
  resp_canon "create-nopid" (Worktree_wire.handle_create wiring (request "{}"));
  resp_canon "create-unknown"
    (Worktree_wire.handle_create wiring (request "{\"projectID\":\"nope\"}"));
  Worktree.Script.slugs := [ "brave-fox" ];
  resp_canon "create-ok"
    (Worktree_wire.handle_create wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "create-ok" wiring;
  resp_canon "create-named"
    (Worktree_wire.handle_create wiring
       (request
          "{\"projectID\":\"proj1\",\"name\":\"feat\",\"branch\":\" dev \"}"));
  state_canon "create-named" wiring;
  resp_canon "create-collide"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"feat\"}"));
  resp_canon "create-from-unseeded"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"from\":\"/other\"}"));
  resp_canon "create-from-missing"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"from\":\"/missing\"}"));
  resp_canon "create-custom-dir"
    (Worktree_wire.handle_create wiring
       (request
          "{\"projectID\":\"proj1\",\"name\":\"x1\",\"directory\":\"/custom/parent\"}"));
  state_canon "create-custom-dir" wiring

let create_exhaust_scenario () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  let parent = "/data/worktree/proj1" in
  Worktree.Script.fs_dirs :=
    parent :: !Worktree.Script.fs_dirs;
  List.iter
    (fun suffix ->
      let name = if suffix = 1 then "full" else "full-" ^ string_of_int suffix in
      Worktree.Script.fs_dirs := (parent ^ "/" ^ name) :: !Worktree.Script.fs_dirs)
    [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 ];
  resp_canon "create-exhausted"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"full\"}"));
  state_canon "create-exhausted" wiring

let create_git_fail_scenario () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  Worktree.Script.git_adds :=
    [ ("/proj", "/data/worktree/proj1/bad", "HEAD", 128, "", "fatal: already exists\n") ];
  resp_canon "create-git-fail"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"bad\"}"));
  Worktree.Script.git_adds :=
    [ ("/proj", "/data/worktree/proj1/bad2", "HEAD", 1, "some stdout", "  ") ];
  resp_canon "create-git-fail-stdout"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"bad2\"}"));
  Worktree.Script.git_adds :=
    [ ("/proj", "/data/worktree/proj1/bad3", "HEAD", 1, "", "") ];
  resp_canon "create-git-fail-empty"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"bad3\"}"));
  state_canon "create-git-fail" wiring

let create_plugin_scenarios () =
  reset ();
  let failing =
    plugin_def "plug"
      [
        ( "/proj",
          "/data/worktree/proj1/p1",
          None,
          Error (Worktree.Destination_exists "/data/worktree/proj1/p1") );
        ( "/proj",
          "/data/worktree/proj1/p2",
          None,
          Error (Worktree.Directory_unavailable "/proj") );
        ( "/proj",
          "/data/worktree/proj1/p3",
          None,
          Ok { Worktree.directory = "/nowhere/p3" } );
      ]
      [] []
  in
  let wiring = make_wiring ~plugins:[ failing ] () in
  Worktree_wire.seed_root wiring project1;
  resp_canon "create-plugin-wrapped"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"p1\"}"));
  resp_canon "create-plugin-passthrough"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"p2\"}"));
  resp_canon "create-plugin-canonical-fail"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"p3\"}"));
  resp_canon "create-plugin-ok"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"p4\"}"));
  state_canon "create-plugin" wiring

let create_start_scenarios () =
  reset ();
  let project_start : Worktree.project =
    { project1 with start_command = Some "make setup" }
  in
  let wiring =
    Worktree_wire.make ~data_dir:"/data"
      ~resolve_project:(fun id -> if id = "proj1" then Some project_start else None)
      ~on_updated ()
  in
  Worktree_wire.seed_root wiring project_start;
  Worktree.Script.starts := [ ("make setup", 0) ];
  resp_canon "create-start-ok"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"s1\"}"));
  Worktree.Script.starts := [ ("make setup", 3) ];
  resp_canon "create-start-fail"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"s2\"}"));
  Worktree.Script.starts := [ ("make setup", -1) ];
  resp_canon "create-start-fail-generic"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"s3\"}"));
  state_canon "create-start" wiring;
  let project_blank : Worktree.project =
    { project1 with start_command = Some "   " }
  in
  let wiring2 =
    Worktree_wire.make ~data_dir:"/data"
      ~resolve_project:(fun id -> if id = "proj1" then Some project_blank else None)
      ~on_updated ()
  in
  Worktree_wire.seed_root wiring2 project_blank;
  resp_canon "create-start-blank"
    (Worktree_wire.handle_create wiring2
       (request "{\"projectID\":\"proj1\",\"name\":\"s4\"}"));
  state_canon "create-start-blank" wiring2

let create_local_scenario () =
  reset ();
  let wiring = make_wiring ~local:false () in
  Worktree_wire.seed_root wiring project1;
  resp_canon "create-local-false"
    (Worktree_wire.handle_create wiring (request "{\"projectID\":\"proj1\"}"));
  resp_canon "remove-local-false"
    (Worktree_wire.handle_remove wiring
       (request "{\"projectID\":\"proj1\",\"directory\":\"/proj\"}"));
  resp_canon "refresh-local-false"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "local-false" wiring

(* ---------- handlers: remove ---------- *)

let remove_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  resp_canon "remove-badjson"
    (Worktree_wire.handle_remove wiring (request "nope"));
  resp_canon "remove-nodir"
    (Worktree_wire.handle_remove wiring (request "{\"projectID\":\"proj1\"}"));
  resp_canon "remove-unowned"
    (Worktree_wire.handle_remove wiring
       (request "{\"projectID\":\"proj1\",\"directory\":\"/proj\"}"));
  resp_canon "remove-unknown-dir"
    (Worktree_wire.handle_remove wiring
       (request "{\"projectID\":\"proj1\",\"directory\":\"/other\"}"));
  resp_canon "remove-missing-dir"
    (Worktree_wire.handle_remove wiring
       (request "{\"projectID\":\"proj1\",\"directory\":\"/missing\"}"));
  ignore
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"feat\"}"));
  Worktree.Script.git_removes :=
    [
      ( "/proj/.git",
        "/data/worktree/proj1/feat",
        false,
        1,
        "",
        "fatal: '/data/worktree/proj1/feat' contains modified or untracked files" );
    ];
  resp_canon "remove-dirty"
    (Worktree_wire.handle_remove wiring
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\"}"));
  resp_canon "remove-force"
    (Worktree_wire.handle_remove wiring
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\",\"force\":true}"));
  state_canon "remove-force" wiring

let remove_discard_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  ignore
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"feat\"}"));
  Worktree.Script.fs_files :=
    [ "/data/worktree/proj1/feat/file.txt" ];
  Worktree.Script.discovers :=
    List.filter (fun (d, _, _) -> d <> "/data/worktree/proj1/feat") !Worktree.Script.discovers;
  resp_canon "remove-discard-noforce"
    (Worktree_wire.handle_remove wiring
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\"}"));
  resp_canon "remove-discard-force"
    (Worktree_wire.handle_remove wiring
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\",\"force\":true}"));
  print_line
    ("FS feat-dir=" ^ bool01 (List.mem "/data/worktree/proj1/feat" !Worktree.Script.fs_dirs)
    ^ " feat-file=" ^ bool01 (List.mem "/data/worktree/proj1/feat/file.txt" !Worktree.Script.fs_files));
  state_canon "remove-discard" wiring

let remove_project_missing_scenario () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  ignore
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"feat\"}"));
  Worktree.Script.fs_dirs :=
    List.filter (fun d -> d <> "/proj") !Worktree.Script.fs_dirs;
  resp_canon "remove-project-missing"
    (Worktree_wire.handle_remove wiring
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\",\"force\":true}"));
  state_canon "remove-project-missing" wiring

let remove_strategy_unavailable_scenario () =
  reset ();
  let plug = plugin_def "plug" [] [] [] in
  let wiring_plug = make_wiring ~plugins:[ plug ] () in
  Worktree_wire.seed_root wiring_plug project1;
  ignore
    (Worktree_wire.handle_create wiring_plug
       (request "{\"projectID\":\"proj1\",\"name\":\"feat\"}"));
  let wiring_plain =
    Worktree_wire.make ~data_dir:"/data" ~resolve_project ~on_updated
      ~store:wiring_plug.service.store ()
  in
  resp_canon "remove-strategy-unavailable"
    (Worktree_wire.handle_remove wiring_plain
       (request
          "{\"projectID\":\"proj1\",\"directory\":\"/data/worktree/proj1/feat\"}"));
  state_canon "remove-strategy-unavailable" wiring_plain

(* ---------- handlers: refresh/dispatch ---------- *)

let refresh_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  resp_canon "refresh-badjson"
    (Worktree_wire.handle_refresh wiring (request "nope"));
  resp_canon "refresh-nopid" (Worktree_wire.handle_refresh wiring (request "{}"));
  resp_canon "refresh-nonstring"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":42}"));
  resp_canon "refresh-unknown"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"nope\"}"));
  Worktree.Script.fs_dirs :=
    "/data/worktree/proj1/feat" :: !Worktree.Script.fs_dirs;
  Worktree.Script.git_lists :=
    [
      ( "/proj",
        0,
        "worktree /proj\nHEAD abc\n\nworktree /data/worktree/proj1/feat\nHEAD def\n\nworktree /missing-wt\nHEAD ghi\n",
        "" );
    ];
  resp_canon "refresh-discover"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-discover" wiring;
  resp_canon "refresh-again"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-again" wiring;
  ignore
    (Worktree.store_create_row wiring.service.store ~project_id:"proj1"
       ~directory:"/gone" ());
  resp_canon "refresh-stale"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-stale" wiring

let refresh_claim_scenario () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  Worktree.Script.fs_dirs :=
    "/data/worktree/proj1/feat" :: !Worktree.Script.fs_dirs;
  ignore
    (Worktree.store_create_row wiring.service.store ~project_id:"proj1"
       ~directory:"/data/worktree/proj1/feat" ());
  Worktree.Script.git_lists :=
    [ ("/proj", 0, "worktree /proj\n\nworktree /data/worktree/proj1/feat\n", "") ];
  resp_canon "refresh-claim"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-claim" wiring;
  Worktree.Script.git_lists := [ ("/proj", 1, "", "fatal: boom") ];
  resp_canon "refresh-list-error"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-list-error" wiring

let refresh_project_missing_scenario () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  Worktree.Script.fs_dirs :=
    List.filter (fun d -> d <> "/proj") !Worktree.Script.fs_dirs;
  resp_canon "refresh-project-missing"
    (Worktree_wire.handle_refresh wiring (request "{\"projectID\":\"proj1\"}"));
  state_canon "refresh-project-missing" wiring

let dispatch_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  let dispatch label operation req =
    match Worktree_wire.handle wiring req (route operation) with
    | Some response -> resp_canon label response
    | None -> print_line ("R " ^ label ^ " None")
  in
  dispatch "dispatch-list" "worktree.list"
    (request ~query:[ ("projectID", "proj1") ] "");
  dispatch "dispatch-create" "worktree.create" (request "{}");
  dispatch "dispatch-remove" "worktree.remove" (request "{}");
  dispatch "dispatch-refresh" "worktree.refresh" (request "{}");
  dispatch "dispatch-bogus" "worktree.bogus" (request "{}");
  dispatch "dispatch-other" "session.list" (request "{}")

(* ---------- sqlite ---------- *)

let sqlite_scenarios () =
  reset ();
  let db = Sqlite_store.create () in
  let wiring =
    Worktree_wire.make_sqlite ~db ~data_dir:"/data" ~resolve_project
      ~on_updated ()
  in
  Worktree_wire.seed_root wiring project1;
  resp_canon "sqlite-create1"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"one\"}"));
  resp_canon "sqlite-create2"
    (Worktree_wire.handle_create wiring
       (request "{\"projectID\":\"proj1\",\"name\":\"two\"}"));
  resp_canon "sqlite-list"
    (Worktree_wire.handle_list wiring
       (request ~query:[ ("projectID", "proj1") ] ""));
  state_canon "sqlite" wiring;
  (match
     Sqlite_store.worktree_create db ~project_id:"proj1" ~directory:"relative"
       ()
   with
   | Ok b -> print_line ("Q sqlite-relative Ok " ^ bool01 b)
   | Error e ->
       print_line ("Q sqlite-relative Error " ^ Sqlite_store.error_to_string e));
  (match
     Sqlite_store.worktree_create db ~project_id:"proj1"
       ~directory:"/data/worktree/proj1/one" ~strategy:"other" ()
   with
   | Ok b -> print_line ("Q sqlite-steal Ok " ^ bool01 b)
   | Error e ->
       print_line ("Q sqlite-steal Error " ^ Sqlite_store.error_to_string e));
  (match
     Sqlite_store.worktree_create db ~project_id:"proj1"
       ~directory:"/data/worktree/proj1/one" ~replace:true ()
   with
   | Ok b -> print_line ("Q sqlite-replace-clear Ok " ^ bool01 b)
   | Error e ->
       print_line ("Q sqlite-replace-clear Error " ^ Sqlite_store.error_to_string e));
  state_canon "sqlite-final" wiring

(* ---------- location ---------- *)

let location_canon label result =
  match result with
  | Ok (loc : Worktree_wire.location) ->
      print_line ("LOC " ^ label ^ " ok root=" ^ loc.root ^ " dir=" ^ loc.directory)
  | Error error -> print_line ("LOC " ^ label ^ " err " ^ error_canon error)

let location_scenarios () =
  reset ();
  let wiring = make_wiring () in
  Worktree_wire.seed_root wiring project1;
  Worktree.Script.slugs := [ "brave-fox"; "brave-fox"; "brave-fox"; "brave-fox"; "brave-fox"; "brave-fox" ];
  Worktree.Script.fs_dirs :=
    "/data/worktree/proj1/brave-fox/sub" :: !Worktree.Script.fs_dirs;
  location_canon "loc-subfolder"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/proj/sub" ());
  location_canon "loc-root"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/proj" ());
  location_canon "loc-missing-sub"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/proj/nope" ());
  location_canon "loc-outside"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/other/x" ());
  location_canon "loc-dotdot"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/proj/..foo" ());
  location_canon "loc-named"
    (Worktree_wire.create_location wiring ~project:project1
       ~directory:"/proj" ~name:"named1" ());
  state_canon "location" wiring;
  let wiring_local = make_wiring ~local:false () in
  Worktree_wire.seed_root wiring_local project1;
  location_canon "loc-local-false"
    (Worktree_wire.create_location wiring_local ~project:project1
       ~directory:"/proj" ());
  print_line ("RUN " ^ esc (Worktree_wire.run_line "/data/worktree/proj1/brave-fox"))

(* ---------- dialog ---------- *)

let session ?(parent_id = None) ?(workspace_id = None) session_id project_id
    directory subpath : Worktree.session_binding =
  { session_id; parent_id; project_id; directory; workspace_id; subpath }

let dialog_roots : Worktree.directory_entry list =
  [
    { directory = "/proj"; strategy = None };
    { directory = "/data/worktree/proj1/feat"; strategy = Some "git" };
    { directory = "/data/worktree/proj1/brave"; strategy = Some "git" };
    { directory = "/other"; strategy = None };
    { directory = "/home/u/wt"; strategy = None };
  ]

let dialog_sessions =
  [
    session "s1" "proj1" "/proj/sub" (Some "sub");
    session "s2" "proj1" "/data/worktree/proj1/feat/pkg" (Some "pkg");
    session "s3" "proj1" "/proj" (Some ".");
    session "s4" "other-proj" "/proj/x" (Some "x");
    session "s5" "proj1" "/nowhere/x" (Some "x");
    session "s6" "proj1" "/proj/sub2" None;
  ]

let value_canon (value : Worktree.selection) =
  match value with
  | Worktree.Directory { directory; subdirectory } ->
      "dir:" ^ directory ^ ":" ^ bool01 subdirectory
  | Worktree.New name -> "new:" ^ name

let option_canon (option : Worktree.dialog_option) =
  option.title ^ "|" ^ option.category ^ "|" ^ value_canon option.value ^ "|"
  ^ opt_str option.title_view

let dialog_canon label (state : Worktree_wire.dialog_state) =
  print_line
    ("D " ^ label ^ " sel=" ^ string_of_int state.selected ^ " td="
    ^ opt_str state.to_delete ^ " rem=" ^ opt_str state.removing ^ " load="
    ^ bool01 state.loading ^ " err=" ^ bool01 state.error ^ " q=" ^ state.query
    ^ " opts=["
    ^ String.concat ";" (List.map option_canon state.options)
    ^ "] filt=["
    ^ String.concat ";"
        (List.map (fun (o : Worktree.dialog_option) -> o.title) (Worktree_wire.filtered state))
    ^ "]")

let action_canon label (state, action) =
  let action_text =
    match action with
    | Worktree_wire.Dialog_continue -> "continue"
    | Worktree_wire.Dialog_move directory -> "move:" ^ directory
    | Worktree_wire.Dialog_new -> "new"
    | Worktree_wire.Dialog_remove { directory; force } ->
        "remove:" ^ directory ^ ":" ^ bool01 force
    | Worktree_wire.Dialog_refresh -> "refresh"
    | Worktree_wire.Dialog_close -> "close"
  in
  print_line ("A " ^ label ^ " " ^ action_text);
  dialog_canon label state

let render_canon label ~in_session state =
  List.iter
    (fun line -> print_line ("L " ^ label ^ " " ^ esc line))
    (Worktree_wire.dialog_render ~in_session state)

let dialog_scenarios () =
  let state =
    Worktree_wire.dialog_open ~roots:dialog_roots
      ~current_directory:(Some "/proj/sub") ~sessions:dialog_sessions
      ~project_id:"proj1" ~home:"/home/u"
  in
  dialog_canon "open" state;
  render_canon "open" ~in_session:true state;
  render_canon "open-nosession" ~in_session:false state;
  dialog_canon "open-none"
    (Worktree_wire.dialog_open ~roots:dialog_roots ~current_directory:None
       ~sessions:dialog_sessions ~project_id:"proj1" ~home:"/home/u");
  dialog_canon "open-empty"
    (Worktree_wire.dialog_open ~roots:[] ~current_directory:None ~sessions:[]
       ~project_id:"proj1" ~home:"/home/u");
  render_canon "loading" ~in_session:true Worktree_wire.dialog_loading;
  render_canon "failed" ~in_session:false
    (Worktree_wire.dialog_failed Worktree_wire.dialog_loading);
  render_canon "empty" ~in_session:true
    (Worktree_wire.dialog_open ~roots:[] ~current_directory:None ~sessions:[]
       ~project_id:"proj1" ~home:"/home/u")

let dialog_filter_scenarios () =
  let state =
    Worktree_wire.dialog_open ~roots:dialog_roots
      ~current_directory:(Some "/proj/sub") ~sessions:dialog_sessions
      ~project_id:"proj1" ~home:"/home/u"
  in
  let with_query q = { state with query = q } in
  dialog_canon "filter-feat" (with_query "feat");
  dialog_canon "filter-FEAT" (with_query "FEAT");
  dialog_canon "filter-wt" (with_query "wt");
  dialog_canon "filter-other" (with_query "other");
  dialog_canon "filter-zzz" (with_query "zzz");
  dialog_canon "filter-spaces" (with_query "worktree feat");
  dialog_canon "filter-pkg" (with_query "pkg");
  dialog_canon "filter-home" (with_query "wt");
  render_canon "filter-feat" ~in_session:true (with_query "feat");
  render_canon "filter-nomatch" ~in_session:true (with_query "zzz")

let dialog_key_scenarios () =
  let state =
    Worktree_wire.dialog_open ~roots:dialog_roots
      ~current_directory:(Some "/proj/sub") ~sessions:dialog_sessions
      ~project_id:"proj1" ~home:"/home/u"
  in
  let key label state k =
    action_canon label (Worktree_wire.dialog_key ~roots:dialog_roots state k)
  in
  key "key-move" state "ctrl+m";
  key "key-new" state "ctrl+a";
  key "key-refresh" state "ctrl+r";
  key "key-escape" state "escape";
  key "key-unknown" state "x";
  key "key-up-clamp" state "up";
  let down1, _ = Worktree_wire.dialog_key ~roots:dialog_roots state "down" in
  dialog_canon "key-down1" down1;
  key "key-move-sub" down1 "ctrl+m";
  key "key-delete-sub" down1 "ctrl+d";
  let down2, _ = Worktree_wire.dialog_key ~roots:dialog_roots down1 "down" in
  key "key-delete-unowned" down2 "ctrl+d";
  let down3, _ = Worktree_wire.dialog_key ~roots:dialog_roots down2 "down" in
  key "key-delete-unowned2" down3 "ctrl+d";
  let down4, _ = Worktree_wire.dialog_key ~roots:dialog_roots down3 "down" in
  key "key-delete-arm" down4 "ctrl+d";
  let armed, _ = Worktree_wire.dialog_key ~roots:dialog_roots down4 "ctrl+d" in
  key "key-delete-confirm" armed "ctrl+d";
  let removing_state, _ = Worktree_wire.dialog_key ~roots:dialog_roots armed "ctrl+d" in
  key "key-delete-while-removing" removing_state "ctrl+d";
  let down_many =
    List.fold_left
      (fun st _ -> fst (Worktree_wire.dialog_key ~roots:dialog_roots st "down"))
      state [ 1; 2; 3; 4; 5; 6; 7; 8; 9; 10 ]
  in
  dialog_canon "key-down-clamp" down_many;
  let empty_state =
    Worktree_wire.dialog_open ~roots:[] ~current_directory:None ~sessions:[]
      ~project_id:"proj1" ~home:"/home/u"
  in
  key "key-empty-move" empty_state "ctrl+m";
  key "key-empty-delete" empty_state "ctrl+d";
  key "key-empty-down" empty_state "down";
  let new_state : Worktree_wire.dialog_state =
    {
      options =
        [
          {
            Worktree.title = "New worktree";
            title_view = None;
            deleting = false;
            removing = false;
            value = Worktree.New "x";
            category = "Other";
          };
        ];
      selected = 0;
      to_delete = None;
      removing = None;
      loading = false;
      error = false;
      query = "";
    }
  in
  key "key-new-move" new_state "ctrl+m";
  key "key-new-delete" new_state "ctrl+d"

let name_scenarios () =
  reset ();
  Worktree.Script.slugs := [ "gen-one"; "gen-two"; "gen-three" ];
  let submit label input =
    print_line
      ("N " ^ label ^ " submit="
      ^ Worktree_wire.name_submit { Worktree_wire.input })
  in
  submit "plain" "My Cool Name!";
  submit "empty" "";
  submit "dashes" "---";
  submit "underscore" "a__b";
  submit "spaces" "  Spaces  ";
  submit "accent" "caf\xc3\xa9";
  submit "digits" "123 abc";
  let generated = Worktree_wire.name_generate { Worktree_wire.input = "x" } in
  print_line ("N generate input=" ^ generated.input);
  List.iter
    (fun line -> print_line ("L name-new " ^ esc line))
    (Worktree_wire.name_render ~new_designs:true { Worktree_wire.input = "" });
  List.iter
    (fun line -> print_line ("L name-old " ^ esc line))
    (Worktree_wire.name_render ~new_designs:false
       { Worktree_wire.input = "feat-x" })

let () =
  settings_scenarios ();
  list_scenarios ();
  create_scenarios ();
  create_exhaust_scenario ();
  create_git_fail_scenario ();
  create_plugin_scenarios ();
  create_start_scenarios ();
  create_local_scenario ();
  remove_scenarios ();
  remove_discard_scenarios ();
  remove_project_missing_scenario ();
  remove_strategy_unavailable_scenario ();
  refresh_scenarios ();
  refresh_claim_scenario ();
  refresh_project_missing_scenario ();
  dispatch_scenarios ();
  sqlite_scenarios ();
  location_scenarios ();
  dialog_scenarios ();
  dialog_filter_scenarios ();
  dialog_key_scenarios ();
  name_scenarios ()
