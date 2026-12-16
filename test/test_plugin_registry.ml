open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let mkdir path =
  let rec go path =
    if path <> "" && path <> "." && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o755
    end
  in
  go path

let write path content =
  mkdir (Filename.dirname path);
  Out_channel.with_open_bin path (fun channel ->
      Out_channel.output_string channel content)

let () =
  let root =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "plugin-registry-%d" (Unix.getpid ()))
  in
  mkdir root;
  (* exports map: conditions, sugar, pattern, null block, gui *)
  let pkg = Filename.concat root "pkg" in
  write (Filename.concat pkg "dist/server.js") "export default {}";
  write (Filename.concat pkg "dist/tui.mjs") "export default {}";
  write (Filename.concat pkg "dist/rpc.js") "export default {}";
  write (Filename.concat pkg "gui/plugin.toml") "name = \"x\"";
  write (Filename.concat pkg "package.json")
    {|{"name":"@acme/pkg","exports":{
      "./server":{"types":"./dist/server.d.ts","bun":"./dist/server.js","default":"./dist/other.js"},
      "./tui":"./dist/tui.mjs",
      "./rpc":null,
      "./gui-experimental":"./gui/plugin.toml",
      ".":"./dist/server.js"}}|};
  let entrypoints = Plugin.resolve_entrypoints pkg in
  assert_eq "exports server condition"
    (Filename.concat pkg "dist/server.js")
    (Option.value entrypoints.Plugin.server ~default:"");
  assert (entrypoints.Plugin.tui <> None);
  assert (entrypoints.Plugin.rpc = None);
  assert (entrypoints.Plugin.gui <> None);
  assert (entrypoints.Plugin.gui_error = None);
  (* declared gui export pointing at unsupported target *)
  let bad = Filename.concat root "bad" in
  write (Filename.concat bad "dist/gui.txt") "nope";
  write (Filename.concat bad "package.json")
    {|{"name":"bad","exports":{".":"./dist/gui.txt","./gui-experimental":"./dist/gui.txt"}}|};
  let entrypoints = Plugin.resolve_entrypoints bad in
  assert (entrypoints.Plugin.gui = None);
  assert (
    match entrypoints.Plugin.gui_error with
    | Some message ->
        String.starts_with ~prefix:"Unsupported ./gui-experimental target:"
          message
    | None -> false);
  (* declared gui export with missing file is an error, undeclared is not *)
  let missing = Filename.concat root "missing" in
  write (Filename.concat missing "index.js") "export default {}";
  write (Filename.concat missing "package.json")
    {|{"name":"missing","exports":{".":"./index.js","./gui-experimental":"./gui.js"}}|};
  let entrypoints = Plugin.resolve_entrypoints missing in
  assert (entrypoints.Plugin.gui_error <> None);
  let plain = Filename.concat root "plain" in
  write (Filename.concat plain "index.js") "export default {}";
  write (Filename.concat plain "package.json")
    {|{"name":"plain","exports":{".":"./index.js"}}|};
  let entrypoints = Plugin.resolve_entrypoints plain in
  assert (entrypoints.Plugin.server <> None);
  assert (entrypoints.Plugin.gui_error = None);
  (* pattern exports + array fallback *)
  let pat = Filename.concat root "pat" in
  write (Filename.concat pat "src/server.ts") "export default {}";
  write (Filename.concat pat "package.json")
    {|{"name":"pat","exports":{"./*":["./missing/*.js","./src/*.ts"]}}|};
  let entrypoints = Plugin.resolve_entrypoints pat in
  assert_eq "pattern server"
    (Filename.concat pat "src/server.ts")
    (Option.value entrypoints.Plugin.server ~default:"");
  (* no exports: conventional names still work *)
  let conv = Filename.concat root "conv" in
  write (Filename.concat conv "server.ts") "export default {}";
  write (Filename.concat conv "package.json") {|{"name":"conv"}|};
  assert ((Plugin.resolve_entrypoints conv).Plugin.server <> None);
  (* State: batch coalesces, group failure disables, shutdown closes *)
  let module S = Plugin_transform.State in
  let notified = ref 0 in
  let state =
    S.create ~name:"demo" ~initial:(fun () -> ref [])
      ~editor:(fun cell -> cell)
      ~notify:(fun _ -> incr notified)
      ()
  in
  let dispose_a =
    S.transform state (fun cell -> cell := !cell @ [ "a" ])
  in
  assert (!(S.get state) = [ "a" ]);
  assert (!notified = 1);
  S.batch (fun () ->
      ignore (S.transform state (fun cell -> cell := !cell @ [ "b" ]) : unit -> unit);
      ignore (S.transform state (fun cell -> cell := !cell @ [ "c" ]) : unit -> unit);
      assert (!(S.get state) = [ "a"; "b"; "c" ]);
      assert (!notified = 1));
  assert (!notified = 2);
  dispose_a ();
  assert (!(S.get state) = [ "b"; "c" ]);
  (* grouped failure: whole group detaches, report fires *)
  let reported = ref [] in
  let group =
    S.group (fun failure refresh ->
        reported := failure.S.state :: !reported;
        refresh ())
  in
  S.with_group group (fun () ->
      ignore (S.transform state (fun cell -> cell := !cell @ [ "g" ]) : unit -> unit);
      ignore (S.transform state (fun _ -> failwith "boom") : unit -> unit));
  assert (!(S.get state) = [ "b"; "c" ]);
  assert (!reported = [ "demo" ]);
  assert (S.group_failed group);
  (* registering into a failed group is a no-op *)
  S.with_group group (fun () ->
      ignore (S.transform state (fun cell -> cell := !cell @ [ "x" ]) : unit -> unit));
  assert (!(S.get state) = [ "b"; "c" ]);
  (* ungrouped failure propagates *)
  assert (
    match S.transform state (fun _ -> failwith "raw") with
    | _ -> false
    | exception Failure message -> message = "raw");
  (* changes projection: first runs, identical suppressed *)
  let changes_notified = ref 0 in
  let notify =
    S.changes
      (fun value -> Json.String value)
      (fun _ -> incr changes_notified)
  in
  notify "one";
  notify "one";
  notify "two";
  assert (!changes_notified = 2);
  (* shutdown batch closes permanently *)
  let state2 =
    S.create ~name:"demo2" ~initial:(fun () -> ref 0)
      ~editor:(fun cell -> cell)
      ~notify:(fun _ -> incr notified)
      ()
  in
  let before = !notified in
  S.shutdown (fun () ->
      ignore (S.transform state2 (fun cell -> cell := 1) : unit -> unit));
  assert (!notified = before);
  ignore (S.transform state2 (fun cell -> cell := 2) : unit -> unit);
  assert (!notified = before);
  (* registry: seed, snapshot merge, events, dispose rebuild *)
  let seed =
    match
      Json.parse
        {|{"agent":{"agents":[{"id":"build","mode":"primary"}],"default":"build"},
           "command":[{"name":"init"}],
           "provider":[{"provider":{"id":"acme"},"models":[{"id":"m1","providerID":"acme"}]}],
           "model":{"models":{"acme":[{"id":"m1","providerID":"acme"}]}}}|}
    with
    | Ok value -> value
    | Error _ -> failwith "seed parse"
  in
  let registry = Plugin_transform.create_registry ~seed () in
  let snapshot =
    match
      Json.parse
        {|{"agent":{"agents":[{"id":"review","mode":"primary"}],"default":"review"},
           "command":[{"name":"deploy","description":"ship"}],
           "provider":[{"provider":{"id":"globex"},"models":[]}],
           "model":{"models":{"acme":[{"id":"m2","providerID":"acme"}]},
                    "defaultModel":{"providerID":"acme","modelID":"m2"}}}|}
    with
    | Ok value -> value
    | Error _ -> failwith "seed parse"
  in
  let dispose =
    Plugin_transform.apply_snapshot registry
      ~report:(fun state cause -> failwith (state ^ ": " ^ cause))
      snapshot
  in
  let agents = Plugin_transform.registry_agents registry in
  assert (List.mem_assoc "build" agents.Plugin_transform.agents);
  assert (List.mem_assoc "review" agents.Plugin_transform.agents);
  assert (agents.Plugin_transform.default = Some "review");
  assert (
    List.mem_assoc "deploy" (Plugin_transform.registry_commands registry));
  assert (
    List.mem_assoc "globex" (Plugin_transform.registry_providers registry));
  let models = Plugin_transform.registry_models registry in
  assert (models.Plugin_transform.default_model = Some ("acme", "m2"));
  let events = Plugin_transform.registry_events registry in
  assert (List.mem "agent.updated" events);
  assert (List.mem "command.updated" events);
  (* seed json round-trips the merged registry for the next plugin *)
  let seed_json = Plugin_transform.registry_seed_json registry in
  assert (Json.find "agent" seed_json <> None);
  dispose ();
  let agents = Plugin_transform.registry_agents registry in
  assert (not (List.mem_assoc "review" agents.Plugin_transform.agents));
  assert (agents.Plugin_transform.default = Some "build");
  print_endline "test_plugin_registry ok"
