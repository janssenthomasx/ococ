open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

(* Compile an OCaml plugin fixture with the SDK (test_sqplugin
   pattern); the repo root is found by walking up so this works
   under both dune exec (cwd = repo root) and dune runtest
   (cwd = _build/default/test). *)
let repo_root () =
  let rec go dir depth =
    if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
    else if depth = 0 then failwith "repo root not found"
    else go (Filename.dirname dir) (depth - 1)
  in
  go (Sys.getcwd ()) 8

let compile_plugin ~dir ~name source =
  let repo = repo_root () in
  write_file (Filename.concat dir (name ^ ".ml")) source;
  let output = Filename.concat dir name in
  let command =
    Printf.sprintf
      "cp %s %s %s && cd %s && ocamlopt -thread -o %s unix.cmxa \
       threads.cmxa json.ml plugin_sdk.ml %s"
      (Filename.quote (Filename.concat repo "lib/json.ml"))
      (Filename.quote (Filename.concat repo "lib/plugin_sdk.ml"))
      (Filename.quote dir) (Filename.quote dir) (Filename.quote output)
      (Filename.quote (name ^ ".ml"))
  in
  if Sys.command command <> 0 then failwith ("compile plugin " ^ name);
  output

let () =
  let dir = Filename.temp_file "plugin-effect" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  (* OCaml plugin: hooks/tools/RPC registration, reverse storage
     and an rpc event emitted during load (on_load). *)
  let effect_dir = Filename.concat dir "effect" in
  Unix.mkdir effect_dir 0o755;
  let effect_plugin =
    compile_plugin ~dir:effect_dir ~name:"effect_plugin"
      {|open Plugin_sdk

let set_field name value = function
  | Json.Object fields ->
      Json.Object ((name, value) :: List.remove_assoc name fields)
  | other -> other

let () =
  serve_server
    { (default_server ~id:"test.effect") with
      hooks =
        [ { domain = "session"; name = "prompt"; provider_id = None;
            run =
              (fun event ->
                match Json.find "text" event with
                | Some (Json.String text) ->
                    Ok (set_field "text" (Json.String (text ^ " [effect]")) event)
                | _ -> Ok event) };
          { domain = "tool"; name = "execute.before"; provider_id = None;
            run =
              (fun event ->
                let input =
                  match Json.find "input" event with
                  | Some value -> value
                  | None -> Json.Object []
                in
                if Json.find "block" input = Some (Json.Bool true) then
                  Error "blocked by effect plugin"
                else
                  Ok
                    (set_field "input"
                       (set_field "seen" (Json.Bool true) input)
                       event)) } ];
      tools =
        [ { name = "fxecho"; description = "Effect echo";
            input = Some (Json.Object [ ("type", Json.String "object") ]);
            run =
              (fun ~input ~context:_ ->
                Ok
                  (Json.Object
                     [ ( "content",
                         Json.String
                           ("fx:"
                           ^ match Json.find "text" input with
                             | Some (Json.String text) -> text
                             | _ -> "") ) ])) } ];
      rpcs = [ { id = "test.echo"; methods = [ "ping"; "boom" ] } ];
      on_load =
        (fun _ ->
          match
            call_host "storage.set"
              (Json.Object
                 [ ("key", Json.String "greeting");
                   ("value", Json.String "hello") ])
          with
          | Error message -> Error message
          | Ok _ -> (
              match
                call_host "storage.get"
                  (Json.Object [ ("key", Json.String "greeting") ])
              with
              | Ok (Json.String "hello") ->
                  emit_rpc_event ~rpc_id:"test.echo" ~name:"ticked"
                    (Json.Object [ ("n", Json.Number "1") ]);
                  Ok ()
              | Ok _ -> Error "storage round-trip failed"
              | Error message -> Error message));
      on_rpc =
        (fun ~rpc_id:_ ~method_name input ->
          match method_name with
          | "ping" ->
              if Json.find "bad" input = Some (Json.Bool true) then
                Error
                  (rpc_error
                     ~data:(Json.Object [ ("why", Json.Number "1") ])
                     "echo.bad" "bad input")
              else
                Ok
                  (Json.Object
                     [ ( "pong",
                         match Json.find "text" input with
                         | Some value -> value
                         | None -> Json.Null ) ])
          | "boom" -> Error (rpc_error "rpc.internal" "RPC call failed")
          | _ -> Error (rpc_error "rpc.internal" "RPC call failed")) }
|};
  in
  (* Second OCaml plugin calling the first plugin's RPC through
     the host (rpc.call reverse) during its own load. *)
  let promise_dir = Filename.concat dir "promise" in
  Unix.mkdir promise_dir 0o755;
  let promise_plugin =
    compile_plugin ~dir:promise_dir ~name:"promise_plugin"
      {|open Plugin_sdk

let () =
  serve_server
    { (default_server ~id:"test.promise") with
      on_load =
        (fun _ ->
          match
            call_host "rpc.call"
              (Json.Object
                 [ ("rpcID", Json.String "test.echo");
                   ("method", Json.String "ping");
                   ("input", Json.Object [ ("text", Json.String "hi") ]) ])
          with
          | Ok reply when Json.find "pong" reply = Some (Json.String "hi") ->
              Ok ()
          | Ok _ -> Error "rpc client failed"
          | Error message -> Error message) }
|};
  in
  let storage = Hashtbl.create 4 in
  let effect_host = ref None in
  let on_reverse method_name params =
    match method_name with
    | "storage.set" ->
        (match (Json.find "key" params, Json.find "value" params) with
         | Some (Json.String key), Some value ->
             Hashtbl.replace storage key value;
             Ok Json.Null
         | _ -> Error "bad storage.set")
    | "storage.get" -> (
        match Json.find "key" params with
        | Some (Json.String key) ->
            Ok (Option.value (Hashtbl.find_opt storage key) ~default:Json.Null)
        | _ -> Error "bad storage.get")
    | "rpc.call" -> (
        match !effect_host with
        | None -> Error "rpc host not ready"
        | Some host -> (
            let rpc_id =
              match Json.find "rpcID" params with
              | Some (Json.String value) -> value
              | _ -> ""
            in
            let method_name =
              match Json.find "method" params with
              | Some (Json.String value) -> value
              | _ -> ""
            in
            let input =
              match Json.find "input" params with
              | Some value -> value
              | None -> Json.Null
            in
            match Plugin_js.rpc_call host ~rpc_id ~method_name ~input with
            | Ok result -> Ok result
            | Error failure -> Error failure.message))
    | _ -> Error ("unknown reverse method: " ^ method_name)
  in
  let host =
    match Plugin_js.spawn_ocaml ~on_reverse ~program:effect_plugin () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  effect_host := Some host;
  let loaded =
    match Plugin_js.load host ~path:effect_plugin with
    | Ok loaded -> loaded
    | Error message -> failwith ("effect load: " ^ message)
  in
  check "effect rpcs" (loaded.rpcs = [ "test.echo" ]);
  check "effect tools"
    (List.map (fun (t : Plugin_js.tool_info) -> t.name) loaded.tools
     = [ "fxecho" ]);
  (* rpc event emitted during load was queued *)
  let events = Plugin_js.drain_events host in
  check "rpc event queued"
    (List.exists
       (fun event ->
         Json.find "type" event = Some (Json.String "rpc.test.echo.ticked"))
       events);
  (* hook + tool through plugin callbacks *)
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.effect" ~domain:"session"
       ~name:"prompt" (Json.Object [ ("text", Json.String "hello") ])
   with
   | Ok event ->
       check "effect prompt hook"
         (Json.find "text" event = Some (Json.String "hello [effect]"))
   | Error message -> failwith ("effect hook: " ^ message));
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.effect" ~domain:"tool"
       ~name:"execute.before"
       (Json.Object
          [ ("tool", Json.String "fxecho");
            ("input", Json.Object [ ("block", Json.Bool true) ]) ])
   with
   | Error message -> check "effect blocked" (message = "blocked by effect plugin")
   | Ok _ -> failwith "effect execute.before should fail");
  (match
     Plugin_js.call_tool host ~plugin_id:"test.effect" ~name:"fxecho"
       ~input:(Json.Object [ ("text", Json.String "yo") ])
   with
   | Ok result ->
       check "effect tool" (Json.find "content" result = Some (Json.String "fx:yo"))
   | Error message -> failwith ("effect tool: " ^ message));
  (* RPC call from OCaml: success, declared error, defect, unknown *)
  (match
     Plugin_js.rpc_call host ~rpc_id:"test.echo" ~method_name:"ping"
       ~input:(Json.Object [ ("text", Json.String "a") ])
   with
   | Ok result ->
       check "rpc ping" (Json.find "pong" result = Some (Json.String "a"))
   | Error failure -> failwith ("rpc ping: " ^ failure.message));
  (match
     Plugin_js.rpc_call host ~rpc_id:"test.echo" ~method_name:"ping"
       ~input:(Json.Object [ ("bad", Json.Bool true) ])
   with
   | Error failure ->
       check "rpc declared error"
         (failure.type_ = "echo.bad" && failure.message = "bad input")
   | Ok _ -> failwith "rpc declared error expected");
  (match
     Plugin_js.rpc_call host ~rpc_id:"test.echo" ~method_name:"boom"
       ~input:(Json.Object [])
   with
   | Error failure ->
       check "rpc internal"
         (failure.type_ = "rpc.internal"
          && failure.message = "RPC call failed")
   | Ok _ -> failwith "rpc boom should fail");
  (match
     Plugin_js.rpc_call host ~rpc_id:"test.echo" ~method_name:"nope"
       ~input:(Json.Object [])
   with
   | Error failure ->
       check "rpc method_not_found"
         (failure.type_ = "rpc.method_not_found"
          && failure.message = "Unknown RPC method: test.echo.nope")
   | Ok _ -> failwith "rpc nope should fail");
  (match
     Plugin_js.rpc_call host ~rpc_id:"missing" ~method_name:"ping"
       ~input:(Json.Object [])
   with
   | Error failure ->
       check "rpc unavailable"
         (failure.type_ = "rpc.unavailable"
          && failure.message = "RPC is unavailable: missing")
   | Ok _ -> failwith "rpc missing should fail");
  (* second plugin uses RPC client against the first plugin *)
  (match Plugin_js.spawn_ocaml ~on_reverse ~program:promise_plugin () with
   | Error message -> failwith ("promise spawn: " ^ message)
   | Ok promise_host -> (
       (match Plugin_js.load promise_host ~path:promise_plugin with
        | Ok loaded -> check "promise id" (loaded.id = "test.promise")
        | Error message -> failwith ("promise load: " ^ message));
       Plugin_js.shutdown promise_host));
  (* dispose: RPC registration goes away *)
  (match Plugin_js.dispose host ~plugin_id:"test.effect" with
   | Ok () -> ()
   | Error message -> failwith ("dispose: " ^ message));
  (match
     Plugin_js.rpc_call host ~rpc_id:"test.echo" ~method_name:"ping"
       ~input:(Json.Object [ ("text", Json.String "a") ])
   with
   | Error failure -> check "rpc disposed" (failure.type_ = "rpc.unavailable")
   | Ok _ -> failwith "rpc should be disposed with plugin scope");
  Plugin_js.shutdown host;

  (* ---- generation activation semantics ---- *)
  let log = ref [] in
  let def id revision outcome =
    {
      Plugin_wiring.def_id = id;
      def_revision = revision;
      def_load =
        (fun () ->
          log := ("load " ^ id ^ "@" ^ revision) :: !log;
          outcome);
      def_close = (fun _ -> log := ("close " ^ id ^ "@" ^ revision) :: !log);
    }
  in
  let registry = Plugin_wiring.create_registry () in
  let must_ok = function Ok () -> () | Error e -> failwith e in
  must_ok
    (Plugin_wiring.activate registry
       [ def "a" "1" (Ok "a1"); def "b" "1" (Ok "b1") ]);
  log := [];
  (* unchanged prefix stays; suffix closes in reverse, reloads *)
  must_ok
    (Plugin_wiring.activate registry
       [ def "a" "1" (Ok "a1x"); def "b" "2" (Ok "b2"); def "c" "1" (Ok "c1") ]);
  check "prefix kept, suffix swapped"
    (List.rev !log = [ "close b@1"; "load b@2"; "load c@1" ]);
  (* identical activation is a no-op *)
  log := [];
  must_ok
    (Plugin_wiring.activate registry
       [ def "a" "1" (Ok "a1y"); def "b" "2" (Ok "b2y"); def "c" "1" (Ok "c1y") ]);
  check "no-op activation" (!log = []);
  (* failed new revision restores previous activation *)
  log := [];
  must_ok
    (Plugin_wiring.activate registry
       [ def "a" "1" (Ok "a1z"); def "b" "3" (Error "b3 broken");
         def "c" "1" (Ok "c1z") ]);
  let slots = Plugin_wiring.registry_slots registry in
  let b_slot = List.nth slots 1 in
  if not (b_slot.slot_value = Some "b2y" && b_slot.slot_error = Some "b3 broken")
  then
    failwith
      (Printf.sprintf "fallback: value=%s error=%s log=%s"
         (Option.value b_slot.slot_value ~default:"<none>")
         (Option.value b_slot.slot_error ~default:"<none>")
         (String.concat "," (List.rev !log)));
  (* duplicate id is a hard error *)
  (match
     Plugin_wiring.activate registry
       [ def "a" "1" (Ok "x"); def "a" "1" (Ok "y") ]
   with
   | Error message -> check "duplicate" (message = "Duplicate plugin ID: a")
   | Ok () -> failwith "duplicate should error");
  (* failed revision is not retried on reorder *)
  let registry2 = Plugin_wiring.create_registry () in
  must_ok (Plugin_wiring.activate registry2 [ def "x" "1" (Error "nope") ]);
  log := [];
  must_ok
    (Plugin_wiring.activate registry2
       [ def "y" "1" (Ok "y1"); def "x" "1" (Ok "x1") ]);
  check "failed revision not retried" (not (List.mem "load x@1" !log));

  (* ---- supervisor resolve semantics ---- *)
  let gen id =
    { Plugin_wiring.id; revision = "1"; source = None; features = None }
  in
  let resolved =
    Plugin_wiring.resolve ~pre:[ gen "opencode.builtin"; gen "keep" ]
      ~post:[] ~guarded:[ "opencode.builtin" ]
      ~running:[ ("pkg", gen "pkg-old") ]
      ~load:(fun target ->
        if target = "pkg" then Plugin_wiring.Load_failed "new broken"
        else if target = "gone" then Plugin_wiring.Blocked
        else Plugin_wiring.Loaded (gen target))
      [
        Plugin.Remove "*";
        Plugin.Add { target = "pkg"; options = [] };
        Plugin.Add { target = "gone"; options = [] };
        Plugin.Add { target = "keep"; options = [] };
      ]
  in
  check "guarded survives remove *"
    (List.exists (fun g -> g.Plugin_wiring.id = "opencode.builtin") resolved.plugins);
  check "failed reload keeps running"
    (List.exists (fun g -> g.Plugin_wiring.id = "pkg-old") resolved.plugins
     && List.length resolved.failures = 1);
  print_endline "test_plugin_effect ok"
