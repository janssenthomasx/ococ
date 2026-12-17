open Ocaml_opencode_lib

(* OCaml plugin process RPC surface (Plugin_js client): load,
   hooks, tools, dispose, ping against a compiled OCaml plugin;
   JS/TS entries are rejected with a migration error and no
   JS host is ever spawned. *)

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let contains haystack needle =
  let n = String.length needle and h = String.length haystack in
  let rec go i =
    i + n <= h && (String.sub haystack i n = needle || go (i + 1))
  in
  go 0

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
  let dir = Filename.temp_file "plugin-js" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let good =
    compile_plugin ~dir ~name:"good_plugin"
      {|open Plugin_sdk

let set_field name value = function
  | Json.Object fields ->
      Json.Object ((name, value) :: List.remove_assoc name fields)
  | other -> other

let () =
  serve_server
    { (default_server ~id:"test.good") with
      hooks =
        [ { domain = "session"; name = "prompt"; provider_id = None;
            run =
              (fun event ->
                match Json.find "text" event with
                | Some (Json.String text) ->
                    Ok (set_field "text" (Json.String (text ^ " [plugin]")) event)
                | _ -> Ok event) };
          { domain = "session"; name = "context"; provider_id = None;
            run = (fun _ -> Error "boom") };
          { domain = "tool"; name = "execute.before"; provider_id = None;
            run =
              (fun event ->
                let input =
                  match Json.find "input" event with
                  | Some value -> value
                  | None -> Json.Object []
                in
                if Json.find "block" input = Some (Json.Bool true) then
                  Error "blocked by plugin"
                else
                  Ok
                    (set_field "input"
                       (set_field "seen" (Json.Bool true) input)
                       event)) } ];
      tools =
        [ { name = "echo"; description = "Echo input";
            input = Some (Json.Object [ ("type", Json.String "object") ]);
            run =
              (fun ~input ~context:_ ->
                Ok
                  (Json.Object
                     [ ("output", input);
                       ( "content",
                         Json.String
                           ("echo:"
                           ^ match Json.find "text" input with
                             | Some (Json.String text) -> text
                             | _ -> "") ) ])) };
          { name = "fail"; description = "Always fails"; input = None;
            run = (fun ~input:_ ~context:_ -> Error "tool exploded") } ] }
|};
  in
  let host =
    match Plugin_js.spawn_ocaml ~program:good () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  check "ocaml runtime" (host.Plugin_js.runtime = Plugin_js.Ocaml);
  (match Plugin_js.ping host with
   | Ok () -> ()
   | Error message -> failwith ("ping: " ^ message));
  let loaded =
    match Plugin_js.load host ~path:good with
    | Ok loaded -> loaded
    | Error message -> failwith ("load: " ^ message)
  in
  check "id" (loaded.id = "test.good");
  check "hooks"
    (List.exists
       (fun (h : Plugin_js.hook_registration) ->
         h.domain = "session" && h.name = "prompt")
       loaded.hooks);
  check "tools"
    (List.map (fun (t : Plugin_js.tool_info) -> t.name) loaded.tools
     = [ "echo"; "fail" ]);
  (* mutable event round-trip *)
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.good" ~domain:"session"
       ~name:"prompt"
       (Json.Object [ ("text", Json.String "hello") ])
   with
   | Ok event ->
       check "prompt mutated"
         (Json.find "text" event = Some (Json.String "hello [plugin]"))
   | Error message -> failwith ("prompt hook: " ^ message));
  (* a non-failing hook error surfaces at the RPC layer; the
     wiring swallows it (covered in test_plugin_wiring) and the
     plugin process stays alive *)
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.good" ~domain:"session"
       ~name:"context" (Json.Object [])
   with
   | Error message -> check "context hook error" (message = "boom")
   | Ok _ -> failwith "context hook should error at RPC layer");
  (* execute.before may fail and rejects the call *)
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.good" ~domain:"tool"
       ~name:"execute.before"
       (Json.Object
          [
            ("tool", Json.String "echo");
            ("input", Json.Object [ ("block", Json.Bool true) ]);
          ])
   with
   | Error message -> check "blocked" (message = "blocked by plugin")
   | Ok _ -> failwith "execute.before should fail");
  (match
     Plugin_js.trigger_hook host ~plugin_id:"test.good" ~domain:"tool"
       ~name:"execute.before"
       (Json.Object
          [ ("tool", Json.String "echo"); ("input", Json.Object []) ])
   with
   | Ok event ->
       check "input seen"
         (match Json.find "input" event with
          | Some input -> Json.find "seen" input = Some (Json.Bool true)
          | None -> false)
   | Error message -> failwith ("execute.before: " ^ message));
  (* tool registration round-trip *)
  (match
     Plugin_js.call_tool host ~plugin_id:"test.good" ~name:"echo"
       ~input:(Json.Object [ ("text", Json.String "hi") ])
   with
   | Ok result ->
       check "tool content"
         (Json.find "content" result = Some (Json.String "echo:hi"))
   | Error message -> failwith ("tool: " ^ message));
  (* tool failure isolated *)
  (match
     Plugin_js.call_tool host ~plugin_id:"test.good" ~name:"fail"
       ~input:(Json.Object [])
   with
   | Error message -> check "tool error" (message = "tool exploded")
   | Ok _ -> failwith "fail tool should error");
  (match Plugin_js.load host ~path:(Filename.concat dir "missing") with
   | Error message ->
       check "entrypoint not found"
         (String.length message > 0 && String.sub message 0 9 = "Plugin en")
   | Ok _ -> failwith "missing plugin should not load");
  (match Plugin_js.ping host with
   | Ok () -> ()
   | Error message -> failwith ("ping after failures: " ^ message));
  (match Plugin_js.dispose host ~plugin_id:"test.good" with
   | Ok () -> ()
   | Error message -> failwith ("dispose: " ^ message));
  Plugin_js.shutdown host;
  (* invalid definition isolated: a process whose load reply has
     no id fails with the original wording *)
  let bad_dir = Filename.concat dir "bad" in
  Unix.mkdir bad_dir 0o755;
  let bad =
    compile_plugin ~dir:bad_dir ~name:"bad_plugin"
      {|let () =
  try
    while true do
      let line = input_line stdin in
      let id =
        match String.index_opt line ':' with
        | Some index ->
            let rest =
              String.sub line (index + 1) (String.length line - index - 1)
            in
            (match String.index_opt rest ',' with
             | Some stop -> String.sub rest 0 stop
             | None -> "1")
        | None -> "1"
      in
      print_string ("{\"id\":" ^ id ^ ",\"result\":{}}\n");
      flush stdout
    done
  with End_of_file -> ()
|};
  in
  (match Plugin_js.spawn_ocaml ~program:bad () with
   | Error message -> failwith ("bad spawn: " ^ message)
   | Ok host ->
       (match Plugin_js.load host ~path:bad with
        | Error message ->
            check "invalid definition" (message = Plugin.invalid_definition)
        | Ok _ -> failwith "bad plugin should not load");
       Plugin_js.shutdown host);
  (* JS/TS entries: explicit migration error, no escape hatch *)
  let js_file = Filename.concat dir "legacy.mjs" in
  write_file js_file "export default { id: \"js\", setup: async () => {} };\n";
  check "js classify" (Plugin_ocaml.classify js_file = Plugin_ocaml.Js_entry);
  (match
     Plugin_wiring.entrypoint_of
       {
         Plugin_wiring.target = js_file;
         options = [];
         kind = Plugin_wiring.Discovered;
         name = None;
       }
   with
   | Error message ->
       check "js migration error"
         (contains message "Migrate the plugin to OCaml"
         && not (contains message "OPENCODE_PLUGIN_RUNTIME"))
   | Ok _ -> failwith "js entry should not resolve");
  let js_dir = Filename.concat dir "js-plugin" in
  Unix.mkdir js_dir 0o755;
  write_file (Filename.concat js_dir "index.mjs")
    "export default { id: \"js\", setup: async () => {} };\n";
  (match
     Plugin_wiring.entrypoint_of
       {
         Plugin_wiring.target = js_dir;
         options = [];
         kind = Plugin_wiring.Configured;
         name = None;
       }
   with
   | Error message ->
       check "js dir migration error"
         (contains message "Migrate the plugin to OCaml")
   | Ok _ -> failwith "js dir should not resolve");
  print_endline "test_plugin_js ok"
