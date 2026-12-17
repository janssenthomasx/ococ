open Ocaml_opencode_lib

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

let () =
  (* OCaml-only: never spawn Bun/Node for JS entries. *)
  let root = Filename.temp_file "sqplugin" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let plugin_dir = Filename.concat root "example" in
  Unix.mkdir plugin_dir 0o755;
  (* Compile the shipped example with the SDK, as a plugin
     author would. *)
  (* Repo root by walking up: dune runtest cwd is _build/default/test. *)
  let repo =
    let rec go dir depth =
      if
      Sys.file_exists (Filename.concat dir "lib/plugin_sdk.ml")
      && Sys.file_exists (Filename.concat dir "dune-project")
    then dir
      else if depth = 0 then failwith "repo root not found"
      else go (Filename.dirname dir) (depth - 1)
    in
    go (Sys.getcwd ()) 8
  in
  let compile source output =
    let command =
      Printf.sprintf
        "cp %s/lib/json.ml %s/lib/plugin_sdk.ml %s && cd %s && ocamlopt -thread -o %s unix.cmxa threads.cmxa json.ml plugin_sdk.ml %s"
        (Filename.quote repo) (Filename.quote repo)
        (Filename.quote plugin_dir) (Filename.quote plugin_dir)
        (Filename.quote output) (Filename.quote source)
    in
    check ("compile " ^ output) (Sys.command command = 0)
  in
  compile
    (Filename.concat repo "examples/ocaml-plugin/server.ml")
    (Filename.concat plugin_dir "server");
  compile
    (Filename.concat repo "examples/ocaml-plugin/tui.ml")
    (Filename.concat plugin_dir "tui");
  (* Server plugin through the real wiring: load + hook + tool. *)
  let plan =
    {
      Plugin_wiring.items =
        [
          {
            Plugin_wiring.target = plugin_dir;
            options = [];
            kind = Plugin_wiring.Configured;
            name = None;
          };
        ];
      diagnostics = [];
    }
  in
  let wiring = Plugin_wiring.load plan in
  (match wiring.plugins with
   | [ plugin ] -> (
       check "ocaml plugin active" (plugin.loaded <> None);
       check "ocaml plugin own process"
         (match plugin.host with
          | Some host -> host.Plugin_js.runtime = Plugin_js.Ocaml
          | None -> false);
       (match
          Plugin_wiring.trigger wiring ~domain:"session" ~name:"prompt"
            (Json.Object [ ("text", Json.String "hello") ])
        with
        | Ok event ->
            check "hook mutated"
              (Json.find "text" event
               = Some (Json.String "hello [ocaml-plugin]"))
        | Error message -> failwith ("hook: " ^ message));
       check "tool registered"
         (List.exists
            (fun (tool : Plugin_wiring.plugin_tool) ->
              tool.info.name = "echo")
            (Plugin_wiring.plugin_tools wiring));
       match plugin.host with
       | Some host -> (
           match
             Plugin_js.call_tool host ~plugin_id:"example.ocaml"
               ~name:"echo"
               ~input:(Json.Object [ ("text", Json.String "hi") ])
           with
           | Ok result ->
               check "tool content"
                 (Json.find "content" result
                  = Some (Json.String "echo:hi"))
           | Error message -> failwith ("tool: " ^ message))
       | None -> failwith "no host")
   | _ -> failwith "expected one plugin");
  Plugin_wiring.shutdown wiring;
  (* JS plugin: explicit migration error, not silent, no spawn. *)
  let js_dir = Filename.concat root "js-plugin" in
  Unix.mkdir js_dir 0o755;
  write_file (Filename.concat js_dir "index.mjs")
    "export default { id: \"js\", setup: async () => {} };\n";
  let wiring =
    Plugin_wiring.load
      {
        Plugin_wiring.items =
          [
            {
              Plugin_wiring.target = js_dir;
              options = [];
              kind = Plugin_wiring.Configured;
              name = None;
            };
          ];
        diagnostics = [];
      }
  in
  (match wiring.plugins with
   | [ plugin ] ->
       check "js plugin not loaded" (plugin.loaded = None);
       check "js plugin no host" (plugin.host = None);
       (match plugin.info.state with
        | Plugin.Failed { error; _ } ->
            check "migration error explicit"
              (contains error "Migrate the plugin to OCaml")
        | _ -> failwith "js plugin should be failed state")
   | _ -> failwith "expected one js plugin");
  (* .ml source: compile-first error. *)
  write_file (Filename.concat root "mine.ml") "let () = ()\n";
  (match
     Plugin_wiring.entrypoint_of
       {
         Plugin_wiring.target = Filename.concat root "mine.ml";
         options = [];
         kind = Plugin_wiring.Discovered;
         name = None;
       }
   with
   | Error message -> check "source error" (contains message "compiled")
   | Ok _ -> failwith "ml source should error");
  (* TUI OCaml plugin: ready + dispatch + deactivate. *)
  (match Tui_plugin_js.load plugin_dir with
   | Error message -> failwith ("tui load: " ^ message)
   | Ok loaded ->
       check "tui id" (loaded.plugin_id = "example.ocaml.tui");
       check "tui commands" (List.length loaded.commands = 1);
       (match Tui_plugin_js.dispatch loaded ~id:"hello" ~input:"world" () with
        | Ok toasts ->
            check "tui dispatch toast"
              (List.exists
                 (fun (toast : Tui_plugin_js.toast) ->
                   toast.message = "ran:world")
                 toasts)
        | Error message -> failwith ("tui dispatch: " ^ message));
       Tui_plugin_js.deactivate loaded;
       check "tui deactivated" (not loaded.alive));
  (* TUI JS entry: migration error, with no legacy escape hatch
     (the JS TUI host is deleted, unlike the server transition). *)
  Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy";
  (match Tui_plugin_js.load js_dir with
   | Error message ->
       check "tui migration error"
         (contains message "Migrate the plugin to OCaml")
   | Ok _ -> failwith "tui js plugin should not load");
  Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "ocaml";
  print_endline "test_sqplugin ok"
