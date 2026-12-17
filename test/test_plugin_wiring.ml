open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let mkdir_p path =
  let rec go dir =
    if dir <> "/" && dir <> "." && not (Sys.file_exists dir) then begin
      go (Filename.dirname dir);
      Unix.mkdir dir 0o755
    end
  in
  go path

let write_file path content =
  mkdir_p (Filename.dirname path);
  let channel = open_out path in
  output_string channel content;
  close_out channel

let plugin_source id extra =
  Printf.sprintf
    {|export default {
  id: %S,
  setup: async (ctx) => {
    ctx.session.hook("prompt", async (event) => { event.text += " [%s]"; });
    ctx.tool.hook("execute.before", async (event) => {
      if (event.input && event.input.block) throw new Error("blocked by %s");
      event.input = { ...event.input, seenBy: %S };
    });
    %s
  },
};
|}
    id id id id extra

let () = Unix.putenv "OPENCODE_PLUGIN_RUNTIME" "legacy" (* JS host coverage; product default is OCaml-only *)
let () =
  let root = Filename.temp_file "plugin-wiring" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  let config_dir = Filename.concat root "config" in
  (* discovered standalone file (legacy form) *)
  let discovered =
    Filename.concat config_dir "plugin/aaa.js"
  in
  write_file discovered
    (plugin_source "test.aaa"
       {|ctx.tool.transform((editor) => {
      editor.add({
        name: "echo",
        description: "Echo input",
        input: { type: "object" },
        execute: async (input) => ({ content: "echo:" + input.text }),
      });
    });|});
  (* discovered directory with server entrypoint, removed by config *)
  let removed_dir = Filename.concat config_dir "plugins/removed" in
  write_file (Filename.concat removed_dir "server.mjs")
    (plugin_source "test.removed" "");
  (* configured directory plugin *)
  let configured_dir = Filename.concat root "mine" in
  write_file (Filename.concat configured_dir "index.mjs")
    (plugin_source "test.mine"
       {|ctx.session.hook("context", async () => { throw new Error("boom"); });|});
  (* configured local file: warned and skipped *)
  let configured_file = Filename.concat root "single.mjs" in
  write_file configured_file (plugin_source "test.single" "");
  (* broken plugin: failed state, others still load *)
  let broken_dir = Filename.concat root "broken" in
  write_file (Filename.concat broken_dir "index.mjs")
    "export default { nope: true };\n";
  let entries =
    [
      Plugin.Spec ("-" ^ removed_dir);
      Plugin.Entry
        {
          package = "./mine";
          options = [ ("greeting", Json.String "hi") ];
        };
      Plugin.Spec configured_file;
      Plugin.Spec broken_dir;
      Plugin.Spec "some-npm-package";
      Plugin.Spec "-";
      Plugin.Spec "opencode.builtin-thing";
    ]
  in
  let plan =
    Plugin_wiring.plan ~config_directories:[ config_dir ]
      ~config_directory:root entries
  in
  let targets = List.map (fun item -> item.Plugin_wiring.target) plan.items in
  check "plan order and removal"
    (targets
     = [ discovered; configured_dir; broken_dir; "some-npm-package" ]);
  check "configured file diagnostic"
    (List.mem Plugin.configured_path_must_be_directory plan.diagnostics);
  check "remove-target diagnostic"
    (List.mem "Plugin remove operation requires a target" plan.diagnostics);
  let wiring = Plugin_wiring.load plan in
  let infos = Plugin_wiring.infos wiring in
  check "info count" (List.length infos = 4);
  let state_of id =
    List.find_map
      (fun (info : Plugin.info) ->
        if info.id = Some id then Some info.state else None)
      infos
  in
  check "aaa active" (state_of "test.aaa" = Some Plugin.Active);
  check "mine active" (state_of "test.mine" = Some Plugin.Active);
  check "removed absent" (state_of "test.removed" = None);
  check "broken failed"
    (List.exists
       (fun (info : Plugin.info) ->
         match info.state with
         | Plugin.Failed { error; _ } -> error = Plugin.invalid_definition
         | Plugin.Active -> false)
       infos);
  check "package failed"
    (List.exists
       (fun (info : Plugin.info) ->
         match info.state with
         | Plugin.Failed { error; _ } ->
             error = Plugin.no_entrypoint_package "some-npm-package"
         | Plugin.Active -> false)
       infos);
  (* hook dispatch threads the event in load order *)
  (match
     Plugin_wiring.trigger wiring ~domain:"session" ~name:"prompt"
       (Json.Object [ ("text", Json.String "hello") ])
   with
   | Ok event ->
       check "prompt threaded"
         (Json.find "text" event
          = Some (Json.String "hello [test.aaa] [test.mine]"))
   | Error message -> failwith ("prompt hook: " ^ message));
  (* non-failing hook failure is swallowed *)
  (match
     Plugin_wiring.trigger wiring ~domain:"session" ~name:"context"
       (Json.Object [])
   with
   | Ok _ -> ()
   | Error message -> failwith ("context hook should swallow: " ^ message));
  (* tool registration joins the registry after built-ins *)
  let definitions = Plugin_wiring.definitions wiring in
  check "echo registered"
    (List.exists
       (fun (definition : Tool_loop.definition) ->
         definition.name = "echo" && definition.description = "Echo input")
       definitions);
  check "builtins kept"
    (List.for_all
       (fun name ->
         List.exists
           (fun (definition : Tool_loop.definition) ->
             definition.name = name)
           definitions)
       Tool_loop.names);
  let context =
    Tool_loop.make_context ~cwd:root ~session_id:"ses_test" ()
  in
  (* plugin tool executes through the loop, before-hook mutates input *)
  let settled =
    Plugin_wiring.execute_call wiring context
      (Tool_loop.call ~id:"call_1" ~name:"echo"
         (Message.Object [ ("text", Message.String "hi") ]))
  in
  (match settled.outcome with
   | Tool_loop.Completed { content = [ Message.ToolText { text } ]; _ } ->
       check "echo content" (text = "echo:hi")
   | _ -> failwith "echo should complete with text");
  check "input mutated by before hooks"
    (match settled.content with
     | Message.Tool { state = Message.Completed { input; _ }; _ } ->
         List.assoc_opt "seenBy" input = Some (Message.String "test.mine")
     | _ -> false);
  (* execute.before rejection settles as a tool error *)
  let blocked =
    Plugin_wiring.execute_call wiring context
      (Tool_loop.call ~id:"call_2" ~name:"echo"
         (Message.Object [ ("block", Message.Bool true) ]))
  in
  (match blocked.outcome with
   | Tool_loop.Failed error ->
       check "blocked message" (error.message = "blocked by test.aaa")
   | _ -> failwith "blocked call should fail");
  (* unknown tool keeps the original wording *)
  let unknown =
    Plugin_wiring.execute_call wiring context
      (Tool_loop.call ~id:"call_3" ~name:"nope" (Message.Object []))
  in
  (match unknown.outcome with
   | Tool_loop.Failed error ->
       check "unknown wording"
         (error.message
          = "No tool named \"nope\" is currently available. Please use a \
             tool from the available tool list.")
   | _ -> failwith "unknown tool should fail");
  Plugin_wiring.shutdown wiring;
  print_endline "test_plugin_wiring ok"
