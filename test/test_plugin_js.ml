open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

let () =
  let dir = Filename.temp_file "plugin-js" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let good = Filename.concat dir "good.mjs" in
  write_file good
    {|export default {
  id: "test.good",
  setup: async (ctx) => {
    ctx.session.hook("prompt", async (event) => { event.text += " [plugin]"; });
    ctx.session.hook("context", async () => { throw new Error("boom"); });
    ctx.tool.hook("execute.before", async (event) => {
      if (event.input && event.input.block) throw new Error("blocked by plugin");
      event.input = { ...event.input, seen: true };
    });
    ctx.tool.transform((editor) => {
      editor.add({
        name: "echo",
        description: "Echo input",
        input: { type: "object" },
        execute: async (input) => ({ output: input, content: "echo:" + input.text }),
      });
      editor.add({
        name: "fail",
        description: "Always fails",
        execute: async () => { throw new Error("tool exploded"); },
      });
    });
  },
};
|};
  let bad = Filename.concat dir "bad.mjs" in
  write_file bad "export default { nope: true };\n";
  match Plugin_js.spawn () with
  | Error message -> failwith ("spawn: " ^ message)
  | Ok host ->
      let finish () = Plugin_js.shutdown host in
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
      (* non-failing hook error is swallowed, host stays alive *)
      (match
         Plugin_js.trigger_hook host ~plugin_id:"test.good" ~domain:"session"
           ~name:"context" (Json.Object [])
       with
       | Ok _ -> ()
       | Error message -> failwith ("context hook should swallow: " ^ message));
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
      (* invalid definition isolated, good plugin still works *)
      (match Plugin_js.load host ~path:bad with
       | Error message ->
           check "invalid definition" (message = Plugin.invalid_definition)
       | Ok _ -> failwith "bad plugin should not load");
      (match Plugin_js.load host ~path:(Filename.concat dir "missing.mjs") with
       | Error message ->
           check "entrypoint not found"
             (String.length message > 0
             && String.sub message 0 9 = "Plugin en")
       | Ok _ -> failwith "missing plugin should not load");
      (match Plugin_js.ping host with
       | Ok () -> ()
       | Error message -> failwith ("ping after failures: " ^ message));
      (match Plugin_js.dispose host ~plugin_id:"test.good" with
       | Ok () -> ()
       | Error message -> failwith ("dispose: " ^ message));
      finish ();
      (* Node runtime path too, when present *)
      (match Plugin_js.find_in_path "node" with
       | None -> ()
       | Some node -> (
           match Plugin_js.spawn ~runtime:(Plugin_js.Node, node) () with
           | Error message -> failwith ("node spawn: " ^ message)
           | Ok host2 ->
               (match Plugin_js.load host2 ~path:good with
                | Ok loaded -> check "node load" (loaded.id = "test.good")
                | Error message -> failwith ("node load: " ^ message));
               Plugin_js.shutdown host2));
      print_endline "test_plugin_js ok"
