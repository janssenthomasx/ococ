open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

let () =
  let dir = Filename.temp_file "plugin-effect" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  (* Effect-form plugin: imports the host "effect" module, registers
     hooks/tools/RPC inside Effect.gen, uses reverse storage. *)
  let effect_plugin = Filename.concat dir "effect.mjs" in
  write_file effect_plugin
    {|import { Effect } from "effect";
import { define } from "@opencode/plugin/effect/plugin";
export default define({
  id: "test.effect",
  effect: (ctx) => Effect.gen(function* () {
    yield* ctx.session.hook("prompt", (event) =>
      Effect.sync(() => { event.text += " [effect]"; }));
    yield* ctx.tool.hook("execute.before", (event) =>
      event.input && event.input.block
        ? Effect.fail(new Error("blocked by effect plugin"))
        : Effect.sync(() => { event.input = { ...event.input, seen: true }; }));
    yield* ctx.tool.transform((editor) => {
      editor.add({
        name: "fxecho",
        description: "Effect echo",
        input: { type: "object" },
        execute: (input) => Effect.succeed({ content: "fx:" + input.text }),
      });
    });
    const reg = yield* ctx.rpc.register(
      { id: "test.echo",
        methods: {
          ping: { input: {}, output: {}, errors: { "echo.bad": {} } },
          boom: { input: {}, output: {} },
        },
        events: { ticked: { schema: {} } } },
      {
        ping: (input, context) => input.bad
          ? Effect.fail(context.error("echo.bad", "bad input", { why: 1 }))
          : Effect.succeed({ pong: input.text }),
        boom: () => Effect.die(new Error("kaboom")),
      });
    yield* ctx.storage.set("greeting", "hello");
    const greeting = yield* ctx.storage.get("greeting");
    if (greeting !== "hello") yield* Effect.die(new Error("storage round-trip failed"));
    yield* reg.events.emit("ticked", { n: 1 });
    yield* Effect.addFinalizer(() => Effect.sync(() => {}));
  }),
});
|};
  (* Promise-form plugin calling the effect plugin's RPC (client)
     and emitting through its own registration. *)
  let promise_plugin = Filename.concat dir "promise.mjs" in
  write_file promise_plugin
    {|export default {
  id: "test.promise",
  setup: async (ctx) => {
    const client = ctx.rpc({ id: "test.echo", methods: { ping: {} }, events: {} });
    const reply = await client.ping({ text: "hi" });
    if (reply.pong !== "hi") throw new Error("rpc client failed");
    return async () => {};
  },
};
|};
  let storage = Hashtbl.create 4 in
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
    | _ -> Error ("unknown reverse method: " ^ method_name)
  in
  let host =
    match Plugin_js.spawn ~on_reverse () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  let loaded =
    match Plugin_js.load host ~path:effect_plugin with
    | Ok loaded -> loaded
    | Error message -> failwith ("effect load: " ^ message)
  in
  check "effect form" (loaded.form = Plugin_js.Effect_form);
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
  (* hook + tool through effect callbacks *)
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
  (* promise plugin uses RPC client against the effect plugin *)
  (match Plugin_js.load host ~path:promise_plugin with
   | Ok loaded -> check "promise form" (loaded.form = Plugin_js.Promise_form)
   | Error message -> failwith ("promise load: " ^ message));
  (* dispose runs scope finalizers: RPC registration goes away *)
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
