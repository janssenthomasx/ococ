open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("check failed: " ^ name)

let write_file path content =
  let channel = open_out path in
  output_string channel content;
  close_out channel

let () =
  let dir = Filename.temp_file "effect2" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let plugin = Filename.concat dir "effect2.mjs" in
  write_file plugin
    {|import { Effect, Layer, Context, Schedule, Stream, Schema, Deferred, Fiber } from "effect";
import { define, Rpc } from "@opencode/plugin/effect/plugin";

const assert = (cond, msg) => { if (!cond) throw new Error(msg); };

class Greeter extends Context.Service()("test/Greeter") {}
class Shouter extends Context.Service()("test/Shouter") {}
const greeterLive = Layer.succeed(Greeter, { greet: (n) => "hi " + n });
const shouterLive = Layer.effect(Shouter, Effect.gen(function* () {
  const greeter = yield* Effect.service(Greeter);
  return { shout: (n) => greeter.greet(n).toUpperCase() };
}));
const appLayer = Layer.provideMerge(shouterLive, greeterLive);

const definition = Rpc.define({
  id: "test.typed",
  methods: {
    add: {
      input: Schema.Struct({ a: Schema.Number, b: Schema.Number }),
      output: Schema.Struct({ sum: Schema.Number }),
      errors: { "add.negative": Schema.Struct({ a: Schema.Number }) },
    },
    badOut: { input: {}, output: Schema.Struct({ n: Schema.Number }) },
    json: {
      input: { type: "object", properties: { name: { type: "string" } }, required: ["name"] },
      output: { type: "object", properties: { hello: { type: "string" } }, required: ["hello"] },
    },
    standard: {
      input: { "~standard": { version: 1, vendor: "test", validate: (v) =>
        typeof v?.x === "number" ? { value: { x: v.x * 2 } } : { issues: [{ message: "x must be number" }] } } },
      output: {},
    },
  },
  events: { counted: { schema: Schema.Struct({ n: Schema.Number }) } },
});

export default define({
  id: "test.effect2",
  effect: (ctx) => Effect.gen(function* () {
    // Context / Layer service injection
    const shouted = yield* Effect.gen(function* () {
      const shouter = yield* Effect.service(Shouter);
      return shouter.shout("bob");
    }).pipe(Effect.provide(appLayer));
    assert(shouted === "HI BOB", "layer provideMerge: " + shouted);
    const direct = yield* Effect.service(Greeter).pipe(
      Effect.map((g) => g.greet("amy")),
      Effect.provideService(Greeter, { greet: (n) => "yo " + n }));
    assert(direct === "yo amy", "provideService: " + direct);
    const missing = yield* Effect.service(Greeter).pipe(Effect.exit);
    assert(missing._tag === "Failure", "missing service should fail");

    // Schedule retry / repeat
    let attempts = 0;
    const retried = yield* Effect.sync(() => {
      attempts++;
      if (attempts < 3) throw new Error("flaky");
      return "ok";
    }).pipe(Effect.retry(Schedule.recurs(5)));
    assert(retried === "ok" && attempts === 3, "retry recurs: " + attempts);
    let tries = 0;
    const exhausted = yield* Effect.sync(() => { tries++; throw new Error("always"); })
      .pipe(Effect.retry({ times: 2 }), Effect.exit);
    assert(exhausted._tag === "Failure" && tries === 3, "retry times: " + tries);
    let ticks = 0;
    const repeated = yield* Effect.sync(() => ++ticks)
      .pipe(Effect.repeat(Schedule.recurs(2)));
    assert(ticks === 3 && repeated === 2, "repeat: " + ticks + "/" + repeated);
    let spaced = 0;
    yield* Effect.sync(() => ++spaced)
      .pipe(Effect.retry(Schedule.intersect(Schedule.spaced(1), Schedule.recurs(1))), Effect.ignore);
    assert(spaced === 1, "schedule intersect loads");

    // Stream operators
    const collected = yield* Stream.fromIterable([1, 2, 3, 4, 5]).pipe(
      Stream.map((n) => n * 2),
      Stream.filter((n) => n > 4),
      Stream.take(2),
      Stream.runCollect);
    assert(JSON.stringify(collected) === "[6,8]", "stream collect: " + collected);
    const folded = yield* Stream.make(1, 2, 3).pipe(
      Stream.mapEffect((n) => Effect.succeed(n + 1)),
      Stream.runFold(0, (a, b) => a + b));
    assert(folded === 9, "stream fold: " + folded);
    const flat = yield* Stream.fromIterable([1, 2]).pipe(
      Stream.flatMap((n) => Stream.make(n, n * 10)),
      Stream.runCollect);
    assert(JSON.stringify(flat) === "[1,10,2,20]", "stream flatMap: " + flat);
    const recovered = yield* Stream.fail(new Error("boom")).pipe(
      Stream.catchAll(() => Stream.succeed(7)),
      Stream.runCollect);
    assert(JSON.stringify(recovered) === "[7]", "stream catchAll");

    // interrupt / timeout / raceFirst
    const fiber = yield* Effect.never.pipe(Effect.fork);
    yield* Fiber.interrupt(fiber);
    const fiberExit = yield* Fiber.await(fiber);
    assert(fiberExit._tag === "Failure" && fiberExit.cause.interrupted, "fiber interrupt");
    let cleaned = false;
    const slow = yield* Effect.sleep(5000).pipe(
      Effect.ensuring(Effect.sync(() => { cleaned = true; })),
      Effect.fork);
    yield* Effect.sleep(5);
    yield* Fiber.interrupt(slow);
    assert(cleaned, "ensuring runs on interrupt");
    const timed = yield* Effect.sleep(5000).pipe(Effect.timeout(5), Effect.exit);
    assert(timed._tag === "Failure" && timed.cause._tag === "TimeoutException", "timeout");
    const raced = yield* Effect.raceFirst(Effect.sleep(5000).pipe(Effect.as("slow")), Effect.succeed("fast"));
    assert(raced === "fast", "raceFirst: " + raced);
    const deferred = yield* Deferred.make();
    const waiter = yield* Deferred.await(deferred).pipe(Effect.fork);
    yield* Deferred.succeed(deferred, 42);
    assert((yield* Fiber.join(waiter)) === 42, "deferred");

    // Schema decode/encode
    const User = Schema.Struct({ name: Schema.String, age: Schema.optional(Schema.Number) });
    assert(Schema.decodeUnknownSync(User)({ name: "a", extra: 1 }).name === "a", "schema struct");
    let schemaFailed = false;
    try { Schema.decodeUnknownSync(User)({ name: 3 }); } catch { schemaFailed = true; }
    assert(schemaFailed, "schema rejects wrong type");

    // RPC with schema validation
    const reg = yield* ctx.rpc.register(definition, {
      add: (input, context) => input.a < 0
        ? Effect.fail(context.error("add.negative", "negative", { a: input.a }))
        : Effect.succeed({ sum: input.a + input.b }),
      badOut: () => Effect.succeed({ n: "not-a-number" }),
      json: (input) => Effect.succeed({ hello: input.name }),
      standard: (input) => Effect.succeed({ x: input.x }),
    });
    yield* reg.events.emit("counted", { n: 1 });
    const badEvent = yield* reg.events.emit("counted", { n: "x" }).pipe(Effect.exit);
    assert(badEvent._tag === "Failure", "event schema enforced");
    const client = ctx.rpc(definition);
    const sum = yield* client.add({ a: 2, b: 3 });
    assert(sum.sum === 5, "rpc typed add");
    const std = yield* client.standard({ x: 21 });
    assert(std.x === 42, "standard schema transform: " + std.x);
  }),
});
|};
  let host =
    match Plugin_js.spawn () with
    | Ok host -> host
    | Error message -> failwith ("spawn: " ^ message)
  in
  (match Plugin_js.load host ~path:plugin with
   | Ok loaded -> check "effect2 form" (loaded.form = Plugin_js.Effect_form)
   | Error message -> failwith ("effect2 load: " ^ message));
  let call method_name input =
    Plugin_js.rpc_call host ~rpc_id:"test.typed" ~method_name ~input
  in
  (match
     call "add"
       (Json.Object [ ("a", Json.Number "2"); ("b", Json.Number "3") ])
   with
   | Ok result -> check "rpc add" (Json.find "sum" result = Some (Json.Number "5"))
   | Error failure -> failwith ("rpc add: " ^ failure.message));
  (match call "add" (Json.Object [ ("a", Json.String "x") ]) with
   | Error failure ->
       check "rpc invalid_input" (failure.type_ = "rpc.invalid_input")
   | Ok _ -> failwith "rpc invalid_input expected");
  (match
     call "add"
       (Json.Object [ ("a", Json.Number "-1"); ("b", Json.Number "3") ])
   with
   | Error failure ->
       check "rpc declared typed error"
         (failure.type_ = "add.negative"
         && failure.data
            = Some (Json.Object [ ("a", Json.Number "-1") ]))
   | Ok _ -> failwith "rpc declared error expected");
  (match call "badOut" (Json.Object []) with
   | Error failure ->
       check "rpc invalid_output" (failure.type_ = "rpc.invalid_output")
   | Ok _ -> failwith "rpc invalid_output expected");
  (match call "json" (Json.Object []) with
   | Error failure ->
       check "rpc json invalid_input" (failure.type_ = "rpc.invalid_input")
   | Ok _ -> failwith "rpc json invalid_input expected");
  (match
     call "json" (Json.Object [ ("name", Json.String "bob") ])
   with
   | Ok result ->
       check "rpc json ok" (Json.find "hello" result = Some (Json.String "bob"))
   | Error failure -> failwith ("rpc json: " ^ failure.message));
  (match call "standard" (Json.Object [ ("x", Json.String "no") ]) with
   | Error failure ->
       check "rpc standard invalid_input"
         (failure.type_ = "rpc.invalid_input"
         && failure.message = "x must be number")
   | Ok _ -> failwith "rpc standard invalid_input expected");
  Plugin_js.shutdown host;
  (* Node runtime: the loader shim must export the same modules. *)
  (match Plugin_js.find_in_path "node" with
   | None -> ()
   | Some node -> (
       match Plugin_js.spawn ~runtime:(Plugin_js.Node, node) () with
       | Error message -> failwith ("node spawn: " ^ message)
       | Ok host ->
           (match Plugin_js.load host ~path:plugin with
            | Ok _ -> ()
            | Error message -> failwith ("node effect2 load: " ^ message));
           Plugin_js.shutdown host));
  print_endline "test_effect2 ok"
