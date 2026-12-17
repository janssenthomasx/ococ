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
    {|import { Effect, Layer, Context, Schedule, Stream, Schema, Deferred, Fiber, Queue, PubSub, Ref, Semaphore, Duration, Cause } from "effect";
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
    // ---- Schema codecs: encode direction, defaults, checks, classes ----
    const Port = Schema.NumberFromString;
    assert(Schema.decodeUnknownSync(Port)("8080") === 8080, "numberFromString decode");
    assert(Schema.encodeSync(Port)(8080) === "8080", "numberFromString encode");
    const JsonUser = Schema.fromJsonString(Schema.Struct({ name: Schema.String }));
    assert(Schema.encodeSync(JsonUser)({ name: "x" }) === '{"name":"x"}', "fromJsonString encode");
    const WithDefault = Schema.Struct({
      name: Schema.String,
      role: Schema.String.pipe(Schema.withDecodingDefault("user")),
      nick: Schema.optionalKey(Schema.String),
      tag: Schema.tag("Person"),
    });
    const decodedDefault = Schema.decodeUnknownSync(WithDefault)({ name: "a" });
    assert(decodedDefault.role === "user" && decodedDefault.tag === "Person" && !("nick" in decodedDefault),
      "decoding default + tag + optionalKey: " + JSON.stringify(decodedDefault));
    let optionalKeyRejected = false;
    try { Schema.decodeUnknownSync(WithDefault)({ name: "a", nick: undefined }); }
    catch { optionalKeyRejected = true; }
    assert(optionalKeyRejected, "optionalKey rejects present undefined");
    const Rest = Schema.StructWithRest({ id: Schema.Number }, Schema.Record(Schema.String, Schema.String));
    assert(Schema.decodeUnknownSync(Rest)({ id: 1, extra: "y" }).extra === "y", "structWithRest");
    const Checked = Schema.String.pipe(Schema.isMinLength(2), Schema.isPattern(/^a/));
    assert(Schema.is(Checked)("ab"), "checks pass");
    assert(!Schema.is(Checked)("b"), "checks fail");
    assert(Schema.is(Schema.NonEmptyString)("x") && !Schema.is(Schema.NonEmptyString)(""), "nonEmptyString");
    assert(Schema.decodeUnknownSync(Schema.Trim)("  hi ") === "hi", "trim");
    const Bytes = Schema.Uint8ArrayFromBase64;
    assert(Schema.encodeSync(Bytes)(Schema.decodeUnknownSync(Bytes)("aGk=")) === "aGk=", "base64 roundtrip");
    class NotFound extends Schema.TaggedError()("NotFound", { id: Schema.String }) {}
    const notFound = new NotFound({ id: "1" });
    assert(notFound instanceof Error && notFound._tag === "NotFound" && notFound.id === "1", "taggedError");
    const caughtTag = yield* Effect.fail(notFound).pipe(
      Effect.catchTag("NotFound", (e) => Effect.succeed("caught " + e.id)));
    assert(caughtTag === "caught 1", "catchTag");
    class Point extends Schema.Class()("Point", { x: Schema.Number, y: Schema.Number }) {}
    const point = Schema.decodeUnknownSync(Point)({ x: 1, y: 2 });
    assert(point instanceof Point && point.x === 1, "schema class");
    assert(Schema.encodeSync(Point)(point).y === 2, "schema class encode");
    const doc = Schema.toJsonSchemaDocument(Schema.Struct({ name: Schema.String, age: Schema.optional(Schema.Number) }));
    assert(doc.schema.properties.name.type === "string" && doc.schema.required.join() === "name",
      "json schema document: " + JSON.stringify(doc));
    const standard = Schema.toStandardSchemaV1(Schema.Number);
    assert(standard["~standard"].validate(3).value === 3 && standard["~standard"].validate("x").issues,
      "standard schema");
    const Shape = Schema.Union(
      Schema.TaggedStruct("Circle", { r: Schema.Number }),
      Schema.TaggedStruct("Square", { s: Schema.Number }),
    ).pipe(Schema.toTaggedUnion("_tag"));
    assert(Shape.match({ _tag: "Circle", r: 2 }, { Circle: (c) => c.r, Square: (s) => s.s }) === 2,
      "toTaggedUnion match");
    assert(Schema.decodeUnknownResult(Schema.Number)("x")._tag === "Failure", "decodeUnknownResult");

    // ---- Schedule cron + combinators ----
    let cronTicks = 0;
    const cronSchedule = Schedule.cron("* * * * * *");
    const cronStep = cronSchedule.next(undefined, undefined);
    assert(!cronStep.done && cronStep.delay >= 0 && cronStep.delay <= 1000, "cron every second delay " + cronStep.delay);
    let cronInvalid = false;
    try { Schedule.cron("61 * * * *"); } catch { cronInvalid = true; }
    assert(cronInvalid, "cron invalid rejected");
    const fib = Schedule.fibonacci(1);
    let fibState;
    const fibDelays = [];
    for (let i = 0; i < 5; i++) { const s = fib.next(fibState); fibDelays.push(s.delay); fibState = s.state; }
    assert(JSON.stringify(fibDelays) === "[1,1,2,3,5]", "fibonacci " + fibDelays);
    let upToTicks = 0;
    yield* Effect.sync(() => ++upToTicks).pipe(
      Effect.repeat(Schedule.spaced(1).pipe(Schedule.upTo({ duration: 5 }))), Effect.ignore);
    assert(upToTicks >= 2 && upToTicks <= 10, "upTo ticks " + upToTicks);
    const collectedOutputs = yield* Effect.succeed(1).pipe(
      Effect.repeat(Schedule.recurs(2).pipe(Schedule.collectAll())));
    assert(JSON.stringify(collectedOutputs) === "[1,2,2]", "collectAll " + collectedOutputs);
    let tapped = 0;
    yield* Effect.fail(new Error("x")).pipe(
      Effect.retry(Schedule.recurs(1).pipe(Schedule.tapInput(() => Effect.sync(() => tapped++)))),
      Effect.ignore);
    assert(tapped === 1, "tapInput");
    const minStep = Schedule.min([Schedule.spaced(100), Schedule.spaced(5)]).next(undefined);
    assert(minStep.delay === 5, "schedule min array");

    // ---- Stream concurrency / backpressure / operators ----
    const merged = yield* Stream.merge(
      Stream.fromIterable([1, 3]).pipe(Stream.mapEffect((n) => Effect.sleep(2).pipe(Effect.as(n)))),
      Stream.fromIterable([2, 4]),
    ).pipe(Stream.runCollect);
    assert(JSON.stringify([...merged].sort()) === "[1,2,3,4]", "stream merge " + merged);
    const zipped = yield* Stream.zip(Stream.make(1, 2, 3), Stream.make("a", "b"))
      .pipe(Stream.runCollect);
    assert(JSON.stringify(zipped) === '[[1,"a"],[2,"b"]]', "stream zip");
    const concatted = yield* Stream.concat(Stream.make(1), Stream.make(2)).pipe(Stream.runCollect);
    assert(JSON.stringify(concatted) === "[1,2]", "stream concat");
    let produced = 0;
    const bufferedFiber = yield* Stream.fromIterable([1, 2, 3, 4, 5, 6, 7, 8]).pipe(
      Stream.tap(() => Effect.sync(() => produced++)),
      Stream.buffer(2),
      Stream.mapEffect((n) => Effect.sleep(20).pipe(Effect.as(n))),
      Stream.runCollect,
      Effect.fork);
    yield* Effect.sleep(10);
    assert(produced <= 4, "buffer backpressure produced " + produced);
    assert((yield* Fiber.join(bufferedFiber)).length === 8, "buffer collect");
    const concurrent = yield* Stream.fromIterable([3, 1, 2]).pipe(
      Stream.mapEffect((n) => Effect.sleep(n).pipe(Effect.as(n * 10)), { concurrency: 3 }),
      Stream.runCollect);
    assert(JSON.stringify(concurrent) === "[30,10,20]", "mapEffect concurrency ordered");
    const lines = yield* Stream.make("ab\nc", "d\nef").pipe(Stream.splitLines, Stream.runCollect);
    assert(JSON.stringify(lines) === '["ab","cd","ef"]', "splitLines " + lines);
    const text = yield* Stream.make(new TextEncoder().encode("hé")).pipe(
      Stream.decodeText, Stream.mkString);
    assert(text === "hé", "decodeText mkString");
    const debounced = yield* Stream.make(1, 2, 3).pipe(Stream.debounce(5), Stream.runCollect);
    assert(JSON.stringify(debounced) === "[3]", "debounce " + debounced);
    const head = yield* Stream.make(9, 8).pipe(Stream.runHead);
    assert(head._tag === "Some" && head.value === 9, "runHead");
    let streamAttempts = 0;
    const streamRetried = yield* Stream.suspend(() => {
      streamAttempts++;
      return streamAttempts < 2 ? Stream.fail(new Error("flaky")) : Stream.make(5);
    }).pipe(Stream.retry(Schedule.recurs(2)), Stream.runCollect);
    assert(JSON.stringify(streamRetried) === "[5]" && streamAttempts === 2, "stream retry");

    // ---- Effect combinators / interrupt cancelers / runSync ----
    assert(Effect.runSync(Effect.succeed(3).pipe(Effect.map((n) => n + 1))) === 4, "runSync");
    let runSyncAsync = false;
    try { Effect.runSync(Effect.sleep(1)); } catch { runSyncAsync = true; }
    assert(runSyncAsync, "runSync rejects async");
    const flipped = yield* Effect.fail(new Error("nope")).pipe(Effect.flip);
    assert(flipped.message === "nope", "flip");
    const racedSuccess = yield* Effect.race(
      Effect.fail(new Error("fast fail")),
      Effect.sleep(5).pipe(Effect.as("slow success")));
    assert(racedSuccess === "slow success", "race first success");
    let canceled = false;
    const callbackFiber = yield* Effect.callback((resume) => {
      const timer = setTimeout(() => resume(Effect.succeed("late")), 5000);
      return Effect.sync(() => { canceled = true; clearTimeout(timer); });
    }).pipe(Effect.fork);
    yield* Effect.sleep(5);
    yield* Fiber.interrupt(callbackFiber);
    assert(canceled, "callback canceler runs on interrupt");
    let onInterruptRan = false;
    const oiFiber = yield* Effect.never.pipe(
      Effect.onInterrupt(() => Effect.sync(() => { onInterruptRan = true; })),
      Effect.fork);
    yield* Fiber.interrupt(oiFiber);
    assert(onInterruptRan, "onInterrupt");
    const timeoutNone = yield* Effect.sleep(100).pipe(Effect.timeoutOption(5));
    assert(timeoutNone._tag === "None", "timeoutOption");
    const optioned = yield* Effect.fail(new Error("x")).pipe(Effect.option);
    assert(optioned._tag === "None", "effect option");

    // ---- Layer memoization / Context.Reference / mock ----
    let builds = 0;
    class Counter extends Context.Service()("test/Counter") {}
    const counterLive = Layer.effect(Counter, Effect.sync(() => ({ n: ++builds })));
    const both = yield* Effect.gen(function* () {
      const a = yield* Effect.service(Counter);
      return a.n;
    }).pipe(Effect.provide(Layer.merge(counterLive, counterLive)));
    assert(builds === 1 && both === 1, "layer memoized builds " + builds);
    const fresh = yield* Effect.service(Counter).pipe(
      Effect.map((c) => c.n),
      Effect.provide(Layer.fresh(counterLive)));
    assert(builds === 2 && fresh === 2, "layer fresh rebuilds");
    const Current = Context.Reference("test/Current", { defaultValue: () => "fallback" });
    assert((yield* Effect.service(Current)) === "fallback", "context reference default");
    const mocked = yield* Effect.service(Greeter).pipe(
      Effect.map((g) => g.greet("z")),
      Effect.provide(Layer.mock(Greeter, { greet: (n) => "mock " + n })));
    assert(mocked === "mock z", "layer mock");

    // ---- Queue / PubSub / Ref / Semaphore / Deferred ----
    const queue = yield* Queue.bounded(1);
    yield* Queue.offer(queue, "a");
    const offerFiber = yield* Queue.offer(queue, "b").pipe(Effect.fork);
    yield* Effect.sleep(5);
    assert((yield* Queue.take(queue)) === "a", "queue take");
    assert((yield* Fiber.join(offerFiber)) === true, "bounded offer unblocks");
    assert((yield* Queue.take(queue)) === "b", "queue second");
    const pubsub = yield* PubSub.unbounded();
    const subQueue = yield* PubSub.subscribe(pubsub);
    yield* PubSub.publish(pubsub, 7);
    assert((yield* Queue.take(subQueue)) === 7, "pubsub");
    const ref = yield* Ref.make(1);
    yield* Ref.update(ref, (n) => n + 1);
    assert((yield* Ref.get(ref)) === 2 && (yield* ref) === 2, "ref");
    const semaphore = yield* Semaphore.make(1);
    let inside = 0, maxInside = 0;
    const guarded = semaphore.withPermits(1)(Effect.gen(function* () {
      inside++; maxInside = Math.max(maxInside, inside);
      yield* Effect.sleep(5);
      inside--;
    }));
    yield* Effect.all([guarded, guarded], { concurrency: "unbounded" });
    assert(maxInside === 1, "semaphore mutual exclusion " + maxInside);
    const deferred2 = yield* Deferred.make();
    assert((yield* Deferred.succeed(deferred2, 1)) === true, "deferred succeed true");
    assert((yield* Deferred.succeed(deferred2, 2)) === false, "deferred succeed twice false");
    assert(Duration.toMillis(Duration.seconds(2)) === 2000, "duration");
    assert(Cause.hasInterruptsOnly((yield* Effect.interrupt.pipe(Effect.exit)).cause), "cause interrupts");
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
