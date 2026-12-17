(* JS plugin host: a Bun/Node subprocess imports the same JS/TS
   plugin modules the original loads in-process
   (core/src/plugin/module.ts, host.ts; plugin/src/effect/plugin.ts).
   The plugin definition is { id, effect } or { id, setup }; setup
   receives a context whose domains register hooks and tools. Only
   tool execute.before may fail (plugin/src/effect/tool.ts); every
   other hook failure is swallowed so one plugin cannot break the
   others (core/test/plugin-failure.test.ts).

   IPC is newline-delimited JSON on the child's stdin/stdout:
   requests {id, method, params}, replies {id, result|error}.
   Methods: load, hook, tool, dispose, ping. The child's stderr is
   drained to a tail buffer for diagnostics and never mixed into
   the protocol stream. *)

type runtime = Bun | Node | Ocaml

let runtime_name = function Bun -> "bun" | Node -> "node" | Ocaml -> "ocaml"

let find_in_path name =
  match Sys.getenv_opt "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let candidate = Filename.concat dir name in
             if Sys.file_exists candidate then Some candidate else None)

(* The original ships on Bun and also builds a Node runtime
   (cli/src/node/plugin-runtime.*.ts); prefer Bun when present. *)
let find_runtime () =
  match Bun_path.find () with
  | Some path -> Some (Bun, path)
  | None -> (
      match find_in_path "node" with
      | Some path -> Some (Node, path)
      | None -> None)

let host_script =
  {|const readline = require("node:readline");
const { pathToFileURL } = require("node:url");
const plugins = new Map();
const rpcRegistry = new Map();
const send = (msg) => process.stdout.write(JSON.stringify(msg) + "\n");
const errText = (e) => (e && e.message ? String(e.message) : String(e));

// ---- minimal Effect runtime (host-provided "effect" module) ----
// Effect values are lazy thunks run against a scope; registrations
// add finalizers to the scope and dispose in reverse order, as in
// the original (plugin/src/effect/plugin.ts, core/src/plugin.ts).
function makeEffectModule() {
  const errText = (e) => (e && e.message ? String(e.message) : String(e));
  class InterruptedError extends Error {
    constructor() { super("Interrupted"); this._tag = "Interrupted"; this.interrupted = true; }
  }
  const isInterrupted = (e) => !!(e && e.interrupted);
  // Env: { scope, context: Map, signal, uninterruptible }.
  // Legacy callers pass a bare scope ({finalizers}); normalize.
  const normalizeEnv = (arg) => {
    if (!arg) return { scope: { finalizers: [] }, context: new Map(), signal: null, uninterruptible: false };
    if (arg.scope && arg.context) return arg;
    if (Array.isArray(arg.finalizers))
      return { scope: arg, context: new Map(), signal: null, uninterruptible: false };
    return { scope: { finalizers: [] }, context: new Map(), signal: null, uninterruptible: false };
  };
  const childEnv = (env, patch) => Object.assign({}, env, patch || {});
  class Eff {
    constructor(run, sync) { this._run = run; this._sync = sync; }
    pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); }
    *[Symbol.iterator]() { return yield this; }
  }
  const eff = (run, sync) => new Eff(run, sync);
  const isEff = (value) =>
    value instanceof Eff ||
    (value && typeof value._run === "function" && typeof value.pipe === "function");
  const runEff = (value, envArg) => {
    const env = normalizeEnv(envArg);
    let promise;
    if (isEff(value)) {
      try { promise = Promise.resolve(value._run(env)); }
      catch (e) { promise = Promise.reject(e); }
    } else if (value && typeof value.then === "function") promise = value;
    else promise = Promise.resolve(value);
    if (env.signal && !env.uninterruptible) {
      if (env.signal.interrupted) return Promise.reject(new InterruptedError());
      return Promise.race([promise, env.signal.promise]);
    }
    return promise;
  };
  // Arity-aware dual, as in Effect: data-first when called with the
  // full argument count (ensuring(finalizerEffect) stays data-last).
  const dual = (fn) => function (...args) {
    if (args.length >= fn.length && isEff(args[0])) return fn(...args);
    return (self) => fn(self, ...args);
  };
  const durationMs = (d) => {
    if (typeof d === "number") return d;
    if (typeof d === "string") {
      const m = d.trim().match(/^([\d.]+)\s*(millis|milliseconds|ms|seconds|second|secs|sec|s|minutes|minute|mins|min|m|hours|hour|h)?$/);
      if (!m) return 0;
      const n = parseFloat(m[1]);
      const unit = m[2] || "ms";
      if (unit.startsWith("h")) return n * 3600000;
      if (unit.startsWith("min") || unit === "m") return n * 60000;
      if (unit.startsWith("s")) return n * 1000;
      return n;
    }
    if (d && typeof d === "object") {
      if (typeof d.millis === "number") return d.millis;
      if (d._tag === "Millis") return d.millis;
      if (d._tag === "Seconds") return d.seconds * 1000;
      if (d._tag === "Minutes") return d.minutes * 60000;
      if (d._tag === "Hours") return d.hours * 3600000;
      if (d._tag === "Infinity") return Infinity;
    }
    return 0;
  };
  const sleepMs = (ms) => new Promise((r) => setTimeout(r, Math.max(0, Math.min(ms, 2147483647))));
  async function closeScope(scope) {
    const finalizers = scope.finalizers.splice(0).reverse();
    for (const fn of finalizers) {
      try { await runEff(fn(), { scope, context: new Map(), signal: null, uninterruptible: true }); }
      catch (e) { process.stderr.write("plugin cleanup failed: " + errText(e) + "\n"); }
    }
  }
  let fiberCounter = 0;
  function forkFiber(self, env, scoped) {
    let rejectInterrupt;
    const signal = {
      interrupted: false,
      cancelers: [],
      promise: new Promise((_, reject) => { rejectInterrupt = reject; }),
    };
    signal.promise.catch(() => {});
    const child = childEnv(env, { signal });
    let settled = null;
    const promise = runEff(self, child).then(
      (value) => { settled = { _tag: "Success", value }; return value; },
      (e) => { settled = { _tag: "Failure", cause: e }; throw e; });
    promise.catch(() => {});
    const interrupt = eff(async () => {
      if (!signal.interrupted) {
        signal.interrupted = true;
        // Registered cancelers (Effect.callback, sleep timers) run
        // uninterruptibly before the fiber settles as interrupted.
        for (const cancel of signal.cancelers.splice(0).reverse())
          await cancel().catch(() => {});
        rejectInterrupt(new InterruptedError());
      }
      await promise.catch(() => {});
    });
    if (scoped && env.scope) env.scope.finalizers.push(() => interrupt);
    return {
      _tag: "Fiber",
      id: { _tag: "Runtime", id: ++fiberCounter },
      join: eff(async () => promise),
      await: eff(async () => {
        try { return { _tag: "Success", value: await promise }; }
        catch (e) { return { _tag: "Failure", cause: e }; }
      }),
      interrupt,
      poll: eff(async () => settled || undefined),
    };
  }
  // ---- Context / Layer ----
  let tagCounter = 0;
  const makeTag = (id) => {
    const tag = function () {};
    tag._tag = "ServiceTag";
    tag.key = id || ("Service" + (++tagCounter));
    tag.id = tag.key;
    tag.of = (impl) => impl;
    tag.pipe = (...fns) => fns.reduce((acc, fn) => fn(acc), tag);
    return tag;
  };
  const tagKey = (tag) => (tag && (tag.key || tag.id)) || String(tag);
  const Context = {
    Service: function () {
      // Context.Service<Service, Impl>()("id", opts?) and Context.Service("id", opts?)
      const withOptions = (id, opts) => {
        const tag = makeTag(id);
        if (opts && opts.default !== undefined)
          tag.defaultLayer = tag.layer = Layer.succeed(tag, opts.default);
        if (opts && opts.make)
          tag.defaultLayer = tag.layer = Layer.effect(tag, opts.make);
        if (opts && opts.defaultValue) tag._defaultValue = opts.defaultValue;
        return tag;
      };
      if (typeof arguments[0] === "string") return withOptions(arguments[0], arguments[1]);
      return (id, opts) => withOptions(id, opts);
    },
    GenericTag: (id) => makeTag(id),
    Tag: (id) => makeTag(id),
    empty: () => new Map(),
    make: (tag, impl) => new Map([[tagKey(tag), impl]]),
    add: function (ctx, tag, impl) {
      if (!(ctx instanceof Map)) {
        const tagArg = ctx, implArg = tag;
        return (context) => Context.add(context, tagArg, implArg);
      }
      const next = new Map(ctx); next.set(tagKey(tag), impl); return next;
    },
    get: (ctx, tag) => {
      if (ctx && ctx.has(tagKey(tag))) return ctx.get(tagKey(tag));
      if (tag && tag._defaultValue) return tag._defaultValue();
      throw new Error("Service not found: " + tagKey(tag));
    },
    getOption: (ctx, tag) =>
      ctx && ctx.has(tagKey(tag)) ? { _tag: "Some", value: ctx.get(tagKey(tag)) }
      : tag && tag._defaultValue ? { _tag: "Some", value: tag._defaultValue() }
      : { _tag: "None" },
    merge: (a, b) => new Map([...(a || []), ...(b || [])]),
    isContext: (v) => v instanceof Map,
  };
  const isLayer = (v) => !!(v && v._layer);
  const makeLayer = (build) => {
    const layer = { _layer: true, pipe(...fns) { return fns.reduce((a, f) => f(a), this); } };
    layer.build = (env) => {
      const memo = env && env.memoMap;
      if (memo && !layer._fresh) {
        if (memo.has(layer)) return memo.get(layer);
        const built = build(env);
        memo.set(layer, built);
        return built;
      }
      return build(env);
    };
    return layer;
  };
  // build(env) -> Promise<Map> of provided services; finalizers go to env.scope
  const Layer = {
    succeed: (tag, impl) => makeLayer(async () => new Map([[tagKey(tag), impl]])),
    sync: (tag, fn) => makeLayer(async () => new Map([[tagKey(tag), fn()]])),
    effect: (tag, effect) => makeLayer(async (env) => new Map([[tagKey(tag), await runEff(effect, env)]])),
    scoped: (tag, effect) => makeLayer(async (env) => new Map([[tagKey(tag), await runEff(effect, env)]])),
    succeedContext: (ctx) => makeLayer(async () => new Map(ctx)),
    empty: makeLayer(async () => new Map()),
    merge: (...layers) => makeLayer(async (env) => {
      const out = new Map();
      for (const layer of layers.flat()) for (const [k, v] of await layer.build(env)) out.set(k, v);
      return out;
    }),
    provide: dualLayer((self, dep) => makeLayer(async (env) => {
      const provided = await dep.build(env);
      return self.build(childEnv(env, { context: Context.merge(env.context, provided) }));
    })),
    provideMerge: dualLayer((self, dep) => makeLayer(async (env) => {
      const provided = await dep.build(env);
      const built = await self.build(childEnv(env, { context: Context.merge(env.context, provided) }));
      return Context.merge(provided, built);
    })),
    fresh: (layer) => layer,
    launch: (layer) => eff(async (env) => { await layer.build(env); return await new Promise(() => {}); }),
    build: (layer) => eff(async (env) => layer.build(env)),
    memoize: (layer) => {
      let built = null;
      return makeLayer((env) => built || (built = layer.build(env)));
    },
  };
  function dualLayer(fn) {
    return function (...args) {
      if (args.length >= fn.length && isLayer(args[0])) return fn(...args);
      return (self) => fn(self, ...args);
    };
  }
  Layer.mergeAll = Layer.merge;
  // ---- Layer / Context: remaining combinators ----
  // Layers are memoized within one build (memoMap on the env);
  // Layer.fresh bypasses the memo for that layer.
  Layer.fresh = (layer) => {
    const fresh = makeLayer((env) => layer.build(env));
    fresh._fresh = true;
    return fresh;
  };
  Layer.mock = (tag, impl) => Layer.succeed(tag, impl);
  Layer.effectDiscard = (effect) => makeLayer(async (env) => {
    await runEff(effect, env);
    return new Map();
  });
  Layer.unwrap = (effect) => makeLayer(async (env) => {
    const layer = await runEff(effect, env);
    return layer.build(env);
  });
  Layer.suspend = (fn) => makeLayer((env) => fn().build(env));
  Layer.tap = dualLayer((self, fn) => makeLayer(async (env) => {
    const built = await self.build(env);
    await runEff(fn(built), env);
    return built;
  }));
  Layer.orDie = dualLayer((self) => self);
  Layer.buildWithScope = (layer, scope) => eff(async (env) =>
    layer.build(childEnv(env, { scope, memoMap: env.memoMap || new Map() })));
  Layer.effectContext = (effect) => makeLayer(async (env) =>
    new Map(await runEff(effect, env)));
  Layer.makeMemoMap = eff(async () => new Map());
  Layer.buildWithMemoMap = (layer, memoMap) => eff(async (env) =>
    layer.build(childEnv(env, { memoMap })));
  Layer.CurrentMemoMap = makeTag("Layer.CurrentMemoMap");
  Context.Reference = (id, opts) => {
    const tag = makeTag(id);
    tag._defaultValue = opts && opts.defaultValue;
    return tag;
  };
  Context.pick = (ctx, ...tags) => {
    const out = new Map();
    for (const tag of tags.flat())
      if (ctx && ctx.has(tagKey(tag))) out.set(tagKey(tag), ctx.get(tagKey(tag)));
    return out;
  };
  Context.omit = (ctx, ...tags) => {
    const out = new Map(ctx || []);
    for (const tag of tags.flat()) out.delete(tagKey(tag));
    return out;
  };
  Context.getOrElse = (ctx, tag, fn) =>
    ctx && ctx.has(tagKey(tag)) ? ctx.get(tagKey(tag)) : fn();
  Context.unsafeGet = Context.get;
  // ---- Schedule ----
  const isSchedule = (v) => !!(v && v._schedule);
  const makeSchedule = (next) => ({
    _schedule: true, next,
    pipe(...fns) { return fns.reduce((a, f) => f(a), this); },
  });
  const Schedule = {
    recurs: (n) => makeSchedule((state) => {
      const count = (state || 0) + 1;
      return count <= n ? { done: false, delay: 0, output: count, state: count } : { done: true, output: count - 1 };
    }),
    once: makeSchedule((state) => state ? { done: true, output: 1 } : { done: false, delay: 0, output: 1, state: true }),
    forever: makeSchedule((state) => ({ done: false, delay: 0, output: (state || 0) + 1, state: (state || 0) + 1 })),
    stop: makeSchedule(() => ({ done: true, output: undefined })),
    spaced: (d) => makeSchedule((state) => ({ done: false, delay: durationMs(d), output: (state || 0) + 1, state: (state || 0) + 1 })),
    fixed: (d) => Schedule.spaced(d),
    exponential: (base, factor) => makeSchedule((state) => {
      const count = state || 0;
      return { done: false, delay: durationMs(base) * Math.pow(factor || 2, count), output: count + 1, state: count + 1 };
    }),
    jittered: dualSchedule((self, opts) => makeSchedule((state, input) => {
      const step = self.next(state, input);
      if (step.done) return step;
      const min = opts && opts.min !== undefined ? opts.min : 0.5;
      const max = opts && opts.max !== undefined ? opts.max : 1.5;
      return { ...step, delay: step.delay * (min + Math.random() * (max - min)) };
    })),
    whileInput: dualSchedule((self, pred) => makeSchedule((state, input) =>
      pred(input) ? self.next(state, input) : { done: true, output: undefined })),
    untilInput: dualSchedule((self, pred) => makeSchedule((state, input) =>
      pred(input) ? { done: true, output: undefined } : self.next(state, input))),
    intersect: dualSchedule((self, other) => makeSchedule((state, input) => {
      const a = self.next(state && state.a, input);
      const b = other.next(state && state.b, input);
      if (a.done || b.done) return { done: true, output: [a.output, b.output] };
      return { done: false, delay: Math.max(a.delay, b.delay), output: [a.output, b.output], state: { a: a.state, b: b.state } };
    })),
    union: dualSchedule((self, other) => makeSchedule((state, input) => {
      const a = self.next(state && state.a, input);
      const b = other.next(state && state.b, input);
      if (a.done && b.done) return { done: true, output: [a.output, b.output] };
      return { done: false, delay: Math.min(a.done ? Infinity : a.delay, b.done ? Infinity : b.delay),
        output: [a.output, b.output], state: { a: a.state, b: b.state } };
    })),
    andThen: dualSchedule((self, other) => makeSchedule((state, input) => {
      if (!state || !state.second) {
        const step = self.next(state && state.first, input);
        if (!step.done) return { ...step, state: { first: step.state } };
        const next = other.next(undefined, input);
        return next.done ? next : { ...next, state: { second: next.state } };
      }
      const step = other.next(state.second, input);
      return step.done ? step : { ...step, state: { second: step.state } };
    })),
    identity: makeSchedule((state, input) => ({ done: false, delay: 0, output: input, state: (state || 0) + 1 })),
  };
  function dualSchedule(fn) {
    return function (...args) {
      if (args.length >= fn.length && isSchedule(args[0])) return fn(...args);
      return (self) => fn(self, ...args);
    };
  }
  // ---- Schedule: cron + remaining combinators ----
  const cronField = (text, min, max, names) => {
    const values = new Set();
    for (const part of text.split(",")) {
      const [range, stepText] = part.split("/");
      const step = stepText === undefined ? 1 : parseInt(stepText, 10);
      if (!Number.isInteger(step) || step <= 0) throw new Error("Invalid cron step: " + part);
      const parseValue = (token) => {
        const named = names && names[token.toUpperCase()];
        const value = named !== undefined ? named : parseInt(token, 10);
        if (!Number.isInteger(value) || value < min || value > max)
          throw new Error("Invalid cron value: " + token);
        return value;
      };
      let lo, hi;
      if (range === "*" || range === "?") { lo = min; hi = max; }
      else if (range.includes("-")) {
        const [a, b] = range.split("-");
        lo = parseValue(a); hi = parseValue(b);
      } else {
        lo = parseValue(range);
        hi = stepText === undefined ? lo : max;
      }
      for (let v = lo; v <= hi; v += step) values.add(v);
    }
    return values;
  };
  const cronAliases = {
    "@yearly": "0 0 1 1 *", "@annually": "0 0 1 1 *", "@monthly": "0 0 1 * *",
    "@weekly": "0 0 * * 0", "@daily": "0 0 * * *", "@midnight": "0 0 * * *",
    "@hourly": "0 * * * *",
  };
  const monthNames = { JAN: 1, FEB: 2, MAR: 3, APR: 4, MAY: 5, JUN: 6,
    JUL: 7, AUG: 8, SEP: 9, OCT: 10, NOV: 11, DEC: 12 };
  const dowNames = { SUN: 0, MON: 1, TUE: 2, WED: 3, THU: 4, FRI: 5, SAT: 6 };
  const parseCron = (expression) => {
    const text = cronAliases[expression.trim().toLowerCase()] || expression.trim();
    const fields = text.split(/\s+/);
    if (fields.length !== 5 && fields.length !== 6)
      throw new Error("Invalid cron expression: " + expression);
    const hasSeconds = fields.length === 6;
    const f = hasSeconds ? fields : ["0", ...fields];
    return {
      seconds: cronField(f[0], 0, 59),
      minutes: cronField(f[1], 0, 59),
      hours: cronField(f[2], 0, 23),
      days: cronField(f[3], 1, 31),
      months: cronField(f[4], 1, 12, monthNames),
      weekdays: cronField(f[5], 0, 7, dowNames),
      dayRestricted: f[3] !== "*" && f[3] !== "?",
      weekdayRestricted: f[5] !== "*" && f[5] !== "?",
    };
  };
  const nextCronDate = (cron, from) => {
    // Search forward second-by-second with field skipping, up to ~5 years
    // (an impossible date such as Feb 31 never matches).
    let t = Math.floor(from.getTime() / 1000) * 1000 + 1000;
    const limit = t + 5 * 366 * 24 * 3600 * 1000;
    while (t < limit) {
      const d = new Date(t);
      if (!cron.months.has(d.getMonth() + 1)) {
        t = new Date(d.getFullYear(), d.getMonth() + 1, 1).getTime();
        continue;
      }
      const dayMatch = cron.days.has(d.getDate());
      const weekdayMatch = cron.weekdays.has(d.getDay()) ||
        (d.getDay() === 0 && cron.weekdays.has(7));
      // Standard cron: when both day fields are restricted, either matches.
      const dateMatch = cron.dayRestricted && cron.weekdayRestricted
        ? dayMatch || weekdayMatch
        : dayMatch && weekdayMatch;
      if (!dateMatch) {
        t = new Date(d.getFullYear(), d.getMonth(), d.getDate() + 1).getTime();
        continue;
      }
      if (!cron.hours.has(d.getHours())) {
        t = new Date(d.getFullYear(), d.getMonth(), d.getDate(), d.getHours() + 1).getTime();
        continue;
      }
      if (!cron.minutes.has(d.getMinutes())) {
        t += (60 - d.getSeconds()) * 1000;
        continue;
      }
      if (!cron.seconds.has(d.getSeconds())) { t += 1000; continue; }
      return d;
    }
    throw new Error("Cron expression has no occurrence within 5 years");
  };
  Schedule.cron = (expression) => {
    const cron = parseCron(expression);
    return makeSchedule((state) => {
      const now = Date.now();
      const from = new Date(Math.max(now, state || 0));
      const next = nextCronDate(cron, from);
      return { done: false, delay: Math.max(0, next.getTime() - now),
        output: next, state: next.getTime() };
    });
  };
  Schedule.fibonacci = (base) => makeSchedule((state) => {
    const a = state ? state.a : 1;
    const b = state ? state.b : 1;
    return { done: false, delay: durationMs(base) * a, output: a, state: { a: b, b: a + b } };
  });
  Schedule.linear = (base) => makeSchedule((state) => {
    const count = (state || 0) + 1;
    return { done: false, delay: durationMs(base) * count, output: count, state: count };
  });
  Schedule.fixed = (d) => makeSchedule((state) => {
    const interval = durationMs(d);
    const now = Date.now();
    const start = state && state.start !== undefined ? state.start : now;
    const count = (state && state.count) || 0;
    const target = start + interval * (count + 1);
    return { done: false, delay: Math.max(0, target - now),
      output: count + 1, state: { start, count: count + 1 } };
  });
  Schedule.elapsed = makeSchedule((state) => {
    const start = state || Date.now();
    return { done: false, delay: 0, output: Date.now() - start, state: start };
  });
  Schedule.duration = (d) => makeSchedule((state) => state
    ? { done: true, output: durationMs(d) }
    : { done: false, delay: durationMs(d), output: durationMs(d), state: true });
  Schedule.upTo = (opts) => dualSchedule((self) => makeSchedule((state, input) => {
    const limit = durationMs(opts && opts.duration !== undefined ? opts.duration : opts);
    const start = state && state.start !== undefined ? state.start : Date.now();
    if (Date.now() - start >= limit) return { done: true, output: undefined };
    const step = self.next(state && state.inner, input);
    return step.done ? step : { ...step, state: { start, inner: step.state } };
  }));
  Schedule.whileOutput = dualSchedule((self, pred) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done || pred(step.output) ? step : { done: true, output: step.output };
  }));
  Schedule.untilOutput = dualSchedule((self, pred) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done || !pred(step.output) ? step : { done: true, output: step.output };
  }));
  Schedule.tapInput = dualSchedule((self, fn) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done ? step : { ...step, tap: () => fn(input) };
  }));
  Schedule.tapOutput = dualSchedule((self, fn) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done ? step : { ...step, tap: () => fn(step.output) };
  }));
  Schedule.addDelay = dualSchedule((self, fn) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done ? step
      : { ...step, delay: step.delay +
          durationMs(fn({ input, output: step.output, duration: step.delay })) };
  }));
  Schedule.modifyDelay = dualSchedule((self, fn) => makeSchedule((state, input) => {
    const step = self.next(state, input);
    return step.done ? step
      : { ...step, delay: durationMs(fn({ input, output: step.output, duration: step.delay })) };
  }));
  Schedule.resetAfter = dualSchedule((self, d) => makeSchedule((state, input) => {
    const now = Date.now();
    const stale = state && now - state.at >= durationMs(d);
    const step = self.next(stale ? undefined : state && state.inner, input);
    return step.done ? step : { ...step, state: { inner: step.state, at: now } };
  }));
  Schedule.collectAll = dualSchedule((self) => makeSchedule((state, input) => {
    const step = self.next(state && state.inner, input);
    const outputs = [...((state && state.outputs) || []), step.output];
    return step.done
      ? { done: true, output: outputs }
      : { ...step, output: outputs, state: { inner: step.state, outputs } };
  }));
  Schedule.collectWhile = dualSchedule((self, pred) => makeSchedule((state, input) => {
    const step = self.next(state && state.inner, input);
    const outputs = [...((state && state.outputs) || [])];
    if (!step.done && pred(step.output)) outputs.push(step.output);
    return step.done || !pred(step.output)
      ? { done: true, output: outputs }
      : { ...step, output: outputs, state: { inner: step.state, outputs } };
  }));
  Schedule.min = (...args) => {
    if (Array.isArray(args[0])) return args[0].reduce((acc, s) => Schedule.min(acc, s));
    return dualSchedule((self, other) => makeSchedule((state, input) => {
    const a = self.next(state && state.a, input);
    const b = other.next(state && state.b, input);
    if (a.done || b.done) return { done: true, output: [a.output, b.output] };
    return { done: false, delay: Math.min(a.delay, b.delay),
      output: [a.output, b.output], state: { a: a.state, b: b.state } };
    }))(...args);
  };
  Schedule.max = (...args) => {
    if (Array.isArray(args[0])) return args[0].reduce((acc, s) => Schedule.max(acc, s));
    return dualSchedule((self, other) => makeSchedule((state, input) => {
    const a = self.next(state && state.a, input);
    const b = other.next(state && state.b, input);
    if (a.done && b.done) return { done: true, output: [a.output, b.output] };
    return { done: false,
      delay: Math.max(a.done ? 0 : a.delay, b.done ? 0 : b.delay),
      output: [a.output, b.output], state: { a: a.state, b: b.state } };
    }))(...args);
  };
  Schedule.both = Schedule.intersect;
  Schedule.either = Schedule.union;
  Schedule.setInputType = dualSchedule((self) => self);
  Schedule.delayed = (d) => Schedule.spaced(d);
  const toSchedule = (opts) => {
    if (isSchedule(opts)) return opts;
    if (typeof opts === "number") return Schedule.recurs(opts);
    if (opts && typeof opts === "object") {
      let schedule = opts.schedule || (opts.times !== undefined ? Schedule.recurs(opts.times) : Schedule.forever);
      if (opts.while) schedule = Schedule.whileInput(schedule, opts.while);
      if (opts.until) schedule = Schedule.untilInput(schedule, opts.until);
      return schedule;
    }
    return Schedule.forever;
  };
  // ---- Schema ----
  const isSchema = (v) => !!(v && v._schema);
  class SchemaError extends Error {
    constructor(message) { super(message); this._tag = "SchemaError"; this.name = "SchemaError"; }
  }
  const schemaError = (message) => new SchemaError(message);
  const typeName = (v) => v === null ? "null" : Array.isArray(v) ? "array" : typeof v;
  // decode and encode are distinct directions (Effect Schema codecs):
  // decode: Encoded -> Type, encode: Type -> Encoded.
  const makeSchema = (kind, decode, extra) => {
    const schema = Object.assign({
      _schema: true, kind, decode, encode: decode,
      pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); },
    }, extra || {});
    return schema;
  };
  const check = (pred, expected) => (v) => {
    if (!pred(v)) throw schemaError("Expected " + expected + ", actual " + typeName(v) + ": " + JSON.stringify(v));
    return v;
  };
  const fieldSchema = (field) => (field && field.schema) || field;
  // Struct field wrappers: optional (absent or undefined), optionalKey
  // (absent only), tag/default (absent decodes to the default).
  const structCodec = (fields, rest, make) => {
    const run = (direction) => (v) => {
      if (!v || typeof v !== "object" || Array.isArray(v))
        throw schemaError("Expected object, actual " + typeName(v));
      const out = {};
      for (const [key, field] of Object.entries(fields)) {
        const inner = fieldSchema(field);
        const hasKey = Object.prototype.hasOwnProperty.call(v, key);
        const present = hasKey && v[key] !== undefined;
        if (hasKey && v[key] === undefined && field && field._optionalKey && !field._optional)
          throw schemaError(key + ": Expected value, actual undefined");
        if (!present) {
          if (direction === "decode" && field && field._default !== undefined) {
            out[key] = typeof field._default === "function" ? field._default() : field._default;
            continue;
          }
          if (field && (field._optional || field._optionalKey || field._default !== undefined)) {
            if (direction === "decode" && field._optional && key in v) out[key] = undefined;
            continue;
          }
          if (direction === "encode" && field && field._encodingDefault !== undefined) {
            out[key] = typeof field._encodingDefault === "function"
              ? field._encodingDefault() : field._encodingDefault;
            continue;
          }
          throw schemaError("Missing key: " + key);
        }
        try { out[key] = inner[direction](v[key]); }
        catch (e) { throw schemaError(key + ": " + e.message); }
      }
      if (rest) {
        for (const [key, val] of Object.entries(v)) {
          if (key in fields) continue;
          try { out[key] = rest[direction](val); }
          catch (e) { throw schemaError(key + ": " + e.message); }
        }
      }
      return make ? make(out) : out;
    };
    return { decode: run("decode"), encode: run("encode") };
  };
  const filterSchema = (schema, pred, opts) => makeSchema(schema.kind, (v) => {
    const out = schema.decode(v);
    if (!pred(out)) throw schemaError((opts && opts.message) || "Filter failed");
    return out;
  }, { encode: (v) => {
    if (!pred(v)) throw schemaError((opts && opts.message) || "Filter failed");
    return schema.encode(v);
  }, schema });
  const makeFilter = (pred, opts) => (schema) => filterSchema(schema, pred, opts);
  const checkFilter = (pred, message) => makeFilter(pred, { message });
  const classSchema = (id, fields, tag, isError) => {
    // _tag is a literal field with a decoding default of the tag.
    const effectiveFields = tag
      ? { _tag: Object.assign(makeSchema("literal", check((v) => v === tag, JSON.stringify(tag))),
          { _default: tag, schema: makeSchema("literal", check((v) => v === tag, JSON.stringify(tag))) }),
          ...fields }
      : fields;
    const effCodec = structCodec(effectiveFields, null, null);
    const Base = isError ? Error : Object;
    class Klass extends Base {
      constructor(props) {
        const decoded = effCodec.decode(props || {});
        if (isError) super(decoded.message || tag || id);
        else super();
        Object.assign(this, decoded);
        if (isError) { this.name = tag || id; this._tag = decoded._tag || tag || id; }
      }
      static decode(v) { return new Klass(v); }
      static encode(v) { return effCodec.encode(v); }
    }
    Klass._schema = true;
    Klass.kind = isError ? "taggedError" : "class";
    Klass.identifier = id;
    Klass.fields = effectiveFields;
    Klass.decode = function (v) { return v instanceof this ? v : new this(v); };
    Klass.encode = (v) => effCodec.encode(v);
    Klass.pipe = (...fns) => fns.reduce((acc, fn) => fn(acc), Klass);
    return Klass;
  };
  const Schema = {
    SchemaError,
    isSchemaError: (v) => v instanceof SchemaError || !!(v && v._tag === "SchemaError"),
    String: makeSchema("string", check((v) => typeof v === "string", "string")),
    Number: makeSchema("number", check((v) => typeof v === "number" && !Number.isNaN(v), "number")),
    Finite: makeSchema("number", check((v) => typeof v === "number" && Number.isFinite(v), "finite number")),
    Int: makeSchema("number", check((v) => Number.isInteger(v), "integer")),
    Boolean: makeSchema("boolean", check((v) => typeof v === "boolean", "boolean")),
    BigInt: makeSchema("bigint", check((v) => typeof v === "bigint", "bigint")),
    Symbol: makeSchema("symbol", check((v) => typeof v === "symbol", "symbol")),
    Unknown: makeSchema("unknown", (v) => v),
    Any: makeSchema("unknown", (v) => v),
    Never: makeSchema("never", (v) => { throw schemaError("Expected never, actual " + JSON.stringify(v)); }),
    Defect: makeSchema("defect", (v) => v),
    Void: makeSchema("void", (v) => { if (v !== undefined) throw schemaError("Expected void"); return v; }),
    Null: makeSchema("null", check((v) => v === null, "null")),
    Undefined: makeSchema("undefined", check((v) => v === undefined, "undefined")),
    Json: makeSchema("json", (v) => { JSON.stringify(v); return v; }),
    ObjectKeyword: makeSchema("object", check((v) => v !== null && typeof v === "object", "object")),
    Literal: (...values) => makeSchema("literal", (v) => {
      if (!values.includes(v)) throw schemaError("Expected " + values.map((x) => JSON.stringify(x)).join(" | ") + ", actual " + JSON.stringify(v));
      return v;
    }, { values }),
    Literals: (values) => Schema.Literal(...values),
    tag: (value) => Object.assign(
      makeSchema("literal", check((v) => v === value, JSON.stringify(value)), { values: [value] }),
      { _default: value }),
    Struct: (fields) => {
      const codec = structCodec(fields, null, null);
      return makeSchema("struct", codec.decode, { encode: codec.encode, fields });
    },
    StructWithRest: (fields, rest) => {
      const codec = structCodec(fields, fieldSchema(rest.valueSchema || rest), null);
      return makeSchema("struct", codec.decode, { encode: codec.encode, fields, rest });
    },
    Array: (item) => makeSchema("array", (v) => {
      if (!Array.isArray(v)) throw schemaError("Expected array, actual " + typeName(v));
      return v.map((x, i) => { try { return item.decode(x); } catch (e) { throw schemaError("[" + i + "]: " + e.message); } });
    }, { encode: (v) => {
      if (!Array.isArray(v)) throw schemaError("Expected array, actual " + typeName(v));
      return v.map((x, i) => { try { return item.encode(x); } catch (e) { throw schemaError("[" + i + "]: " + e.message); } });
    }, item }),
    NonEmptyArray: (item) => filterSchema(Schema.Array(item), (v) => v.length > 0,
      { message: "Expected a non-empty array" }),
    Record: (keySchema, valueSchema) => {
      const run = (direction) => (v) => {
        if (!v || typeof v !== "object" || Array.isArray(v)) throw schemaError("Expected record");
        const out = {};
        for (const [k, val] of Object.entries(v)) {
          keySchema[direction](k);
          try { out[k] = valueSchema[direction](val); }
          catch (e) { throw schemaError(k + ": " + e.message); }
        }
        return out;
      };
      return makeSchema("record", run("decode"), { encode: run("encode"), valueSchema });
    },
    Union: (...members) => {
      const flat = members.flat();
      const run = (direction) => (v) => {
        let last;
        for (const member of flat) { try { return member[direction](v); } catch (e) { last = e; } }
        throw schemaError("Expected union member: " + (last ? last.message : ""));
      };
      return makeSchema("union", run("decode"), { encode: run("encode"), members: flat });
    },
    optional: (schema) => isSchema(schema)
      ? Object.assign(makeSchema("optional", (v) => v === undefined ? undefined : schema.decode(v),
          { encode: (v) => v === undefined ? undefined : schema.encode(v), schema }),
          { _optional: true })
      : (s) => Schema.optional(s),
    optionalKey: (schema) => isSchema(schema)
      ? Object.assign(makeSchema("optional", (v) => schema.decode(v),
          { encode: (v) => schema.encode(v), schema }), { _optionalKey: true })
      : (s) => Schema.optionalKey(s),
    optionalWith: (schema, opts) => {
      const wrapped = opts && opts.exact ? Schema.optionalKey(schema) : Schema.optional(schema);
      if (opts && opts.default !== undefined) wrapped._default = opts.default;
      if (opts && opts.nullable) return Schema.NullOr(wrapped);
      return wrapped;
    },
    NullOr: (schema) => Schema.Union(Schema.Null, schema),
    UndefinedOr: (schema) => Schema.Union(Schema.Undefined, schema),
    Tuple: (...items) => {
      const run = (direction) => (v) => {
        if (!Array.isArray(v) || v.length !== items.length)
          throw schemaError("Expected tuple of " + items.length);
        return items.map((item, i) => item[direction](v[i]));
      };
      return makeSchema("tuple", run("decode"), { encode: run("encode"), items });
    },
    filter: (pred, opts) => makeFilter(pred, opts),
    makeFilter,
    check: (pred, opts) => makeFilter(pred, opts),
    int: () => checkFilter((v) => Number.isInteger(v), "Expected integer"),
    isInt: () => checkFilter((v) => Number.isInteger(v), "Expected integer"),
    minLength: (n) => checkFilter((v) => v.length >= n, "Expected length >= " + n),
    isMinLength: (n) => checkFilter((v) => v.length >= n, "Expected length >= " + n),
    maxLength: (n) => checkFilter((v) => v.length <= n, "Expected length <= " + n),
    isMaxLength: (n) => checkFilter((v) => v.length <= n, "Expected length <= " + n),
    pattern: (re) => checkFilter((v) => re.test(v), "Expected pattern " + re),
    isPattern: (re) => checkFilter((v) => re.test(v), "Expected pattern " + re),
    greaterThanOrEqualTo: (n) => checkFilter((v) => v >= n, "Expected >= " + n),
    isGreaterThanOrEqualTo: (n) => checkFilter((v) => v >= n, "Expected >= " + n),
    lessThanOrEqualTo: (n) => checkFilter((v) => v <= n, "Expected <= " + n),
    isLessThanOrEqualTo: (n) => checkFilter((v) => v <= n, "Expected <= " + n),
    isGreaterThan: (n) => checkFilter((v) => v > n, "Expected > " + n),
    isLessThan: (n) => checkFilter((v) => v < n, "Expected < " + n),
    isBetween: (min, max, opts) => checkFilter((v) =>
      (opts && opts.exclusiveMin ? v > min : v >= min) &&
      (opts && opts.exclusiveMax ? v < max : v <= max),
      "Expected between " + min + " and " + max),
    isNonEmpty: () => checkFilter((v) => v.length > 0, "Expected non-empty"),
    isStartingWith: (prefix) => checkFilter((v) => v.startsWith(prefix), "Expected starting with " + JSON.stringify(prefix)),
    isEndingWith: (suffix) => checkFilter((v) => v.endsWith(suffix), "Expected ending with " + JSON.stringify(suffix)),
    isIncludes: (part) => checkFilter((v) => v.includes(part), "Expected including " + JSON.stringify(part)),
    isUUID: () => checkFilter(
      (v) => /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(v),
      "Expected UUID"),
    NonEmptyString: null,
    Trim: null,
    brand: (name) => (schema) => Object.assign(
      makeSchema(schema.kind, (v) => schema.decode(v), { encode: (v) => schema.encode(v), schema, brand: name }),
      {}),
    mutable: (schema) => schema,
    readonly: (schema) => schema,
    annotations: (ann) => (schema) => Object.assign(
      makeSchema(schema.kind, schema.decode, { encode: schema.encode, schema, annotations: ann }),
      schema.fields ? { fields: schema.fields } : {}),
    annotate: (ann) => Schema.annotations(ann),
    declare: (fn) => makeSchema("declare", (v) => {
      if (!fn(v)) throw schemaError("Expected declared type, actual " + JSON.stringify(v));
      return v;
    }),
    suspend: (fn) => makeSchema("suspend", (v) => fn().decode(v),
      { encode: (v) => fn().encode(v) }),
    transform: (from, to, opts) => makeSchema("transform",
      (v) => opts.decode(from.decode(v)),
      { encode: (v) => from.encode(opts.encode(to.decode(v))) }),
    decodeTo: (to, opts) => (from) => Schema.transform(from, to, opts),
    transformOrFail: (from, to, opts) => Schema.transform(from, to, opts),
    withDecodingDefault: (value) => (schema) => Object.assign(
      makeSchema(schema.kind, (v) => v === undefined
        ? (typeof value === "function" ? value() : value) : schema.decode(v),
        { encode: (v) => schema.encode(v), schema }),
      { _default: value, _optional: true }),
    withEncodingDefault: (value) => (schema) => Object.assign(
      makeSchema(schema.kind, (v) => schema.decode(v),
        { encode: (v) => v === undefined
          ? (typeof value === "function" ? value() : value) : schema.encode(v), schema }),
      { _encodingDefault: value, _optional: true }),
    catchDecoding: (fn) => (schema) => makeSchema(schema.kind, (v) => {
      try { return schema.decode(v); }
      catch (e) { return fn(e, v); }
    }, { encode: (v) => schema.encode(v), schema }),
    NumberFromString: null,
    IntFromString: null,
    BooleanFromString: null,
    BigIntFromString: null,
    DateFromString: null,
    Date: null,
    Uint8Array: null,
    Uint8ArrayFromBase64: null,
    DurationFromString: null,
    TemplateLiteral: (...parts) => {
      let pattern = "^";
      for (const part of parts) {
        if (typeof part === "string") pattern += part.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
        else if (part && part.kind === "number") pattern += "-?\\d+(?:\\.\\d+)?";
        else if (part && part.values) pattern += "(?:" + part.values.join("|") + ")";
        else pattern += ".+?";
      }
      const re = new RegExp(pattern + "$");
      return makeSchema("string", check((v) => typeof v === "string" && re.test(v), "template literal"));
    },
    Class: function () {
      // Schema.Class<Self>()("id", fields) and Schema.Class("id", fields)
      if (typeof arguments[0] === "string") return classSchema(arguments[0], arguments[1] || {}, null, false);
      return (id, fields) => classSchema(id, fields || {}, null, false);
    },
    TaggedClass: function () {
      if (typeof arguments[0] === "string")
        return classSchema(arguments[0], arguments[2] || {}, arguments[1], false);
      return (id, tag, fields) => classSchema(id, fields || {}, tag, false);
    },
    TaggedStruct: (tag, fields) => Schema.Struct({ _tag: Schema.tag(tag), ...fields }),
    TaggedError: function () {
      // Schema.TaggedError<Self>()("id", fields?) or
      // Schema.TaggedError<Self>("id")("Tag", fields)
      const make = (id, tag, fields) => classSchema(id, fields || {}, tag, true);
      if (typeof arguments[0] === "string") {
        const id = arguments[0];
        if (arguments[1] && typeof arguments[1] === "object") return make(id, id, arguments[1]);
        return (tag, fields) => make(id, tag, fields);
      }
      return (id, fields) => make(id, id, fields);
    },
    Enums: (obj) => Schema.Literal(...Object.values(obj)),
    isSchema,
    is: (schema) => (v) => { try { schema.decode(v); return true; } catch { return false; } },
    decodeUnknownSync: (schema) => (v) => schema.decode(v),
    encodeSync: (schema) => (v) => schema.encode(v),
    decodeUnknownEffect: (schema) => (v) => eff(async () => schema.decode(v)),
    encodeUnknownEffect: (schema) => (v) => eff(async () => schema.encode(v)),
    decodeEffect: (schema) => (v) => eff(async () => schema.decode(v)),
    encodeEffect: (schema) => (v) => eff(async () => schema.encode(v)),
    decodeUnknownOption: (schema) => (v) => {
      try { return { _tag: "Some", value: schema.decode(v) }; } catch { return { _tag: "None" }; }
    },
    decodeUnknownResult: (schema) => (v) => {
      try { return { _tag: "Success", value: schema.decode(v) }; }
      catch (e) { return { _tag: "Failure", cause: e }; }
    },
    decodeUnknownPromise: (schema) => async (v) => schema.decode(v),
    encodePromise: (schema) => async (v) => schema.encode(v),
    fromJsonString: (schema) => makeSchema("jsonString", (v) => {
      if (typeof v !== "string") throw schemaError("Expected JSON string");
      let parsed;
      try { parsed = JSON.parse(v); } catch { throw schemaError("Expected JSON string"); }
      return schema.decode(parsed);
    }, { encode: (v) => JSON.stringify(schema.encode(v)), schema }),
    toType: (schema) => schema,
    toEncoded: (schema) => schema,
    toCodecJson: (schema) => makeSchema("json", (v) => schema.decode(v),
      { encode: (v) => schema.encode(v), schema }),
    toStandardSchemaV1: (schema) => ({
      "~standard": {
        version: 1, vendor: "effect",
        validate: (v) => {
          try { return { value: schema.decode(v) }; }
          catch (e) { return { issues: [{ message: e.message }] }; }
        },
      },
    }),
    toJsonSchemaDocument: (schema) => ({ schema: jsonSchemaOf(schema), definitions: {} }),
    toTaggedUnion: (tagField) => (schema) => {
      const members = schema.members || [schema];
      const tagged = makeSchema("union", schema.decode, { encode: schema.encode, members });
      tagged.cases = {};
      for (const member of members) {
        const field = member.fields && member.fields[tagField || "_tag"];
        const value = field && (field._default !== undefined ? field._default
          : field.values && field.values[0]);
        if (value !== undefined) tagged.cases[value] = member;
      }
      tagged.match = (value, cases) => {
        const fn = cases[value[tagField || "_tag"]];
        if (!fn) throw schemaError("No case for tag " + value[tagField || "_tag"]);
        return fn(value);
      };
      tagged.is = (tag) => (value) => value && value[tagField || "_tag"] === tag;
      return tagged;
    },
  };
  Schema.NonEmptyString = filterSchema(Schema.String, (v) => v.length > 0,
    { message: "Expected a non-empty string" });
  Schema.Trim = makeSchema("string", (v) => Schema.String.decode(v).trim(),
    { encode: (v) => Schema.String.decode(v).trim() });
  Schema.NumberFromString = makeSchema("number", (v) => {
    if (typeof v !== "string" || v.trim() === "" || Number.isNaN(Number(v)))
      throw schemaError("Expected number string, actual " + JSON.stringify(v));
    return Number(v);
  }, { encode: (v) => String(Schema.Number.decode(v)) });
  Schema.IntFromString = makeSchema("number", (v) => {
    const n = Schema.NumberFromString.decode(v);
    if (!Number.isInteger(n)) throw schemaError("Expected integer string, actual " + JSON.stringify(v));
    return n;
  }, { encode: (v) => String(Schema.Int.decode(v)) });
  Schema.BooleanFromString = makeSchema("boolean", (v) => {
    if (v === "true") return true;
    if (v === "false") return false;
    throw schemaError("Expected boolean string, actual " + JSON.stringify(v));
  }, { encode: (v) => String(Schema.Boolean.decode(v)) });
  Schema.BigIntFromString = makeSchema("bigint", (v) => {
    try { return BigInt(v); } catch { throw schemaError("Expected bigint string, actual " + JSON.stringify(v)); }
  }, { encode: (v) => String(v) });
  Schema.Date = makeSchema("date", (v) => {
    const d = v instanceof Date ? v : new Date(v);
    if (Number.isNaN(d.getTime())) throw schemaError("Expected date, actual " + JSON.stringify(v));
    return d;
  }, { encode: (v) => (v instanceof Date ? v : new Date(v)).getTime() });
  Schema.DateFromString = makeSchema("date", (v) => {
    if (typeof v !== "string") throw schemaError("Expected date string");
    const d = new Date(v);
    if (Number.isNaN(d.getTime())) throw schemaError("Expected date string, actual " + JSON.stringify(v));
    return d;
  }, { encode: (v) => (v instanceof Date ? v : new Date(v)).toISOString() });
  Schema.Uint8Array = makeSchema("uint8array",
    check((v) => v instanceof Uint8Array, "Uint8Array"));
  const bytesToBase64 = (bytes) => {
    let binary = "";
    for (let i = 0; i < bytes.length; i += 0x8000)
      binary += String.fromCharCode(...bytes.subarray(i, i + 0x8000));
    return btoa(binary);
  };
  const base64ToBytes = (text) => {
    const binary = atob(text);
    const bytes = new Uint8Array(binary.length);
    for (let i = 0; i < binary.length; i++) bytes[i] = binary.charCodeAt(i);
    return bytes;
  };
  Schema.Uint8ArrayFromBase64 = makeSchema("uint8array", (v) => {
    if (typeof v !== "string") throw schemaError("Expected base64 string");
    try { return base64ToBytes(v); }
    catch { throw schemaError("Expected base64 string, actual " + JSON.stringify(v)); }
  }, { encode: (v) => bytesToBase64(v) });
  Schema.DurationFromString = makeSchema("duration", (v) => {
    if (typeof v !== "string") throw schemaError("Expected duration string");
    return { _tag: "Millis", millis: durationMs(v) };
  }, { encode: (v) => durationMs(v) + "ms" });
  Schema.JsonObject = Schema.Record(Schema.String, Schema.Json);
  Schema.JsonArray = Schema.Array(Schema.Json);
  function jsonSchemaOf(schema) {
    if (!isSchema(schema)) return {};
    const inner = fieldSchema(schema);
    switch (inner.kind) {
      case "string": return { type: "string" };
      case "number": return { type: "number" };
      case "boolean": return { type: "boolean" };
      case "null": return { type: "null" };
      case "literal": return inner.values && inner.values.length === 1
        ? { const: inner.values[0] } : { enum: inner.values || [] };
      case "array": return { type: "array", items: jsonSchemaOf(inner.item) };
      case "tuple": return { type: "array", prefixItems: (inner.items || []).map(jsonSchemaOf) };
      case "record": return { type: "object", additionalProperties: jsonSchemaOf(inner.valueSchema) };
      case "union": return { anyOf: (inner.members || []).map(jsonSchemaOf) };
      case "struct": case "class": case "taggedError": {
        const properties = {};
        const required = [];
        for (const [key, field] of Object.entries(inner.fields || {})) {
          properties[key] = jsonSchemaOf(fieldSchema(field));
          if (!(field._optional || field._optionalKey || field._default !== undefined))
            required.push(key);
        }
        return { type: "object", properties, required, additionalProperties: false };
      }
      case "optional": return jsonSchemaOf(inner.schema);
      default: return inner.schema ? jsonSchemaOf(inner.schema) : {};
    }
  }
  Schema.decodeSync = Schema.decodeUnknownSync;
  Schema.encodeUnknownSync = Schema.encodeSync;
  // Value-schema validation for RPC (core/src/rpc.ts parse/encode):
  // Effect Schema, Standard Schema (~standard), or JSON Schema.
  const validateJsonSchema = (schema, value, path) => {
    if (!schema || typeof schema !== "object") return value;
    const fail = (msg) => { throw schemaError((path ? path + ": " : "") + msg); };
    if (schema.const !== undefined && value !== schema.const) fail("Expected " + JSON.stringify(schema.const));
    if (Array.isArray(schema.enum) && !schema.enum.includes(value)) fail("Expected one of " + JSON.stringify(schema.enum));
    if (Array.isArray(schema.anyOf)) {
      if (!schema.anyOf.some((s) => { try { validateJsonSchema(s, value, path); return true; } catch { return false; } }))
        fail("Expected anyOf match");
    }
    if (Array.isArray(schema.oneOf)) {
      const matches = schema.oneOf.filter((s) => { try { validateJsonSchema(s, value, path); return true; } catch { return false; } });
      if (matches.length !== 1) fail("Expected oneOf match");
    }
    if (Array.isArray(schema.allOf)) for (const s of schema.allOf) validateJsonSchema(s, value, path);
    const types = schema.type === undefined ? null : (Array.isArray(schema.type) ? schema.type : [schema.type]);
    if (types) {
      const ok = types.some((t) =>
        t === "object" ? (value !== null && typeof value === "object" && !Array.isArray(value)) :
        t === "array" ? Array.isArray(value) :
        t === "integer" ? Number.isInteger(value) :
        t === "number" ? (typeof value === "number" && !Number.isNaN(value)) :
        t === "null" ? value === null :
        typeof value === t);
      if (!ok) fail("Expected " + types.join(" | ") + ", actual " + typeName(value));
    }
    if (typeof value === "number") {
      if (schema.minimum !== undefined && value < schema.minimum) fail("Expected >= " + schema.minimum);
      if (schema.maximum !== undefined && value > schema.maximum) fail("Expected <= " + schema.maximum);
      if (schema.exclusiveMinimum !== undefined && value <= schema.exclusiveMinimum) fail("Expected > " + schema.exclusiveMinimum);
      if (schema.exclusiveMaximum !== undefined && value >= schema.exclusiveMaximum) fail("Expected < " + schema.exclusiveMaximum);
    }
    if (typeof value === "string") {
      if (schema.minLength !== undefined && value.length < schema.minLength) fail("Expected length >= " + schema.minLength);
      if (schema.maxLength !== undefined && value.length > schema.maxLength) fail("Expected length <= " + schema.maxLength);
      if (schema.pattern && !(new RegExp(schema.pattern)).test(value)) fail("Expected pattern " + schema.pattern);
    }
    if (Array.isArray(value)) {
      if (schema.minItems !== undefined && value.length < schema.minItems) fail("Expected at least " + schema.minItems + " items");
      if (schema.maxItems !== undefined && value.length > schema.maxItems) fail("Expected at most " + schema.maxItems + " items");
      if (schema.items) value.forEach((item, i) => validateJsonSchema(schema.items, item, (path || "") + "[" + i + "]"));
    }
    if (value && typeof value === "object" && !Array.isArray(value)) {
      for (const key of schema.required || [])
        if (value[key] === undefined) fail("Missing key: " + key);
      for (const [key, sub] of Object.entries(schema.properties || {}))
        if (value[key] !== undefined) validateJsonSchema(sub, value[key], path ? path + "." + key : key);
      if (schema.additionalProperties === false)
        for (const key of Object.keys(value))
          if (!(schema.properties && key in schema.properties)) fail("Unexpected key: " + key);
      else if (schema.additionalProperties && typeof schema.additionalProperties === "object")
        for (const [key, val] of Object.entries(value))
          if (!(schema.properties && key in schema.properties))
            validateJsonSchema(schema.additionalProperties, val, path ? path + "." + key : key);
    }
    return value;
  };
  const parseValueSchema = async (schema, value) => {
    if (schema === undefined || schema === null) return value;
    if (isSchema(schema)) return schema.decode(value);
    if (typeof schema === "object" && schema["~standard"]) {
      const result = await schema["~standard"].validate(value);
      if (result.issues) throw schemaError(result.issues.map((issue) => issue.message).join("\n"));
      return result.value;
    }
    return validateJsonSchema(schema, value, "");
  };
  const encodeValueSchema = async (schema, value) => {
    if (isSchema(schema)) return schema.encode(value);
    return parseValueSchema(schema, value);
  };
  const readValueSchema = async (schema, value) =>
    isSchema(schema) ? schema.decode(value) : value;
  // ---- Stream ----
  class StreamImpl {
    constructor(make) { this._make = make; }
    pipe(...fns) { return fns.reduce((a, f) => f(a), this); }
    [Symbol.asyncIterator]() { return this._make(normalizeEnv(null)); }
  }
  const isStream = (v) => v instanceof StreamImpl;
  const dualStream = (fn, dataFirstArity) => function (...args) {
    if (args.length >= (dataFirstArity || fn.length) && isStream(args[0])) return fn(...args);
    return (self) => fn(self, ...args);
  };
  const Stream = {
    isStream,
    empty: new StreamImpl(async function* () {}),
    never: new StreamImpl(() => ({ next: () => new Promise(() => {}), return: async () => ({ done: true }) })),
    succeed: (v) => new StreamImpl(async function* () { yield v; }),
    fail: (e) => new StreamImpl(async function* () { throw e; }),
    fromIterable: (items) => new StreamImpl(async function* () { for (const item of items) yield item; }),
    make: (...items) => Stream.fromIterable(items),
    fromAsyncIterable: (iterable) => new StreamImpl((env) => {
      const iterator = iterable[Symbol.asyncIterator]();
      return iterator;
    }),
    fromEffect: (effect) => new StreamImpl(async function* (env) { yield await runEff(effect, env); }),
    map: dualStream((self, fn) => new StreamImpl(async function* (env) {
      for await (const item of self._make(env)) yield fn(item);
    })),
    filter: dualStream((self, pred) => new StreamImpl(async function* (env) {
      for await (const item of self._make(env)) if (pred(item)) yield item;
    })),
    take: dualStream((self, n) => new StreamImpl(async function* (env) {
      let count = 0;
      if (n <= 0) return;
      for await (const item of self._make(env)) { yield item; if (++count >= n) break; }
    })),
    drop: dualStream((self, n) => new StreamImpl(async function* (env) {
      let count = 0;
      for await (const item of self._make(env)) if (++count > n) yield item;
    })),
    scan: dualStream((self, initial, fn) => new StreamImpl(async function* (env) {
      let acc = initial;
      yield acc;
      for await (const item of self._make(env)) { acc = fn(acc, item); yield acc; }
    })),
    mapEffect: dualStream((self, fn) => new StreamImpl(async function* (env) {
      for await (const item of self._make(env)) yield await runEff(fn(item), env);
    })),
    flatMap: dualStream((self, fn) => new StreamImpl(async function* (env) {
      for await (const item of self._make(env)) {
        const inner = fn(item);
        for await (const value of (isStream(inner) ? inner._make(env) : inner)) yield value;
      }
    })),
    tap: dualStream((self, fn) => new StreamImpl(async function* (env) {
      for await (const item of self._make(env)) { await runEff(fn(item), env); yield item; }
    })),
    catchAll: dualStream((self, fn) => new StreamImpl(async function* (env) {
      try { for await (const item of self._make(env)) yield item; }
      catch (e) {
        if (isInterrupted(e)) throw e;
        const inner = fn(e);
        for await (const value of (isStream(inner) ? inner._make(env) : inner)) yield value;
      }
    })),
    runCollect: dualStream((self) => eff(async (env) => {
      const out = [];
      for await (const item of self._make(env)) out.push(item);
      return out;
    })),
    runDrain: dualStream((self) => eff(async (env) => {
      for await (const _ of self._make(env)) {}
    })),
    runForEach: dualStream((self, fn) => eff(async (env) => {
      for await (const item of self._make(env)) await runEff(fn(item), env);
    })),
    provideService: dualStream((self, tag, impl) => new StreamImpl((env) =>
      self._make(childEnv(env, { context: Context.add(env.context, tag, impl) })))),
    provide: dualStream((self, layer) => new StreamImpl(async function* (env) {
      const provided = isLayer(layer) ? await layer.build(env) : layer;
      for await (const item of self._make(childEnv(env, { context: Context.merge(env.context, provided) }))) yield item;
    })),
  };
  // ---- Stream: concurrency, backpressure, remaining operators ----
  // Pull-based async generators are inherently backpressured; buffer
  // decouples producer and consumer with a bounded queue (the producer
  // pauses while the queue is full), and merge pulls concurrently.
  const streamFrom = (make) => new StreamImpl(make);
  Stream.concat = dualStream((self, other) => streamFrom(async function* (env) {
    for await (const item of self._make(env)) yield item;
    for await (const item of other._make(env)) yield item;
  }));
  Stream.merge = dualStream((self, other, opts) => Stream.mergeAll([self, other], opts), 2);
  Stream.mergeAll = (streams, opts) => streamFrom(async function* (env) {
    const iterators = streams.map((s) => s._make(env));
    const pending = new Map();
    const pull = (i) => {
      if (!pending.has(i))
        pending.set(i, iterators[i].next().then(
          (result) => ({ i, result }), (error) => ({ i, error })));
      return pending.get(i);
    };
    try {
      let active = iterators.length;
      while (active > 0) {
        const { i, result, error } = await Promise.race(
          iterators.map((_, idx) => pending.has(idx) || iterators[idx] ? pull(idx) : null)
            .filter(Boolean));
        pending.delete(i);
        if (error) throw error;
        if (result.done) { iterators[i] = null; active--; continue; }
        yield result.value;
      }
    } finally {
      for (const it of iterators) if (it && it.return) await it.return().catch(() => {});
    }
  });
  Stream.zip = dualStream((self, other) => Stream.zipWith(self, other, (a, b) => [a, b]));
  Stream.zipWith = dualStream((self, other, fn) => streamFrom(async function* (env) {
    const a = self._make(env);
    const b = other._make(env);
    try {
      while (true) {
        const [ra, rb] = await Promise.all([a.next(), b.next()]);
        if (ra.done || rb.done) break;
        yield fn(ra.value, rb.value);
      }
    } finally {
      if (a.return) await a.return().catch(() => {});
      if (b.return) await b.return().catch(() => {});
    }
  }));
  Stream.interleave = dualStream((self, other) => streamFrom(async function* (env) {
    const a = self._make(env);
    const b = other._make(env);
    let aDone = false, bDone = false;
    while (!aDone || !bDone) {
      if (!aDone) { const r = await a.next(); if (r.done) aDone = true; else yield r.value; }
      if (!bDone) { const r = await b.next(); if (r.done) bDone = true; else yield r.value; }
    }
  }));
  Stream.buffer = dualStream((self, opts) => streamFrom(async function* (env) {
    const capacity = typeof opts === "number" ? opts
      : opts && opts.capacity !== undefined ? opts.capacity : 16;
    const queue = [];
    let done = false, failure = null, wakeConsumer = null, wakeProducer = null;
    const iterator = self._make(env);
    const producer = (async () => {
      try {
        while (true) {
          const result = await iterator.next();
          if (result.done) break;
          while (queue.length >= capacity && !done)
            await new Promise((resolve) => { wakeProducer = resolve; });
          if (done) break;
          queue.push(result.value);
          if (wakeConsumer) { wakeConsumer(); wakeConsumer = null; }
        }
      } catch (e) { failure = e; }
      done = true;
      if (wakeConsumer) { wakeConsumer(); wakeConsumer = null; }
    })();
    producer.catch(() => {});
    try {
      while (true) {
        while (queue.length === 0 && !done)
          await new Promise((resolve) => { wakeConsumer = resolve; });
        if (queue.length > 0) {
          const value = queue.shift();
          if (wakeProducer) { wakeProducer(); wakeProducer = null; }
          yield value;
          continue;
        }
        if (failure) throw failure;
        break;
      }
    } finally {
      done = true;
      if (wakeProducer) wakeProducer();
      if (iterator.return) await iterator.return().catch(() => {});
    }
  }));
  Stream.mapEffect = dualStream((self, fn, opts) => {
    const concurrency = opts && opts.concurrency;
    if (!concurrency || concurrency === 1)
      return streamFrom(async function* (env) {
        for await (const item of self._make(env)) yield await runEff(fn(item), env);
      });
    const limit = concurrency === "unbounded" ? Infinity : concurrency;
    return streamFrom(async function* (env) {
      const iterator = self._make(env);
      const window = [];
      let exhausted = false;
      try {
        while (true) {
          while (!exhausted && window.length < limit) {
            const result = await iterator.next();
            if (result.done) { exhausted = true; break; }
            const promise = runEff(fn(result.value), env);
            promise.catch(() => {});
            window.push(promise);
          }
          if (window.length === 0) break;
          yield await window.shift();
        }
      } finally {
        if (iterator.return) await iterator.return().catch(() => {});
      }
    });
  }, 2);
  Stream.flatMap = dualStream((self, fn, opts) => {
    const concurrency = opts && opts.concurrency;
    if (!concurrency || concurrency === 1)
      return streamFrom(async function* (env) {
        for await (const item of self._make(env)) {
          const inner = fn(item);
          for await (const value of (isStream(inner) ? inner._make(env) : inner)) yield value;
        }
      });
    return streamFrom(async function* (env) {
      const inners = [];
      for await (const item of self._make(env)) inners.push(fn(item));
      for await (const value of Stream.mergeAll(inners)._make(env)) yield value;
    });
  }, 2);
  Stream.filterEffect = dualStream((self, pred) => streamFrom(async function* (env) {
    for await (const item of self._make(env))
      if (await runEff(pred(item), env)) yield item;
  }));
  Stream.takeWhile = dualStream((self, pred) => streamFrom(async function* (env) {
    for await (const item of self._make(env)) {
      if (!pred(item)) break;
      yield item;
    }
  }));
  Stream.dropWhile = dualStream((self, pred) => streamFrom(async function* (env) {
    let dropping = true;
    for await (const item of self._make(env)) {
      if (dropping && pred(item)) continue;
      dropping = false;
      yield item;
    }
  }));
  Stream.takeUntil = dualStream((self, pred) => streamFrom(async function* (env) {
    for await (const item of self._make(env)) {
      yield item;
      if (pred(item)) break;
    }
  }));
  Stream.mapError = dualStream((self, fn) => streamFrom(async function* (env) {
    try { for await (const item of self._make(env)) yield item; }
    catch (e) { if (isInterrupted(e)) throw e; throw fn(e); }
  }));
  Stream.catchTag = dualStream((self, tag, fn) => streamFrom(async function* (env) {
    try { for await (const item of self._make(env)) yield item; }
    catch (e) {
      if (isInterrupted(e) || !e || e._tag !== tag) throw e;
      const inner = fn(e);
      for await (const value of (isStream(inner) ? inner._make(env) : inner)) yield value;
    }
  }));
  Stream.ensuring = dualStream((self, fin) => streamFrom(async function* (env) {
    try { for await (const item of self._make(env)) yield item; }
    finally {
      await runEff(typeof fin === "function" ? fin() : fin,
        childEnv(env, { uninterruptible: true })).catch(() => {});
    }
  }));
  Stream.onEnd = dualStream((self, fn) => streamFrom(async function* (env) {
    for await (const item of self._make(env)) yield item;
    await runEff(typeof fn === "function" ? fn() : fn, env);
  }));
  Stream.onStart = dualStream((self, fn) => streamFrom(async function* (env) {
    await runEff(typeof fn === "function" ? fn() : fn, env);
    for await (const item of self._make(env)) yield item;
  }));
  Stream.interruptWhen = dualStream((self, effect) => streamFrom(async function* (env) {
    const iterator = self._make(env);
    const signal = runEff(effect, env).then(() => ({ interrupted: true }));
    signal.catch(() => {});
    try {
      while (true) {
        const result = await Promise.race([
          iterator.next().then((r) => ({ next: r })), signal]);
        if (result.interrupted) break;
        if (result.next.done) break;
        yield result.next.value;
      }
    } finally {
      if (iterator.return) await iterator.return().catch(() => {});
    }
  }));
  Stream.unwrap = (effect) => streamFrom(async function* (env) {
    const inner = await runEff(effect, env);
    for await (const item of inner._make(env)) yield item;
  });
  Stream.suspend = (fn) => streamFrom(async function* (env) {
    for await (const item of fn()._make(env)) yield item;
  });
  Stream.range = (start, end) => streamFrom(async function* () {
    for (let i = start; i <= end; i++) yield i;
  });
  Stream.iterate = (initial, fn) => streamFrom(async function* () {
    let value = initial;
    while (true) { yield value; value = fn(value); }
  });
  Stream.unfold = (initial, fn) => streamFrom(async function* (env) {
    let state = initial;
    while (true) {
      const result = await runEff(fn(state), env);
      if (!result || result._tag === "None") break;
      const [value, next] = result._tag === "Some" ? result.value : result;
      yield value;
      state = next;
    }
  });
  Stream.paginate = (initial, fn) => streamFrom(async function* (env) {
    let state = initial;
    while (true) {
      const [chunk, next] = await runEff(fn(state), env);
      for (const item of chunk) yield item;
      if (!next || next._tag === "None") break;
      state = next._tag === "Some" ? next.value : next;
    }
  });
  Stream.repeatEffect = (effect) => streamFrom(async function* (env) {
    while (true) yield await runEff(effect, env);
  });
  Stream.fromEffectRepeat = Stream.repeatEffect;
  Stream.fromArray = (items) => Stream.fromIterable(items);
  Stream.die = (e) => Stream.fail(e instanceof Error ? e : new Error(String(e)));
  Stream.zipWithIndex = dualStream((self) => streamFrom(async function* (env) {
    let index = 0;
    for await (const item of self._make(env)) yield [item, index++];
  }));
  Stream.withPrevious = dualStream((self) => streamFrom(async function* (env) {
    let previous = { _tag: "None" };
    for await (const item of self._make(env)) {
      yield [previous, item];
      previous = { _tag: "Some", value: item };
    }
  }));
  Stream.dedupe = dualStream((self) => streamFrom(async function* (env) {
    let last, first = true;
    for await (const item of self._make(env)) {
      if (first || item !== last) yield item;
      first = false;
      last = item;
    }
  }));
  Stream.grouped = dualStream((self, n) => streamFrom(async function* (env) {
    let group = [];
    for await (const item of self._make(env)) {
      group.push(item);
      if (group.length >= n) { yield group; group = []; }
    }
    if (group.length > 0) yield group;
  }));
  Stream.sliding = dualStream((self, windowSize, step) => streamFrom(async function* (env) {
    const stride = step || 1;
    let window = [];
    let since = 0;
    for await (const item of self._make(env)) {
      window.push(item);
      if (window.length > windowSize) window.shift();
      since++;
      if (window.length === windowSize && since >= stride) { yield [...window]; since = 0; }
    }
  }));
  Stream.intersperse = dualStream((self, separator) => streamFrom(async function* (env) {
    let first = true;
    for await (const item of self._make(env)) {
      if (!first) yield separator;
      first = false;
      yield item;
    }
  }));
  Stream.debounce = dualStream((self, d) => streamFrom(async function* (env) {
    const iterator = self._make(env);
    let pending = iterator.next();
    pending.catch(() => {});
    let buffered, hasBuffered = false;
    try {
      while (true) {
        const race = hasBuffered
          ? await Promise.race([
              pending.then((r) => ({ next: r })),
              sleepMs(durationMs(d)).then(() => ({ timeout: true }))])
          : { next: await pending };
        if (race.timeout) {
          yield buffered;
          hasBuffered = false;
          continue;
        }
        if (race.next.done) {
          if (hasBuffered) yield buffered;
          break;
        }
        buffered = race.next.value;
        hasBuffered = true;
        pending = iterator.next();
        pending.catch(() => {});
      }
    } finally {
      if (iterator.return) await iterator.return().catch(() => {});
    }
  }));
  Stream.timeout = dualStream((self, d) => streamFrom(async function* (env) {
    const iterator = self._make(env);
    try {
      while (true) {
        const result = await Promise.race([
          iterator.next(),
          sleepMs(durationMs(d)).then(() => null)]);
        if (result === null) {
          const e = new Error("Operation timed out");
          e._tag = "TimeoutException";
          throw e;
        }
        if (result.done) break;
        yield result.value;
      }
    } finally {
      if (iterator.return) await iterator.return().catch(() => {});
    }
  }));
  Stream.retry = dualStream((self, opts) => streamFrom(async function* (env) {
    const schedule = toSchedule(opts);
    let state;
    while (true) {
      try {
        for await (const item of self._make(env)) yield item;
        return;
      } catch (e) {
        if (isInterrupted(e)) throw e;
        const step = schedule.next(state, e);
        if (step.done) throw e;
        state = step.state;
        if (step.tap) await runEff(step.tap(), env);
        if (step.delay > 0) await sleepMs(step.delay);
      }
    }
  }));
  Stream.repeat = dualStream((self, opts) => streamFrom(async function* (env) {
    const schedule = toSchedule(opts);
    let state;
    while (true) {
      for await (const item of self._make(env)) yield item;
      const step = schedule.next(state, undefined);
      if (step.done) return;
      state = step.state;
      if (step.delay > 0) await sleepMs(step.delay);
    }
  }));
  Stream.decodeText = dualStream((self) => streamFrom(async function* (env) {
    const decoder = new TextDecoder();
    for await (const chunk of self._make(env)) {
      const text = decoder.decode(chunk, { stream: true });
      if (text) yield text;
    }
    const tail = decoder.decode();
    if (tail) yield tail;
  }));
  Stream.encodeText = dualStream((self) => streamFrom(async function* (env) {
    const encoder = new TextEncoder();
    for await (const chunk of self._make(env)) yield encoder.encode(chunk);
  }));
  Stream.splitLines = dualStream((self) => streamFrom(async function* (env) {
    let buffer = "";
    for await (const chunk of self._make(env)) {
      buffer += chunk;
      let index;
      while ((index = buffer.indexOf("\n")) >= 0) {
        yield buffer.slice(0, index).replace(/\r$/, "");
        buffer = buffer.slice(index + 1);
      }
    }
    if (buffer) yield buffer.replace(/\r$/, "");
  }));
  Stream.mkString = dualStream((self, separator) => eff(async (env) => {
    const parts = [];
    for await (const item of self._make(env)) parts.push(String(item));
    return parts.join(separator || "");
  }), 1);
  Stream.mkUint8Array = dualStream((self) => eff(async (env) => {
    const chunks = [];
    let total = 0;
    for await (const chunk of self._make(env)) { chunks.push(chunk); total += chunk.length; }
    const out = new Uint8Array(total);
    let offset = 0;
    for (const chunk of chunks) { out.set(chunk, offset); offset += chunk.length; }
    return out;
  }));
  Stream.runHead = dualStream((self) => eff(async (env) => {
    for await (const item of self._make(env)) return { _tag: "Some", value: item };
    return { _tag: "None" };
  }));
  Stream.runLast = dualStream((self) => eff(async (env) => {
    let last = { _tag: "None" };
    for await (const item of self._make(env)) last = { _tag: "Some", value: item };
    return last;
  }));
  Stream.runCount = dualStream((self) => eff(async (env) => {
    let count = 0;
    for await (const _ of self._make(env)) count++;
    return count;
  }));
  Stream.fromQueue = (queue) => streamFrom(async function* (env) {
    while (true) {
      let value;
      try { value = await runEff(queue.take, env); }
      catch (e) { if (isInterrupted(e)) return; throw e; }
      yield value;
    }
  });
  Stream.fromPubSub = (pubsub) => streamFrom(async function* (env) {
    const queue = await runEff(pubsub.subscribe, env);
    try {
      while (true) {
        try { yield await runEff(queue.take, env); }
        catch (e) { if (isInterrupted(e)) return; throw e; }
      }
    } finally {
      if (queue.shutdown) await runEff(queue.shutdown, env).catch(() => {});
    }
  });
  Stream.provideContext = dualStream((self, context) => streamFrom((env) =>
    self._make(childEnv(env, { context }))));
  Stream.toAsyncIterableWith = dualStream((self) => streamFrom((env) => self._make(env)));
  Stream.toAsyncIterable = Stream.toAsyncIterableWith;
  Stream.catch = Stream.catchAll;
  Stream.runFold = dualStream((self, initial, fn) => eff(async (env) => {
    let acc = initial;
    for await (const item of self._make(env)) acc = fn(acc, item);
    return acc;
  }));
  // ---- Effect ----
  const Effect = {
    succeed: (v) => eff(async () => v, () => v),
    sync: (fn) => eff(async () => fn(), () => fn()),
    promise: (fn) => eff(async () => fn()),
    tryPromise: (opts) => eff(async () => {
      try { return await (typeof opts === "function" ? opts() : opts.try()); }
      catch (e) { throw opts && opts.catch ? opts.catch(e) : e; }
    }),
    try: (opts) => eff(async () => {
      try { return typeof opts === "function" ? opts() : opts.try(); }
      catch (e) { throw opts && opts.catch ? opts.catch(e) : e; }
    }),
    fail: (e) => eff(async () => { throw e; }, () => { throw e; }),
    die: (e) => eff(async () => { throw e instanceof Error ? e : new Error(String(e)); }),
    void: eff(async () => undefined, () => undefined),
    unit: eff(async () => undefined, () => undefined),
    never: eff(() => new Promise(() => {})),
    interrupt: eff(async () => { throw new InterruptedError(); }),
    suspend: (fn) => eff((env) => runEff(fn(), env)),
    gen: (fn) => eff(async (env) => {
      const it = fn();
      let step = it.next();
      while (!step.done) {
        try { step = it.next(await runEff(step.value, env)); }
        catch (e) { step = it.throw(e); }
      }
      return step.value;
    }),
    fn: function (...args) {
      const impl = args[args.length - 1];
      if (typeof impl !== "function") return (f) => Effect.fn(f);
      return (...callArgs) => {
        const out = impl(...callArgs);
        if (out && typeof out.next === "function" && typeof out.throw === "function")
          return Effect.gen(() => out);
        return isEff(out) ? out : eff(async () => out);
      };
    },
    map: dual((self, fn) => eff(async (env) => fn(await runEff(self, env)),
      self._sync ? () => fn(self._sync()) : undefined)),
    flatMap: dual((self, fn) => eff(async (env) => runEff(fn(await runEff(self, env)), env),
      self._sync ? () => { const next = fn(self._sync());
        if (!next._sync) throw new Error("Effect.runSync: asynchronous effect");
        return next._sync(); } : undefined)),
    tap: dual((self, fn) => eff(async (env) => { const v = await runEff(self, env); await runEff(fn(v), env); return v; })),
    catch: dual((self, fn) => eff(async (env) => {
      try { return await runEff(self, env); }
      catch (e) { if (isInterrupted(e)) throw e; return runEff(fn(e), env); }
    })),
    catchAll: null,
    catchDefect: dual((self, fn) => eff(async (env) => {
      try { return await runEff(self, env); }
      catch (e) { if (isInterrupted(e)) throw e; return runEff(fn(e), env); }
    })),
    ensuring: dual((self, fin) => eff(async (env) => {
      try { return await runEff(self, env); }
      finally {
        await runEff(typeof fin === "function" ? fin() : fin,
          childEnv(env, { uninterruptible: true })).catch(() => {});
      }
    })),
    ignore: dual((self) => eff(async (env) => { try { await runEff(self, env); } catch (e) { if (isInterrupted(e)) throw e; } })),
    as: dual((self, v) => eff(async (env) => { await runEff(self, env); return v; })),
    exit: dual((self) => eff(async (env) => {
      try { return { _tag: "Success", value: await runEff(self, env) }; }
      catch (e) { return { _tag: "Failure", cause: e }; }
    })),
    either: dual((self) => eff(async (env) => {
      try { return { _tag: "Right", right: await runEff(self, env) }; }
      catch (e) { if (isInterrupted(e)) throw e; return { _tag: "Left", left: e }; }
    })),
    addFinalizer: (fn) => eff(async (env) => { if (env.scope) env.scope.finalizers.push(fn); }),
    acquireRelease: (acquire, release) => eff(async (env) => {
      const value = await runEff(acquire, env);
      if (env.scope) env.scope.finalizers.push(() => release(value));
      return value;
    }),
    scoped: dual((self) => eff(async (env) => {
      const scope = { finalizers: [] };
      try { return await runEff(self, childEnv(env, { scope })); }
      finally { await closeScope(scope); }
    })),
    fork: dual((self) => eff(async (env) => forkFiber(self, env, false))),
    forkScoped: dual((self) => eff(async (env) => forkFiber(self, env, true))),
    forkDaemon: dual((self) => eff(async (env) => forkFiber(self, env, false))),
    sleep: (d) => eff((env) => new Promise((resolve) => {
      const timer = setTimeout(resolve, Math.max(0, Math.min(durationMs(d), 2147483647)));
      if (env.signal) env.signal.cancelers.push(async () => clearTimeout(timer));
    })),
    all: (items, opts) => eff(async (env) => {
      const list = Array.isArray(items) ? items : Object.values(items);
      const concurrency = opts && opts.concurrency;
      let out;
      if (concurrency && concurrency !== 1) {
        out = await Promise.all(list.map((item) => runEff(item, env)));
      } else {
        out = [];
        for (const item of list) out.push(await runEff(item, env));
      }
      return Array.isArray(items) ? out : Object.fromEntries(Object.keys(items).map((k, i) => [k, out[i]]));
    }),
    forEach: (items, fn, opts) => eff(async (env) => {
      if (opts && opts.concurrency && opts.concurrency !== 1)
        return Promise.all(items.map((item) => runEff(fn(item), env)));
      const out = [];
      for (const item of items) out.push(await runEff(fn(item), env));
      return out;
    }),
    log: (...a) => eff(async () => process.stderr.write(a.map(String).join(" ") + "\n")),
    logWarning: (...a) => eff(async () => process.stderr.write(a.map(String).join(" ") + "\n")),
    logError: (...a) => eff(async () => process.stderr.write(a.map(String).join(" ") + "\n")),
    logDebug: (...a) => eff(async () => process.stderr.write(a.map(String).join(" ") + "\n")),
    context: () => eff(async (env) => env.context),
    service: (tag) => eff(async (env) => Context.get(env.context, tag)),
    serviceOption: (tag) => eff(async (env) => Context.getOption(env.context, tag)),
    provideService: dual((self, tag, impl) => eff((env) =>
      runEff(self, childEnv(env, { context: Context.add(env.context, tag, impl) })))),
    provideServiceEffect: dual((self, tag, effect) => eff(async (env) => {
      const impl = await runEff(effect, env);
      return runEff(self, childEnv(env, { context: Context.add(env.context, tag, impl) }));
    })),
    provide: dual((self, layer) => eff(async (env) => {
      const buildEnv = childEnv(env, { memoMap: env.memoMap || new Map() });
      const provided = isLayer(layer) ? await layer.build(buildEnv) : layer;
      return runEff(self, childEnv(buildEnv, { context: Context.merge(env.context, provided) }));
    })),
    annotateLogs: dual((self) => self),
    withSpan: dual((self) => self),
    timeout: dual((self, d) => eff(async (env) => {
      const fiber = forkFiber(self, env, false);
      const result = await Promise.race([
        fiber.await._run(env),
        sleepMs(durationMs(d)).then(() => null),
      ]);
      if (result === null) {
        await runEff(fiber.interrupt, env).catch(() => {});
        const e = new Error("Operation timed out");
        e._tag = "TimeoutException";
        throw e;
      }
      if (result._tag === "Failure") throw result.cause;
      return result.value;
    })),
    timeoutTo: dual((self, opts) => eff(async (env) => {
      try { return await runEff(Effect.timeout(self, opts.duration), env); }
      catch (e) {
        if (e && e._tag === "TimeoutException") return runEff(opts.onTimeout(), env);
        throw e;
      }
    })),
    retry: dual((self, opts) => eff(async (env) => {
      const schedule = toSchedule(opts);
      let state;
      while (true) {
        try { return await runEff(self, env); }
        catch (e) {
          if (isInterrupted(e)) throw e;
          const step = schedule.next(state, e);
          if (step.done) throw e;
          state = step.state;
          if (step.tap) await runEff(step.tap(), env);
          if (step.delay > 0) await runEff(Effect.sleep(step.delay), env);
        }
      }
    })),
    repeat: dual((self, opts) => eff(async (env) => {
      const schedule = toSchedule(opts);
      let state;
      let output;
      while (true) {
        const value = await runEff(self, env);
        const step = schedule.next(state, value);
        output = step.output;
        if (step.done) return output;
        state = step.state;
        if (step.tap) await runEff(step.tap(), env);
        if (step.delay > 0) await runEff(Effect.sleep(step.delay), env);
      }
    })),
    raceFirst: dual((self, other) => eff(async (env) => {
      const a = forkFiber(self, env, false);
      const b = forkFiber(other, env, false);
      const winner = await Promise.race([
        a.await._run(env).then((exit) => ({ fiber: a, loser: b, exit })),
        b.await._run(env).then((exit) => ({ fiber: b, loser: a, exit })),
      ]);
      await runEff(winner.loser.interrupt, env).catch(() => {});
      if (winner.exit._tag === "Failure") throw winner.exit.cause;
      return winner.exit.value;
    })),
    uninterruptible: dual((self) => eff((env) =>
      runEff(self, childEnv(env, { uninterruptible: true })))),
    interruptible: dual((self) => eff((env) =>
      runEff(self, childEnv(env, { uninterruptible: false })))),
    isEffect: (v) => isEff(v),
    runPromise: (self) => runEff(self, null),
    runSync: (self) => {
      if (self && self._sync) return self._sync();
      throw new Error("Effect.runSync: asynchronous effect cannot be run synchronously");
    },
  };
  Effect.andThen = Effect.flatMap;
  Effect.catchAll = Effect.catch;
  Effect.race = Effect.raceFirst;
  Effect.asVoid = dual((self) => Effect.as(self, undefined));
  Effect.tapError = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { await runEff(fn(e), env).catch(() => {}); throw e; }
  }));
  Effect.timeoutFail = dual((self, opts) => eff(async (env) => {
    try { return await runEff(Effect.timeout(self, opts.duration), env); }
    catch (e) {
      if (e && e._tag === "TimeoutException") throw opts.onTimeout();
      throw e;
    }
  }));
  // ---- Effect: remaining combinators ----
  Effect.flip = dual((self) => eff(async (env) => {
    try { await runEff(self, env); }
    catch (e) { if (isInterrupted(e)) throw e; return e; }
    throw new Error("Effect.flip: effect succeeded");
  }));
  Effect.orDie = dual((self) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { throw e instanceof Error ? e : new Error(String(e)); }
  }));
  Effect.dieMessage = (message) => Effect.die(new Error(message));
  Effect.mapError = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { if (isInterrupted(e)) throw e; throw fn(e); }
  }));
  Effect.catchTag = dual((self, tag, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) {
      if (isInterrupted(e) || !e || e._tag !== tag) throw e;
      return runEff(fn(e), env);
    }
  }));
  Effect.catchTags = dual((self, handlers) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) {
      if (isInterrupted(e) || !e || !handlers[e._tag]) throw e;
      return runEff(handlers[e._tag](e), env);
    }
  }));
  Effect.catchCause = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { return runEff(fn(e), env); }
  }));
  Effect.tapCause = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { await runEff(fn(e), env).catch(() => {}); throw e; }
  }));
  Effect.tapBoth = dual((self, opts) => eff(async (env) => {
    try {
      const value = await runEff(self, env);
      if (opts.onSuccess) await runEff(opts.onSuccess(value), env);
      return value;
    } catch (e) {
      if (opts.onFailure) await runEff(opts.onFailure(e), env).catch(() => {});
      throw e;
    }
  }));
  Effect.orElseSucceed = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { if (isInterrupted(e)) throw e; return typeof fn === "function" ? fn() : fn; }
  }));
  Effect.orElseFail = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) { if (isInterrupted(e)) throw e; throw typeof fn === "function" ? fn() : fn; }
  }));
  Effect.option = dual((self) => eff(async (env) => {
    try { return { _tag: "Some", value: await runEff(self, env) }; }
    catch (e) { if (isInterrupted(e)) throw e; return { _tag: "None" }; }
  }));
  Effect.result = dual((self) => eff(async (env) => {
    try { return { _tag: "Success", value: await runEff(self, env) }; }
    catch (e) { if (isInterrupted(e)) throw e; return { _tag: "Failure", cause: e }; }
  }));
  Effect.fromResult = (result) => result._tag === "Success"
    ? Effect.succeed(result.value) : Effect.fail(result.cause);
  Effect.fromNullishOr = (value, onNullish) => value === null || value === undefined
    ? Effect.fail(onNullish()) : Effect.succeed(value);
  Effect.succeedNone = eff(async () => ({ _tag: "None" }));
  Effect.succeedSome = (value) => eff(async () => ({ _tag: "Some", value }));
  Effect.undefined = eff(async () => undefined);
  Effect.yieldNow = eff(async () => { await sleepMs(0); });
  Effect.logInfo = Effect.log;
  Effect.logWithLevel = (level, ...a) => Effect.log(...a);
  Effect.filterOrFail = dual((self, pred, onFalse) => eff(async (env) => {
    const value = await runEff(self, env);
    if (!pred(value)) throw onFalse(value);
    return value;
  }));
  Effect.filter = dual((self, pred) => eff(async (env) => {
    const value = await runEff(self, env);
    return pred(value) ? { _tag: "Some", value } : { _tag: "None" };
  }));
  Effect.match = dual((self, opts) => eff(async (env) => {
    try { return opts.onSuccess(await runEff(self, env)); }
    catch (e) { if (isInterrupted(e)) throw e; return opts.onFailure(e); }
  }));
  Effect.matchEffect = dual((self, opts) => eff(async (env) => {
    try { return runEff(opts.onSuccess(await runEff(self, env)), env); }
    catch (e) {
      if (isInterrupted(e)) throw e;
      return runEff(opts.onFailure(e), env);
    }
  }));
  Effect.if = (condition, opts) => eff((env) =>
    runEff(condition ? opts.onTrue : opts.onFalse, env));
  Effect.when = dual((self, condition) => eff(async (env) => {
    const cond = typeof condition === "boolean" ? condition : await runEff(condition, env);
    return cond ? { _tag: "Some", value: await runEff(self, env) } : { _tag: "None" };
  }));
  Effect.unless = dual((self, condition) => eff(async (env) => {
    const cond = typeof condition === "boolean" ? condition : await runEff(condition, env);
    return cond ? { _tag: "None" } : { _tag: "Some", value: await runEff(self, env) };
  }));
  Effect.forever = dual((self) => eff(async (env) => {
    while (true) await runEff(self, env);
  }));
  Effect.delay = dual((self, d) => eff(async (env) => {
    await runEff(Effect.sleep(d), env);
    return runEff(self, env);
  }));
  Effect.cached = dual((self) => {
    let cached = null;
    return eff(async (env) => {
      if (!cached) {
        cached = runEff(self, env).then(
          (value) => ({ ok: true, value }), (error) => ({ ok: false, error }));
      }
      const result = await cached;
      if (!result.ok) throw result.error;
      return result.value;
    });
  });
  Effect.once = Effect.cached;
  Effect.withFiber = (fn) => eff(async (env) => runEff(fn(env.fiber || null), env));
  Effect.serviceWith = (tag, fn) => eff(async (env) => fn(Context.get(env.context, tag)));
  Effect.serviceWithEffect = (tag, fn) => eff(async (env) =>
    runEff(fn(Context.get(env.context, tag)), env));
  Effect.provideContext = dual((self, context) => eff((env) =>
    runEff(self, childEnv(env, { context }))));
  Effect.setContext = (context) => eff(async () => undefined);
  Effect.callback = (register) => eff((env) => new Promise((resolve, reject) => {
    const resume = (effect) => {
      runEff(effect, childEnv(env, { signal: null })).then(resolve, reject);
    };
    let canceler;
    try { canceler = register(resume); }
    catch (e) { reject(e); return; }
    if (canceler && env.signal) {
      env.signal.cancelers.push(async () => {
        await runEff(typeof canceler === "function" ? canceler() : canceler,
          childEnv(env, { signal: null, uninterruptible: true })).catch(() => {});
      });
    }
  }));
  Effect.async = Effect.callback;
  Effect.asyncInterrupt = (register) => Effect.callback(register);
  Effect.onInterrupt = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) {
      if (isInterrupted(e))
        await runEff(typeof fn === "function" ? fn() : fn,
          childEnv(env, { signal: null, uninterruptible: true })).catch(() => {});
      throw e;
    }
  }));
  Effect.onExit = dual((self, fn) => eff(async (env) => {
    try {
      const value = await runEff(self, env);
      await runEff(fn({ _tag: "Success", value }), env).catch(() => {});
      return value;
    } catch (e) {
      await runEff(fn({ _tag: "Failure", cause: e }),
        childEnv(env, { signal: null, uninterruptible: true })).catch(() => {});
      throw e;
    }
  }));
  Effect.onError = dual((self, fn) => eff(async (env) => {
    try { return await runEff(self, env); }
    catch (e) {
      await runEff(fn(e), childEnv(env, { signal: null, uninterruptible: true }))
        .catch(() => {});
      throw e;
    }
  }));
  Effect.acquireUseRelease = (acquire, use, release) => eff(async (env) => {
    const value = await runEff(acquire, childEnv(env, { uninterruptible: true }));
    try { return await runEff(use(value), env); }
    finally {
      await runEff(release(value, { _tag: "Success" }),
        childEnv(env, { signal: null, uninterruptible: true })).catch(() => {});
    }
  });
  Effect.acquireDisposable = (acquire) => eff(async (env) => {
    const value = await runEff(acquire, env);
    if (env.scope) env.scope.finalizers.push(() =>
      value[Symbol.dispose] ? value[Symbol.dispose]()
        : value.dispose ? value.dispose() : undefined);
    return value;
  });
  Effect.forkChild = Effect.fork;
  Effect.forkDetach = Effect.forkDaemon;
  Effect.forkIn = dual((self, scope) => eff(async (env) =>
    forkFiber(self, childEnv(env, { scope }), true)));
  Effect.uninterruptibleMask = (fn) => eff((env) => {
    const restore = (effect) => eff((innerEnv) =>
      runEff(effect, childEnv(innerEnv, { uninterruptible: false })));
    return runEff(fn(restore), childEnv(env, { uninterruptible: true }));
  });
  Effect.interruptibleMask = (fn) => eff((env) => {
    const restore = (effect) => eff((innerEnv) =>
      runEff(effect, childEnv(innerEnv, { uninterruptible: true })));
    return runEff(fn(restore), childEnv(env, { uninterruptible: false }));
  });
  // Effect.race: first success wins; fails only when both fail
  // (raceFirst, above, takes the first completion either way).
  Effect.race = dual((self, other) => eff(async (env) => {
    const a = forkFiber(self, env, false);
    const b = forkFiber(other, env, false);
    const exits = new Map();
    const winner = await new Promise((resolve) => {
      const check = (fiber, loser, exit) => {
        exits.set(fiber, exit);
        if (exit._tag === "Success") resolve({ fiber, loser, exit });
        else if (exits.size === 2) resolve({ fiber, loser, exit });
      };
      a.await._run(env).then((exit) => check(a, b, exit));
      b.await._run(env).then((exit) => check(b, a, exit));
    });
    await runEff(winner.loser.interrupt, env).catch(() => {});
    if (winner.exit._tag === "Failure") throw winner.exit.cause;
    return winner.exit.value;
  }));
  Effect.raceAll = (effects) => eff(async (env) => {
    let result = effects[0];
    for (const effect of effects.slice(1)) result = Effect.race(result, effect);
    return runEff(result, env);
  });
  Effect.timeoutOption = dual((self, d) => eff(async (env) => {
    try { return { _tag: "Some", value: await runEff(Effect.timeout(self, d), env) }; }
    catch (e) {
      if (e && e._tag === "TimeoutException") return { _tag: "None" };
      throw e;
    }
  }));
  Effect.timeoutOrElse = dual((self, opts) => eff(async (env) => {
    try { return await runEff(Effect.timeout(self, opts.duration), env); }
    catch (e) {
      if (e && e._tag === "TimeoutException") return runEff(opts.orElse(), env);
      throw e;
    }
  }));
  Effect.cause = dual((self) => eff(async (env) => {
    try { await runEff(self, env); return { _tag: "Empty" }; }
    catch (e) { return e; }
  }));
  Effect.failCause = (cause) => eff(async () => { throw cause; });
  Effect.runPromiseExit = (self) => runEff(Effect.exit(self), null);
  Effect.runFork = (self) => forkFiber(self, normalizeEnv(null), false);
  Effect.runSyncExit = (self) => {
    try { return { _tag: "Success", value: Effect.runSync(self) }; }
    catch (e) { return { _tag: "Failure", cause: e }; }
  };
  Effect.fnUntraced = Effect.fn;
  Effect.withTracer = dual((self) => self);
  Effect.annotateCurrentSpan = () => eff(async () => undefined);
  const Scope = {
    Scope: makeTag("Scope"),
    make: () => eff(async () => ({ finalizers: [] })),
    makeUnsafe: () => ({ finalizers: [] }),
    close: (scope) => eff(async () => closeScope(scope)),
    addFinalizer: (scope, fin) => eff(async () => { scope.finalizers.push(fin); }),
    fork: (scope) => eff(async () => {
      const child = { finalizers: [] };
      if (scope) scope.finalizers.push(() => closeScope(child));
      return child;
    }),
    provide: (scope) => (effect) => eff((env) =>
      runEff(effect, childEnv(env, { scope }))),
    extend: (scope, effect) => eff((env) =>
      runEff(effect, childEnv(env, { scope }))),
  };
  const createDeferred = () => {
    let resolve, reject, done = false, value, failure;
    const promise = new Promise((res, rej) => { resolve = res; reject = rej; });
    promise.catch(() => {});
    const deferred = {
      _deferred: true,
      await: eff(async () => promise),
      succeed: (v) => eff(async () => {
        if (done) return false;
        done = true; value = v; resolve(v); return true;
      }),
      fail: (e) => eff(async () => {
        if (done) return false;
        done = true; failure = e; reject(e); return true;
      }),
      done: (exit) => eff(async () => {
        if (done) return false;
        done = true;
        if (exit._tag === "Success") { value = exit.value; resolve(exit.value); }
        else { failure = exit.cause; reject(exit.cause); }
        return true;
      }),
      isDone: eff(async () => done),
      isDoneUnsafe: () => done,
      poll: eff(async () => !done ? undefined
        : failure !== undefined ? { _tag: "Failure", cause: failure }
        : { _tag: "Success", value }),
      pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); },
      *[Symbol.iterator]() { return yield this.await; },
    };
    return deferred;
  };
  const Deferred = {
    make: () => eff(async () => createDeferred()),
    makeUnsafe: () => createDeferred(),
    await: (d) => d.await,
    succeed: (d, v) => d.succeed(v),
    fail: (d, e) => d.fail(e),
    done: (d, exit) => d.done(exit),
    doneUnsafe: (d, exit) => { runEff(d.done(exit), null); },
    isDone: (d) => d.isDone,
    isDoneUnsafe: (d) => d.isDoneUnsafe(),
    poll: (d) => d.poll,
  };
  const Fiber = {
    join: (fiber) => fiber.join,
    await: (fiber) => fiber.await,
    interrupt: (fiber) => fiber.interrupt,
    interruptWith: (fiber) => fiber.interrupt,
    poll: (fiber) => fiber.poll,
    awaitAll: (fibers) => eff(async (env) =>
      Promise.all(fibers.map((fiber) => runEff(fiber.await, env)))),
    joinAll: (fibers) => eff(async (env) =>
      Promise.all(fibers.map((fiber) => runEff(fiber.join, env)))),
    interruptAll: (fibers) => eff(async (env) => {
      for (const fiber of fibers) await runEff(fiber.interrupt, env);
    }),
  };
  const Exit = {
    succeed: (value) => ({ _tag: "Success", value }),
    fail: (cause) => ({ _tag: "Failure", cause }),
    isSuccess: (exit) => exit._tag === "Success",
    isFailure: (exit) => exit._tag === "Failure",
  };
  const Option = {
    some: (value) => ({ _tag: "Some", value }),
    none: () => ({ _tag: "None" }),
    isSome: (o) => o && o._tag === "Some",
    isNone: (o) => !o || o._tag === "None",
    getOrElse: (o, fn) => o && o._tag === "Some" ? o.value : fn(),
    getOrUndefined: (o) => o && o._tag === "Some" ? o.value : undefined,
    map: dual((o, fn) => o && o._tag === "Some" ? { _tag: "Some", value: fn(o.value) } : { _tag: "None" }),
  };
  const Either = {
    right: (right) => ({ _tag: "Right", right }),
    left: (left) => ({ _tag: "Left", left }),
    isRight: (e) => e && e._tag === "Right",
    isLeft: (e) => e && e._tag === "Left",
  };
  // ---- Cause / Duration ----
  const Cause = {
    fail: (error) => error,
    die: (defect) => {
      const e = defect instanceof Error ? defect : new Error(String(defect));
      e._defect = true;
      return e;
    },
    interrupt: () => new InterruptedError(),
    empty: { _tag: "Empty" },
    squash: (cause) => cause,
    pretty: (cause) => cause && cause.stack ? cause.stack : String(cause && cause.message || cause),
    prettyErrors: (cause) => [cause],
    hasInterrupts: (cause) => isInterrupted(cause),
    hasInterruptsOnly: (cause) => isInterrupted(cause),
    hasDies: (cause) => !!(cause && cause._defect),
    isDieReason: (cause) => !!(cause && cause._defect),
    isFailReason: (cause) => !!cause && !cause._defect && !isInterrupted(cause),
    isInterruptReason: (cause) => isInterrupted(cause),
    isCause: (cause) => cause instanceof Error,
    failOption: (cause) => cause && !cause._defect && !isInterrupted(cause)
      ? { _tag: "Some", value: cause } : { _tag: "None" },
    dieOption: (cause) => cause && cause._defect
      ? { _tag: "Some", value: cause } : { _tag: "None" },
    isTimeoutError: (cause) => !!(cause && cause._tag === "TimeoutException"),
  };
  const Duration = {
    millis: (n) => ({ _tag: "Millis", millis: n }),
    seconds: (n) => ({ _tag: "Millis", millis: n * 1000 }),
    minutes: (n) => ({ _tag: "Millis", millis: n * 60000 }),
    hours: (n) => ({ _tag: "Millis", millis: n * 3600000 }),
    days: (n) => ({ _tag: "Millis", millis: n * 86400000 }),
    weeks: (n) => ({ _tag: "Millis", millis: n * 604800000 }),
    zero: { _tag: "Millis", millis: 0 },
    infinity: { _tag: "Infinity" },
    toMillis: (d) => durationMs(d),
    toSeconds: (d) => durationMs(d) / 1000,
    fromInputUnsafe: (input) => ({ _tag: "Millis", millis: durationMs(input) }),
    decode: (input) => ({ _tag: "Millis", millis: durationMs(input) }),
    isDuration: (v) => !!(v && (v._tag === "Millis" || v._tag === "Infinity")),
    greaterThan: (a, b) => durationMs(a) > durationMs(b),
    lessThan: (a, b) => durationMs(a) < durationMs(b),
    equals: (a, b) => durationMs(a) === durationMs(b),
    sum: (a, b) => ({ _tag: "Millis", millis: durationMs(a) + durationMs(b) }),
    times: (d, n) => ({ _tag: "Millis", millis: durationMs(d) * n }),
    format: (d) => durationMs(d) + "ms",
  };
  // ---- Queue / PubSub ----
  const makeQueue = (capacity, strategy) => {
    const items = [];
    const takers = [];
    const offerers = [];
    let shutdown = false;
    let failure = null;
    const wakeOfferer = () => {
      while (offerers.length > 0 && items.length < capacity && !shutdown) {
        const offerer = offerers.shift();
        items.push(offerer.value);
        offerer.resolve(true);
        if (takers.length > 0) takers.shift().resolve(items.shift());
      }
    };
    const queue = {
      _queue: true,
      offer: (value) => eff(async () => queue.offerUnsafe(value) === "offered"
        ? true
        : queue.offerUnsafe(value) === "dropped"
          ? false
          : new Promise((resolve) => offerers.push({ value, resolve }))),
      offerUnsafe: (value) => {
        if (shutdown) return "dropped";
        if (takers.length > 0) { takers.shift().resolve(value); return "offered"; }
        if (items.length < capacity) { items.push(value); return "offered"; }
        if (strategy === "sliding") { items.shift(); items.push(value); return "offered"; }
        if (strategy === "dropping") return "dropped";
        return "full";
      },
      take: eff(async () => {
        if (items.length > 0) {
          const value = items.shift();
          wakeOfferer();
          return value;
        }
        if (failure) throw failure;
        if (shutdown) throw new InterruptedError();
        return new Promise((resolve, reject) => takers.push({ resolve, reject }));
      }),
      poll: eff(async () => {
        if (items.length === 0) return { _tag: "None" };
        const value = items.shift();
        wakeOfferer();
        return { _tag: "Some", value };
      }),
      pollUnsafe: () => items.length === 0 ? undefined : items.shift(),
      size: eff(async () => items.length),
      sizeUnsafe: () => items.length,
      isShutdown: eff(async () => shutdown),
      isShutdownUnsafe: () => shutdown,
      shutdown: eff(async () => {
        shutdown = true;
        for (const taker of takers.splice(0)) taker.reject(new InterruptedError());
        for (const offerer of offerers.splice(0)) offerer.resolve(false);
      }),
      end: eff(async () => { await runEff(queue.shutdown, null); }),
      fail: (error) => eff(async () => {
        failure = error;
        shutdown = true;
        for (const taker of takers.splice(0)) taker.reject(error);
        for (const offerer of offerers.splice(0)) offerer.resolve(false);
      }),
      clear: eff(async () => { items.length = 0; }),
    };
    queue.offerAll = (values) => eff(async () => {
      let count = 0;
      for (const value of values) if (await runEff(queue.offer(value), null)) count++;
      return count;
    });
    queue.takeAll = eff(async () => items.splice(0));
    return queue;
  };
  const Queue = {
    unbounded: () => eff(async () => makeQueue(Infinity, "bounded")),
    bounded: (capacity) => eff(async () => makeQueue(capacity, "bounded")),
    sliding: (capacity) => eff(async () => makeQueue(capacity, "sliding")),
    dropping: (capacity) => eff(async () => makeQueue(capacity, "dropping")),
    offer: (queue, value) => queue.offer(value),
    take: (queue) => queue.take,
    poll: (queue) => queue.poll,
    size: (queue) => queue.size,
    shutdown: (queue) => queue.shutdown,
    end: (queue) => queue.end,
    fail: (queue, error) => queue.fail(error),
    offerUnsafe: (queue, value) => queue.offerUnsafe(value) === "offered",
    sizeUnsafe: (queue) => queue.sizeUnsafe(),
    isShutdownUnsafe: (queue) => queue.isShutdownUnsafe(),
  };
  const makePubSub = (capacity, strategy) => {
    const subscribers = new Set();
    let shutdown = false;
    const pubsub = {
      _pubsub: true,
      publish: (value) => eff(async () => {
        if (shutdown) return false;
        for (const queue of subscribers) queue.offerUnsafe(value);
        return true;
      }),
      subscribe: eff(async (env) => {
        const queue = makeQueue(capacity, strategy);
        subscribers.add(queue);
        if (env.scope) env.scope.finalizers.push(() => {
          subscribers.delete(queue);
          return queue.shutdown;
        });
        return queue;
      }),
      shutdown: eff(async () => {
        shutdown = true;
        for (const queue of subscribers) await runEff(queue.shutdown, null);
        subscribers.clear();
      }),
      isShutdown: eff(async () => shutdown),
    };
    return pubsub;
  };
  const PubSub = {
    unbounded: () => eff(async () => makePubSub(Infinity, "bounded")),
    bounded: (capacity) => eff(async () => makePubSub(capacity, "bounded")),
    sliding: (capacity) => eff(async () => makePubSub(capacity, "sliding")),
    dropping: (capacity) => eff(async () => makePubSub(capacity, "dropping")),
    publish: (pubsub, value) => pubsub.publish(value),
    subscribe: (pubsub) => pubsub.subscribe,
    shutdown: (pubsub) => pubsub.shutdown,
  };
  // ---- Ref / Semaphore / Cache ----
  const makeRef = (initial) => {
    let value = initial;
    const ref = {
      _ref: true,
      get: eff(async () => value, () => value),
      set: (next) => eff(async () => { value = next; }, () => { value = next; }),
      update: (fn) => eff(async () => { value = fn(value); }),
      getAndUpdate: (fn) => eff(async () => { const old = value; value = fn(value); return old; }),
      updateAndGet: (fn) => eff(async () => { value = fn(value); return value; }),
      modify: (fn) => eff(async () => { const [result, next] = fn(value); value = next; return result; }),
      pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); },
      *[Symbol.iterator]() { return yield this.get; },
    };
    ref.unsafeGet = () => value;
    return ref;
  };
  const Ref = {
    make: (initial) => eff(async () => makeRef(initial)),
    makeUnsafe: (initial) => makeRef(initial),
    get: (ref) => ref.get,
    set: (ref, value) => ref.set(value),
    update: (ref, fn) => ref.update(fn),
    getAndUpdate: (ref, fn) => ref.getAndUpdate(fn),
    updateAndGet: (ref, fn) => ref.updateAndGet(fn),
    modify: (ref, fn) => ref.modify(fn),
    getUnsafe: (ref) => ref.unsafeGet(),
  };
  const makeSemaphore = (permits) => {
    let available = permits;
    const waiters = [];
    const acquire = (n) => eff((env) => new Promise((resolve, reject) => {
      const tryAcquire = () => {
        if (available >= n) { available -= n; resolve(); return true; }
        return false;
      };
      if (!tryAcquire()) {
        const waiter = { n, resolve, reject };
        waiters.push(waiter);
        if (env.signal) env.signal.cancelers.push(async () => {
          const index = waiters.indexOf(waiter);
          if (index >= 0) waiters.splice(index, 1);
        });
      }
    }));
    const release = (n) => eff(async () => {
      available += n;
      while (waiters.length > 0 && available >= waiters[0].n) {
        const waiter = waiters.shift();
        available -= waiter.n;
        waiter.resolve();
      }
    });
    const semaphore = {
      _semaphore: true,
      take: (n) => acquire(n === undefined ? 1 : n),
      release: (n) => release(n === undefined ? 1 : n),
      available: eff(async () => available),
      withPermits: (n) => (effect) => eff(async (env) => {
        await runEff(acquire(n), env);
        try { return await runEff(effect, env); }
        finally { await runEff(release(n), childEnv(env, { signal: null, uninterruptible: true })); }
      }),
      withPermit: (effect) => semaphore.withPermits(1)(effect),
    };
    return semaphore;
  };
  const Semaphore = {
    make: (permits) => eff(async () => makeSemaphore(permits)),
    makeUnsafe: (permits) => makeSemaphore(permits),
    withPermits: (semaphore, n) => semaphore.withPermits(n),
    withPermit: (semaphore) => semaphore.withPermit,
  };
  const Cache = {
    make: (opts) => eff(async () => {
      const entries = new Map();
      const ttl = opts.timeToLive === undefined ? Infinity : durationMs(opts.timeToLive);
      const cache = {
        get: (key) => eff(async (env) => {
          const entry = entries.get(key);
          if (entry && Date.now() - entry.at < ttl) return entry.value;
          const value = await runEff(opts.lookup(key), env);
          entries.set(key, { value, at: Date.now() });
          if (opts.capacity && entries.size > opts.capacity)
            entries.delete(entries.keys().next().value);
          return value;
        }),
        invalidate: (key) => eff(async () => { entries.delete(key); }),
        invalidateAll: eff(async () => entries.clear()),
        refresh: (key) => eff(async (env) => {
          entries.delete(key);
          return runEff(cache.get(key), env);
        }),
        contains: (key) => eff(async () => entries.has(key)),
        size: eff(async () => entries.size),
      };
      return cache;
    }),
  };
  // ---- Clock / Console / Logger / Config / Random ----
  const Clock = {
    Clock: makeTag("Clock"),
    currentTimeMillis: eff(async () => Date.now()),
    currentTimeNanos: eff(async () => BigInt(Date.now()) * 1000000n),
    sleep: (d) => Effect.sleep(d),
  };
  const Console = {
    Console: makeTag("Console"),
    log: (...a) => Effect.log(...a),
    info: (...a) => Effect.log(...a),
    warn: (...a) => Effect.logWarning(...a),
    error: (...a) => Effect.logError(...a),
    debug: (...a) => Effect.logDebug(...a),
  };
  const LogLevel = {
    All: { _tag: "All", label: "ALL" },
    Trace: { _tag: "Trace", label: "TRACE" },
    Debug: { _tag: "Debug", label: "DEBUG" },
    Info: { _tag: "Info", label: "INFO" },
    Warning: { _tag: "Warning", label: "WARN" },
    Error: { _tag: "Error", label: "ERROR" },
    Fatal: { _tag: "Fatal", label: "FATAL" },
    None: { _tag: "None", label: "NONE" },
  };
  const Logger = {
    Logger: makeTag("Logger"),
    make: (fn) => ({ log: fn }),
    formatStructured: { log: (options) => process.stderr.write(JSON.stringify(options) + "\n") },
    map: (logger, fn) => ({ log: (options) => logger.log(fn(options)) }),
    layer: (logger) => Layer.succeed(Logger.Logger, logger),
    add: (logger) => Layer.succeed(Logger.Logger, logger),
    replace: (logger) => Layer.succeed(Logger.Logger, logger),
  };
  const configValue = (name, parse) => eff(async () => {
    const raw = process.env[name];
    if (raw === undefined) {
      const e = new Error("Missing data at " + name + ": Expected " + name + " to exist in the process context");
      e._tag = "ConfigError";
      throw e;
    }
    return parse(raw);
  });
  const Config = {
    string: (name) => configValue(name, (v) => v),
    number: (name) => configValue(name, (v) => Number(v)),
    integer: (name) => configValue(name, (v) => parseInt(v, 10)),
    boolean: (name) => configValue(name, (v) => v === "true" || v === "1"),
    withDefault: dual((self, fallback) => eff(async (env) => {
      try { return await runEff(self, env); }
      catch { return fallback; }
    })),
    layer: (config, value) => Layer.succeed(makeTag("Config"), value),
  };
  const Random = {
    next: eff(async () => Math.random()),
    nextInt: eff(async () => Math.floor(Math.random() * 2147483647)),
    nextRange: (min, max) => eff(async () => min + Math.random() * (max - min)),
    nextIntBetween: (min, max) => eff(async () =>
      min + Math.floor(Math.random() * (max - min))),
    nextBoolean: eff(async () => Math.random() < 0.5),
    shuffle: (items) => eff(async () => {
      const out = [...items];
      for (let i = out.length - 1; i > 0; i--) {
        const j = Math.floor(Math.random() * (i + 1));
        [out[i], out[j]] = [out[j], out[i]];
      }
      return out;
    }),
  };
  // ---- Brand / Redacted / Data / Match / Predicate / Chunk ----
  const Brand = {
    nominal: () => (value) => value,
    refined: (pred, onError) => (value) => {
      if (!pred(value)) throw onError ? onError(value) : new Error("Brand refinement failed");
      return value;
    },
  };
  const Redacted = {
    make: (value) => ({
      _tag: "Redacted", value,
      toJSON: () => "<redacted>",
      toString: () => "<redacted>",
    }),
    value: (redacted) => redacted.value,
    isRedacted: (v) => !!(v && v._tag === "Redacted"),
    unsafeWipe: (redacted) => { redacted.value = undefined; },
  };
  const Data = {
    TaggedError: (tag) => class extends Error {
      constructor(props) {
        super((props && props.message) || tag);
        this._tag = tag;
        Object.assign(this, props || {});
      }
    },
    Error: class extends Error {
      constructor(props) {
        super((props && props.message) || "Error");
        Object.assign(this, props || {});
      }
    },
    Case: (props) => ({ ...props }),
    taggedEnum: () => ({}),
  };
  const matchBuilder = (value) => {
    const cases = [];
    const builder = {
      when: (pattern, fn) => {
        cases.push([pattern, fn]);
        return builder;
      },
      orElse: (fn) => {
        for (const [pattern, handler] of cases) {
          const matched = typeof pattern === "function"
            ? pattern(value)
            : pattern && typeof pattern === "object"
              ? Object.entries(pattern).every(([k, v]) => value && value[k] === v)
              : value === pattern;
          if (matched) return handler(value);
        }
        return fn(value);
      },
      exhaustive: () => builder.orElse(() => {
        throw new Error("Match.exhaustive: no case matched");
      }),
    };
    return builder;
  };
  const Match = {
    value: (value) => matchBuilder(value),
    type: () => matchBuilder(undefined),
    discriminators: () => matchBuilder(undefined),
  };
  const Predicate = {
    isString: (v) => typeof v === "string",
    isNumber: (v) => typeof v === "number",
    isBoolean: (v) => typeof v === "boolean",
    isUndefined: (v) => v === undefined,
    isNotUndefined: (v) => v !== undefined,
    isNullable: (v) => v === null || v === undefined,
    isNotNullable: (v) => v !== null && v !== undefined,
    isObject: (v) => v !== null && typeof v === "object",
    isArray: (v) => Array.isArray(v),
    isFunction: (v) => typeof v === "function",
    hasProperty: (v, property) => v !== null && typeof v === "object" && property in v,
  };
  const makeChunk = (items) => Object.assign([...items], { _chunk: true });
  const Chunk = {
    empty: makeChunk([]),
    make: (...items) => makeChunk(items),
    fromIterable: (items) => makeChunk([...items]),
    toArray: (chunk) => [...chunk],
    map: (chunk, fn) => makeChunk(chunk.map(fn)),
    filter: (chunk, pred) => makeChunk(chunk.filter(pred)),
    size: (chunk) => chunk.length,
    isChunk: (v) => !!(v && v._chunk),
    append: (chunk, item) => makeChunk([...chunk, item]),
    concat: (a, b) => makeChunk([...a, ...b]),
  };
  const Hash = {
    fast: (value) => {
      const text = typeof value === "string" ? value : JSON.stringify(value);
      let hash = 0x811c9dc5;
      for (let i = 0; i < text.length; i++) {
        hash ^= text.charCodeAt(i);
        hash = Math.imul(hash, 0x01000193);
      }
      return hash >>> 0;
    },
    string: (value) => Hash.fast(value),
    number: (value) => Hash.fast(String(value)),
  };
  const Equal = {
    equals: (a, b) => {
      if (Object.is(a, b)) return true;
      if (!a || !b || typeof a !== "object" || typeof b !== "object") return false;
      if (Array.isArray(a) !== Array.isArray(b)) return false;
      const keysA = Object.keys(a);
      const keysB = Object.keys(b);
      return keysA.length === keysB.length &&
        keysA.every((key) => Equal.equals(a[key], b[key]));
    },
  };
  const DateTime = {
    makeUnsafe: (input) => {
      const millis = input instanceof Date ? input.getTime()
        : typeof input === "number" ? input : new Date(input).getTime();
      return { _tag: "Utc", epochMillis: millis,
        toISOString: () => new Date(millis).toISOString() };
    },
    now: eff(async () => DateTime.makeUnsafe(Date.now())),
    toEpochMillis: (dateTime) => dateTime.epochMillis,
    formatIso: (dateTime) => new Date(dateTime.epochMillis).toISOString(),
    add: (dateTime, duration) =>
      DateTime.makeUnsafe(dateTime.epochMillis + durationMs(duration)),
    subtract: (dateTime, duration) =>
      DateTime.makeUnsafe(dateTime.epochMillis - durationMs(duration)),
    isDateTime: (v) => !!(v && v._tag === "Utc" && typeof v.epochMillis === "number"),
  };
  const ManagedRuntime = {
    make: (layer) => {
      const scope = { finalizers: [] };
      let contextPromise = null;
      const build = () => contextPromise || (contextPromise =
        layer.build({ scope, context: new Map(), signal: null,
          uninterruptible: false, memoMap: new Map() }));
      return {
        runPromise: async (effect) => {
          const context = await build();
          return runEff(effect, { scope, context, signal: null, uninterruptible: false });
        },
        runSync: (effect) => Effect.runSync(effect),
        runFork: (effect) => forkFiber(effect, normalizeEnv(null), false),
        dispose: eff(async () => closeScope(scope)),
        context: eff(async () => build()),
      };
    },
  };
  const Runtime = {
    defaultRuntime: {
      runPromise: (effect) => runEff(effect, null),
      runSync: (effect) => Effect.runSync(effect),
    },
    runPromiseWith: (runtime) => (effect) => runtime.runPromise(effect),
    runSyncWith: (runtime) => (effect) => runtime.runSync(effect),
  };
  Exit.void = { _tag: "Success", value: undefined };
  Exit.die = (defect) => ({ _tag: "Failure", cause: Cause.die(defect) });
  Exit.failCause = (cause) => ({ _tag: "Failure", cause });
  Exit.hasInterrupts = (exit) => exit._tag === "Failure" && isInterrupted(exit.cause);
  Exit.findErrorOption = (exit) => exit._tag === "Failure" && !isInterrupted(exit.cause)
    ? { _tag: "Some", value: exit.cause } : { _tag: "None" };
  Exit.map = dual((exit, fn) => exit._tag === "Success"
    ? { _tag: "Success", value: fn(exit.value) } : exit);
  Exit.match = dual((exit, opts) => exit._tag === "Success"
    ? opts.onSuccess(exit.value) : opts.onFailure(exit.cause));
  Option.fromNullishOr = (value) => value === null || value === undefined
    ? { _tag: "None" } : { _tag: "Some", value };
  Option.flatMap = dual((o, fn) => o && o._tag === "Some" ? fn(o.value) : { _tag: "None" });
  Option.filter = dual((o, pred) => o && o._tag === "Some" && pred(o.value)
    ? o : { _tag: "None" });
  Option.match = dual((o, opts) => o && o._tag === "Some"
    ? opts.onSome(o.value) : opts.onNone());
  Option.getOrThrow = (o) => {
    if (o && o._tag === "Some") return o.value;
    throw new Error("Option.getOrThrow: None");
  };
  Option.toArray = (o) => o && o._tag === "Some" ? [o.value] : [];
  Option.flatten = (o) => o && o._tag === "Some" ? o.value : { _tag: "None" };
  Option.liftThrowable = (fn) => (...args) => {
    try { return { _tag: "Some", value: fn(...args) }; }
    catch { return { _tag: "None" }; }
  };
  Either.map = dual((e, fn) => e._tag === "Right"
    ? { _tag: "Right", right: fn(e.right) } : e);
  Either.flatMap = dual((e, fn) => e._tag === "Right" ? fn(e.right) : e);
  Either.match = dual((e, opts) => e._tag === "Right"
    ? opts.onRight(e.right) : opts.onLeft(e.left));
  Either.getOrElse = (e, fn) => e._tag === "Right" ? e.right : fn(e.left);
  return { Effect, Scope, Stream, Layer, Context, Schedule, Schema, Deferred, Fiber, Exit, Option, Either,
    Cause, Duration, Queue, PubSub, Ref, Semaphore, Cache, ManagedRuntime, Runtime,
    Clock, Console, Logger, LogLevel, Config, Random, Brand, Redacted, Data, Match,
    Predicate, Chunk, Hash, Equal, DateTime,
    _Eff: Eff, _run: runEff, _closeScope: closeScope,
    _parseValueSchema: parseValueSchema, _encodeValueSchema: encodeValueSchema,
    _readValueSchema: readValueSchema, _isSchema: isSchema };
}
const effectModule = makeEffectModule();
const { Effect } = effectModule;
const runEff = effectModule._run;

// Host-provided modules, as in plugin/src/runtime.ts: plugins use
// the host's "effect" and "@opencode/plugin", not their own copies.
function installRuntimeModules() {
  const define = (plugin) => plugin;
  const rpcDefine = (definition) => {
    const reserved = Object.values(definition.methods || {})
      .flatMap((method) => Object.keys(method.errors || {}))
      .find((name) => name.startsWith("rpc."));
    if (reserved) throw new Error('RPC error names starting with "rpc." are reserved: ' + reserved);
    return definition;
  };
  const pluginExports = { define, Rpc: { define: rpcDefine } };
  if (typeof Bun !== "undefined" && Bun.plugin) {
    Bun.plugin({
      name: "opencode-plugin-runtime",
      setup(build) {
        build.module("effect", () => ({ exports: effectModule, loader: "object" }));
        for (const spec of ["@opencode/plugin", "@opencode/plugin/effect/plugin",
          "@opencode/plugin/promise/plugin", "@opencode/plugin/effect/rpc",
          "@opencode/plugin/promise/rpc"])
          build.module(spec, () => ({ exports: pluginExports, loader: "object" }));
      },
    });
    return;
  }
  try {
    const { register } = require("node:module");
    const shim = "const m = (" + makeEffectModule.toString() + ")();\n" +
      "export const Effect = m.Effect; export const Scope = m.Scope; export const Stream = m.Stream;\n" +
      "export const Layer = m.Layer; export const Context = m.Context; export const Schedule = m.Schedule;\n" +
      "export const Schema = m.Schema; export const Deferred = m.Deferred; export const Fiber = m.Fiber;\n" +
      "export const Exit = m.Exit; export const Option = m.Option; export const Either = m.Either;\n" +
      "export const Cause = m.Cause; export const Duration = m.Duration; export const Queue = m.Queue;\n" +
      "export const PubSub = m.PubSub; export const Ref = m.Ref; export const Semaphore = m.Semaphore;\n" +
      "export const Cache = m.Cache; export const ManagedRuntime = m.ManagedRuntime; export const Runtime = m.Runtime;\n" +
      "export const Clock = m.Clock; export const Console = m.Console; export const Logger = m.Logger;\n" +
      "export const LogLevel = m.LogLevel; export const Config = m.Config; export const Random = m.Random;\n" +
      "export const Brand = m.Brand; export const Redacted = m.Redacted; export const Data = m.Data;\n" +
      "export const Match = m.Match; export const Predicate = m.Predicate; export const Chunk = m.Chunk;\n" +
      "export const Hash = m.Hash; export const Equal = m.Equal; export const DateTime = m.DateTime;\n" +
      "export default m;\n";
    const pluginShim = "export const define = (p) => p;\n" +
      "export const Rpc = { define: (d) => { const r = Object.values(d.methods || {}).flatMap((m) => Object.keys(m.errors || {})).find((n) => n.startsWith('rpc.')); if (r) throw new Error('RPC error names starting with \"rpc.\" are reserved: ' + r); return d; } };\n";
    const loader = "export async function resolve(specifier, context, next) {\n" +
      "  if (specifier === 'effect') return { url: " + JSON.stringify("data:text/javascript," + encodeURIComponent(shim)) + ", shortCircuit: true };\n" +
      "  if (specifier.startsWith('@opencode/plugin')) return { url: " + JSON.stringify("data:text/javascript," + encodeURIComponent(pluginShim)) + ", shortCircuit: true };\n" +
      "  return next(specifier, context);\n}\n";
    register("data:text/javascript," + encodeURIComponent(loader));
  } catch (e) {
    process.stderr.write("plugin runtime modules unavailable: " + errText(e) + "\n");
  }
}
installRuntimeModules();

// ---- reverse RPC to the OCaml host ----
let nextReverseId = 1;
const reversePending = new Map();
function reverse(method, params) {
  const id = nextReverseId++;
  return new Promise((resolve, reject) => {
    reversePending.set(id, { resolve, reject });
    send({ reverse_id: id, method, params });
  });
}

// ---- RPC registry (core/src/rpc.ts) ----
class DeclaredError extends Error {
  constructor(type, message, data) { super(message); this.type = type; this.data = data; this.declared = true; }
}
const rpcFailure = (type, message, data) => {
  const failure = { type, message };
  if (data !== undefined) failure.data = data;
  return failure;
};
async function rpcCall(rpcID, name, input) {
  const entries = rpcRegistry.get(rpcID);
  const entry = entries && entries[entries.length - 1];
  if (!entry) throw rpcFailure("rpc.unavailable", "RPC is unavailable: " + rpcID);
  if (!Object.hasOwn(entry.definition.methods || {}, name) || !Object.hasOwn(entry.handlers, name))
    throw rpcFailure("rpc.method_not_found", "Unknown RPC method: " + rpcID + "." + name);
  const method = entry.definition.methods[name];
  const context = { error: (type, message, data) => new DeclaredError(type, message, data) };
  let parsed;
  try {
    // An absent input crosses the JSON boundary as null; a method
    // declared Schema.Undefined/Void still receives undefined.
    if (input === null && method.input && (method.input.kind === "undefined" || method.input.kind === "void"))
      input = undefined;
    parsed = await effectModule._parseValueSchema(method.input, input);
  } catch (e) {
    throw rpcFailure("rpc.invalid_input", e instanceof Error ? e.message : "Invalid RPC input");
  }
  let result;
  try {
    result = await runEff(entry.handlers[name](parsed, context), entry.scope);
  } catch (e) {
    if (e && e.declared) {
      if (!method.errors || !Object.hasOwn(method.errors, e.type)) {
        process.stderr.write("rpc handler failed (" + rpcID + " " + name + "): Undeclared RPC error: " + e.type + "\n");
        throw rpcFailure("rpc.internal", "RPC call failed");
      }
      let data;
      try { data = await effectModule._encodeValueSchema(method.errors[e.type], e.data); }
      catch (cause) {
        process.stderr.write("rpc handler failed (" + rpcID + " " + name + "): " + errText(cause) + "\n");
        throw rpcFailure("rpc.internal", "RPC call failed");
      }
      throw rpcFailure(e.type, e.message, data);
    }
    process.stderr.write("rpc handler failed (" + rpcID + " " + name + "): " + errText(e) + "\n");
    throw rpcFailure("rpc.internal", "RPC call failed");
  }
  try {
    return await effectModule._encodeValueSchema(method.output, result);
  } catch (e) {
    throw rpcFailure("rpc.invalid_output", e instanceof Error ? e.message : "Invalid RPC output");
  }
}
const eventSubscribers = new Map();
async function emitRpcEvent(definition, name, data) {
  if (!definition.events || !Object.hasOwn(definition.events, name))
    throw new Error("Unknown RPC event: " + definition.id + "." + name);
  data = await effectModule._encodeValueSchema(definition.events[name].schema, data);
  const type = "rpc." + definition.id + "." + name;
  send({ event: "rpc.event", rpcID: definition.id, name, type, data: data ?? null });
  const subs = eventSubscribers.get(type);
  if (subs) for (const push of [...subs]) push({ type, data });
}
function subscribeRpcEvent(definition, name) {
  if (!definition.events || !Object.hasOwn(definition.events, name))
    throw new Error("Unknown RPC event: " + definition.id + "." + name);
  const type = "rpc." + definition.id + "." + name;
  const queue = [];
  let waiting = null;
  const push = (value) => { if (waiting) { const w = waiting; waiting = null; w({ value, done: false }); } else queue.push(value); };
  if (!eventSubscribers.has(type)) eventSubscribers.set(type, new Set());
  eventSubscribers.get(type).add(push);
  return {
    [Symbol.asyncIterator]() { return this; },
    next() {
      if (queue.length) return Promise.resolve({ value: queue.shift(), done: false });
      return new Promise((resolve) => { waiting = resolve; });
    },
    return() {
      eventSubscribers.get(type)?.delete(push);
      return Promise.resolve({ value: undefined, done: true });
    },
  };
}

// ---- plugin context (effect and promise forms) ----
function makeContext(record, options, location, form) {
  const isEffect = form === "effect";
  const wrap = (promiseFn) => isEffect
    ? new effectModule._Eff(async () => promiseFn())
    : promiseFn();
  const registration = (dispose) => isEffect
    ? { dispose: new effectModule._Eff(async () => dispose()) }
    : { dispose: async () => dispose() };
  const hookDomain = (domain) => ({
    hook: (name, callback, opts) => {
      const entry = { domain, name, providerID: opts && opts.providerID, callback };
      record.hooks.push(entry);
      const dispose = () => {
        const i = record.hooks.indexOf(entry);
        if (i >= 0) record.hooks.splice(i, 1);
      };
      if (isEffect) record.scope.finalizers.push(dispose);
      const reg = registration(dispose);
      return isEffect ? Effect.succeed(reg) : reg;
    },
  });
  const editor = {
    list: () => [...record.tools.values()].map((t) => ({ id: t.name, name: t.name, description: t.description })),
    get: (id) => { const t = record.tools.get(id); return t && { id: t.name, name: t.name, description: t.description }; },
    namespace: () => {},
    add: (tool) => { record.tools.set(tool.name, tool); },
    update: (id, update) => { const t = record.tools.get(id); if (t) update(t); },
    remove: (id) => { record.tools.delete(id); },
  };
  // Transform editors (plugin/src/effect/{agent,command,provider,
  // model}.ts; core/src/{agent,command,provider,model}.ts over
  // core/src/state.ts): callbacks are synchronous replayable edits.
  // Registering applies in registration order over the seeded
  // state; disposing removes that registration and rebuilds by
  // replaying the survivors over a fresh seed.
  const seed = () => JSON.parse(JSON.stringify(record.seed || {}));
  const rebuild = (domain) => {
    record.state[domain] = seed()[domain] || defaultState(domain);
    for (const entry of record.transforms[domain]) entry.callback(editors[domain]());
  };
  const defaultState = (domain) =>
    domain === "agent" ? { agents: {}, default: undefined }
    : domain === "command" ? {}
    : domain === "provider" ? {}
    : { models: {}, defaultModel: undefined, providers: {} };
  const editors = {
    agent: () => {
      const state = record.state.agent;
      return {
        list: () => Object.values(state.agents),
        get: (id) => state.agents[id],
        default: (id) => { state.default = id; },
        update: (id, update) => {
          const current = state.agents[id] ?? { id };
          state.agents[id] = current;
          update(current);
          current.id = id;
        },
        remove: (id) => { delete state.agents[id]; },
      };
    },
    command: () => ({
      add: (definition) => { record.state.command[definition.name] = definition; },
    }),
    provider: () => {
      const state = record.state.provider;
      const entry = (id) => state[id] ?? (state[id] = { provider: { id }, models: {} });
      const index = (models) => Object.fromEntries((models || []).map((m) => [m.id, JSON.parse(JSON.stringify(m))]));
      return {
        list: () => Object.values(state),
        get: (id) => state[id],
        add: (definition) => {
          state[definition.info.id] = {
            provider: JSON.parse(JSON.stringify(definition.info)),
            models: index(definition.models),
            sourceConnection: definition.sourceConnection,
          };
        },
        update: (id, update) => { const r = entry(id); update(r.provider); r.provider.id = id; },
        remove: (id) => { delete state[id]; },
        models: {
          set: (id, models) => { entry(id).models = index(models); },
          update: (providerID, modelID, update) => {
            const r = entry(providerID);
            const model = r.models[modelID] ? JSON.parse(JSON.stringify(r.models[modelID])) : { id: modelID, providerID };
            update(model);
            model.id = modelID;
            r.models[modelID] = model;
          },
          remove: (providerID, modelID) => { if (state[providerID]) delete state[providerID].models[modelID]; },
        },
      };
    },
    model: () => {
      const state = record.state.model;
      return {
        list: (providerID) => {
          const ids = providerID === undefined ? Object.keys(state.models) : [providerID];
          return ids.flatMap((id) => Object.values(state.models[id] || {}).map((m) => JSON.parse(JSON.stringify(m))));
        },
        get: (providerID, modelID) => {
          const m = (state.models[providerID] || {})[modelID];
          return m && JSON.parse(JSON.stringify(m));
        },
        update: (providerID, modelID, update) => {
          // Model edits cannot create/enable a provider.
          if (!state.models[providerID]) return;
          const model = state.models[providerID][modelID]
            ? JSON.parse(JSON.stringify(state.models[providerID][modelID]))
            : { id: modelID, providerID };
          update(model);
          model.id = modelID;
          model.providerID = providerID;
          state.models[providerID][modelID] = model;
        },
        remove: (providerID, modelID) => { if (state.models[providerID]) delete state.models[providerID][modelID]; },
        default: {
          get: () => state.defaultModel,
          set: (providerID, modelID) => { state.defaultModel = { providerID, modelID }; },
        },
        provider: {
          list: () => Object.values(state.providers || {}),
          get: (id) => (state.providers || {})[id],
        },
      };
    },
  };
  const transformDomain = (domain) => ({
    transform: (callback) => {
      if (domain === "tool") {
        callback(editor);
        const reg = registration(() => {});
        return isEffect ? Effect.succeed(reg) : reg;
      }
      const entry = { callback };
      record.transforms[domain].push(entry);
      callback(editors[domain]());
      const dispose = () => {
        const i = record.transforms[domain].indexOf(entry);
        if (i >= 0) { record.transforms[domain].splice(i, 1); rebuild(domain); }
      };
      if (isEffect) record.scope.finalizers.push(dispose);
      const reg = registration(dispose);
      return isEffect ? Effect.succeed(reg) : reg;
    },
    reload: () => wrap(async () => {
      await reverse(domain + ".reload", {}).catch(() => {});
      if (domain !== "tool") rebuild(domain);
    }),
    list: (input) => wrap(async () => {
      if (domain === "tool") return editor.list();
      const result = await reverse(domain + ".list", input || {}).catch(() => null);
      if (result !== null && result !== undefined)
        return result.data !== undefined ? result : { data: result };
      const local = domain === "command"
        ? Object.values(record.state.command).map((c) => ({ name: c.name, description: c.description }))
        : editors[domain]().list(input && input.providerID);
      return { data: local };
    }),
    get: (input) => wrap(async () => {
      const result = await reverse(domain + ".get", input || {});
      return result && result.data !== undefined ? result : { data: result };
    }),
    ...(domain === "model" ? {
      default: () => wrap(async () => {
        const result = await reverse("model.default", {}).catch(() => null);
        if (result !== null && result !== undefined)
          return result.data !== undefined ? result : { data: result };
        return { data: record.state.model.defaultModel ?? null };
      }),
    } : {}),
  });
  const rpcClient = (definition) => {
    const methods = {};
    for (const name of Object.keys(definition.methods || {})) {
      const method = definition.methods[name] || {};
      methods[name] = (input) => wrap(async () => {
        try {
          const value = await rpcCall(definition.id, name, input);
          return await effectModule._readValueSchema(method.output, value);
        } catch (e) {
          if (e && method.errors && Object.hasOwn(method.errors, e.type))
            throw rpcFailure(e.type, e.message,
              await effectModule._readValueSchema(method.errors[e.type], e.data));
          throw e;
        }
      });
    }
    methods.events = { subscribe: (name) => subscribeRpcEvent(definition, name) };
    return methods;
  };
  const rpc = Object.assign(rpcClient, {
    register: (definition, handlers) => {
      const entry = { definition, handlers, scope: record.scope };
      if (!rpcRegistry.has(definition.id)) rpcRegistry.set(definition.id, []);
      rpcRegistry.get(definition.id).push(entry);
      record.rpcs.push(definition.id);
      const dispose = () => {
        const remaining = (rpcRegistry.get(definition.id) || []).filter((c) => c !== entry);
        if (remaining.length === 0) rpcRegistry.delete(definition.id);
        else rpcRegistry.set(definition.id, remaining);
      };
      if (isEffect) record.scope.finalizers.push(dispose);
      const reg = Object.assign(registration(dispose), {
        events: { emit: (name, data) => wrap(async () => emitRpcEvent(definition, name, data)) },
      });
      return isEffect ? Effect.succeed(reg) : reg;
    },
    call: (rpcID, name, input) => wrap(() => rpcCall(rpcID, name, input)),
  });
  const storage = {
    get: (key) => wrap(async () => {
      const result = await reverse("storage.get", { pluginID: record.id, key }).catch(() => null);
      return result === null ? undefined : result;
    }),
    set: (key, value) => wrap(() => reverse("storage.set", { pluginID: record.id, key, value }).catch(() => {})),
    remove: (key) => wrap(() => reverse("storage.remove", { pluginID: record.id, key }).catch(() => {})),
    scan: (opts) => wrap(() => reverse("storage.scan", { pluginID: record.id, ...(opts || {}) }).catch(() => ({ entries: [] }))),
  };
  // experimental.artifact (plugin/effect/artifact.ts +
  // core/plugin/host.ts): transform editor add/remove/default over
  // provider definitions whose callbacks stay in this host; the
  // OCaml side registers the metadata and calls back through
  // artifact_call. Reload replays the transform callbacks.
  const artifactEditor = () => ({
    add: (definition) => { record.artifactProviders.set(definition.id, definition); },
    remove: (id) => { record.artifactProviders.delete(id); },
    default: {
      get: () => record.artifactDefault,
      set: (providerID) => { record.artifactDefault = providerID; },
    },
  });
  const artifactDomain = {
    transform: (callback) => {
      const entry = { callback };
      record.artifactTransforms.push(entry);
      callback(artifactEditor());
      const dispose = () => {
        const i = record.artifactTransforms.indexOf(entry);
        if (i >= 0) {
          record.artifactTransforms.splice(i, 1);
          record.artifactProviders.clear();
          record.artifactDefault = undefined;
          for (const e of record.artifactTransforms) e.callback(artifactEditor());
        }
      };
      if (isEffect) record.scope.finalizers.push(dispose);
      const reg = registration(dispose);
      return isEffect ? Effect.succeed(reg) : reg;
    },
    reload: () => wrap(async () => {
      record.artifactProviders.clear();
      record.artifactDefault = undefined;
      for (const e of record.artifactTransforms) e.callback(artifactEditor());
      await reverse("artifact.reload", {
        pluginID: record.id,
        artifactProviders: [...record.artifactProviders.values()].map((d) => ({
          id: d.id, name: d.name, capabilities: d.capabilities || [],
          audiences: d.audiences || [], defaultAudience: d.defaultAudience,
          prompt: d.prompt || "", hasRead: typeof d.read === "function",
        })),
        artifactDefault: record.artifactDefault ?? null,
      }).catch(() => {});
    }),
  };

  // vcs / worktree (plugin/{effect,promise}/{vcs,worktree}.ts +
  // core/plugin/host.ts): transform editor add/default over
  // provider/strategy definitions whose callbacks stay in this
  // host; the OCaml side registers metadata and calls back
  // through vcs_call/worktree_call with an AbortSignal (promise
  // form) so interruption reaches the callback. Reload replays
  // the transform callbacks and pushes a fresh snapshot.
  const callbackDomain = (kind) => {
    const providers = () => record[kind + "Providers"];
    const editor = () => ({
      add: (definition) => {
        providers().set(definition.id, definition);
        // Worktree add selects the strategy as default; later
        // active registrations win (worktree.ts editor).
        if (kind === "worktree") record.worktreeDefault = definition.id;
      },
      default: {
        get: () => record[kind + "Default"],
        set: (selection) => { record[kind + "Default"] = selection; },
      },
    });
    const snapshot = () => ({
      pluginID: record.id,
      [kind + "Providers"]: [...providers().values()].map((d) => ({
        id: d.id, name: d.name ?? null,
        hasInit: typeof d.init === "function",
        hasBase: typeof d.base === "function",
      })),
      [kind + "Default"]: record[kind + "Default"] ?? null,
    });
    const replay = () => {
      providers().clear();
      record[kind + "Default"] = undefined;
      for (const e of record[kind + "Transforms"]) e.callback(editor());
    };
    const api = (name) => (input) => wrap(async () => {
      const result = await reverse(kind + "." + name, input || {});
      return result && result.data !== undefined ? result : { data: result };
    });
    const domain = {
      transform: (callback) => {
        const entry = { callback };
        record[kind + "Transforms"].push(entry);
        callback(editor());
        const dispose = () => {
          const i = record[kind + "Transforms"].indexOf(entry);
          if (i >= 0) { record[kind + "Transforms"].splice(i, 1); replay(); }
        };
        if (isEffect) record.scope.finalizers.push(dispose);
        return registration(dispose);
      },
      reload: () => wrap(async () => {
        replay();
        await reverse(kind + ".reload", snapshot()).catch(() => {});
      }),
    };
    if (kind === "vcs") {
      domain.get = api("get");
      domain.base = api("base");
      domain.branch = { list: api("branch.list") };
      domain.status = api("status");
      domain.diff = api("diff");
    } else {
      domain.list = api("list");
      domain.create = api("create");
      domain.refresh = api("refresh");
      domain.remove = api("remove");
    }
    return domain;
  };
  return {
    app: {},
    location: location || {},
    options: options || {},
    aisdk: hookDomain("aisdk"),
    session: Object.assign(hookDomain("session"), (() => {
      const call = (name) => (input) => wrap(() => reverse("session." + name, input || {}));
      const api = {};
      for (const name of ["list", "create", "get", "remove", "switchAgent",
        "switchModel", "prompt", "generate", "command", "compact",
        "synthetic", "interrupt", "update", "move", "context", "wait"])
        api[name] = call(name);
      api.form = {};
      for (const name of ["list", "create", "get", "reply", "cancel"])
        api.form[name] = call("form." + name);
      api.instructions = { entry: {} };
      for (const name of ["list", "put", "remove"])
        api.instructions.entry[name] = call("instructions.entry." + name);
      return api;
    })()),
    permission: hookDomain("permission"),
    shell: hookDomain("shell"),
    experimental: { push: hookDomain("push"), artifact: artifactDomain },
    push: hookDomain("push"),
    tool: Object.assign(hookDomain("tool"), transformDomain("tool")),
    agent: transformDomain("agent"),
    command: transformDomain("command"),
    provider: transformDomain("provider"),
    model: transformDomain("model"),
    event: { subscribe: (input) => subscribeHostEvents(input) },
    storage,
    rpc,
    plugin: { list: () => wrap(() => reverse("plugin.list", {}).catch(() => ({ data: [] }))) },
    credential: { activate: (input) => wrap(() => reverse("credential.activate", input || {})) },
    vcs: callbackDomain("vcs"),
    worktree: callbackDomain("worktree"),
  };
}
const hostEventSubscribers = new Set();
function subscribeHostEvents(input) {
  const types = input && input.types;
  const queue = [];
  let waiting = null;
  const push = (value) => {
    if (types && !types.includes(value.type)) return;
    if (waiting) { const w = waiting; waiting = null; w({ value, done: false }); } else queue.push(value);
  };
  hostEventSubscribers.add(push);
  return {
    [Symbol.asyncIterator]() { return this; },
    next() {
      if (queue.length) return Promise.resolve({ value: queue.shift(), done: false });
      return new Promise((resolve) => { waiting = resolve; });
    },
    return() { hostEventSubscribers.delete(push); return Promise.resolve({ value: undefined, done: true }); },
  };
}

async function load(params) {
  const mod = await import(pathToFileURL(params.path).href);
  const def = mod && mod.default;
  if (!def || typeof def.id !== "string" ||
      (typeof def.setup !== "function" && typeof def.effect !== "function")) {
    throw new Error("Plugin must export a default definition with an id and an effect or setup function.");
  }
  const form = typeof def.effect === "function" ? "effect" : "promise";
  const record = { id: def.id, hooks: [], tools: new Map(), rpcs: [], scope: { finalizers: [] }, cleanup: null, form,
    seed: params.state || {},
    transforms: { agent: [], command: [], provider: [], model: [] },
    artifactProviders: new Map(), artifactTransforms: [], artifactDefault: undefined,
    vcsProviders: new Map(), vcsTransforms: [], vcsDefault: undefined,
    worktreeProviders: new Map(), worktreeTransforms: [], worktreeDefault: undefined,
    state: {
      agent: (params.state && params.state.agent) || { agents: {}, default: undefined },
      command: (params.state && params.state.command) || {},
      provider: (params.state && params.state.provider) || {},
      model: (params.state && params.state.model) || { models: {}, defaultModel: undefined, providers: {} },
    } };
  const context = makeContext(record, params.options, params.location, form);
  try {
    if (form === "effect") {
      await runEff(def.effect(context), record.scope);
    } else {
      const cleanup = await def.setup(context);
      if (typeof cleanup === "function") record.cleanup = cleanup;
    }
  } catch (e) {
    await effectModule._closeScope(record.scope);
    throw e;
  }
  const previous = plugins.get(def.id);
  if (previous) await disposeRecord(previous);
  plugins.set(def.id, record);
  return {
    id: def.id,
    form,
    hooks: record.hooks.map((h) => ({ domain: h.domain, name: h.name, providerID: h.providerID ?? null })),
    tools: [...record.tools.values()].map((t) => ({
      name: t.name,
      description: t.description || "",
      input: t.input && typeof t.input === "object" ? t.input : null,
      async: typeof t.async === "boolean" ? t.async : null,
      native: t.native && typeof t.native === "object" ? t.native : null,
      freeform: t.freeform && typeof t.freeform === "object" ? t.freeform : null,
    })),
    rpcs: [...new Set(record.rpcs)],
    artifactProviders: [...record.artifactProviders.values()].map((d) => ({
      id: d.id, name: d.name, capabilities: d.capabilities || [],
      audiences: d.audiences || [], defaultAudience: d.defaultAudience,
      prompt: d.prompt || "", hasRead: typeof d.read === "function",
    })),
    artifactDefault: record.artifactDefault ?? null,
    vcsProviders: [...record.vcsProviders.values()].map((d) => ({
      id: d.id, name: d.name ?? null,
      hasInit: typeof d.init === "function",
      hasBase: typeof d.base === "function",
    })),
    vcsDefault: record.vcsDefault ?? null,
    worktreeProviders: [...record.worktreeProviders.values()].map((d) => ({
      id: d.id, name: d.name ?? null, hasInit: false, hasBase: false,
    })),
    worktreeDefault: record.worktreeDefault ?? null,
    commands: Object.values(record.state.command).map((c) => ({ name: c.name, description: c.description ?? null })),
    transforms: JSON.parse(JSON.stringify({
      agent: { agents: Object.values(record.state.agent.agents), default: record.state.agent.default ?? null },
      command: Object.values(record.state.command).map((c) => ({ name: c.name, description: c.description ?? null })),
      provider: Object.values(record.state.provider).map((r) => ({
        provider: r.provider,
        models: Object.values(r.models || {}),
        sourceConnection: r.sourceConnection ?? null,
      })),
      model: {
        models: Object.fromEntries(Object.entries(record.state.model.models)
          .map(([id, models]) => [id, Object.values(models)])),
        defaultModel: record.state.model.defaultModel ?? null,
      },
    })),
  };
}

async function disposeRecord(record) {
  if (record.cleanup) {
    try { await record.cleanup(); } catch (e) {
      process.stderr.write("plugin cleanup failed (" + record.id + "): " + errText(e) + "\n");
    }
    record.cleanup = null;
  }
  await effectModule._closeScope(record.scope);
  record.hooks.length = 0;
  record.tools.clear();
}

async function hook(params) {
  const record = plugins.get(params.pluginID);
  if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
  const event = params.event;
  for (const h of [...record.hooks]) {
    if (h.domain !== params.domain || h.name !== params.name) continue;
    if (h.providerID !== undefined && h.providerID !== null &&
        h.providerID !== params.providerID) continue;
    try {
      await runEff(h.callback(event), record.scope);
    } catch (e) {
      if (params.domain === "tool" && params.name === "execute.before") throw e;
      process.stderr.write("plugin hook failed (" + record.id + " " +
        params.domain + " " + params.name + "): " + errText(e) + "\n");
    }
  }
  return event;
}

async function tool(params) {
  const record = plugins.get(params.pluginID);
  if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
  const t = record.tools.get(params.name);
  if (!t) throw new Error("Tool not found: " + params.name);
  const result = await runEff(t.execute(params.input, params.context || {}), record.scope);
  if (typeof result === "string") return { content: result };
  return result ?? {};
}


// Invoke a vcs/worktree definition callback. Promise-form
// definitions receive (input, { signal }); abortAfterMs aborts
// the signal so a hung callback observes interruption, matching
// the Effect fiber interrupt the original delivers.
async function callbackCall(kind, params) {
  const record = plugins.get(params.pluginID);
  if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
  const definition = record[kind + "Providers"].get(params.providerID);
  if (!definition)
    throw new Error((kind === "vcs" ? "VCS provider" : "Worktree strategy") +
      " not found: " + params.providerID);
  const fn = definition[params.op];
  if (typeof fn !== "function")
    throw new Error("Unknown " + kind + " operation: " + params.op);
  const controller = new AbortController();
  const timer = params.abortAfterMs
    ? setTimeout(() => controller.abort(), params.abortAfterMs) : null;
  try {
    const result = record.form === "effect"
      ? await runEff(fn(params.input), record.scope)
      : await fn(params.input, { signal: controller.signal });
    return result ?? null;
  } finally {
    if (timer) clearTimeout(timer);
  }
}

const methods = {
  ping: async () => ({ ok: true }),
  load,
  hook,
  tool,
  rpc_call: async (params) => {
    try {
      const result = await rpcCall(params.rpcID, params.method, params.input);
      return { ok: true, result: result ?? null };
    } catch (failure) {
      return { ok: false, failure };
    }
  },
  command_execute: async (params) => {
    const record = plugins.get(params.pluginID);
    if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
    const definition = record.state.command[params.name];
    if (!definition) throw new Error("Command not found: " + params.name);
    try {
      await runEff(definition.execute(params.invocation || {}), record.scope);
    } catch (e) {
      throw new Error(errText(e) || "Command execution failed");
    }
    return { ok: true };
  },
  emit_event: async (params) => {
    for (const push of [...hostEventSubscribers]) push(params.event);
    return { ok: true };
  },
  artifact_call: async (params) => {
    const record = plugins.get(params.pluginID);
    if (!record) throw new Error("Plugin not loaded: " + params.pluginID);
    const definition = record.artifactProviders.get(params.providerID);
    if (!definition) throw new Error("Artifact provider not found: " + params.providerID);
    const b64 = (text) => Buffer.from(text || "", "base64");
    const input = params.input || {};
    const publishInput = () => ({
      id: input.id, title: input.title, entry: input.entry,
      visibility: input.visibility, destination: input.destination,
      manifest: input.manifest,
      assets: Object.fromEntries(Object.entries(input.assets || {}).map(([path, file]) => [path, {
        bytes: new Uint8Array(b64(file.bytesBase64)), contentType: file.contentType,
      }])),
      serverFiles: Object.fromEntries(Object.entries(input.serverFiles || {}).map(([path, bytes]) =>
        [path, new Uint8Array(b64(bytes))])),
      ...(input.receipt !== undefined && input.receipt !== null ? { receipt: input.receipt } : {}),
      ...(input.sessionID ? { sessionID: input.sessionID } : {}),
    });
    const target = () => ({
      id: input.id, title: input.title,
      ...(input.receipt !== undefined && input.receipt !== null ? { receipt: input.receipt } : {}),
    });
    if (params.op === "destination")
      return { destination: await runEff(definition.destination(target()), record.scope) };
    if (params.op === "create")
      return await runEff(definition.create(publishInput()), record.scope) ?? {};
    if (params.op === "update")
      return await runEff(definition.update(input.id, publishInput()), record.scope) ?? {};
    if (params.op === "read") {
      if (typeof definition.read !== "function")
        throw new Error("Artifact provider does not support read: " + params.providerID);
      const files = await runEff(definition.read(input.id,
        input.receipt === null ? undefined : input.receipt), record.scope);
      return { files: Object.fromEntries(Object.entries(files || {}).map(([path, bytes]) =>
        [path, Buffer.from(bytes).toString("base64")])) };
    }
    if (params.op === "delete") {
      await runEff(definition.delete(input.id,
        input.receipt === null ? undefined : input.receipt), record.scope);
      return { ok: true };
    }
    throw new Error("Unknown artifact operation: " + params.op);
  },

  vcs_call: async (params) => callbackCall("vcs", params),
  worktree_call: async (params) => callbackCall("worktree", params),
  dispose: async (params) => {
    const record = plugins.get(params.pluginID);
    if (record) { plugins.delete(params.pluginID); await disposeRecord(record); }
    return { ok: true };
  },
};

const rl = readline.createInterface({ input: process.stdin });
rl.on("line", async (line) => {
  if (!line.trim()) return;
  let msg;
  try { msg = JSON.parse(line); } catch { return; }
  if (msg.reverse_id !== undefined) {
    const pending = reversePending.get(msg.reverse_id);
    if (pending) {
      reversePending.delete(msg.reverse_id);
      if (msg.error !== undefined) pending.reject(new Error(String(msg.error)));
      else pending.resolve(msg.result ?? null);
    }
    return;
  }
  try {
    const fn = methods[msg.method];
    if (!fn) throw new Error("Unknown method: " + msg.method);
    const result = await fn(msg.params || {});
    send({ id: msg.id, result: result ?? null });
  } catch (e) {
    send({ id: msg.id, error: errText(e) });
  }
});
|}

(* Reverse RPC: plugin code calling back into the host (storage,
   list domains, credential activation). The handler receives the
   method name ("storage.get", "agent.list", ...) and JSON params;
   an Error reply rejects the plugin-side promise/effect. *)
type reverse_handler = string -> Json.t -> (Json.t, string) result

type host = {
  runtime : runtime;
  on_reverse : reverse_handler option;
  mutable events : Json.t list;
  mutable stashed : (int * Json.t) list;
  pid : int;
  stdin : Unix.file_descr;
  stdout : Unix.file_descr;
  stderr : Unix.file_descr;
  mutable buffer : string;
  mutable stderr_tail : string;
  mutable next_id : int;
  mutable closed : bool;
}

let max_frame = 16 * 1024 * 1024
let stderr_tail_limit = 1000

(* The host script outgrew the kernel's per-argument exec limit
   (MAX_ARG_STRLEN, 128 KiB), so it is materialized to a
   content-addressed temp file and executed by path. *)
let host_script_path () =
  let digest = Digest.to_hex (Digest.string host_script) in
  let path =
    Filename.concat (Filename.get_temp_dir_name ())
      ("ocaml-opencode-plugin-host-" ^ digest ^ ".js")
  in
  let up_to_date =
    try (Unix.stat path).Unix.st_size = String.length host_script
    with _ -> false
  in
  if not up_to_date then (
    let tmp = path ^ "." ^ string_of_int (Unix.getpid ()) ^ ".tmp" in
    let channel = open_out_bin tmp in
    output_string channel host_script;
    close_out channel;
    Unix.rename tmp path);
  path

(* Spawn one plugin host process. For JS plugins [program] is
   Bun/Node running the embedded host script; for an OCaml
   plugin [program] is the plugin executable itself and the
   NDJSON RPC on stdin/stdout is identical (Plugin_ocaml). *)
let spawn_program ?on_reverse ~kind ~program ~args () =
  let chosen = Some (kind, program) in
  match chosen with
  | None -> Error "No Bun or Node runtime found for JS plugins"
  | Some (kind, program) -> (
      let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
      match Unix.fork () with
      | 0 ->
          (try
             Unix.dup2 stdin_read Unix.stdin;
             Unix.dup2 stdout_write Unix.stdout;
             Unix.dup2 stderr_write Unix.stderr;
             List.iter Unix.close
               [
                 stdin_read;
                 stdin_write;
                 stdout_read;
                 stdout_write;
                 stderr_read;
                 stderr_write;
               ];
             Unix.execv program (Array.of_list (program :: args))
           with _ -> ());
          Unix._exit 127
      | pid ->
          Unix.close stdin_read;
          Unix.close stdout_write;
          Unix.close stderr_write;
          Unix.set_nonblock stderr_read;
          Ok
            {
              runtime = kind;
              on_reverse;
              events = [];
              stashed = [];
              pid;
              stdin = stdin_write;
              stdout = stdout_read;
              stderr = stderr_read;
              buffer = "";
              stderr_tail = "";
              next_id = 1;
              closed = false;
            }
      | exception Unix.Unix_error (error, _, _) ->
          List.iter
            (fun fd -> try Unix.close fd with _ -> ())
            [
              stdin_read;
              stdin_write;
              stdout_read;
              stdout_write;
              stderr_read;
              stderr_write;
            ];
          Error (Unix.error_message error))

let spawn ?runtime ?on_reverse ?(timeout_ms = 30_000) () =
  ignore timeout_ms;
  let chosen =
    match runtime with
    | Some (kind, path) -> Some (kind, path)
    | None -> find_runtime ()
  in
  match chosen with
  | None -> Error "No Bun or Node runtime found for JS plugins"
  | Some (kind, program) ->
      spawn_program ?on_reverse ~kind ~program
        ~args:[ host_script_path () ] ()

(* One OCaml plugin = one process; it answers the same load/
   hook/tool/... NDJSON requests the JS host answered. *)
let spawn_ocaml ?on_reverse ~program () =
  spawn_program ?on_reverse ~kind:Ocaml ~program ~args:[] ()

let drain_stderr host =
  let chunk = Bytes.create 4096 in
  let rec loop () =
    match Unix.read host.stderr chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        let text = host.stderr_tail ^ Bytes.sub_string chunk 0 n in
        let len = String.length text in
        host.stderr_tail <-
          (if len > stderr_tail_limit then
             String.sub text (len - stderr_tail_limit) stderr_tail_limit
           else text);
        loop ()
    | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
    | exception Unix.Unix_error _ -> ()
  in
  loop ()

let write_all fd text =
  let bytes = Bytes.of_string text in
  let rec loop offset =
    if offset < Bytes.length bytes then
      let written = Unix.write fd bytes offset (Bytes.length bytes - offset) in
      loop (offset + written)
  in
  loop 0

(* Read one NDJSON reply line, honouring the timeout; stderr is
   drained while waiting so a chatty plugin cannot deadlock. *)
let read_line host ~timeout_ms =
  let deadline = Unix.gettimeofday () +. (float_of_int timeout_ms /. 1000.) in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    match String.index_opt host.buffer '\n' with
    | Some index ->
        let line = String.sub host.buffer 0 index in
        host.buffer <-
          String.sub host.buffer (index + 1)
            (String.length host.buffer - index - 1);
        Ok line
    | None ->
        if String.length host.buffer > max_frame then
          Error "Plugin host frame exceeds 16 MiB"
        else
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0. then Error "Plugin host request timed out"
          else
            match Unix.select [ host.stdout; host.stderr ] [] [] remaining with
            | [], _, _ -> Error "Plugin host request timed out"
            | ready, _, _ ->
                if List.mem host.stderr ready then drain_stderr host;
                if List.mem host.stdout ready then (
                  match Unix.read host.stdout chunk 0 (Bytes.length chunk) with
                  | 0 ->
                      drain_stderr host;
                      Error
                        (Printf.sprintf
                           "Plugin host process exited: %s"
                           (String.trim host.stderr_tail))
                  | n ->
                      host.buffer <-
                        host.buffer ^ Bytes.sub_string chunk 0 n;
                      loop ()
                  | exception Unix.Unix_error (error, _, _) ->
                      Error (Unix.error_message error))
                else loop ()
            | exception Unix.Unix_error (error, _, _) ->
                Error (Unix.error_message error)
  in
  loop ()

let request ?(timeout_ms = 30_000) host method_name params =
  if host.closed then Error "Plugin host is closed"
  else
    let id = host.next_id in
    host.next_id <- id + 1;
    let payload =
      Json.Object
        [
          ("id", Json.Number (string_of_int id));
          ("method", Json.String method_name);
          ("params", params);
        ]
    in
    (* Writer thread: a >4KiB payload written inline deadlocks
       when the host fills stdout (reverse RPC / events) before
       consuming stdin; reading replies concurrently drains it. *)
    let write_error = ref None in
    let _writer =
      Thread.create
        (fun () ->
          match write_all host.stdin (Json.to_string payload ^ "\n") with
          | () -> ()
          | exception Unix.Unix_error (error, _, _) ->
              write_error := Some (Unix.error_message error))
        ()
    in
    match !write_error with
    | Some message -> Error message
    | None -> (
        let reply_of message =
          match Json.find "error" message with
          | Some (Json.String text) -> Error text
          | _ ->
              Ok
                (match Json.find "result" message with
                 | Some result -> result
                 | None -> Json.Null)
        in
        (* While awaiting our reply, service reverse RPC calls from
           plugin code and queue unsolicited rpc events; replies to
           nested requests (a reverse handler calling back in) are
           stashed for their own await. *)
        let service_reverse message =
          match
            ( Json.find "reverse_id" message,
              Json.find "method" message )
          with
          | Some reverse_id, Some (Json.String method_name) ->
              let params =
                match Json.find "params" message with
                | Some params -> params
                | None -> Json.Object []
              in
              let outcome =
                match host.on_reverse with
                | Some handler -> (
                    match handler method_name params with
                    | Ok result ->
                        Json.Object
                          [ ("reverse_id", reverse_id); ("result", result) ]
                    | Error text ->
                        Json.Object
                          [
                            ("reverse_id", reverse_id);
                            ("error", Json.String text);
                          ])
                | None ->
                    Json.Object
                      [
                        ("reverse_id", reverse_id);
                        ( "error",
                          Json.String
                            ("Reverse RPC is not available: " ^ method_name)
                        );
                      ]
              in
              (try write_all host.stdin (Json.to_string outcome ^ "\n")
               with Unix.Unix_error _ -> ());
              true
          | _ -> false
        in
        let rec await_reply () =
          match List.assoc_opt id host.stashed with
          | Some message ->
              host.stashed <- List.remove_assoc id host.stashed;
              reply_of message
          | None -> (
              match read_line host ~timeout_ms with
              | Error _ as error -> error
              | Ok line -> (
                  match Json.parse line with
                  | Error _ -> await_reply ()
                  | Ok message ->
                      if service_reverse message then await_reply ()
                      else if Json.find "event" message <> None then begin
                        host.events <- host.events @ [ message ];
                        await_reply ()
                      end
                      else (
                        match Json.find "id" message with
                        | Some value when Json.as_int value = Some id ->
                            reply_of message
                        | Some value -> (
                            match Json.as_int value with
                            | Some other ->
                                host.stashed <-
                                  (other, message) :: host.stashed;
                                await_reply ()
                            | None -> await_reply ())
                        | None -> await_reply ())))
        in
        await_reply ())

type hook_registration = {
  domain : string;
  name : string;
  provider_id : string option;
}

type tool_info = {
  name : string;
  description : string;
  input : Json.t option;
  (* ToolDefinition.async / native declared by the plugin tool
     (ai schema/tools.ts); read through when present. *)
  async_ : bool option;
  native : Json.t option;
  freeform : Ai_freeform.format option;
}

type form = Effect_form | Promise_form

type command_info = { name : string; description : string option }

(* experimental.artifact provider definition metadata; the
   callbacks stay in the JS host (artifact_call). *)
type artifact_provider_info = {
  artifact_id : string;
  artifact_name : string;
  capabilities : string list;
  audiences : string list;
  default_audience : string;
  prompt : string;
  has_read : bool;
}

(* vcs/worktree provider metadata (plugin/{effect,promise}/
   {vcs,worktree}.ts): callbacks stay in the JS host
   (vcs_call/worktree_call). *)
type callback_provider_info = {
  provider_id : string;
  provider_name : string option;
  has_init : bool;
  has_base : bool;
}

type loaded = {
  id : string;
  form : form;
  hooks : hook_registration list;
  tools : tool_info list;
  rpcs : string list;
  commands : command_info list;
  transforms : Json.t;
  (* Mutable: experimental.artifact reload replays the transform
     callbacks in the host and pushes a fresh snapshot back
     (artifact.reload reverse RPC). *)
  mutable artifact_providers : artifact_provider_info list;
  mutable artifact_default : string option;
  mutable vcs_providers : callback_provider_info list;
  mutable vcs_default : string option;
  mutable worktree_providers : callback_provider_info list;
  mutable worktree_default : string option;
}

let string_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let artifact_providers_of_json result =
  let strings name item =
    match Json.find name item with
    | Some (Json.Array items) ->
        List.filter_map
          (function Json.String value -> Some value | _ -> None)
          items
    | _ -> []
  in
  match Json.find "artifactProviders" result with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match string_field "id" item with
          | Some artifact_id ->
              Some
                {
                  artifact_id;
                  artifact_name =
                    Option.value (string_field "name" item)
                      ~default:artifact_id;
                  capabilities = strings "capabilities" item;
                  audiences = strings "audiences" item;
                  default_audience =
                    Option.value (string_field "defaultAudience" item)
                      ~default:"local";
                  prompt =
                    Option.value (string_field "prompt" item) ~default:"";
                  has_read =
                    (match Json.find "hasRead" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                }
          | None -> None)
        items
  | _ -> []

(* artifact.reload reverse RPC: replace a loaded plugin's provider
   snapshot with the host's replayed transform result. *)
let apply_artifact_reload (loaded : loaded) params =
  loaded.artifact_providers <- artifact_providers_of_json params;
  loaded.artifact_default <- string_field "artifactDefault" params

let callback_providers_of_json kind result =
  match Json.find (kind ^ "Providers") result with
  | Some (Json.Array items) ->
      List.filter_map
        (fun item ->
          match string_field "id" item with
          | Some provider_id ->
              Some
                {
                  provider_id;
                  provider_name = string_field "name" item;
                  has_init =
                    (match Json.find "hasInit" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                  has_base =
                    (match Json.find "hasBase" item with
                     | Some (Json.Bool value) -> value
                     | _ -> false);
                }
          | None -> None)
        items
  | _ -> []

(* vcs.reload / worktree.reload reverse RPC: replace the loaded
   plugin's provider snapshot with the host's replayed result. *)
let apply_callback_reload (loaded : loaded) kind params =
  if Json.find (kind ^ "Providers") params = None then ()
  else if kind = "vcs" then begin
    loaded.vcs_providers <- callback_providers_of_json "vcs" params;
    loaded.vcs_default <- string_field "vcsDefault" params
  end
  else begin
    loaded.worktree_providers <-
      callback_providers_of_json "worktree" params;
    loaded.worktree_default <- string_field "worktreeDefault" params
  end


let load ?timeout_ms ?(options = Json.Object []) ?(location = Json.Object [])
    ?(state = Json.Object []) host ~path =
  if not (Sys.file_exists path) then
    Error (Plugin.entrypoint_not_found path)
  else
    let params =
      Json.Object
        [
          ("path", Json.String path);
          ("options", options);
          ("location", location);
          ("state", state);
        ]
    in
    match request ?timeout_ms host "load" params with
    | Error _ as error -> error
    | Ok result -> (
        match string_field "id" result with
        | None -> Error Plugin.invalid_definition
        | Some id ->
            let hooks =
              match Json.find "hooks" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match (string_field "domain" item, string_field "name" item)
                      with
                      | Some domain, Some name
                        when Plugin.is_hook_point domain name ->
                          Some
                            {
                              domain;
                              name;
                              provider_id = string_field "providerID" item;
                            }
                      | _ -> None)
                    items
              | _ -> []
            in
            let tools =
              match Json.find "tools" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match string_field "name" item with
                      | Some name ->
                          Some
                            {
                              name;
                              description =
                                Option.value
                                  (string_field "description" item)
                                  ~default:"";
                              input =
                                (match Json.find "input" item with
                                 | Some Json.Null -> None
                                 | other -> other);
                              async_ =
                                (match Json.find "async" item with
                                 | Some (Json.Bool value) -> Some value
                                 | _ -> None);
                              native =
                                (match Json.find "native" item with
                                 | Some (Json.Object _ as value) -> Some value
                                 | _ -> None);
                              freeform =
                                Option.bind (Json.find "freeform" item)
                                  Ai_freeform.format_of_json;
                            }
                      | None -> None)
                    items
              | _ -> []
            in
            let form =
              match string_field "form" result with
              | Some "effect" -> Effect_form
              | _ -> Promise_form
            in
            let rpcs =
              match Json.find "rpcs" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (function Json.String id -> Some id | _ -> None)
                    items
              | _ -> []
            in
            let commands =
              match Json.find "commands" result with
              | Some (Json.Array items) ->
                  List.filter_map
                    (fun item ->
                      match string_field "name" item with
                      | Some name ->
                          Some
                            {
                              name;
                              description = string_field "description" item;
                            }
                      | None -> None)
                    items
              | _ -> []
            in
            let transforms =
              match Json.find "transforms" result with
              | Some value -> value
              | None -> Json.Object []
            in
            let artifact_providers = artifact_providers_of_json result in
            let artifact_default = string_field "artifactDefault" result in
            let vcs_providers = callback_providers_of_json "vcs" result in
            let vcs_default = string_field "vcsDefault" result in
            let worktree_providers =
              callback_providers_of_json "worktree" result
            in
            let worktree_default = string_field "worktreeDefault" result in
            Ok
              {
                id;
                form;
                hooks;
                tools;
                rpcs;
                commands;
                transforms;
                artifact_providers;
                artifact_default;
                vcs_providers;
                vcs_default;
                worktree_providers;
                worktree_default;
              })

(* Trigger one plugin's callbacks for a hook point over the shared
   mutable event; the mutated event comes back. Only tool
   execute.before surfaces an error; the host swallows the rest. *)
let trigger_hook ?timeout_ms ?provider_id host ~plugin_id ~domain ~name event
    =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("domain", Json.String domain);
        ("name", Json.String name);
        ( "providerID",
          match provider_id with
          | Some id -> Json.String id
          | None -> Json.Null );
        ("event", event);
      ]
  in
  request ?timeout_ms host "hook" params

let call_tool ?timeout_ms ?(context = Json.Object []) host ~plugin_id ~name
    ~input =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("name", Json.String name);
        ("input", input);
        ("context", context);
      ]
  in
  request ?timeout_ms host "tool" params

(* Execute a command a plugin registered through command.transform;
   unknown names fail with the original NotFound wording. *)
let command_execute ?timeout_ms host ~plugin_id ~name ~invocation =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("name", Json.String name);
        ("invocation", invocation);
      ]
  in
  match request ?timeout_ms host "command_execute" params with
  | Ok _ -> Ok ()
  | Error _ as error -> error

(* experimental.artifact provider callback in the JS host:
   destination/create/update/read/delete over JSON (file bytes
   base64, see the host artifact_call method). *)
let artifact_call ?timeout_ms host ~plugin_id ~provider_id ~op ~input =
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("providerID", Json.String provider_id);
        ("op", Json.String op);
        ("input", input);
      ]
  in
  request ?timeout_ms host "artifact_call" params

(* Invoke a vcs/worktree definition callback in the host. The
   abort deadline fires just before the request timeout so a
   hung promise-form callback observes its AbortSignal. *)
let callback_call kind ?timeout_ms host ~plugin_id ~provider_id ~op ~input =
  let timeout_ms = Option.value timeout_ms ~default:30_000 in
  let params =
    Json.Object
      [
        ("pluginID", Json.String plugin_id);
        ("providerID", Json.String provider_id);
        ("op", Json.String op);
        ("input", input);
        ( "abortAfterMs",
          Json.Number (string_of_int (max 1 (timeout_ms - 50))) );
      ]
  in
  request ~timeout_ms host (kind ^ "_call") params

let vcs_call = callback_call "vcs"
let worktree_call = callback_call "worktree"

let dispose ?timeout_ms host ~plugin_id =
  match
    request ?timeout_ms host "dispose"
      (Json.Object [ ("pluginID", Json.String plugin_id) ])
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let ping ?timeout_ms host =
  match request ?timeout_ms host "ping" (Json.Object []) with
  | Ok _ -> Ok ()
  | Error _ as error -> error

(* RPC failure shape from core/src/rpc.ts: {type, message, data?}
   with rpc.unavailable / rpc.method_not_found / rpc.internal for
   system errors and the declared type for handler errors. *)
type rpc_failure = { type_ : string; message : string; data : Json.t option }

let rpc_call ?timeout_ms host ~rpc_id ~method_name ~input :
    (Json.t, rpc_failure) result =
  let params =
    Json.Object
      [
        ("rpcID", Json.String rpc_id);
        ("method", Json.String method_name);
        ("input", input);
      ]
  in
  match request ?timeout_ms host "rpc_call" params with
  | Error message ->
      Error { type_ = "rpc.internal"; message; data = None }
  | Ok result -> (
      match Json.find "ok" result with
      | Some (Json.Bool true) ->
          Ok
            (match Json.find "result" result with
             | Some value -> value
             | None -> Json.Null)
      | _ ->
          let failure =
            match Json.find "failure" result with
            | Some failure -> failure
            | None -> Json.Object []
          in
          Error
            {
              type_ =
                Option.value (string_field "type" failure)
                  ~default:"rpc.internal";
              message =
                Option.value (string_field "message" failure)
                  ~default:"RPC call failed";
              data = Json.find "data" failure;
            })

(* Unsolicited rpc events emitted by plugins, oldest first. *)
let drain_events host =
  let events = host.events in
  host.events <- [];
  events

let emit_event ?timeout_ms host event =
  match
    request ?timeout_ms host "emit_event"
      (Json.Object [ ("event", event) ])
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let shutdown host =
  if not host.closed then begin
    host.closed <- true;
    (try Unix.close host.stdin with _ -> ());
    let deadline = Unix.gettimeofday () +. 3. in
    let rec wait () =
      match Unix.waitpid [ Unix.WNOHANG ] host.pid with
      | 0, _ ->
          if Unix.gettimeofday () < deadline then begin
            Unix.sleepf 0.05;
            wait ()
          end
          else begin
            (try Unix.kill host.pid Sys.sigkill with _ -> ());
            ignore (Unix.waitpid [] host.pid)
          end
      | _ -> ()
      | exception Unix.Unix_error _ -> ()
    in
    wait ();
    (try Unix.close host.stdout with _ -> ());
    (try Unix.close host.stderr with _ -> ())
  end
