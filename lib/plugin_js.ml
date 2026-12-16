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

type runtime = Bun | Node

let runtime_name = function Bun -> "bun" | Node -> "node"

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
  match find_in_path "bun" with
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
    constructor(run) { this._run = run; }
    pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); }
    *[Symbol.iterator]() { return yield this; }
  }
  const eff = (run) => new Eff(run);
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
  function forkFiber(self, env, scoped) {
    let rejectInterrupt;
    const signal = {
      interrupted: false,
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
        rejectInterrupt(new InterruptedError());
      }
      await promise.catch(() => {});
    });
    if (scoped && env.scope) env.scope.finalizers.push(() => interrupt);
    return {
      _tag: "Fiber",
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
      // Context.Service<Service, Impl>()("id") and Context.Service("id")
      if (typeof arguments[0] === "string") return makeTag(arguments[0]);
      return (id) => makeTag(id);
    },
    GenericTag: (id) => makeTag(id),
    Tag: (id) => makeTag(id),
    empty: () => new Map(),
    make: (tag, impl) => new Map([[tagKey(tag), impl]]),
    add: (ctx, tag, impl) => { const next = new Map(ctx); next.set(tagKey(tag), impl); return next; },
    get: (ctx, tag) => {
      if (!ctx || !ctx.has(tagKey(tag))) throw new Error("Service not found: " + tagKey(tag));
      return ctx.get(tagKey(tag));
    },
    getOption: (ctx, tag) =>
      ctx && ctx.has(tagKey(tag)) ? { _tag: "Some", value: ctx.get(tagKey(tag)) } : { _tag: "None" },
    merge: (a, b) => new Map([...(a || []), ...(b || [])]),
    isContext: (v) => v instanceof Map,
  };
  const isLayer = (v) => !!(v && v._layer);
  const makeLayer = (build) => ({ _layer: true, build, pipe(...fns) { return fns.reduce((a, f) => f(a), this); } });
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
    jittered: dualSchedule((self) => makeSchedule((state, input) => {
      const step = self.next(state, input);
      if (step.done) return step;
      return { ...step, delay: step.delay * (0.5 + Math.random()) };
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
  const schemaError = (message) => { const e = new Error(message); e._tag = "SchemaError"; return e; };
  const typeName = (v) => v === null ? "null" : Array.isArray(v) ? "array" : typeof v;
  const makeSchema = (kind, decode, extra) => Object.assign({
    _schema: true, kind, decode, encode: decode,
    pipe(...fns) { return fns.reduce((acc, fn) => fn(acc), this); },
  }, extra || {});
  const check = (pred, expected) => (v) => {
    if (!pred(v)) throw schemaError("Expected " + expected + ", actual " + typeName(v) + ": " + JSON.stringify(v));
    return v;
  };
  const Schema = {
    String: makeSchema("string", check((v) => typeof v === "string", "string")),
    Number: makeSchema("number", check((v) => typeof v === "number" && !Number.isNaN(v), "number")),
    Finite: makeSchema("number", check((v) => typeof v === "number" && Number.isFinite(v), "finite number")),
    Int: makeSchema("number", check((v) => Number.isInteger(v), "integer")),
    Boolean: makeSchema("boolean", check((v) => typeof v === "boolean", "boolean")),
    Unknown: makeSchema("unknown", (v) => v),
    Any: makeSchema("unknown", (v) => v),
    Void: makeSchema("void", (v) => { if (v !== undefined) throw schemaError("Expected void"); return v; }),
    Null: makeSchema("null", check((v) => v === null, "null")),
    Undefined: makeSchema("undefined", check((v) => v === undefined, "undefined")),
    Json: makeSchema("json", (v) => { JSON.stringify(v); return v; }),
    Literal: (...values) => makeSchema("literal", (v) => {
      if (!values.includes(v)) throw schemaError("Expected " + values.map((x) => JSON.stringify(x)).join(" | ") + ", actual " + JSON.stringify(v));
      return v;
    }),
    Struct: (fields) => makeSchema("struct", (v) => {
      if (!v || typeof v !== "object" || Array.isArray(v))
        throw schemaError("Expected object, actual " + typeName(v));
      const out = {};
      for (const [key, field] of Object.entries(fields)) {
        if (v[key] === undefined) {
          if (field && field._optional) continue;
          throw schemaError("Missing key: " + key);
        }
        try { out[key] = (field._optional ? field.schema : field).decode(v[key]); }
        catch (e) { throw schemaError(key + ": " + e.message); }
      }
      return out;
    }),
    Array: (item) => makeSchema("array", (v) => {
      if (!Array.isArray(v)) throw schemaError("Expected array, actual " + typeName(v));
      return v.map((x, i) => { try { return item.decode(x); } catch (e) { throw schemaError("[" + i + "]: " + e.message); } });
    }),
    Record: (keySchema, valueSchema) => makeSchema("record", (v) => {
      if (!v || typeof v !== "object" || Array.isArray(v)) throw schemaError("Expected record");
      const out = {};
      for (const [k, val] of Object.entries(v)) { keySchema.decode(k); out[k] = valueSchema.decode(val); }
      return out;
    }),
    Union: (...members) => makeSchema("union", (v) => {
      let last;
      for (const member of members) { try { return member.decode(v); } catch (e) { last = e; } }
      throw schemaError("Expected union member: " + (last ? last.message : ""));
    }),
    optional: (schema) => isSchema(schema)
      ? Object.assign(makeSchema("optional", (v) => v === undefined ? undefined : schema.decode(v)), { _optional: true, schema })
      : (s) => Schema.optional(s),
    NullOr: (schema) => Schema.Union(Schema.Null, schema),
    UndefinedOr: (schema) => Schema.Union(Schema.Undefined, schema),
    Tuple: (...items) => makeSchema("tuple", (v) => {
      if (!Array.isArray(v) || v.length !== items.length) throw schemaError("Expected tuple of " + items.length);
      return items.map((item, i) => item.decode(v[i]));
    }),
    filter: (pred, opts) => (schema) => makeSchema(schema.kind, (v) => {
      const out = schema.decode(v);
      if (!pred(out)) throw schemaError((opts && opts.message) || "Filter failed");
      return out;
    }),
    int: () => Schema.filter((v) => Number.isInteger(v), { message: "Expected integer" }),
    minLength: (n) => Schema.filter((v) => v.length >= n, { message: "Expected length >= " + n }),
    maxLength: (n) => Schema.filter((v) => v.length <= n, { message: "Expected length <= " + n }),
    pattern: (re) => Schema.filter((v) => re.test(v), { message: "Expected pattern " + re }),
    greaterThanOrEqualTo: (n) => Schema.filter((v) => v >= n),
    lessThanOrEqualTo: (n) => Schema.filter((v) => v <= n),
    isSchema,
    is: (schema) => (v) => { try { schema.decode(v); return true; } catch { return false; } },
    decodeUnknownSync: (schema) => (v) => schema.decode(v),
    encodeSync: (schema) => (v) => schema.encode(v),
    decodeUnknownEffect: (schema) => (v) => eff(async () => schema.decode(v)),
    encodeUnknownEffect: (schema) => (v) => eff(async () => schema.encode(v)),
    decodeUnknownOption: (schema) => (v) => {
      try { return { _tag: "Some", value: schema.decode(v) }; } catch { return { _tag: "None" }; }
    },
    fromJsonString: (schema) => makeSchema("jsonString", (v) => {
      if (typeof v !== "string") throw schemaError("Expected JSON string");
      return schema.decode(JSON.parse(v));
    }),
    suspend: (fn) => makeSchema("suspend", (v) => fn().decode(v)),
    transform: (from, to, opts) => Object.assign(makeSchema("transform", (v) => opts.decode(from.decode(v))),
      { encode: (v) => from.encode(opts.encode(to.decode(v))) }),
    TaggedStruct: (tag, fields) => Schema.Struct({ _tag: Schema.Literal(tag), ...fields }),
    Enums: (obj) => Schema.Literal(...Object.values(obj)),
  };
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
  const dualStream = (fn) => function (...args) {
    if (args.length >= fn.length && isStream(args[0])) return fn(...args);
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
  Stream.catch = Stream.catchAll;
  Stream.runFold = dualStream((self, initial, fn) => eff(async (env) => {
    let acc = initial;
    for await (const item of self._make(env)) acc = fn(acc, item);
    return acc;
  }));
  // ---- Effect ----
  const Effect = {
    succeed: (v) => eff(async () => v),
    sync: (fn) => eff(async () => fn()),
    promise: (fn) => eff(async () => fn()),
    tryPromise: (opts) => eff(async () => {
      try { return await (typeof opts === "function" ? opts() : opts.try()); }
      catch (e) { throw opts && opts.catch ? opts.catch(e) : e; }
    }),
    try: (opts) => eff(async () => {
      try { return typeof opts === "function" ? opts() : opts.try(); }
      catch (e) { throw opts && opts.catch ? opts.catch(e) : e; }
    }),
    fail: (e) => eff(async () => { throw e; }),
    die: (e) => eff(async () => { throw e instanceof Error ? e : new Error(String(e)); }),
    void: eff(async () => undefined),
    unit: eff(async () => undefined),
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
    map: dual((self, fn) => eff(async (env) => fn(await runEff(self, env)))),
    flatMap: dual((self, fn) => eff(async (env) => runEff(fn(await runEff(self, env)), env))),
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
    sleep: (d) => eff(() => sleepMs(durationMs(d))),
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
      const provided = isLayer(layer) ? await layer.build(env) : layer;
      return runEff(self, childEnv(env, { context: Context.merge(env.context, provided) }));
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
    runSync: (self) => { throw new Error("Effect.runSync is not supported in the plugin host"); },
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
  const Scope = {
    Scope: makeTag("Scope"),
    make: () => eff(async () => ({ finalizers: [] })),
    close: (scope) => eff(async () => closeScope(scope)),
    addFinalizer: (scope, fin) => eff(async () => { scope.finalizers.push(fin); }),
  };
  const Deferred = {
    make: () => eff(async () => {
      let resolve, reject, done = false, value;
      const promise = new Promise((res, rej) => { resolve = res; reject = rej; });
      promise.catch(() => {});
      return {
        _deferred: true,
        await: eff(async () => promise),
        succeed: (v) => eff(async () => { if (!done) { done = true; value = v; resolve(v); } return !done; }),
        fail: (e) => eff(async () => { if (!done) { done = true; reject(e); } }),
        isDone: eff(async () => done),
        poll: eff(async () => done ? { _tag: "Success", value } : undefined),
      };
    }),
    await: (d) => d.await,
    succeed: (d, v) => d.succeed(v),
    fail: (d, e) => d.fail(e),
    isDone: (d) => d.isDone,
  };
  const Fiber = {
    join: (fiber) => fiber.join,
    await: (fiber) => fiber.await,
    interrupt: (fiber) => fiber.interrupt,
    poll: (fiber) => fiber.poll,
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
  return { Effect, Scope, Stream, Layer, Context, Schedule, Schema, Deferred, Fiber, Exit, Option, Either,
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
    experimental: { push: hookDomain("push") },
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
    })),
    rpcs: [...new Set(record.rpcs)],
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

let spawn ?runtime ?on_reverse ?(timeout_ms = 30_000) () =
  ignore timeout_ms;
  let chosen =
    match runtime with
    | Some (kind, path) -> Some (kind, path)
    | None -> find_runtime ()
  in
  match chosen with
  | None -> Error "No Bun or Node runtime found for JS plugins"
  | Some (kind, program) -> (
      let stdin_read, stdin_write = Unix.pipe () in
      let stdout_read, stdout_write = Unix.pipe () in
      let stderr_read, stderr_write = Unix.pipe () in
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
             Unix.execv program [| program; "-e"; host_script |]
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
    match write_all host.stdin (Json.to_string payload ^ "\n") with
    | exception Unix.Unix_error (error, _, _) ->
        Error (Unix.error_message error)
    | () -> (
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
}

type form = Effect_form | Promise_form

type command_info = { name : string; description : string option }

type loaded = {
  id : string;
  form : form;
  hooks : hook_registration list;
  tools : tool_info list;
  rpcs : string list;
  commands : command_info list;
  transforms : Json.t;
}

let string_field name json =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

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
            Ok { id; form; hooks; tools; rpcs; commands; transforms })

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
