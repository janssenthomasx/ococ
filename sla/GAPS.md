# SLA frontend gaps hit by the ococ port

Each entry: construct, minimal reproduction (against
ocaml-sci-sla `test_sla --run-file`, 2026-12-19), expected
semantics, and the workaround used in this port. Gaps are fixed in
the xiaomao-sla segment through the five gates, not here.

## G1. No native-string substring / slice-to-string conversion (str_view_coerce)

- Construct: build a `string` value from a byte range of another
  string (OCaml `String.sub`).
- Repro: `return __slice_view(PTR_BYTE_ADD(STR_PTR(s), 2), 3);`
  from a `-> string` fn rejects ("expected a string literal,
  string variable, string field or computed string"); binding the
  view to a `string` let rejects ("annotated ptr but value has
  type &[u8]"); returning a view over a heap buffer rejects with
  `error.BorrowEscape`. `format("{}", view)` and `view + ""` also
  reject. There is no `string` constructor from (ptr, len).
- Expected: a conversion from a byte view / (ptr, len) pair to an
  owned `string` (copying bytes that must outlive the frame, like
  computed strings stored into fields already do).
- Workaround: OCaml strings are represented as `Str` (ptr+len
  over an owned buffer) in `sla/crates/str_util/src/str_util.sla`, built with
  `sa_string_from_bytes` / `sa_string_concat`. This is the
  sla_std Str surface; behavior is byte-exact.

## G2. No tuple types

- Construct: `(string * string)` return (OCaml `Model.parse`).
- Repro: `fn pair() -> (i64, i64) { return (3, 4); }` rejects at
  parse time ("expected a type, found '('").
- Expected: tuple types with construction and `.0` / pattern
  projection, or an equivalent product surface.
- Workaround: two-field structs (`ModelPair { provider, model }`).
  Behavior (the two component values) is identical; the API shape
  differs and is documented at the port site.

## G3. Panics carry no message

- Construct: OCaml `failwith message` (observable `Failure msg`).
- Repro: SLA `panic(n)` takes only a numeric code; there is no
  `panic_msg(string)` or Result-to-exception bridge. A ported
  `parse_exn` on invalid input traps with exit 141 and no text
  (evidence: model_ref_exn_sla.txt), while OCaml raises
  `Failure "Invalid model reference: ..."`.
- Expected: a message-carrying panic whose text is observable by
  the caller / test harness.
- Workaround: `model_ref_parse_exn` panics with code 9101 on the
  error path. Success path is identical; the failure message text
  is still produced exactly by `model_ref_parse`'s `Err` value
  (differential-verified), only its delivery as an exception
  message is missing.

## G4. Vec<u8> is not a packed byte array; &v[0] cast path is broken

- Construct: bytes-to-string from a `Vec<u8>` (sla_std
  `str_from_bytes_v` idiom: `&v[0] as u64` then
  `sa_string_from_bytes(ptr, len)`).
- Repro: elements live in 8-byte slots (probed: element i at
  `VEC_AS_PTR(v)+8*i`), so copying `len` raw bytes from
  `VEC_AS_PTR` yields `x\0` for `[120, 121]`. The
  `&v[0] as u64 as ptr` form yields an empty string (len 0).
- Expected: either packed `Vec<u8>` storage, or a documented
  bytes view / `VEC_AS_PTR` contract stating the element stride.
- Workaround: `str_from_vec` packs bytes through
  `RAW_ALLOC` + `PTR_WRITE_U64` (little-endian chunks) before
  `sa_string_from_bytes`.

## G5. No aggregate Box payloads (recursive structs)

- Construct: `struct E { cause: Option<Box<E>> }` (OCaml
  recursive record `cause : error option`).
- Repro: rejects with "Box<E> is not in the sla unit 21 subset
  (scalar payloads only; aggregate payloads are a later slice)".
- Expected: `Box<T>` for aggregate T with construction, deref
  match, and deep-copy independence, so recursive types can be
  represented directly.
- Workaround: `error_summary` flattens the cause chain into a
  `Vec<ErrorNode>` at construction (`make` appends the cause's
  node and its causes). `from` / `entry_json` / `to_json` outputs
  are identical for every acyclic error, which is every error
  constructible in SLA.

## G6. No f64 in aggregates

- Construct: f64 struct field, `Option<f64>` field, f64 enum
  payload, `Vec<f64>` (OCaml `errno : float option`,
  `` `Number of float ``, `Message.Float of float`).
- Repro: all reject with "fields of type 'f64' are not in the sla
  unit 9 subset" / "Vec<f64> is not in the sla unit 9 subset".
  f64 scalars, parameters, returns, arithmetic, casts and
  printing all work.
- Expected: f64 stored in struct/enum/Vec payloads with exact
  IEEE-754 value preservation.
- Workaround: aggregates store the f64 bit pattern as `u64`
  (`sla/crates/float_bits_util/src/float_bits_util.sla` converts
  f64 <-> bits exactly for every non-NaN value, subnormals and
  infinities included). NaN sign/payload is unobservable in SLA
  (probed 2026-12-19: `0.0/0.0` and its negation both print
  "nan", all comparisons false) and unpreservable without a
  bitcast, so NaN canonicalizes to 0x7ff8000000000000 on both
  sides of the differential; OCaml's `nan` constant
  (0x7ff0000000000001) is the one value whose bits differ, and
  only `Int64.bits_of_float` can observe it. A f64 bitcast
  (`f64_to_bits` / `f64_from_bits` intrinsics) or f64 aggregate
  storage closes this completely.

## G7. Cyclic recursive values cannot be constructed

- Construct: OCaml `let rec e = { ...; cause = Some e }` cycles,
  guarded in `Error_summary.from` by `List.memq` physical
  identity.
- Repro: with G5 unimplemented and value semantics throughout,
  no SLA program can build a cyclic error, so the identity guard
  has no observable case.
- Expected: with G5, a way to observe node identity (physical
  equality) so the guard can be mirrored exactly.
- Workaround: none needed for constructible inputs; the OCaml
  oracle records the cyclic case as separate evidence
  (error_summary_cycle_evidence.txt) and the SLA `from`
  implements the 8-entry cap, which bounds every chain.

## G8. Spurious duplicate-function rejection with many same-signature functions

- Construct: many `() -> Json` functions (one per test value),
  defined and called.
- Repro (2026-12-19): with `json_val_0`..`json_val_14`
  (`() -> Json`) defined, adding and calling a 16th
  `() -> Json` function rejects with "Redeclaration: duplicate
  function `json_val_15` is already defined (identical
  parameters and return type)" -- for any name and any body.
  Defining without calling, or calling with a different
  signature, passes. Minimal probes p_dup3..p_dup11.
- Expected: distinct names never collide; overload groups keyed
  by name + signature accept any count.
- Workaround: test values are built by a few `(i64) -> Json`
  dispatch functions instead of one function per value.
- Addendum (slice2, 2026-12-19): the same spurious
  "duplicate function" rejection also fires for a single
  function whose body returns early from inside a `match`
  inside a `while` loop over an aggregate-typed `Option`
  (`Option<JsonT>` found-flag pattern in json_find_in_fields).
  Renaming does not help; restructuring the loop with a
  `done` bool flag and one trailing return passes. The
  scalar-Option form of the same pattern (unicode_norm's
  `Option<i64>` lookups) compiles, so the trigger involves
  the aggregate payload. Same workaround family: avoid the
  early-return-inside-match-inside-while shape for aggregate
  Options.

## G9. Per-function instruction limit vs inlined deep-copy cost

- Construct: `Vec<Json>` pushes / aggregate constructions in
  bulk (test value tables, entry_json field assembly).
- Repro: the SA referee traps `FnSizeLimitExceeded` above 5000
  instructions per function; each `Vec<Json>` push inlines
  ~700-1000 instructions of deep-copy/drop machinery, so a
  21-push table function reaches ~19500. `error_entry_json`
  reached 6721 before splitting.
- Expected: shared (non-inlined) deep-copy helpers per type, or
  a limit that accounts for generated code; either keeps
  natural function granularity legal.
- Workaround: port and harness code split into small functions
  (per-field push helpers, per-value dispatch). Behavior is
  unaffected; only code shape is constrained.
- Addendum (slice2, 2026-12-19): measured costs on JsonT
  (recursive enum): one `Vec<JsonTField>` push of a
  constructed field inlines ~1400 instructions (obj2 helper
  3133, obj3 4430), so two 2-field objects in one function
  trap. By-value aggregate parameters also inline a deep
  copy per call site; the json accessors therefore borrow
  (`&JsonT`, `&Vec<JsonTField>`) and copy only the found
  value out. Harness value construction uses per-group
  `(i64) -> JsonT` makers over obj1/obj2/obj3 and
  field-chain (fs1/fsp) helpers, one push per helper.

## G10. No first-class callbacks, mutable aliasing, or host IO surface for Str

- Construct: OCaml higher-order host parameters (`~real_path`,
  `~read_file`, command `execute` callbacks, transform editors),
  mutable records shared by alias (`Command_service.t`), and host
  effects (`Sys.getcwd`, file reads) over byte strings.
- Repro (2026-12-19): SLA closures may only be let-bound and called
  locally -- passing a closure as an argument, returning it, or
  storing it in a field rejects ("used as a value"); closure
  parameters/results are scalar/string only. Aggregate parameters
  are by-value copies (probed: a function pushing into a struct's
  Vec field or a Vec parameter does not mutate the caller's value),
  so there is no shared mutable service/lock table. Extern
  functions reject string parameters/returns and struct parameters,
  so no Str host IO (getcwd/readFile/stat) can be declared.
- Expected: first-class function values (including aggregate
  parameters/results), reference/mutable aggregate aliasing or an
  equivalent shared-cell surface, and host IO externs over (ptr,
  len) byte strings.
- Workaround: ports split host effects from pure cores. fs_util
  takes explicit cwd and host outcomes and returns exact fatal
  message text in Result form; command_service carries execute_id
  host dispatch ids, returns updated services from add, and splits
  execute into lookup/finish; npm_config parses supplied contents
  and maps read outcomes. Host stubs trap loudly (panic 9201 /
  9401 / 9501) instead of fabricating effects.

## G11. No threads, mutexes, or exception-protected sections

- Construct: `File_mutation.with_lock` -- a process-global keyed
  mutex table, Thread.id ownership with re-entry depth, blocking
  acquisition, and `Fun.protect` release on exceptions.
- Repro (2026-12-19): the SLA subset used by this port has no
  Thread/Mutex surface, no global mutable state (top-level const
  only), no first-class callbacks to wrap in a protected section
  (G10), and panics carry no message (G3), so neither blocking
  acquisition nor exception-safe release can be expressed.
- Expected: mutex/thread primitives with thread identity, shared
  global state, and a protected-section construct whose finally
  clause runs on panic/exception.
- Workaround: file_mutation ports the exact lock keys and
  sorted-unique acquisition order, and models the owner/depth
  discipline as an explicit state machine (Acquired / Reentrant /
  WouldBlock, Released / StillHeld, reverse-order release of an
  acquired prefix). The blocking host lock remains a loud stub
  (panic 9301); WouldBlock is a model observation, not a blocking
  equivalent.

## G12. No first-class functions / callbacks

- Construct: function-typed parameters and stored callbacks
  (OCaml `bind ~resolve`, `lookup ~getenv`, `which ?env`,
  `bun_path ?getenv`, `List.find_map` predicates).
- Repro: `fn twice(f: fn(i64) -> i64, x: i64) -> i64` rejects
  at parse time ("expected a type, found 'fn'"), 2026-12-19.
- Expected: function types with values that can be passed,
  stored and called.
- Workaround: callbacks become explicit data. An OCaml
  `getenv : string -> string option` becomes a
  `Vec<EnvPair>` assoc environment (`env_util` crate:
  `env_assoc_opt`, first match wins, exactly `List.assoc_opt`)
  or the real process env via `sys_getenv_opt`
  (`sa_env_get`: 0 = unset, nonzero handle = value, empty
  string included; `sa_env_has` is status-style 0 = present).
  `Location.bind`'s resolver decomposes into the pure
  `location_decision` (local/persist) + `location_assemble`
  from a caller-computed `LocResolvedProject`, with
  `location_bind_remote` wiring the one resolver the module
  defines. Higher-order list operations are hand-written
  loops. Behavior on every constructible input is identical;
  only the API shape differs.

## G13. No access(2) / getuid / getgid surface

- Construct: `Unix.access path [X_OK]` (which_util
  is_executable, bun_path executable).
- Repro: the sa_std fs surface exposes metadata (lstat:
  is_file/is_directory/is_symlink/mode) and read_link, but no
  access(2) and no process uid/gid externs (checked
  sla_import.ml extern list, 2026-12-19).
- Expected: an access(2) equivalent honoring real uid/gid and
  supplementary groups, or getuid/getgid + group list so the
  permission class can be selected exactly.
- Workaround: `fs_access_x_ok` (fs_util crate) = stat-follow
  succeeds and any execute bit is set (`mode & 0o111 != 0`).
  Divergence class: a file whose only execute bits belong to
  a class the process does not fall into (e.g. owner-only
  0o100 owned by another user) reads executable here but not
  under access(2); ACLs and noexec mounts are likewise
  invisible. Stat-follow itself is exact: the metadata
  externs are lstat-shaped and canonicalize does not resolve
  dangling/looping links (both probed), so fs_util follows
  the final symlink chain manually with read_link, depth
  cap 40 (kernel ELOOP), differential-verified against
  Unix.stat/access on dir/file/exec/symlink/dangling/loop
  fixtures (fs_util 9/9).

## G14. Json.parse / Json.to_string_pretty and Global_paths not yet ported

- Construct: model_preference load/save/file_path
  (`Json.parse`, `Json.to_string_pretty`,
  `Global_paths.of_env Sys.getenv_opt`).
- Repro: the json crate ports only the Json.t value surface
  (find/as_string) that provider_options_v1 and
  model_preference decode/encode need. The JSONC parser
  (lib/json.ml, 537 lines) and printer are a later slice, as
  is Global_paths (lib/global_paths.ml).
- Expected: full Json.parse/to_string_pretty ports and a
  Global_paths port, after which load/save/file_path become
  real (the sa_std fs surface already has read_file,
  file write, rename and mkdir externs for the IO half).
- Workaround: `model_pref_load` returns empty and
  `model_pref_save` is a no-op -- both explicitly stubbed
  and marked TODO(G12) in the source. load's stub matches
  OCaml only when the file is missing/unreadable/unparseable.
  Everything load/save compose (decode, encode,
  with_variant, recent_models, favorite_models, toggle
  enablement, file_path's Filename.concat tail) is ported
  and differential-verified, including against the real
  OCaml save_variant/toggle_favorite running through temp
  files (model_preference 30/30).

## G15. No module-level mutable state; no shared Vec growth through borrows

- Construct: OCaml heap records with mutable fields and
  module-level singletons (`Session_environment.global`,
  `Handoff_signal.t` with `mutable expires_at`,
  `Event_logger.t` listener list). Copies of the record alias
  the same state.
- Repro (2026-12-19, batch B probes): struct parameters copy by
  value including Vec fields (caller sees no mutation); `&T`
  borrows write scalar fields through but Vec pushes are not
  visible to the caller (header updated locally); module-level
  `let` rejects ("'let' declarations are not in the sla unit 7
  subset"). Casting a plain u64 variable to ptr more than once
  traps SA referee UseAfterMove; casting through a struct field
  path works. A RAW_ALLOC block returned inside a struct also
  traps UseAfterMove; blocks allocated through the Str fmt
  buffer path (str_from_vec) return cleanly.
- Expected: shared mutable aggregates (interior mutability with
  aliasing) and module-level state, or a documented cell type
  whose copies alias.
- Workaround: raw-cell handles -- a struct { cell: u64 } whose
  cell points at a state block allocated via str_from_vec
  zero-fill; copies share the block exactly like OCaml record
  aliasing. Vec-like state is hand-managed word arrays inside
  the block (session_environment entries, event_logger
  listeners). The process-global instance lives in a sa_std
  modstate u64 slot (sa_modstate_get/set_u64, FNV-1a-64 key of
  the qualified name); modstate slots are thread-local, which
  is unobservable in the current single-threaded runtime but
  differs from OCaml's process-global under real threads.

## G16. No first-class closures (function fields, callback lists, unsubscribe closures)

- Construct: `now : unit -> int` record field
  (Handoff_signal.make ?now), `(event -> unit) list` listeners
  with physical-identity unsubscribe (Event_logger.listen
  returns `fun () -> filter (fun l -> l != listener)`).
- Repro: SLA has no function values in the current subset
  (closures are not first-class values; only named fn calls).
- Expected: closure values with capture, storable in structs
  and Vecs, callable through the value, with an identity
  notion for unsubscribe-by-identity.
- Workaround: handoff_signal's clock is an enum
  Clock::System | Clock::Cell(ClockCell) -- the test-injected
  `fun () -> !clock` maps to a settable ms cell; arbitrary
  injected functions (e.g. auto-incrementing) are not
  representable. event_logger listeners are registrations:
  External(id) or the built-in LogSink; publish returns
  deliveries (Notify(id) / Log(entry)) in registration order
  for the caller to dispatch, preserving synchronous call
  order; unsubscribe(id) removes every registration with that
  id, matching the physical-identity filter when the same
  closure is registered twice.

## G17. sa_std time contracts not in the frontend's resolved import set

- Construct: wall-clock milliseconds (Unix.gettimeofday).
- Repro: `@import "sa_std/time/time.sai"` rejects ("import ...
  is not resolved in sla unit 7"); `extern "C" fn
  gettimeofday` compiles but the interpreter traps "unknown
  extern 'gettimeofday'".
- Expected: sa_std/time/time.sai (sa_time_unix_ms etc.) in the
  resolved import set.
- Workaround: declare `extern "C" fn sa_time_unix_ms() -> i64;`
  inline -- the interpreter implements it (probed 2026-12-19).
  handoff_signal's system clock uses it; it matches
  int_of_float (gettimeofday *. 1000.) for positive epoch
  times.

## G18. No threads / mutex / condition surface

- Construct: OCaml `Mutex`/`Condition`/`Thread` (keyed_mutex
  blocking acquire, shared_cache load threads and join,
  Virtual_clock sleep-until-advance).
- Repro: the SLA subset has no thread creation, mutex, or
  condition-wait construct; a blocking `acquire` cannot be
  expressed directly.
- Expected: a thread/mutex/condition surface (or an async
  equivalent) with the original's broadcast semantics.
- Workaround: keyed_mutex and shared_cache port the exact queue
  / cache state machines with explicit thread ids and virtual
  time (acquire_step passes, synchronous load with modeled
  loading flag and delivered slot). Every state transition,
  queue order, retry/backoff amount, and delivery rule matches;
  only the blocking itself is left to a future runtime driver.

## G19. No first-class closures / polymorphic payloads

- Construct: OCaml closures stored in records
  (state_group's initial/notify/transforms/on_failure,
  shared_cache's load/keep/transient callbacks) and polymorphic
  payload types (`'a domain`, `('a, 'e) exit`, `Obj.t` erasure).
- Repro: SLA functions are not values in the current subset;
  a struct field cannot hold a function, and types cannot be
  parameterized by a payload type.
- Expected: closure values (or a defunctionalized equivalent
  the frontend generates) and generic payloads.
- Workaround: callbacks become data -- state_group transforms
  are op-coded records over an i64 value domain, shared_cache
  loads are scripted outcome tables with Str payloads and
  kind-coded predicates. Control flow and observable results
  match for the encoded algebra; widening to arbitrary closures
  waits on the frontend.

## G20. JSON parse error detail not carried (kv-local)

- Construct: lib/json.ml `Json.parse` returns a structured
  error (message, offset, line, column) and Bun-style syntax
  error strings.
- Repro: the kv crate's json_val parser collapses failures to
  `Err(0)`; Kv only distinguishes Ok/Error, so no kv-observable
  behavior differs, but the error text itself is not ported.
- Expected: the json crate slice ports the full error surface.
- Workaround: acceptance semantics (JSONC comments, trailing
  commas, dedup, depth cap, surrogate handling) are ported
  exactly; only the error payload is stubbed.

## G21. FnSizeLimitExceeded pressure from deep-copy inlining (batch D note)

- Construct: functions passing/returning structs containing
  Vec<JsonVal>/Vec<JsonField>/Vec<SgDomain> by value.
- Repro: frontend instruction counts of 2500-4500 for such
  functions (jp_object_fields_loop, kv_append_entries,
  sg_transform) trap the SA referee's 5000 limit after
  deep-copy inlining; each Vec<aggregate> push costs roughly
  700-1000 SA instructions.
- Expected: shared deep-copy helpers (see G9).
- Workaround: aggressive splitting -- per-push helper
  functions, state-struct threading, recursive loop helpers --
  as applied throughout batch D. Behavior is unaffected.

## G22. No first-class functions (callbacks cannot be passed or stored)

- Construct: callback parameters and stored callbacks (OCaml
  `fetch` argument of `Network_guard.refuse_network`, the
  `editor` record of functions and listener list of
  `Location_watcher_policy`, `Plugin_transform.State` transform
  and notify closures, dispose closures returned by
  `State.transform` / `observe`).
- Repro (2026-12-19): `fn apply(f: fn(i64) -> i64, x: i64)`
  rejects at parse time ("expected a type, found 'fn'"); a struct
  field `f: fn(i64) -> i64` rejects the same way. Closure
  literals exist (unit 12) but are let-bound only: passing,
  storing or returning a closure rejects loudly
  (docs/SLA_FRONTEND.md unit 12).
- Expected: function-pointer types or first-class closures with
  capture, so callback-taking APIs port directly.
- Workaround: callback-id + explicit dispatch. The ported crate
  owns the state machine and exposes transitions; callbacks are
  i64 ids and the caller (harness now, the eventual top-level
  wiring later) dispatches by id, threading state explicitly.
  Observable behavior (call order, reentrancy, disposal) is
  preserved at that boundary; the API shape differs.

## G23. No float_of_string intrinsic (decimal parse rounding)

- Construct: OCaml `float_of_string_opt` on `Json.Number` source
  text (`Json.as_float` / `Json.as_int`).
- Repro: SLA has f64 literals and arithmetic but no string ->
  f64 conversion. A naive f64 digit accumulation mis-rounds:
  "9007199254740991.0" accumulated digit-by-digit gives
  9007199254740990, while OCaml's correctly-rounded parse gives
  9007199254740991 (observed 2026-12-19, json crate I27).
- Expected: a `float_of_string` intrinsic with correct rounding
  (strtod semantics), including OCaml's full grammar (hex
  floats, "inf"/"nan", underscores).
- Workaround: `json_parse_number_bits` accumulates the mantissa
  exactly in u64 (digits past u64 range round half-up), folds
  trailing zeros into the decimal exponent, and scales by exact
  powers of ten (10^k exact for k <= 22) in chunks. This matches
  correct rounding for the JSON number shapes lib/json.ml
  produces except possibly in the last ulp for mantissas over
  19 digits with large exponents; hex/inf/nan spellings are not
  accepted (JSON numbers never carry them). Differential: json
  crate 40/40 lines, 0 diff.
## G24. No f64 floor/round or Float.compare surface; Int32 arithmetic absent

- Construct: `Float.floor` (session_usage round_half_up),
  OCaml total-order float compare behind generic max/min
  (NaN greatest), and Int32 wrapping arithmetic
  (Project_id.sha1_hex, used by websocket accept_key).
- Repro (2026-12-19): the SLA subset exposes f64 arithmetic,
  casts and comparisons but no floor/ceil/round intrinsic
  and no Float.compare; integer types are i64/u64/u8 (no
  32-bit wrapping type).
- Expected: f64 floor/round intrinsics (or a Float module
  surface), a total-order compare, and 32-bit integer
  arithmetic with wraparound.
- Workaround: session_usage implements floor via
  truncation toward zero (exact: |x| >= 2^52 is already
  integral, NaN/inf pass through) and ocaml_max_f64 /
  ocaml_min_f64 with the NaN-greatest total order;
  websocket's SHA-1 runs on u64 values masked to 32 bits
  after every operation. All differential-verified
  (session_usage round/tier cases, websocket SHA-1 vectors).
  A related runtime cost note: per-byte Vec<u8> pushes and
  repeated str_cat over multi-KB strings are slow in the SA
  referee (oauth_page documents, websocket 64K frames);
  ports build headers via Vec and append payloads with one
  concat, mirroring OCaml Buffer.add_string.

## G25. access(2) class selection and sub-ms mtime unmodeled

- Construct: OCaml `Unix.access path [X_OK]` (lib/plugin_ocaml
  is_executable_file) and `Unix.stat` st_mtime as float seconds
  (lib/shell_cleanup.ml).
- Repro: sa_std fs metadata (sa_fs_metadata / is_file /
  modified_ms / mode) is callable from .sla port code and
  runtime-verified (2026-12-19), but there is no euid/egid or
  access(2) surface, and modified_ms is millisecond-resolution
  where OCaml st_mtime is a float (sub-ms fractions lost).
- Expected: an access(X_OK) surface (or geteuid/getegid to
  select the mode class), and mtime at float-second precision.
- Workaround: X_OK is emulated as "any exec bit in mode"
  (differs from access(2) only when the exec bit is set solely
  for a class the process does not belong to); mtime compares
  use modified_ms / 1000.0. Decision logic additionally exists
  as pure cores taking probe results explicitly
  (plugin_classify_with, shell_cleanup_plan), differential-
  verified against the OCaml original on real temp files.

## G26. No getcwd/getenv/realpath/localtime host surfaces

- Construct: OCaml `Sys.getcwd`, `Sys.getenv_opt`,
  `Unix.realpath` (lib/git_executable.ml) and
  `Unix.localtime` (lib/instruction_builtins.ml date_string).
- Repro: sa_std exposes fs metadata/exists/remove/read_dir
  (runtime-verified 2026-12-19) but no getcwd, getenv,
  realpath, or localtime surface callable from .sla port code.
- Expected: host surfaces returning cwd string, env option,
  canonicalized path option, and broken-down local time.
- Workaround: decision logic is ported as *_with cores taking
  cwd/env/link-target/time-parts explicitly and is
  differential-verified; OCaml-signature wrappers use
  "" / None / None fallbacks. On Linux git_executable's
  wrappers are exact (non-win32/darwin returns "git" before
  consulting host surfaces); instruction_builtins date
  formatting is exact given time parts.

## G27. No getuid/getpid self externs

- Construct: OCaml `Unix.getuid ()` / `Unix.getpid ()`
  (private_executable ownership checks and temp naming).
- Repro: the sa_std process/fs surfaces (sla_import modelled
  .sai) carry no uid/pid-of-self extern; metadata exposes the
  uid of a path, not of the process.
- Expected: `sa_process_uid() -> u32` and `sa_process_pid() -> i32`
  (or equivalents) in process.sai.
- Workaround: uid is read from `sa_std_fs_metadata(".")` (the
  working directory is owned by the invoking user in every
  supported run, and the differential runs both sides in
  user-owned trees); the pid slot of the temporary name is 0
  (uniqueness still comes from the counter and microsecond
  fields, as in the original).

## G28. No global variables

- Construct: module-level mutable state (OCaml `let counter = ref 0`,
  `let table = Hashtbl.create ...`, session_execution's
  module-level mutex/condition/table).
- Repro: top-level `let x: i64 = 0;` and `static` declarations
  reject; only `const` and functions are allowed at top level.
- Expected: module-level mutable globals with the usual
  initialization semantics, or an equivalent state-cell surface.
- Workaround: explicit state structs threaded as `&State`
  parameters (`SeState`, `PeState`, `LtState`, `LtmState`,
  `CwState`). `&Struct` / `&Vec<T>` parameters mutate fields
  and elements in place (probed), so the state-machine shape
  is preserved; only the API surface gains a parameter.

## G29. No thread / mutex / condition surface

- Construct: OCaml `Thread`, `Mutex`, `Condition` (session_execution's
  per-session execution serialization: try_run / await_idle).
- Repro: no thread spawn, mutex, or condition externs in the
  modelled sa_std surfaces; `await_idle` blocking semantics
  cannot be expressed.
- Expected: a thread/mutex/condition surface (spawn with a
  function + argument, lock/unlock, wait/signal with a
  predicate loop) sufficient for the state machine.
- Workaround: session_execution is ported as a single-threaded
  state machine: the calling thread is an explicit `me: i64`
  parameter, mutex lock/unlock are no-ops, and `await_idle`
  consumes a `pending_finish` queue that models other threads'
  completions. Every observable state transition matches; true
  blocking/interleaving is the repair-round item.

## G30. No first-class closures

- Construct: registering callbacks (`(unit -> unit) list ref`
  subscribers, hooks, transform editors, `~read` thunks).
- Repro: functions cannot be stored in structs/Vecs or passed
  as values; only direct calls by name resolve.
- Expected: function values (at least non-capturing, ideally
  capturing) storable in aggregates.
- Workaround: id-tagged dispatch seams: hooks/subscribers/
  editors are small integer ids (or enum tags) resolved by a
  dispatch function at call time (session_execution hooks,
  config_wire subscribers and transform editors,
  private_executable's PeRead seam). Call order and effects
  match; arbitrary user closures remain a repair-round item.

## G31. Large aggregate by-value copy glue exceeds the referee limit

- Construct: by-value construction/copy of large aggregates:
  an 11-variant enum (`Message.t`), a 4-variant enum with
  record payloads (`tool_state`), 16-field structs
  (`Message.assistant`), 9-field store structs, and
  `Vec<assistant_content>` pushes (live_overlay).
- Repro: each traps `FnSizeLimitExceeded` (5000) on its own:
  a two-variant match on `Message.t` by value, a
  `MsgAssistant` struct literal, a `Vec<MsgContent>` push.
  Borrowed matches and borrowed field assignment stay under
  the limit (probed 2026-12-19).
- Expected: shared deep-copy/drop helpers per type (same fix
  as G9), so natural aggregate handling is legal at any size.
- Workaround: live_overlay uses a handle/store model: messages
  and parts are (kind, index) handles into per-variant stores,
  overlays clone entries field-by-field through borrowed
  assignments. config_wire likewise indexes configs instead of
  embedding them. Behavior is differential-verified; the API
  shape is the cost.

## G32. No Sys.os_type / platform identity surface

- Construct: OCaml `Sys.os_type` ("Win32" / "Cygwin" / "Unix")
  in Permission.ignores_case.
- Repro: no extern reports the host platform family.
- Expected: a platform extern (or compile-time constant) so
  platform-conditional semantics port exactly.
- Workaround: the Win32/Cygwin tests are the Unix constant
  false (the port targets Unix); the
  `/System/Library/CoreServices` existence probe in
  platform_ignores_case is real via fs.sai. Windows-targeted
  semantics are a repair-round item if the port ever targets
  Windows.
## G33. Filesystem effects modeled, not executed (session_blob stage)

- Construct: `Session_blob.stage` (lib/session_blob.ml:46-122):
  mkdir_p, exclusive .part creation, write loop, fsync,
  chmod 0400/0600, rename, cleanup on every error path.
- Repro (2026-12-19): the SLA subset has no filesystem
  surface in this port's harness scope; stage is ported as
  a decision model over injected SbStageFacts (mkdir/open/
  write/rename outcomes, target existence, .part name from
  Message.Identifier.descending) returning the observable
  outcome (ok, error string, target state, part leftovers,
  action trace).
- Expected: a filesystem surface (open/write/fsync/chmod/
  rename with Unix_error-shaped results) so stage can run
  for real.
- Workaround: differential oracle runs the real stage in a
  temp directory (fresh publish, existing target re-chmod,
  mkdir under a regular file, pre-created .part EEXIST) and
  compares observables; the write-error and rename-race
  branches are model-only (not reproducible deterministically
  in the oracle) and are marked as such. Note the original
  binds the Unix_error function-name component as the error
  string ("mkdir", "openfile"), which the model mirrors.

## G34. Strict JSON parser recursion depth cap (ai_media_outcomes)

- Construct: Stream.Json parse (lib/stream.ml) recurses
  without a depth bound; the port's local strict parser
  caps nesting at 512.
- Repro (2026-12-19): the JSONC path matches lib/json.ml's
  own 512 cap (lib/json.ml:444, differential 600-deep case
  agrees); the strict path (Stream.Json, used by
  default_terminal) has no cap in the original, so a
  terminal payload nested deeper than 512 would be
  accepted there but rejected by the port.
- Expected: unbounded (or stack-bounded) recursion parity
  on the strict path.
- Workaround: cap documented in the crate; terminal
  payloads are shallow in practice, and the differential
  covers the JSONC depth boundary. A string/comment-aware
  bracket-depth pre-scan (amo_depth_exceeds) rejects >512
  before recursing: without it the recursive descent traps
  the SA interpreter (main exit 236 at 600 deep, observed
  2026-12-19), silently truncating harness output.

## G35. No float-to-string formatting surface (Printf %g)

- Construct: `Printf.sprintf "%g" seconds`
  (lib/shell_result.ml:162).
- Repro (2026-12-19): the SLA subset has no float
  formatting; f64-to-decimal conversion must be built from
  bits.
- Expected: a float formatting intrinsic (shortest
  round-trip and/or %g-style precision formatting).
- Workaround: shell_result implements C %g (6 significant
  digits) exactly: f64 decomposed to m * 2^e, expanded to
  exact decimal digits with a base-1e9 bignum, rounded
  half-to-even; differential-verified against OCaml's %g
  including exact-tie probes (1234565/1234575 ms).

## G36. Media_limit service state not ported (bounds / bound_media / learned caps)

- Construct: `Media_limit_wire.bound_history` and
  `record_failure` / `clear_session`, which compose the
  Media_limit service in lib/media_limit.ml: per-(session,
  route) learned caps (`bounds`), the bounding algorithm
  (`bound_media`: newest-first media trimming against image /
  audio-video budgets with removed-note replacement),
  `record_count_failure` / `record_payload_failure` cap
  learning from provider errors, and `clear_session`.
- Repro: the service is a module-level mutable Hashtbl keyed
  by session then route (G15 state problem) plus the
  bound_media algorithm, which is its own slice (the
  media_limit module, ~700 lines with the provider-message
  parsers). The wire module itself only composes it.
- Expected: a media_limit crate porting make_service / bounds
  / bound_media / record_* / clear_session with the service
  state held in a raw-cell handle (G15 pattern), after which
  bound_history becomes real end to end.
- Workaround: media_limit_wire ports the conversions
  (of_history / removed_notes / append_notes), route_key,
  recoverable, and the pure measurement surface
  (media_bytes, Mime.essence/media_kind, measure_media)
  for real, differential-verified. bounds / bound_media /
  record_* / clear_session trap loudly (panic 9602);
  bound_history and record_failure keep the original
  composition/dispatch shape around the stubs. The oracle
  records the real bound_history result as BH-EVIDENCE.

## G37. No subprocess capture / per-path mutex host surface (repository_cache)

- Construct: `Repository_cache.ensure` host execution:
  `run_capture` (Unix.pipe + create_process_env + waitpid
  status mapping 128+signal), `git` invocations (clone /
  fetch / reset --hard / config --get), `checkout_origin`'s
  `.git` existence + origin probe, the per-path Mutex table
  with Fun.protect release, remove_tree / mkdir_p filesystem
  mutation, and the KV get/set callbacks.
- Repro: the SLA subset has no process-spawn/pipe surface and
  no Mutex (G11); extern functions cannot take Str/aggregate
  parameters (G10), so git argv and captured output cannot
  cross a host boundary.
- Expected: a host process surface (spawn with argv Vec<Str>,
  captured stdout/stderr, exit/signal status) plus the G11
  mutex surface; then ensure's execution half becomes real.
- Workaround: repository_cache ports the full decision layer
  for real -- validate_branch, encode_uri_component,
  cache_path, the ensure plan (Cached / FetchReset(target) /
  Clone / InvalidBranch, with refresh recording the attempt
  before fetching and clone recording after success),
  attemptedAt KV decoding and the "%.0f" record text, and
  the exact failure-message builders -- differential-verified
  against the original ensure running on real git
  repositories. repository_cache_ensure validates and
  computes the path, then traps 9701 at the host boundary.

## G20. Native-backend Str/Vec ownership quirks (tui_graphics, auth_models)

- Construct: object-mode native execution (dump-sa -> bear
  build-asm --object) of code that (a) threads a Vec<u8>
  builder through by-value helper round trips
  (`out = push_bytes(out, s)`), or (b) rebuilds a Vec<Str>
  via reassignment (`out = next`) with elements copied by
  `str_cat(x, "")`.
- Repro: (a) the 256MiB SA heap arena exhausts mid-run
  (tui_graphics harness died at sixel case S2 after 44/54
  lines; a single-case probe passed): a by-value Vec copy
  resets capacity, so every subsequent push reallocates and
  the bump arena never reclaims the churn. (b) Vec<Str>
  elements read back empty and, at 17 elements, the process
  segfaults (auth_models models_output): str_cat(s, "")
  aliases s's buffer, and dropping the source vec on
  reassignment leaves dangling elements.
- Expected: Vec copies preserve capacity (or push growth is
  amortized after a copy), str_cat always materializes a
  fresh buffer, and Vec reassignment transfers ownership
  without freeing transferred elements.
- Workaround: build strings by Str accumulation (str_cat
  onto a growing Str) instead of Vec<u8> by-value round
  trips; deep-copy Str elements byte-by-byte
  (am_str_copy) and mutate Vec<Str> in place with index
  assignment instead of reassignment. Both differentials
  then pass natively in seconds (tui_graphics 54 lines,
  auth_models 47 lines, 0 diff). Probes:
  sla/crates/tui_graphics/tests/tg_probe.sla,
  sla/crates/auth_models/tests/am_probe{,2}.sla.

## G38. Native-backend Str/Vec ownership quirks (tui_graphics, auth_models)

- Construct: object-mode native execution (dump-sa -> bear
  build-asm --object) of code that (a) threads a Vec<u8>
  builder through by-value helper round trips
  (`out = push_bytes(out, s)`), or (b) rebuilds a Vec<Str>
  via reassignment (`out = next`) with elements copied by
  `str_cat(x, "")`.
- Repro: (a) the 256MiB SA heap arena exhausts mid-run
  (tui_graphics harness died at sixel case S2 after 44/54
  lines; a single-case probe passed): a by-value Vec copy
  resets capacity, so every subsequent push reallocates and
  the bump arena never reclaims the churn. (b) Vec<Str>
  elements read back empty and, at 17 elements, the process
  segfaults (auth_models models_output): str_cat(s, "")
  aliases s's buffer, and dropping the source vec on
  reassignment leaves dangling elements.
- Expected: Vec copies preserve capacity (or push growth is
  amortized after a copy), str_cat always materializes a
  fresh buffer, and Vec reassignment transfers ownership
  without freeing transferred elements.
- Workaround: build strings by Str accumulation (str_cat
  onto a growing Str) instead of Vec<u8> by-value round
  trips; deep-copy Str elements byte-by-byte
  (am_str_copy) and mutate Vec<Str> in place with index
  assignment instead of reassignment. Both differentials
  then pass natively in seconds (tui_graphics 54 lines,
  auth_models 47 lines, 0 diff). Probes:
  sla/crates/tui_graphics/tests/tg_probe.sla,
  sla/crates/auth_models/tests/am_probe{,2}.sla.

## G39. No getpwuid / passwd-home surface

- Construct: `Unix.getpwuid (Unix.getuid ())` home fallback
  (Global_paths.os_home when HOME is unset or empty).
- Repro (2026-12-19): the sa_std env surface has sa_env_get /
  sa_env_home_dir, but home_dir merely mirrors $HOME (empty
  when HOME is unset or empty, probed); there is no getpwuid
  or getuid-home extern (sa_std_process_user_id gives the uid
  only, no passwd entry).
- Expected: a getpwuid equivalent returning pw_dir, or an
  os.homedir equivalent with the passwd fallback built in.
- Workaround: the pure core takes passwd_home explicitly
  (gp_os_home_from / gp_of_env_from, differential-verified
  against the real passwd value); the host wrapper
  gp_host_passwd_home returns "", matching OCaml only when
  its passwd lookup fails.

## G40. No EC (P-256 ECDH) or CSPRNG host surface

- Construct: Push_crypto.agree (P-256 keypair generation and
  ECDH derive through the openssl CLI with temp files,
  Machine_link.run_openssl/with_temp_file) and the
  random-nonce form of Push_crypto.seal (Machine_link
  random_bytes reads /dev/urandom).
- Repro (2026-12-19): the sa_std surface has process/env/fs
  externs but no EC key generation/derive, no subprocess
  pipe capture with temp-file staging ported yet, and no
  CSPRNG byte source (sa_math_random is a float PRNG, not
  suitable for nonces).
- Expected: an EC P-256 keygen/derive equivalent (or a
  ported run_openssl + with_temp_file over the process
  surface) and a CSPRNG random_bytes equivalent.
- Workaround: SHA-256/HMAC/HKDF, base64, hex and AES-256-GCM
  are ported exactly (pure OCaml in the original) and
  differential-verified, including seal/open_sealed against a
  real OCaml-derived agreement secret. pc_agree performs the
  exact phone-key validation (canonical base64, 65-byte
  uncompressed point) and then returns None at the EC step;
  pc_seal with an explicit nonce is exact, the None-nonce
  form returns None.

## G41. No byte-buffer place for &u8 read externs

- Construct: sa_std_fs_file_read_at / sa_std_fs_file_read /
  sa_io_read take `buf: &u8`; a RAW_ALLOC block (Raw_ptr)
  cannot be passed (`buf as ptr` and bare `buf` both reject
  with "argument for & parameter 'buf' must be a ref
  argument"), and a Vec<u8> is slot-addressed, not a packed
  byte buffer, so &vec[0] is not a byte buffer either.
- Repro (2026-12-19): Logging.trim's chunked in-place
  compaction needs a 64KiB scratch buffer for read_at /
  write_at; no SLA place denotes packed bytes.
- Expected: a packed byte-buffer place (e.g. a Str buffer
  whose &first-byte is passable) or ptr-typed read externs
  matching write_at's `buf: ptr`.
- Workaround: log_trim_body uses the whole-file form
  (read_file capped at the stat size, line-start scan,
  truncated rewrite of the kept suffix); final bytes and
  lock behavior match the OCaml chunked compaction on every
  scenario without a mid-copy IO error, and a read error
  still aborts before truncation.

## G42. Native object mode: rebuild-and-reassign Vec insert miscompiles

- Construct: insertion sort that rebuilds the list per item
  (`let next = Vec::new(); ... next.push(out[k]); ...
  out = next;`) yields a shifted list in native object mode
  (first element empty, last dropped) while the interpreter
  runs it correctly.
- Repro (2026-12-20): config_watch cw_sort_strs on
  [.opencode, opencode.json, .agents, .claude] natively gave
  [; .agents; .claude; opencode.json]; isolated in
  sla/crates/config_watch/tests/probe_aggvec.sla.
- Workaround: in-place insertion sort (shift elements, no
  rebuild/reassign). Behavior-identical (names distinct).

## G43. Native object mode: Vec assignment inside if-block lost when loops are empty

- Construct: `let v = Vec::new(); if cond { ... v = f(all); }
  return v;` returns the empty Vec in native object mode when
  the intermediate loops execute zero iterations, while the
  interpreter and the early-return shape both work.
- Repro (2026-12-20): config_discovery cd_claude_from(true,
  true, "/h/.claude", []) natively returned [] instead of
  ["/h/.claude"]; isolated in probe_aggvec.sla probe3.
- Workaround: early-return shape mirroring cd_agents_from
  (build at top level, return the call result directly).

## G44. Deep JsonT nesting: native stack/arena pressure from by-value subtree copies

Recursive-descent JsonM parse/print over JsonT returns subtrees by
value, so each nesting level deep-copies the accumulated subtree
(O(n^2) node copies at depth n). At the lib/json.ml depth limit
(512) the native object-mode binary needs an unlimited stack
(aggregate-heavy recursion frames) and an enlarged SA heap arena
(the differential runtime raises SA_HEAP_BYTES to 2GB; the stock
256MiB arena exhausts). Behavior is equivalent; this is a resource
envelope gap, not a semantics gap. Work-struct threading of the
accumulator made it worse (extra subtree copies per level) and was
replaced with inline loops + place pushes in jsonm_array_items /
jsonm_object_fields. Differential: jsonm 71/71 lines, 0 diff
(object mode, run_jsonm_objdiff.sh).

## G46. Watch thread timing and metadata ref mutation (background_jobs)

- Construct: a background watch thread polls jobs and fires
  completion notices; `notice_metadata` is a mutable ref
  cell the caller may update after registration
  (lib/background_jobs.ml).
- Repro (2026-12-20): no threads (G29) and no shared
  mutable cells; wall-clock poll cadence and external
  metadata mutation are not expressible.
- Expected: threads plus shared mutable state.
- Workaround: the watch loop is modeled as a single
  explicit step (refresh, then claim+notify settled jobs);
  poll/cancel behavior is injected per job as descriptors;
  notice metadata is stored as pre-rendered JSON text at
  registration (the module itself never reads the values,
  so only external mutation after registration is
  unmodeled). Time is an injected millisecond clock;
  canonical lines record timestamp presence and state
  transitions, not raw times.
## G45. Unported dependency type face mirrored locally (tui_slash)

- Construct: `Tui_slash` returns `Tui_input.completion_option`
  values; `Tui_input` itself is not ported yet
  (lib/tui_slash.ml).
- Repro (2026-12-20): the completion option type and its
  constructor defaults live in an unported module, so the
  port cannot import the real face.
- Expected: the dependency ported, or a shared face crate.
- Workaround: `Tui_input.completion_option` is mirrored as a
  local face (`TsCompletionOption` plus constructor defaults)
  inside the tui_slash crate; the differential oracle compiles
  the real `lib/tui_slash.ml` against a face file with the
  same type and defaults. Replace the mirror when Tui_input
  is ported.


## G47. Environment facts injected, not read from the OS (fs_search)

- Construct: `Fs_search` reads `OPENCODE_DISABLE_FFF`, `HOME`,
  the Win32 platform flag, and `.git` existence to pick its
  search backend (lib/fs_search.ml).
- Repro (2026-12-20): the SLA subset has no getenv / platform
  / stat host surface (G26/G32), so these facts cannot be
  read directly.
- Expected: host environment and filesystem stat surfaces.
- Workaround: environment facts are injected via `FsEnv`;
  the differential oracle runs with `HOME` and
  `OPENCODE_DISABLE_FFF` unset so both arms see the same
  facts.

## G48. Ripgrep subprocess and directory walk injected (fs_search)

- Construct: `Fs_search` shells out to ripgrep and falls back
  to a recursive readdir/lstat walk (lib/fs_search.ml).
- Repro (2026-12-20): no subprocess or directory-listing
  host surface (G13/G26); walk output order in the original
  is readdir-defined.
- Expected: subprocess execution plus readdir/lstat.
- Workaround: the ripgrep result is injected via `FsRg`
  (present/code/lines or error); the walk runs over a flat
  DFS pre-order node list (`FsNode` with subtree sizes) and
  follows the injected child order. The oracle drives the
  real module over a fixed temp tree so both arms observe
  the same order.

## G49. Injected clock and fuzzy ranking (fs_search)

- Construct: the per-directory index cache has a 10s TTL
  driven by wall time, and the ripgrep branch ranks hits
  with `Fuzzy.go` (lib/fs_search.ml, lib/fuzzy.ml).
- Repro (2026-12-20): no wall-clock surface (G17), and
  fuzzysort ranking is a separate module not ported here.
- Expected: a millisecond clock surface; Fuzzy ported.
- Workaround: time is an injected millisecond clock
  (`now_ms`) for the cache TTL; the ripgrep branch ranking
  is injected as a rank index list generated from the
  oracle's `fuzzy|` lines (the runner strips those lines
  from the canonical comparison and feeds the ranks to the
  harness).

## G50. TUI harness callbacks injected as facts (drive_ui)

- Construct: `Drive_ui` dispatches JSON-RPC calls into TUI
  harness callbacks (capture/state/snapshot, matches,
  execute) (lib/drive_ui.ml).
- Repro (2026-12-20): no first-class closures or callback
  values (G22/G30), so harness behavior cannot be passed
  as functions.
- Expected: first-class functions, or the harness ported
  behind a descriptor interface.
- Workaround: harness behavior is injected as facts
  (`DuHarness`: capture/state/snapshot values, matches
  rules, execute rules); results are rendered to JSON text
  at the handle boundary so dispatch output is
  byte-identical to the original's `Json.to_string`
  responses. `failwith` becomes `Result Err` with the
  verbatim message; dispatch's try/with becomes a match.

## G51. Socket serve loop modeled over injected chunks (drive_ui)

- Construct: `serve_client` reads WebSocket frames from a
  socket, writes replies under a send mutex, and runs on a
  thread per client (lib/drive_ui.ml).
- Repro (2026-12-20): no sockets, threads, or mutexes
  (G29); blocking reads are not expressible.
- Expected: socket and thread surfaces.
- Workaround: `serve_client` runs over an injected
  read-chunk sequence (`DuRead`) and returns the write
  sequence plus an exit reason; sockets, threads, and the
  send mutex are not modeled because writes are sequential
  in the original's observable behavior.

## G52. Socket bind and accept loop injected (drive_ui)

- Construct: `start` binds a listening socket and loops on
  accept, spawning a client thread per connection
  (lib/drive_ui.ml).
- Repro (2026-12-20): no socket bind/accept surface (G51).
- Expected: listening-socket surface.
- Workaround: the bind outcome is injected (`bind_error` /
  `actual_port`) and the accept loop is modeled as a single
  accept step; bind-failure and port-reporting behavior is
  differentially covered, connection fan-out is not.

## G53. Entry/load/subscribe callbacks scripted (config_observers)

- Construct: config observers are driven by entries/load/
  subscribe callbacks over config entries
  (lib/config_observers.ml).
- Repro (2026-12-20): no first-class closures (G22/G30);
  subscription timing cannot be expressed.
- Expected: first-class functions, or the config store
  ported behind a descriptor interface.
- Workaround: the callbacks become scripted sequences with
  cursors; the oracle compiles the real module against stub
  faces (`stub_*.ml`) with verbatim create/transform/reload
  semantics so both arms replay the same script.

## G54. Domain editor lists as descriptor enums (config_observers)

- Construct: observers apply Shell_select / Tool_output /
  Snapshot transforms and the websearch editor list to the
  latest loaded entries (lib/config_observers.ml).
- Repro (2026-12-20): the editor functions are closures
  over domain modules (G53); only Shell_select is ported.
- Expected: the domain modules ported with callable faces.
- Workaround: editor lists become descriptor enums replayed
  over the latest loaded entries; each descriptor names the
  transform the oracle's stub face performs, so observable
  entry results match.

## G55. Reload side effects as counters and traces (config_observers)

- Construct: reloads fire `on_updated` callbacks and call
  the location watcher / worktree configure hooks
  (lib/config_observers.ml).
- Repro (2026-12-20): side-effecting callbacks cannot be
  invoked (G53); watcher state lives outside the module.
- Expected: callable hooks, or the watcher ported.
- Workaround: reload side effects become counters
  (`on_updated`) and returned traces (location watcher /
  worktree configure calls); the differential compares the
  traces against the oracle's recorded calls.

## G56. Config.t reduced to the fields read (config_observers)

- Construct: observers read `Config.t` fields (shell,
  snapshots, extra) from the full config record
  (lib/config_observers.ml, lib/config.ml).
- Repro (2026-12-20): `Config` is not ported yet; the full
  record shape is unavailable (G36 pattern).
- Expected: Config ported, or a shared face crate.
- Workaround: `Config.t` is reduced to the fields this
  module reads (`CoConfig`: shell, snapshots, extra); the
  oracle's stub config face exposes the same fields.
## G61. Session_runner loop and Compaction planner scripted (batch L)

- Construct: Session_runner.create/admit/drain (the
  execution loop: steps, tool continuation, retry, title)
  and Compaction.plan/estimate_prompt (ceiling, due,
  split, prompt building).
- Repro: runner_multistep ports the wiring layer only:
  ask_of_mode settling, emit stats counting,
  maybe_compact's decision flow over a scripted plan +
  summarizer, prompt/drain ordering, exit-code and ACP
  stop-reason mapping. The runner is a scripted
  admit/drain/event source; sessions are an existence
  table.
- Expected: session_runner and compaction crate ports
  replace the scripts.
- Workaround: differential oracle stubs both modules with
  the same scripts and drives the real
  lib/runner_multistep.ml.

## G62. Aggregate JSON fields stored as printed text (batch L, G9/G21 pressure)

- Construct: Mcp.tool input_schema/output_schema/
  annotations/meta and Mcp.skill frontmatter/raw are
  Json.t aggregates.
- Repro: a struct carrying four JsonT aggregates
  deep-copies at roughly 5800 SA instructions per
  by-value return/push, over the referee limit; any
  function returning or pushing it traps.
- Expected: shared deep-copy helpers (G9) or Box
  aggregates (G5) would keep the native representation.
- Workaround: schemas/frontmatter/raw are stored as
  their Json.to_string text and re-parsed on emit. The
  printer/parser round trip is exact for parser-produced
  values (Number raw text and field order preserved;
  dedup already applied by Json.parse upstream in both
  implementations), and the mcp_resilience differential
  covers encode/decode round trips.

## G63. OCaml 63-bit int wrap in shift arithmetic (batch L)

- Construct: `min (1000 * (1 lsl (failures - 1))) 10000`
  in Mcp_resilience.next_retry.
- Repro: OCaml 63-bit ints mask the shift count to 6 bits
  and wrap the product mod 2^63 (signed), so failures
  54..69 yield negative or zero delays; a naive
  "cap at 5" port diverges there (verified against
  OCaml 4.14.1).
- Expected: ports of shift/min patterns must emulate the
  63-bit semantics explicitly.
- Workaround: mcp_retry_delay emulates s = (f-1) mod 64,
  63-bit masking and sign extension; the differential
  probes failures up to 200 and negative counts.
## G57. Exceptions carried as Result payloads (batch L)

- Construct: OCaml exceptions with structured payloads --
  Repository.Invalid_reference / Unsupported_local /
  Invalid_branch (input + message), Json parse errors,
  Identity token errors.
- Repro: SLA has no exception surface with payloads (G3
  covers message-less panic). Ports return
  Result<T, ErrorStruct> carrying the exception payload
  verbatim (kind code + input + message).
- Expected: callers that catch by exception identity in
  OCaml map to matching on the kind code.
- Workaround: batch L ports (repository_surface,
  identity_wire) reproduce payload text exactly; the
  differential oracles print kind + payload.

## G58. Environment-variable reads are host state (batch L)

- Construct: Sys.getenv_opt inside pure-looking functions
  (Repository.github_remote reads
  OPENCODE_REPO_CLONE_GITHUB_BASE_URL).
- Repro: SLA ports cannot read process env; the value is
  threaded as an explicit Option<Str> parameter
  (github_base) through repo_parse/repo_parse_remote.
- Expected: host supplies the env value at the boundary.
- Workaround: differential covers None / Some "" / Some
  base with and without trailing slash.

## G59. Plugin_transform.State batching, shutdown and groups not modeled (batch L)

- Construct: State.run_batch coalesces notifications,
  shutdown batches close states permanently, grouped
  transforms disable whole groups on throw.
- Repro: the reference crate models the single-state,
  non-batched path: rebuild-on-dirty replay, State.changes
  projection dedup, invalidate+notify on
  transform/unregister/reload. Transforms are data-coded
  editor-op lists (G10/G12), so grouped-throw behavior has
  no scripted equivalent yet.
- Expected: batch/group semantics join when the
  plugin_transform crate is ported.
- Workaround: reference differential drives the real State
  module (extracted verbatim) on the same non-batched
  scenarios.

## G60. Identity token service behavior scripted (batch L)

- Construct: Identity.create_service token/headers --
  OIDC discovery, token refresh classification, command
  token spawn, header filling against live credentials.
- Repro: identity_wire's service is scripted (per-identity
  token results, one headers result); provider_headers
  error propagation and Identity.request_headers
  composition are ported exactly. claims.exp is kept as
  raw Number text (Identity.expiry stays with the
  Identity port).
- Expected: the identity crate port replaces the script
  with the real service.
- Workaround: differential oracle stubs create_service
  with the same script tables.

## G38. Aggregate JSON fields stored as printed text (batch L, G9/G21 pressure)

- Construct: Mcp.tool input_schema/output_schema/
  annotations/meta and Mcp.skill frontmatter/raw are
  Json.t aggregates.
- Repro: a struct carrying four JsonT aggregates
  deep-copies at roughly 5800 SA instructions per
  by-value return/push, over the referee limit; any
  function returning or pushing it traps.
- Expected: shared deep-copy helpers (G9) or Box
  aggregates (G5) would keep the native representation.
- Workaround: schemas/frontmatter/raw are stored as
  their Json.to_string text and re-parsed on emit. The
  printer/parser round trip is exact for parser-produced
  values (Number raw text and field order preserved;
  dedup already applied by Json.parse upstream in both
  implementations), and the mcp_resilience differential
  covers encode/decode round trips.

## G39. OCaml 63-bit int wrap in shift arithmetic (batch L)

- Construct: `min (1000 * (1 lsl (failures - 1))) 10000`
  in Mcp_resilience.next_retry.
- Repro: OCaml 63-bit ints mask the shift count to 6 bits
  and wrap the product mod 2^63 (signed), so failures
  54..69 yield negative or zero delays; a naive
  "cap at 5" port diverges there (verified against
  OCaml 4.14.1).
- Expected: ports of shift/min patterns must emulate the
  63-bit semantics explicitly.
- Workaround: mcp_retry_delay emulates s = (f-1) mod 64,
  63-bit masking and sign extension; the differential
  probes failures up to 200 and negative counts.

## G64. Filesystem probes injected as facts (batch P, file_access)

- Construct: Unix.lstat / Unix.realpath / Unix.readlink in
  File_access.real_prefix, and the injected type_following /
  exists functions of File_access.context.
- Repro: SLA has no host filesystem probe surface that
  answers lstat kinds, link targets and realpath results
  (G13/G26 family); real_prefix's walk-up, dangling-link and
  loop-cap control flow is pure given those answers.
- Expected: a host stat/readlink/realpath extern surface
  would let the port probe directly.
- Workaround: FaFsFacts fact table -- one entry per path
  lstat answers for (kind, link target, realpath result or
  failure), including paths through symlink components as
  the kernel resolves them. real_prefix_depth and stat
  following mirror the original step for step over the
  facts; the differential materializes the same fixture on
  disk for the oracle and injects it as facts for SLA.

## G65. Config file read/write surface injected as facts (batch P, config_update)

- Construct: Unix.stat, open_in_bin / open_out_bin,
  Global_paths.mkdir_p and Global_paths.current().config in
  Config_update.update; the update mutex.
- Repro: SLA has no host file read/write surface with
  Sys_error/Unix_error message fidelity (G13/G26 family);
  read_safe's NotFound/EACCES-as-absent arms and
  write_with_dirs' mkdir_p ancestor walk are pure given
  stat kinds and file contents.
- Expected: a host stat/read/write extern surface with
  errno-to-message mapping would let the port probe and
  write directly.
- Workaround: CuFsFacts -- stat-view entries (kind, content,
  read error facts); write outcomes computed from the same
  ancestor walk mkdir_p performs (a non-directory ancestor
  blocks creation, open then fails ENOTDIR; a directory
  target fails EISDIR); Sys_error messages composed as
  "<path>: <strerror>" for opens and bare strerror for
  channel reads, matching the stdlib. The mutex serializes
  patches; in the single-threaded model it is a no-op
  (G18). The EACCES-as-absent arm is modeled but not
  differentially reachable when tests run as root.
- G66: no subprocess spawn/wait surface. deps.run_install (Unix.create_process + waitpid) returns 1, matching the empty-argv and spawn-failure arms; the differential covers those arms, the existing-program arm is unmodeled.
- G67: identifier randomness/clock and limits-editor closures are injected. tool_output's ToIdState carries scripted Random.int bytes and now_ms; limits editors are descriptors (configure, add-lines delta) instead of limits -> unit closures (G16). Tui_util.graphemes is reproduced locally in tool_output (UAX #29 rules + range tables extracted from lib/tui_util.ml) until tui_util itself is ported.
- G68: FS error message surface is derived from path state. tool_output maps ensure_dir/write failures to the OCaml texts (bare strerror for Unix_error, "<path>: <strerror>" first line for Sys_error), deriving the errno class from path prefixes (file-blocked -> "Not a directory"); cleanup mtime uses sa_fs_metadata_modified_ms (ms resolution vs Unix.stat float seconds).
- G69: oauth_refresh mirrors the Credential store surface locally (OrCredValue/OrEntry/OrStore with get/update/expiring semantics) pending the credential crate merge; now_ms/stale/refresh/send/fetch callbacks are injected scripts (scripted now sequence, stale descriptors, refresh scripts that mutate/remove the row or re-enter).
- G70: the credential-refresh file lock is modeled by creating the real lock file and logging lock/unlock events; flock mutual exclusion across processes is unmodeled. A missing lock dir raises like Unix.openfile.
- G71: generation route callbacks (status/result/cancel) and the interrupt instant are scripted (GnRoute outcome sequences with call counters, Hang as an outcome); the virtual millisecond clock is the module's own, so no host clock is involved. float_of_string_opt and Printf %g/%.3f are reproduced locally with exact round-to-nearest-even (bignum ratio rounding).

## G72. Machine_link surface mirrored locally (batch T)

machine_link.ml (5735 lines) is not ported yet. machine_iroh
mirrors the surface it uses: identity, relay_mode, the carrier
shape, and base64url_encode (ported from machine_link.ml);
serve and configure_relays are scripted outcomes. Move the
mirrors into the machine_link crate when it lands and rewire
machine_iroh to it.

## G73. Threads, clock and fd IO injected as facts (batch T)

machine_iroh's carrier and endpoint flow run on threads,
mutexes, Unix.gettimeofday deadlines and fd reads/writes.
The port scripts them: read/write/drop are chunk scripts, a
stalled send is a scripted fact (the 60 s stall deadline is
not re-run in differentials), with_timeout completion is a
fact, the handshake counter is threaded state, and
per-connection threads in listen_with are modeled
sequentially. The framing, budget and refusal logic itself is
ported exactly.

## G74. Http_server and Pty surfaces mirrored locally (batch T)

http_server.ml and pty.ml are not ported yet. pty_socket
mirrors the surface it uses: request/response records,
header/query lookup, cors_origin_allowed, unauthorized,
authorized as a scripted credential fact, and the Pty
registry/ticket/attach surface as scripted outcomes (replay,
cursor, persistent info/events, input/control recording).
meta_frame, chunks and decode_input are ported from pty.ml.
Move the mirrors into the http_server and pty crates when
they land.

## G75. Socket fd, clock and callbacks injected as facts (batch T)

pty_socket connections run on nonblocking fds with a select
loop and gettimeofday keepalive timing. The port scripts
them: reads are chunk/EAGAIN/error/EOF scripts, writes accept
a scripted byte count or raise EAGAIN/error, the clock is an
injected f64, and detach/on_message/tick callbacks are
recorded calls and scripted tick frames. Queueing, framing,
fragmentation and close semantics are ported exactly.

## G76 - Tui_dialogs surface mirrored locally in tui_effects

`tui_effects.ml` depends on `Tui_dialogs` (setting/setting_value/
mcp_server types, the 37-entry settings registry, setting_id,
rename_confirm, usage_loading, usage_no_limits), which is not
ported yet. `tui_effects.sla` mirrors that surface locally
(TeSetting/TeSettingValue/TeMcpServer + te_settings registry
extracted verbatim from lib/tui_dialogs.ml: title/category/path/
description/default). When tui_dialogs is ported, the mirror is
replaced by the real crate.

## G77 - Host effects injected as facts in tui_effects

Filesystem (read_file, mkdir_p, save_setting temp-file+rename),
environment lookups (OPENCODE_CLI_CONFIG_CONTENT, TMUX/STY,
SSH_CONNECTION/SSH_CLIENT/SSH_TTY/MOSH_CONNECTION,
WSL_DISTRO_NAME/WSL_INTEROP, DISPLAY/WAYLAND_DISPLAY), the
clipboard emit/run/exists hooks, and open_url's opener existence
and exit status are injected facts (TeFs, TeEnvPair lists,
TeClipboardFacts with recorded runs, TeOpenResult inputs). The
oracle runs the real module against a real temp filesystem, the
module's own injectable clipboard hooks, and this machine's real
/usr/bin/open + /usr/bin/xdg-open probe.

## Batch S gaps (renumbered G78-G84)

- G78: Identifier.ascending clock/entropy not modelled (batch S, credential). create() with no id generates "cred_" ^ Identifier.ascending (12 lowercase-hex time/counter chars + 14 base62 random chars, Random.self_init). SLA has no clock/entropy host face here; the port derives a same-shape id deterministically from a per-store counter (golden-ratio mix). Uniqueness within a store is preserved; time-ordering and cross-process entropy are not. The differential normalizes cred_<26 chars> to cred_# on both sides. TODO(G78) in credential.sla.
- G79: subprocess/stat/external-resolution host faces injected (batch S, tool_glob). run_rg's fork/pipe/select runner (30s timeout, early stop at limit+1 items, 8KiB stderr cap, kill/waitpid code mapping) is injected as TgHost rg outcome (raw stdout split lines, exit code, stderr, timed_out); Unix.stat path typing as path_kind; File_access external-directory resolution (Tool_read.resolve_target) as TgExternal; the authorize callback as deny_at with a checked-request trace; HOME as Option<Str> (G26). run_rg's line post-processing (split, drop empties, Tool_bash.utf8_lossy) is reproduced in the port. The oracle runs the real run_rg against a fake rg script and real fixture dirs, so args/order/truncation/code mapping are differentially verified end to end. TODO(G79) in tool_glob.sla.
- G80: drop_last on text ending in invalid UTF-8 bytes: the original raises (negative
  String.sub length after FFFD replacement widens the last cluster); the port returns
  the text unchanged (form_present fp_drop_last). Differential avoids invalid-tail
  backspace cases.
- G81: presenter callbacks (read_key / render / on_event closures) have no SLA
  counterpart; form_present models the presenter as scripted key/event queues
  (FpPresenter) and the run loop's observable outcomes are compared. TODO(G81) in
  form_present.sla.
- G82: wall clock (Message.now_ms), Sys.getcwd and Identifier id generation have no
  SLA host face; session injects SeHost { now, cwd } and derives generated message
  ids from the live message count ("msg_gen<n>"). Differentials normalize generated
  ids and wall-clock time values, and compare time-advance relations as booleans.
  TODO(G82) in session.sla.
- G83 (native backend): copying a large struct with several Vec fields plus a
  recursive-enum field through a struct-literal field fill / field read corrupts
  Vec headers natively (SeSession via SeAddOut: runaway allocation; direct
  return/parameter copies are correct). Workaround: mutators return the struct
  directly, never wrapped in a carrier struct. Probe: session chunk-chain
  reproduction 2026-12-20.
- G84: goal_wire host faces injected (batch S, goal_wire). The ops record
  (storage get/set/remove/scan, emit_changed, synthetic, prompt, generate,
  compact, get_session, update_title, history, now_ms, new_id, boot,
  arm/disarm/has timer, log_warning) plus the current-wire registry and
  timer callbacks are modelled as GwWorld state: storage as an ordered
  assoc list (set replaces in place, scan is prefix-filtered), generate
  as a scripted queue (empty queue yields Error "unscripted generate"),
  timers as (session, delay, captured goal) entries fired explicitly
  (disarm-then-settle), sessions as GwSessionInfo (parent/title/created
  minimal face), history as GwMsg minimal face (kind/text/tool/compaction
  completed/goalID), now injected as f64 bits, new_id as "gid<n>"
  counter, boot as world state, current wire as an index. Goal pure
  layer (lib/goal.ml state/command/idle/verdict/round/reminder/event/
  sweep/templates) is ported inside the crate as Gw* mirrors; templates
  are mechanically extracted from lib/goal.ml. Message ids for the
  context reminder are the fixed "msg_reminder" (differential
  normalizes msg_*). TODO(G84) in goal_wire.sla.
