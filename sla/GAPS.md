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
## G85. Usage_limits host surface scripted (batch Q)

- Construct: Usage_limits.make_service's injected
  credential/http/refresh/now_ms functions and the announced
  Hashtbl.
- Repro: usage_limits models the service as data -- a fixed
  credential result per service, an HTTP script table keyed
  by exact URL (first match wins; an unscripted URL is the
  transport error "unscripted url: <url>"), a recorded
  refresh log, a settable now_ms field, and the announced
  table as a Vec with replace-in-place. A stateful transport
  that answers the same URL differently per call is not
  modeled; the 15 second overall timeout stays with the
  transport, as in the original.
- Expected: the credential/transport crate ports replace
  the script with the real resolution and HTTP stack.
- Workaround: differential oracle builds the same script
  tables over refs; every call (url + headers) is recorded
  and diffed, so URL/header construction is fully covered.

## G86. Connect/Identity/Credential surfaces mirrored in usage_limits (batch Q)

- Construct: Connect.console_server, Connect.console_headers,
  Identity.parse_iso8601_ms and Credential.value as used by
  lib/usage_limits.ml.
- Repro: the crate ports console_server/console_headers and
  parse_iso8601_ms verbatim as local helpers, and reduces
  Credential.value to kind + key/access + metadata
  (method_id, refresh and expires are never observed by
  this module). The oracle compiles lib/usage_limits.ml
  against verbatim surface stubs for Connect and Identity
  plus real lib/json.ml and lib/credential.ml.
- Expected: the connect, identity and credential crate
  ports replace these mirrors.
- Workaround: stub extractions are byte-verbatim from
  lib/connect.ml and lib/identity.ml, so the differential
  still runs the original definitions.

## G87. Usage_limits floats as bits, finite_field decimal parse (batch Q)

- Construct: meter.percent, budget.limit/spent and the
  optional spent/input_price_at_least floats.
- Repro: floats travel as u64 IEEE bits (G6). finite_field
  is Json.as_float + Float.is_finite via the json crate's
  jsone_parse_number_bits with a local -0 sign fix
  (float_of_string "-0" is -0.0; the decimal parser yields
  +0). Inherits the G11 last-ulp caveat for mantissas
  needing more than 19 digits with large exponents.
- Expected: an f64-carrying aggregate surface (G5/G6) and
  a correctly rounded decimal parser would retire both.
- Workaround: differential dumps floats as bit patterns
  and covers -0, 1e999 (non-finite), 1e-999 (underflow to
  zero) and long decimals inside the exact-scaling range.

## G88. No OCaml int_of_string equivalent for date slices (batch Q)

- Construct: Identity.parse_iso8601_ms's
  int_of_string (String.sub ...) field reads.
- Repro: the port carries a local ul_ocaml_int_str
  replicating int_of_string on the fixed slices: optional
  sign, 0x/0o/0b prefixes, underscores after a first digit,
  failure on any other byte; separators and field ranges
  stay unvalidated exactly as the original (month 13,
  day 40, hex years and "_"-separated years all parse the
  same way). Overflow is unreachable on the <=4-byte
  slices the parser reads.
- Expected: an SLA std int_of_string would replace the
  local helper.
- Workaround: differential probes pin the slice semantics
  (hex/underscore/sign forms, offset body shapes, negative
  years) against the verbatim Identity stub.

## G89. Usage_limits fn-size decomposition (batch Q, G9/G21 pressure)

- Construct: by-value UlService/UlInfo/Vec<UlBudget>
  transfers in get/read_budgets.
- Repro: the first object-mode build put ul_http_get at
  5185 and ul_get_step at 10555 SA instructions, over the
  5000 fn-size guard; the service split into a borrowed
  UlConfig plus a by-value UlState, single-exit classify,
  and after_budgets/after_go/finish/wrap decomposition
  brought every function under the guard (ul_get_dispatch
  at 4930 is the closest).
- Expected: shared deep-copy helpers (G9) or Box
  aggregates (G5) would let the port keep the original's
  single-function shape.
- Workaround: the decomposition is behavior-neutral; the
  differential covers the same call/announce sequencing.

## G90. Server9 follow Mutex/Condition/Queue scripted (batch Q)

- Construct: lib/server9.ml's follow record -- Queue.t pending,
  queue_mutex, queue_cond, and follow_wait_idle's
  Condition.wait loop.
- Repro: the SLA subset has no thread/mutex/condition surface
  (G11/G18/G29), so blocking acquisition and condition waits
  cannot be expressed directly.
- Expected: a thread/mutex/condition surface (or async
  equivalent) with the original's broadcast semantics.
- Workaround: server9 ports the exact queue/draining state
  machine single-threaded: pending is a Vec FIFO (head at
  index 0, take = in-place shift + pop), lock/unlock are
  no-ops, Condition.broadcast is counted in S9Follow.broadcasts
  (a modeled host effect with no OCaml-side observation
  channel), and s9_follow_wait_idle returns true exactly when
  the original's wait loop exits (not draining and queue
  empty), false when it would block. The differential oracle
  runs a real waiter thread that can only wake through
  follow_dequeue's empty-branch broadcast, so the blocked/woke
  observations are checked against true blocking semantics;
  only the blocking itself is left to a future runtime driver.

## G91. Physical equality on follow_event modeled by injected id (batch Q)

- Construct: follow_drop_head's `Queue.peek follow.pending ==
  event` -- OCaml physical (allocation) equality on records.
- Repro: SLA values have no allocation identity, so `==`
  cannot be observed directly.
- Expected: a reference-identity surface for heap values, or
  Box aggregates with observable identity (G5).
- Workaround: S9Event carries a host-injected `id` naming the
  allocation; enqueue/peek/dequeue preserve it (clones keep
  the id) and drop_head compares ids. The differential covers
  both arms: a fresh equal-valued event (new id) keeps the
  head, the peeked event (same id) drops it.

## G92. web_etag int_of_string Failure modeled as None (batch Q)

- Construct: web_etag's `int_of_string ("0x" ^ String.sub
  digest_hex (i*2) 2)` byte reads, which raise
  Failure "int_of_string" on a non-hex slice.
- Repro: SLA panics carry no message (G3), so the raise
  cannot be delivered as an observable exception.
- Expected: a message-carrying panic or a Result-to-exception
  bridge (G3).
- Workaround: s9_web_etag returns None exactly where the
  original raises (and Some etag otherwise); the slice
  semantics are exact, including the OCaml parser's trailing
  underscore form ("1_" parses as 1, "_1" raises), verified
  against the real int_of_string in the oracle. Callers that
  need the exception delivery wrap the None as a panic.

## G93. OCaml 63-bit int wrap in server9 counters (batch Q)

- Construct: back_off's `now_ms + retry_after_ms`, and the
  race_guard generation / follow seq counters (OCaml 63-bit
  int arithmetic).
- Repro: the port carries these as i64; at the 63-bit edge
  OCaml wraps (max_int + 30000 goes negative) where i64 does
  not.
- Expected: a 63-bit int type or checked-wrap arithmetic in
  the SLA subset (G63 class).
- Workaround: arithmetic is exact inside the 63-bit range;
  the differential probes the boundary from below
  (retry_at = max_int exactly) and stays inside the range.
  stats_main_sql's %Ld bounds are int64 and exact.

## G94. Skill_discovery filesystem as injected directory tree (batch Q)

- Construct: lib/skill_discovery.ml's Unix/Sys surface --
  Sys.file_exists, open_in_bin/really_input_string,
  open_out_bin, open_out_gen append, Unix.lstat/readdir/
  rmdir/unlink/rename, and Global_paths.mkdir_p over them.
- Repro: the SLA subset's sa_std fs surface is a real-filesystem
  surface; the port's differential caliber (same facts on both
  sides) models the filesystem as injected data instead.
- Expected: a host fs surface whose error kinds (ENOENT vs
  ENOTDIR vs ELOOP vs EISDIR) are observable at the same
  granularity the OCaml catch sites distinguish.
- Workaround: SdEntry rows (canonical path, kind
  file/dir/symlink, content, link target) with kernel-style
  path resolution (component walk, symlink substitution,
  40-link ELOOP cap, ".." popping the resolved prefix).
  Outcomes collapse to the booleans/options the original's
  catch sites observe (exists -> false on any stat failure,
  read -> None, write/append/rename/rmdir/unlink -> failure
  flag), and mkdir_p keeps the original recursion and
  swallowed mkdir errors. The oracle runs the identical
  scenarios on a real fixture tree (files, dirs, symlinks,
  dangling links, link loops, file-blocked parents) and the
  tree dumps match. Known caliber limit: OCaml's
  Sys.file_exists raises Sys_error on ELOOP, so
  Global_paths.mkdir_p alone raises on a looping path where
  the port's mkdir_p returns silently; every write_file path
  still fails identically afterwards, and a direct
  mkdir_p-on-loop probe is excluded.

## G95. Http_engine split_head closure bug replicated; crash arm as panic (batch Q)

- Construct: lib/http_engine.ml split_head's find_header_end
  closes over split_head's outer [raw], so the 1xx/CONNECT
  skip loop re-slices each successive body with the first
  block's (index, sep) instead of searching the new body.
- Repro: when interim and final head lengths differ, the
  original truncates/extends the head mid-headers and starts
  the body at the first block's offset; when the remaining
  body is shorter than index + sep it raises
  Invalid_argument("String.sub / Bytes.sub"), which
  http_fetch/fetch_ok/pull propagate uncaught.
- Expected: a message-carrying panic or Result-to-exception
  bridge (G3) for the raise arm.
- Workaround: sd_split_head replicates the closure capture
  bug-for-bug (search once on the original raw, re-slice
  every body with that offset) and reports the raise arm as
  kind 2, which sd_http_fetch delivers as panic(9101). The
  differential probes the non-crashing arms (equal-length
  heads, longer final head with mid-header truncation,
  CONNECT in both cases) against the verbatim stub; the
  crash arm kills the oracle process and is excluded by
  caliber. Http_engine.request itself is a per-URL outcome
  script; the curl config path is the fixed host fact "CFG"
  on both sides (the real temp path is unobservable in
  skill_discovery's behavior).

## G96. Skill_discovery Random/sleep/pid injected (batch Q)

- Construct: fetch_ok's Unix.sleepf (delay *. (0.5 +.
  Random.float 1.0)) with delay doubling from 0.2, and the
  version-refresh staging token "%d-%d" (Unix.getpid (),
  Random.int 1_000_000_000).
- Repro: the SLA subset has no sleep, PRNG or pid surface
  (G27 class); OCaml's Random PRNG sequence is not
  replicated.
- Expected: sa_std sleep/random/pid externs with OCaml
  Random-compatible seeding.
- Workaround: SdState carries injected Random.float bit
  patterns and Random.int results plus SdConfig.pid;
  sd_record_sleep records a SLEEP event with the exact
  duration bits. The oracle derives SLEEP lines from its
  attempt log by fetch_ok's grouping rule (a group closes
  on a 2xx or after 3 attempts) and computes durations in
  OCaml float arithmetic from the same injected constants,
  so retry sequencing, delay progression, float arithmetic
  and consumption order are differential-verified; only the
  PRNG sequence itself is a host fact. The staging token is
  unobservable in final state (staging is always removed,
  backup always removed or restored), so token values are
  not printed; swap outcomes are pinned by tree dumps.

## G97. Skill_discovery fetch parameter as script table (batch Q)

- Construct: type fetch = url:string -> headers:... ->
  (int * string) option, pull's ?fetch parameter defaulting
  to http_fetch.
- Repro: SLA has no first-class functions (G12), so the
  fetcher cannot be a parameter value.
- Expected: a function-value or trait-object surface.
- Workaround: fetch_kind selects the scripted fetch table
  (0) or the Http_engine mirror (1); the script table is
  keyed by exact URL with per-URL response sequences
  (retries consume successive entries; unscripted or
  exhausted URLs are transport failures), and every call
  (url + headers) is recorded in state.events. The oracle's
  scripted_fetch implements the identical table semantics.

## G98. Skill_discovery pull_memoized Hashtbl/Mutex modeled (batch Q)

- Construct: module-level pull_cache Hashtbl and pull_mutex
  in pull_memoized (non-empty results memoized per URL,
  empty results retried).
- Repro: no global mutable state (G28) and no mutex surface
  (G90 class) in the SLA subset.
- Expected: a global-state or mutex surface with the
  original's lock/unlock-finally semantics.
- Workaround: SdState.memo is an assoc table with replace
  semantics threaded through sd_pull_memoized; the mutex is
  a no-op single-threaded. The differential covers cache
  hit (no new HTTP calls), empty-result retry, trailing-
  slash key distinction, and origin-failure retry against
  the real Hashtbl/Mutex oracle.

## G99. Digest.string is MD5; pure-SLA MD5 for sha1_hex (batch Q)

- Construct: sha1_hex = hex of Digest.string (OCaml's
  Digest is MD5, so the result is 32 hex chars, not SHA-1's
  40) used for the <cache>/skills/<hash> source root.
- Repro: no Digest surface in the SLA subset; sa_std
  crypto.sai does expose sa_md5, but its raw-buffer extern
  shape does not match the port's Str-valued digest use.
- Expected: a Str-valued MD5 (or Digest) surface.
- Workaround: sd_md5_hex is a pure-SLA RFC 1321 MD5
  (push_crypto SHA-256 precedent), differential-verified
  against Digest.string on empty, boundary-length
  (55/56/64/119/120/200-byte) and binary inputs, and
  end-to-end through the source-root paths in every pull
  tree dump.

## G100. Skill_discovery fn-size decomposition (batch Q, G9/G21 pressure)

- Construct: by-value SdState threading through
  fetch_ok/download/pull and the filesystem operations.
- Repro: the first object-mode build put sd_fs_write at
  6123, sd_http_fetch at 8320, sd_fetch_ok at 7942,
  sd_download at 8142, sd_pull_skill at 9011 and sd_pull at
  9053 SA instructions, over the 5000 fn-size guard.
- Expected: shared deep-copy helpers (G9) or Box aggregates
  (G5) would let the port keep the original's
  single-function shapes.
- Workaround: the filesystem state split into a
  single-field SdFs threaded separately from SdState,
  single-exit fetch_ok, and pull decomposed into
  sd_pull_index / sd_pull_skills / sd_skill_plan /
  sd_skill_apply / sd_refresh_versioned stages brought
  every function under the guard (sd_pull_memoized at 4814
  is the closest). The decomposition is behavior-neutral;
  the differential covers the same call/FS sequencing.

## G101. Skill_discovery refresh rename-failure arm unprobed (batch Q)

- Construct: the version-refresh swap's failure arms --
  Unix.rename staging->root raising (restore backup, log
  "failed to refresh skill"), write_file of the staging
  .opencode-version raising, and the cross-origin /
  destination-equals-root validation arms in pull.
- Repro: rename failure needs a pre-existing backup or a
  permission denial; the backup name carries the
  unpredictable pid+random token and the oracle runs as
  root (permission bits do not bind), so no deterministic
  fixture triggers it. The cross-origin arm is unreachable
  after is_safe_relative_path validation (the resource is
  always base-prefixed with a safe relative path), and
  destination = root needs an empty file entry, which
  is_safe_relative_path rejects.
- Expected: a fault-injection fs surface (scripted rename
  failures) would make the restore arm differential-
  reachable.
- Workaround: the arms are ported exactly (restore attempt
  then refresh-failure log, staging removed on every path)
  and the reachable neighbors are probed: staging download
  failure keeps the old cache, source-root-as-file fails
  staging writes with download-failure logs, and root-as-
  file swaps successfully. The unprobed arms are recorded
  here as a caliber limit.

## G102. Tool_schema_projection validate callback modeled as outcome (batch Q)

- Construct: validate_standard ~validate takes a
  higher-order callback (Json.t -> (Json.t, issue list)
  result); SLA has no function-typed parameters, so the
  port's tsp_validate_standard takes the callback's
  pre-evaluated Result<JsonT, Vec<TspIssue>> and maps
  Ok v -> Ok v, Error issues -> Error (issues_to_string
  issues), exactly the original's match.
- Repro: a validator that throws or diverges is outside
  the modeled surface; the original's validate is total
  over its result type (throwing validators are adapted
  by callers into Error issues or a message before this
  function, per the module comment), so every reachable
  outcome is one of the two modeled arms.
- Expected: function-typed parameters (or a validator
  trait surface) would let the port take the callback
  itself.
- Workaround: the differential evaluates the same
  validators on both sides (identity passthrough,
  transforming Ok, Error with issues, Error []) and
  feeds the SLA side the corresponding outcome value;
  the mapping itself is probed end-to-end (s09-s12).

## G103. Tool_schema_projection minItems as_float caliber (batch Q)

- Construct: cut_loops reads minItems through
  Json.as_float (float_of_string_opt on the Number raw)
  and tests > 0. The JsonT face has no as_float, so the
  port uses jsone_parse_number_bits + f64_from_bits.
- Repro: the two parsers agree on every raw the Json
  parser can produce (plain JSON numbers) except
  extreme-exponent boundaries (subnormal results such
  as 5e-324, overflow to infinity such as 1e999, where
  jsone's scale-by-powers-of-ten rounding can land on
  the other side of 0/infinity). Hand-built Number
  raws that float_of_string_opt accepts but JSON never
  produces ("inf", "nan", hex floats "0x1p3",
  underscores "1_0", leading "+") diverge: jsone
  rejects them (None -> 0 -> not positive) while
  float_of_string_opt parses them ("inf" would be
  positive).
- Expected: a JsonT as_float with exact
  float_of_string_opt semantics (correctly-rounded
  decimal-to-binary conversion incl. hex/underscore
  forms) would close the gap.
- Workaround: the differential probes minItems on
  JSON-number raws (0, 0.0, -0, 0.5, 1, 1e2, -2) and a
  non-number (g22-g28, g61, g62), where the verdicts
  agree; the exotic-raw divergence is recorded here as
  a caliber limit. Only the > 0 verdict is observable
  in this module, so mantissa rounding differences
  that preserve sign and zeroness are invisible.

## G104. Tool_schema_projection optional-argument presence (batch Q)

- Construct: model_compatibility and tools take OCaml
  optional arguments ?sanitizer / ?protocol_sanitizer.
  The port takes Option<Str> parameters; Some "" is a
  present-but-unknown sanitizer (sanitizer_of_name
  returns None, so the object root passes through and
  the model name is never consulted), matching the
  original's Option.bind behavior.
- Repro: no divergence is known: presence, absence and
  the empty string are all representable and probed
  (c07, c08, c13, c17). The gap is only that callers
  must spell None explicitly where OCaml omits the
  argument.
- Expected: optional parameters with defaults would
  let call sites mirror the OCaml surface exactly.
- Workaround: Option<Str> parameters throughout; the
  selection cascade (explicit sanitizer, then protocol
  default, then model name) is probed across all
  presence combinations (c01-c22, t01-t08).

## G105. Tool_schema_projection fn-size decomposition (batch Q, G9/G21 pressure)

- Construct: the per-field step functions (gemini_node's
  step, moonshot_node's step, cut_loops) each carry
  several json_t_clone / recursive-node call sites whose
  bodies inline at the call site; the direct port put
  tsp_gemini_step at 14894 SA instructions, over the
  5000 fn-size guard (tsp_cut_loops 5019, tsp_moonshot_node
  5792, tsp_object_root 5580, tsp_tool_entry 5620,
  tsp_empty_input_json_schema 6842 before decomposition).
- Expected: shared deep-copy helpers (G9) or Box
  aggregates (G5) would let the port keep the original's
  single-function step shapes.
- Workaround: the steps are split one heavy call per
  function behind a TspStepOut handled-flag chain
  (tsp_gs_values / tsp_gs_maps / tsp_gs_required /
  tsp_gs_bounds / tsp_gs_items / tsp_gs_additional and
  the tsp_ms_* arms), the per-object context is built by
  tsp_gemini_props / tsp_gemini_bounds, and cut_loops /
  moonshot_node / object_root / tools / empty-input are
  decomposed into arm functions. The decomposition is
  behavior-neutral; the differential covers the same
  branch order (values, schema_maps, required, bounds,
  items, additionalItems / prefixItems, unevaluatedItems)
  and field-emission order. The closest function to the
  guard is tsp_enum_type at 4864.

## G106. Ai_speech float_of_string_opt exact conversion (batch Q, G23)

- Construct: parse_usage_header exposes exact
  float_of_string_opt result bits for arbitrary header
  text, and Json.as_float (parse_record timestamps)
  exposes them for JSON number raws. The shared
  jsone_parse_number_bits is an approximation (u64
  mantissa, pow10 scaling) that diverges on
  correctly-rounded boundaries (1e23, subnormal
  midpoints, long decimals; see G103), so this crate
  implements asp_fos locally: underscore stripping,
  leading-isspace skip, inf/infinity/nan[(...)] words,
  hex floats, and decimal conversion via base-2^32
  bignum arithmetic with round-to-nearest-even
  (subnormals included). Semantics were probed against
  OCaml 4.14.1 (evidence probe/ and probe2/): underscores
  are stripped everywhere including keywords ("i_nf",
  "0_x1p3"), trailing junk rejects ("1 " after the
  caller's trim is fine, "1\x0b" is not), exponents
  saturate.
- Repro: no divergence is known: the differential
  covers the probe corpus (h01-h136) plus timestamp
  floats (r22, r30, r36-r38) at 0 diff. The one
  deliberate divergence is NaN payloads from nan(...)
  text: OCaml yields payload bits (nan(123) ->
  0x7ff800000000007b), asp_fos yields the canonical
  quiet NaN. No function in this module can observe a
  NaN payload (parse_usage_header rejects non-finite
  values; Json.as_float only sees JSON number raws,
  which cannot spell nan), so the divergence is
  unobservable here.
- Expected: a frontend float_of_string builtin with
  exact OCaml semantics would replace asp_fos and its
  bignum layer.
- Workaround: asp_fos as above; exponent magnitudes
  saturate at 1000000, which is behavior-neutral
  because digit-count shortcuts decide inf/zero well
  below that bound for any input whose digit count is
  itself below the saturation point.

## G107. Ai_speech check_unsupported_full optional wrapping (batch Q)

- Construct: ?speed / ?language take the request's own
  option values (the only lib caller passes
  ~speed:(float_field payload "speed"), a float
  option); the original Option.join's them and tests
  presence. The port takes the request options directly
  (Option<u64> speed bits, Option<Str> language), so
  presence is Some on both sides. Omitted and
  ~speed:None are both absent in the original and both
  None in the port (u68, u69).
- Repro: the OCaml function is polymorphic in the
  payload element type; instantiating it with a nested
  option (~speed:(Some None), payload element float
  option) makes presence true where the joined value
  is None. That instantiation is not representable in
  the port, and no lib caller uses it: callers pass
  float option / string option request fields. The
  differential probes the float/string instantiation
  the caller uses (u12-u16, u28-u30, u55, u56, u64).
- Expected: optional parameters whose payload is an
  option would let the port mirror the wrapping
  exactly, polymorphism included.
- Workaround: joined Option parameters throughout;
  provider and language_allowed presence follow the
  same pattern (u64-u67).

## G108. Ai_speech stream-error parse granularity (batch Q)

- Construct: classify_openai_frame / classify_cartesia_frame
  / classify_google_body and parse_record match on
  Json.parse's Ok/Error only. The port uses jsonm_parse
  (Option<JsonT>), dropping the error record (message,
  offset, line, column) the original also discards via
  Error _. The Provider_incomplete constructor is
  ported for surface completeness; no function in the
  original returns it, so no differential probe can
  produce it on either side.
- Repro: no divergence is known: JSONC comments,
  trailing commas, BOM, duplicate keys and malformed
  frames are probed across the classifiers and record
  lines (co09-co28, cc05, cg06, r07, r24, r29) at
  0 diff.
- Expected: nothing for this module; a Json.parse
  surface returning the error record would matter only
  to modules that print it.
- Workaround: Option-based parse; error bodies keep
  the original frame/body text exactly as the original
  does (Invalid_output / Content_filter payloads
  compare by length + hash + head in the differential).

## G109. Ai_speech OCaml int width in sample_rate_of_mime (batch Q)

- Construct: int_of_string_opt on the mime rate digits
  rejects values above OCaml max_int (4611686018427387903,
  2^62 - 1) while the port's sample_rate is i64. The
  port enforces the OCaml bound explicitly in
  asp_ios_digits (empty digits and overflow are None,
  leading zeros of any length are accepted).
- Repro: no divergence is known: the boundary values
  are probed (s10-s12, s18, dg17) at 0 diff.
- Expected: nothing; the bound is a property of the
  OCaml original, not of the frontend.
- Workaround: explicit cap in asp_ios_digits; describe
  functions carry the resulting i64 unchanged (a
  caller-supplied sample_rate outside the OCaml int
  range is not representable in the original either).

## G110. Openapi gzip subprocess replaced by pure-SLA inflate (batch Q)

- Construct: gunzip_text in the original locates a
  gzip executable (Which_util.which over
  Global_paths.current().bin and PATH) and runs it as
  a subprocess, feeding the snapshot bytes on stdin.
  The port keeps the which availability gate against
  the real filesystem (gp_of_env over an injected
  EnvPair list) but decodes in pure SLA:
  openapi_gzip.sla implements gzip members over
  DEFLATE (stored/fixed/dynamic), the .Z LZW format
  and single-entry zip extraction, mirroring gzip
  1.12's observable accept/reject behavior (member
  concatenation, trailing-zero tolerance, FHCRC,
  incomplete-code exceptions, LZW truncation
  tolerance, zip descriptor handling).
- Repro: the pack format (1f 1e), which gzip also
  decodes, is not implemented and returns None; a
  non-gzip executable named gzip in bin/PATH would
  be run by the original but only passes the
  presence gate in the port. Both are outside the
  differential's probed surface (the fixtures use
  the real gzip and non-executable/absent cases).
- Expected: nothing for the snapshot payloads, which
  are genuine gzip streams; pack support would need
  the pack format spec pinned before porting.
- Workaround: gate + pure decoder; 118 binary cases
  (g01-g60, z01-z26, p01-p32) plus the e01-e06 env
  matrix and the d05-d12 cache sequence compare at
  0 diff against the subprocess original.

## G111. Openapi rename_refs function parameter narrowed (batch Q)

- Construct: rename_refs takes a rename function
  (string -> string) in the original. SLA has no
  first-class function parameters in the ported
  surface, so the port takes an OaRename record
  {pairs, transitive}: an association list with an
  optional transitive-closure resolution. The two
  original call sites are exactly an assoc lookup
  (stabilize's rename map) and the transitive
  resolve (collapse_copies), so the narrowed form
  covers every reachable use in this module.
- Repro: no divergence is known: rename behavior is
  probed directly (y12-y17 assoc and transitive
  chains, cycles) and through stabilize/collapse at
  0 diff.
- Expected: a general function-valued parameter
  surface would matter only if another module
  passes a non-assoc rename; none in ococ does.
- Workaround: OaRename record; oa_rename_lookup and
  oa_resolve_name reproduce the two original
  closures, including cycle termination by the
  visited set.
## G112. Unported dependency surfaces mirrored locally (batch R)

- Symptom: api_with depends on Ai_loop (request/message/part/
  event records, fold_tool_updates) and
  Embedding.merge_native_options; neither module is ported yet.
- Expected: the ai_loop and embedding crates provide these
  surfaces when they land.
- Workaround: api_with mirrors the Ai_loop records and
  plan/fold_tool_updates over ToolEntry, and merge_json_records
  locally. Replace the mirrors when the crates land; the
  differential pins the behavior meanwhile.

## G113. Closure-valued fields scripted as data (batch R)

- Symptom: by_model's By_model (string -> Json.t option),
  base_url_lazy (unit -> string), and Ai_loop.plan's
  declarable/placeable closures cannot be stored or composed
  (G12/G22).
- Expected: first-class closures, or per-module scripted
  equivalents.
- Workaround: By_model is a model table plus default (merge
  composition computes the merged table entry-wise);
  base_url_lazy carries its resolved value; declarable is a
  name denylist, placeable an allowed-index list. Observable
  results match on every input the differential names.

## G114. Custom stream function scripted (batch R)

- Symptom: Api.make's stream (request -> key -> events) is a
  host function.
- Expected: the host supplies the stream at the IO layer.
- Workaround: AwStreamScript modes (fixed events, key-selected
  events, tools-count delta plus events); run_custom's
  key resolution, normalization and finish check are exact.

## G115. Environment lookup is host state (batch R)

- Symptom: resolveApiKey reads environment variables.
- Expected: a getenv host surface (G26).
- Workaround: the caller passes an env table; first-set-wins
  and empty-string skipping are exact.

### G116 -- Unported dependency surfaces mirrored locally (connect_exec)

- **What ococ does**: Connect_exec drives /connect effects
  against Tui_app state, Connect domain types, and the
  Auth_login client.
- **What SLA can't do (yet)**: Tui_app (15942 lines), Connect
  (1290) and Auth_login (1392) are not ported yet.
- **Workaround**: connect_exec mirrors the exact surfaces it
  touches -- connect_view payloads, the set_connect_* setters,
  toast_show coalescing, integration/method/attempt types,
  members/choices/accounts, connected/disconnected toasts --
  and the accounts dialog is mirrored as the accounts data it
  displays (dialog rendering stays host-side). Oracle stubs
  carry the same mirrored surfaces verbatim from the originals.
- **Fix**: port Tui_app/Connect/Auth_login; retire mirrors.

### G117 -- Host effects scripted (connect_exec)

- **What ococ does**: the Auth_login client performs HTTP
  calls; env.open_url/copy_to_clipboard/now_ms/credential
  store mutations and on_connected are runtime effects.
- **What SLA can't do (yet)**: no host callback/HTTP surface.
- **Workaround**: CeEnv scripts per-operation results, status
  queues, store mutations (rename/remove/activate/add), a
  scripted clock, and an on_connected script; every host call
  appends to env.call_log, which the differential observes.
- **Fix**: host callback surface; wire real client.

### G118 -- Host effects scripted + local JSON parser (wellknown)

- **What ococ does**: Wellknown fetches manifests over HTTP,
  persists sources/manifests/configs in KV, publishes the
  updated event, substitutes {env:NAME} from the process
  environment, and parses JSON with lib/json.ml (JSONC:
  comments, BOM, trailing commas, duplicate keys
  first-position/last-value, depth cap 512, positioned
  error messages). Json.equal compares numbers as floats.
- **What SLA can't do (yet)**: no HTTP/KV/publish/getenv host
  surface; the jsonm face exposes no parse error detail and
  no float parser for Json.equal's number semantics.
- **Workaround**: WkEnv scripts per-URL HTTP response queues,
  a KV table, an env-var table and a publish counter; every
  host call appends to env.log, which the differential
  observes. The service Mutex is uncontended in the
  differential (ops are atomic units). A local parser
  mirrors lib/json.ml exactly, including error messages and
  line/column. Number equality uses exact decimal
  normalization, which differs from float equality only for
  distinct decimals that round to the same f64.
- **Fix**: host HTTP/KV/env surface; a json face with
  positioned parse errors and float parsing.

### G119 -- SA arena churn from by-value aggregate copies (qr)

- **What ococ does**: qr.ml mutates module matrices in
  place (Array.make_matrix + cell writes).
- **What SLA can't do (yet)**: a by-value struct parameter
  deep-copies its Vec fields on every call, and the SA heap
  arena does not reclaim the intermediates within a run;
  a per-cell setter over a 177x177 grid exhausts the 2 GiB
  arena across a handful of encodes.
- **Workaround**: grid writes are direct index writes on
  the owning local (one copy per draw phase, not per
  cell); bit appends and penalty line scans are inlined
  into their owning loops. Invalid_argument from encode is
  carried as a result error (G57 pattern).
- **Fix**: backend copy elision / arena reclamation for
  dead by-value aggregates.

### G120 -- Unported dependency surfaces + host effects scripted (mcp_skill)

- **What ococ does**: Mcp_skill parses Mcp.skill entries,
  registers them through Instructions (safe-segment/path
  checks, skill:// URIs, the origin-version table), hashes
  versions with Provider_bedrock.sha256_hex, and reads
  verified files through injected read_skill / get_skill.
- **What SLA can't do (yet)**: Mcp, Instructions and
  Provider_bedrock are not ported; no host callback
  surface for the injected readers.
- **Workaround**: mcp_skill mirrors the exact surfaces it
  touches -- skill records, is_safe_segment /
  is_safe_relative_path with URI-component decoding, the
  skill:// URI form, the origin-version table -- plus a
  local SHA-256 pinned against the real implementation
  and known vectors. read_skill / get_skill are scripted
  in MsEnv with a call log; entry frontmatter/raw JSON
  are stored as printed text (G62).
- **Fix**: port Mcp/Instructions/Provider_bedrock; host
  callback surface; retire mirrors.

### G121 Worktree core surface mirrored locally; FS/git/start/sqlite host scripted; Fuzzy fuzzysort mirrored (worktree_wire)

worktree_wire ports lib/worktree_wire.ml (424 lines) plus the Fuzzy
filter (lib/fuzzy.ml + lib/fuzzy_accents.ml) it uses. Worktree
itself is not ported yet, so its core surface (types, settings,
strategies, store, service) is mirrored locally in the crate,
following the wire's exact calls; when lib/worktree.ml lands as its
own crate the mirror should collapse onto it. Host effects are
scripted in WwEnv: a filesystem table (is_dir/exists/canonical/
mkdir_p/remove_recursive with OCaml stdlib semantics), git
subprocess results (discover/add/remove/list with porcelain parsing
and error texts verbatim), start-command exit codes, a slug queue,
and project-id resolution. The store's sqlite backend is modeled
with its observable semantics (absolute-path validation, claim
rules, scripted clock) since there is no sqlite host surface. Fuzzy
is a faithful fuzzysort mirror (JS String.toLowerCase via full
codepoint ranges, accent fold table, UTF-16 scoring with
normalize/denormalize, priority queue), because dialog filtering
depends on its exact ranking. JSON body parsing uses jsonm (JSONC
tolerant) against lib Json.parse; scenario bodies are strict JSON
or malformed, where the two agree. The libm externs (exp/log/pow)
are declared with extern "C" fn in the crate because sa_std/math.sai
is a shim whose nested import the frontend does not chase.
## G149. Cd.authorize callback scripted (batch V, tool_cd_classify)

Cd.authorize is a pure callback type with no use inside the
module; SLA has no function values, so it is modeled as a
scripted request/result pair (TcCdAuthorizeReq/Res +
tc_cd_authorize_scripted), same caliber as generation route
callbacks. Real host wiring lives on the Tool_loop side.

## G150. Negative NaN formatting unproven (batch V, tool_cd_classify)

p formats negative NaN as "-nan" by sign bit (matching glibc
%.2f), but the harness constructs no negative-NaN case (SLA
0.0/0.0 sign is not controllable); that branch is code-mirrored
only, without differential evidence.

## G151. Deep-copy fn-size pressure in tool_cd_classify (batch V)

13 tc_ functions carry fn-size warnings (3412-4309, under the
5000 cap): match-bound Vec<Json> deep copies inline expensively;
dispatch splits plus shallow read-only field views keep them
under the cap. G8/G9 family; no behavior difference.

## G134. Unix socket serve surface not modeled (batch V, server_sse)

serve/serve_fd/dispatch/serve_connection/flush/client_gone,
Protocol.match_route + auth routing and Server_handlers
mounting are not modeled. Only the pure out-buffer half
(queue_out/pump/out_drained) is ported; the oracle verifies it
over a socketpair-built connection.

## G135. True concurrency not modeled (batch V, server_sse)

The original bus is itself not thread-safe (its comment requires
publishing from the serving thread); the port is a sequential
state machine with Queue modeled as Vec plus head index.

## G136. Random/clock injection (batch V, server_sse)

random_uuid is fed LCG draws (uuid values differ from OCaml
Random; the differential checks shape plus normalized frames).
Message.Identifier.ascending/now_ms are deterministic counters
(asc%04d, 1700000000000+ms), not real base62 plus clock.

## G137. Dependency surfaces mirrored locally (batch V, server_sse)

Http_server/Protocol/Bus.Routing/Message are mirrored in this
crate (frame/cors/sse_headers, full is_event_type list, Routing
scopes+transitions, JsonT face); cors_origins global extras are
modeled as the SsRequest.cors_extra field. Rewire when those
crates land.

## G138. http_date_now injected (batch V, server_sse)

http_date_now is an injected fixed date string; GMT clock
formatting is not ported (Http_server surface).

## G139. Closure surfaces descriptorized (batch V, server_sse)

bus.encode becomes encode_mode (0=frame, 1=rpc.boom failure,
2=always fails); extensions become scripted event lists plus
fail_open. Arbitrary encode functions and stateful extension
open are not expressible.

## G140. Subscriber identity removal by flag (batch V, server_sse)

Physical-identity subscriber removal is modeled with a removed
flag plus stable indices; poll/count/membership observations are
equivalent, identity itself is not observable.

## G141. G43 variant: Vec reassign lost for 1-element list (batch V, server_sse)

New G43 evidence: in `if len(ts) > 0 { has_types = true;
type_list = ts; }` the Vec reassign silently drops for a
1-element list (the bool assignment survives), while a 2-element
list on the same path survives. Worked around with a
match-returned struct (ss_norm_types).

## G142. OCaml partial-function exceptions modeled as flags (batch V, ai_freeform)

decode_line's String.sub (header < 12 bytes), describe's
List.hd (empty fields), not_starting_with's List.tl (empty
string) and line_grammar's List.map2 (unequal lengths) have no
SLA exception counterpart; modeled with raised flags on
AfText/AfDecode, aligned in the harness as EXC lines.

## G143. Option<f64> carrier (batch V, ai_freeform)

Option<f64> is outside the subset; schema_number carries
AfOptF {has, bits:u64} (same family as G6).

## G144. float_of_string_opt / %g exact mirrors (batch V, ai_freeform)

No stdlib face for float_of_string_opt or Printf "%g";
af_float_of_string/af_format_g are exact mirrors of
generation's gn_ machinery (bignum rounding), mechanically
extracted and renamed af_, not hand-copied.

## G145. OCaml float edge semantics hand-mirrored (batch V, ai_freeform)

Polymorphic max is IEEE a>=b?a:b (max 1. nan=nan, max nan 1.=1);
Float.is_integer is false for inf/nan; int_of_float truncates
64-bit then wraps 63-bit (2^62 -> -2^62, >=2^63 -> 0).
af_fmax/af_is_integer/af_int_of_float implement these from
probe evidence.

## G146. Move/clone glue fn-size pressure (batch V, ai_freeform)

Under the 5000-instruction cap, JsonT/AfCustom/AfPending
move/clone glue inlines at every construction and Vec push
site; constructor/push-helper splits are required
(af_custom_with_options, af_push_field_copy, hs_push_json).
Several 2000-4900 warnings remain, all within cap.

## G147. Ai_tool_stream dependency (batch V, ai_freeform)

close depends on Ai_tool_stream (Input_delta/partial_input)
beyond Json; the SLA side imports the ai_tool_stream crate's
at_partial_input/AtEvent; the oracle extracts lib/ai_core.ml
164-483 as Ai_core_face following the ai_tool_stream runner
precedent.

## G148. Same-scope let redeclaration rejected (batch V, ai_freeform)

Same-scope let rebinding is rejected; one harness tag rebinding
was rewritten as assignment.

## G128. Debug_log host surface (batch V, sqrequest)

SLA captures message bodies in SqState.log_lines; the real log
file (timestamped filename, clock prefix, redact() scrub,
stderr notice, XDG log directory) is not modeled. The
differential reads bodies back from the real log file (clock
prefix stripped); scenario strings avoid redact triggers.
Production needs a Debug_log crate or an sa_std log surface.

## G129. find_cache_mutex no-op (batch V, sqrequest)

lock/unlock are modeled as no-ops (single-threaded
differential). Concurrent find() cache consistency
(last-writer-wins, revalidation races) is not modeled.

## G130. executable() facts are root-caliber (batch V, sqrequest)

regular && perm&0o111!=0. Non-root owner/group/other class
resolution is not modeled; the differential runs as root
(uid 0). Non-root deployment needs per-entry uid/gid+owner
facts.

## G131. stat error classes merged (batch V, sqrequest)

Fact-table absence models all Unix_error kinds
(ENOENT/EACCES/ELOOP...). The oracle covers the ENOENT class
(missing, dangling symlink); path-component EACCES and ELOOP
are indistinguishable under root and modeled by absence only.
readdir EACCES likewise via has_listing=false (oracle covers
ENOENT/ENOTDIR).

## G132. chmod failure classes (batch V, sqrequest)

Modeled by a per-entry chmod_fails fact; the oracle verifies
with a real EPERM on /proc/self/cmdline. EROFS and non-root
foreign-owner take the same Unix_error->false branch in the
original, so the model branches are complete, but only procfs
EPERM has oracle evidence.

## G133. find()'s Sys.argv.(0) (batch V, sqrequest)

OCaml indexes directly (empty argv raises Invalid_argument);
SLA models argv0 as a state input that always exists. The
empty-argv crash is not modeled (the replica entry always has
argv0; unreachable).

## G152. Subprocess/HTTP execution surface (batch V, sqrequest)

lib/sqrequest.ml contains no spawn code (pure integration seam;
host-pool spawn lives in Provider_transport). Frame encode/decode
is fully ported; spawn-side behavior belongs to the
provider_transport port.

## G153. Symlink aliasing (batch V, sqrequest)

The fact table keys stat results by queried path; chmod through
a link updates only that path's entry, not the target's. The
differential observes chmod results through the same path
(oracle stat follows links); cross-path alias observation
(chmod via link, stat via target) is not modeled.

## G154. Sqlite_store/Migrations mirrored as state (batch V, store_wiring)

Sqlite_store/Migrations are not ported; the DB surface is
mirrored state (tables/journal/rows). SQL text is differentially
checked verbatim only on the bootstrap and migration-journal
faces; credential/session SQL text is not.

## G155. Migration bodies are no-ops (batch V, store_wiring)

Migration bodies only insert journal rows (plus scripted
failures); their table-creation side effects are unobservable
after a full-schema reopen and are not differentially checked.

## G156. Probe subprocess injected (batch V, store_wiring)

Probe subprocess results are injected (exit code 26, signal
-10, ENOENT text measured on local sqlite3 3.45.1); completed
row order is modeled as TEXT PRIMARY KEY covering-index
ascending.

## G157. Session_store byte eviction not modeled (batch V, store_wiring)

The 96MB byte eviction is not modeled, only count eviction
(32; scenarios differential-test with 3); fingerprint cost
terms are always 0 (scenarios do not vary cost);
threads/locks/settle hooks are out of scope.

## G158. Duplicate-id UNIQUE error text approximate (batch V, store_wiring)

append_message's duplicate-id UNIQUE error text is approximate
("UNIQUE constraint failed: session_message.id"); the real
sqlite text is not differentially checked.

## G159. Json.as_int decimal-exact mirror (batch V, store_wiring)

Json.as_int mirrors the float route with exact decimal
arithmetic; fractional rounding corners near 2^53 may deviate
(scenario expires values are all safe).

## G160. JSON error locator partial (batch V, store_wiring)

The JSON error locator mirrors only lib/json.ml's main fail
sites (deep \u escape / comment corners not fully covered);
jsonm_parse itself has no error text.

## G161. instruction_entry_put FK constraint not modeled (batch V, store_wiring)

The FK constraint for a nonexistent session is not modeled
(mirror returns Ok).

## G162. Credential.create duplicate id (batch V, store_wiring)

The real module raises invalid_arg on duplicate id; the mirror
returns the existing entry (unreachable on the load path).

## G163. Session physical identity by token (batch V, store_wiring)

Session physical identity is mirrored with obj tokens;
Session_store.put's == semantics are approximate.

## G164. Sqlite_store connect failure surface (batch V, store_wiring)

Connect failures (missing directory etc.) are modeled only by
scripted fail_open; restrict_to_owner and other file-permission
surfaces are not modeled.

## G122. Models_catalog not ported (batch V, free_models)

SLA side mirrors locally (arena-indexed FmCatalog/FmModel/
FmProvider); the oracle uses models_catalog_stub.ml (verbatim
extraction of the free_models-reachable closure of
lib/models_catalog.ml, including the later-added
available_of_types fields). The real closure is too heavy
(dune lacks notty.unix; Service->Http_server cascade explodes).
The stub omits apply_config/snapshot merge/discovery/small/
resolve/timeouts and other free_models-unreachable surfaces.

## G123. Variant.resolve spelling surface not mirrored (batch V, free_models)

With reasoning.supported=true the SLA decode yields variants=[]
(the real one spells variants); variants in cache JSON are
covered through variant_of_json/to_json round-trips. Harness
source models keep reasoning.supported non-true (v1 m1 has
reasoning=true but supports=[] on both sides).

## G124. utc_day host clock injected as today (batch V, free_models)

fm_decode_fetch_response / fm_apply_date_costs /
fm_catalog_of_cache_entry / fm_apply_refresh all take a today
parameter. Differential dates agree for any today in
2020..2998; SLA today="2026-12-20", oracle passes the same
~today explicitly except decode_fetch_response, which runs the
real clock but with collect=true promotion is always None and
date_costs records are clock-independent.

## G125. released_ms 63-bit overflow wrap not mirrored (batch V, free_models)

OCaml int overflow vs SLA f64 arithmetic for released_ms is not
exactly mirrored; tier gt/gte int_of_float overflow is
mirrored (|f|>=2^62 -> 0, probed 1e30->0). Harness years are
in normal range; 275760 is covered via the next_day bound.

## G126. mode_cost/tier_prices and collect=false not mirrored (batch V, free_models)

free_models reaches base_promotion only via collect:true and
decode_source_model never calls mode_cost; SLA implements only
collect=true semantics (promotion=None plus date_cost output).

## G127. JSON printing hand-written in free_models (batch V)

jsonm_to_string's by-value Vec<u8> threading exhausts the SA
heap arena on catalog-scale values (the 2GB cap is imm32-bound
and cannot be raised). free_models writes its own fm_jw*
(shared &Vec<u8> direct push) with escape rules mirrored
verbatim from lib/json.ml to_string; differentially covered.
The json crate itself is unchanged.
- G165: artifact provider function fields are descriptors, not closures. ApProvider carries a kind tag (0 = console); the console destination/create/update/read/delete closures take an explicit ApConsole state (transport, storage, credential, wakes) threaded functionally, and the registry's mutable fields are threaded the same way (add/remove/set_default return the new registry; lookup returns an index). Registry-observable behavior (order, default fallback, prompts, create-description rendering) is differentially pinned.
- G166: the Console host surfaces are injected in artifact_provider. The transport is a scripted response queue with a request log (method/path/body compared byte for byte); credential values use the ApCredValue mirror pending the credential crate merge (G69 pattern); Connect.console_server is mirrored locally (metadata server or default, retired console.opencode.ai host maps onto the default) pending the connect crate; slug storage is an ApStorage KV table. The oracle compiles the real artifact_provider.ml with stub Credential/Connect/Provider_bedrock modules carrying only the used surface verbatim (value types, console_server, sha256), since the real modules pull in the whole CLI chain.
- G167: Json.as_int has no JsonT-face equivalent in the json crate (only the JsonE face carries one). tool_media reproduces it locally as tm_as_int over generation's exact float_of_string_opt mirror (integer-valued and |f| < 2^53), differentially pinned including the f64-rounding edge (4503599627370496.5 reads as Some). Image.finished_output with no written files and no failure raises Failure "hd" in the original; the SLA port has no exception mirror for that arm and the differential excludes it (the host only calls it with at least one written file or a failure).
- G168: http_engine's process surface is an injected host model. HeHost carries the Sqrequest.resolve facts (OPENCODE_TRANSPORT value, discovery result; Sqrequest.find's filesystem search and Debug_log side effects are host facts), config/head fd numbers, the curl argv template ("{config}"/"{head}" tokens), the create_process failure message, and the pid. HeIo scripts the byte arrival (select ready/empty/EINTR, read data/EOF/EAGAIN/error in <=65536 slices with pending remainders), gettimeofday readings for deadline arithmetic, the waitpid status (OCaml abstract signal numbers, SIGKILL = -7), and stderr file content. The differential runs the oracle against real /bin/sh children; EINTR/EAGAIN/read-error steps are implemented in the model but not differentially pinned (not producible deterministically). read_chunk with a negative max raises Invalid_argument in the original (Bytes.create); the port clamps to 0 and the differential excludes it.
- G169: Http_engine.split_head has a closure bug, replicated exactly: find_header_end scans the ORIGINAL raw on every go() round, so after a 1xx / proxy-CONNECT skip the head/body substrings are taken at the original offsets from the shortened body. Short bodies raise Invalid_argument ("String.sub / Bytes.sub"); long bodies return a mis-sliced head/body. he_split_head mirrors this with a raised outcome kind; parse_head (single pass) does not have the bug. Callers in cli.ml match on the result without catching, so the raise is live behavior in the original.
- G170: ai_executor mirrors the Provider_error/Provider_transport/Tui_util surfaces locally pending those crates' merge: the reason record (18 fields), is_retryable, classify_provider_failure with the full media/payload/overflow/thinking/content/quota/auth/rate/server/invalid branch order and pattern tables, provider_error_message, problem_of_reason, provider_codes JSON extraction, aws_error_type, reported_code; header_value, retry_after_ms, parse_http_date, provider_message, request_target, utf16_length/slice; utf8_prefix + UTF-8 decode. The embedded provider_error regex engine is reproduced as a node-arena backtracking matcher (case-insensitive byte classes, captures, lookahead/lookbehind, \b, {n,m}, lazy markers ignored as in the original's greedy-only semantics pinned by the differential).
- G171: ai_executor's handler/middleware/driver/connect surfaces are scripted descriptors, not closures. Handler kinds (respond/error/raise/echo-tls/echo-url), middleware kinds (pass/short-ok/short-err/mutate-url/raise/nested-execute/call-twice), driver create/observe rule tables (match key and observation frame text stored separately), and connect outcome sequences (last outcome repeats) are injected; raised exceptions carry the Printexc.to_string text. The wall clock behind retry_after_ms is injected (now_ms), and current_tls/in_scoped/pool/commit counters are explicit state threaded functionally, including the original's non-clearing of current_tls when a handler raises.
- G172: parse_http_date replaces OCaml's mktime local-time correction dance with exact days-from-civil arithmetic. Under a UTC host the results are identical (differentially pinned); in a non-UTC timezone the original's DST-edge behavior can differ by one hour, which the port does not reproduce.

## G80 本地镜像面：provider3_wire 依赖的 projection / effort 谓词未等本 crate 落地

`provider3_wire.sla` 移植时，`Tool_schema_projection.model_compatibility`
（object_root 强制、gemini 改写 + $ref 环切、moonshot 改写）与
`Effort_updates.supports`（claude 版本扫描、gpt 版本扫描、三路协议谓词）
所依赖的模块尚未作为独立 crate 落地（tool_schema_projection 与
effort_updates 在批次顺序中排在本模块之后/他批），故 provider3_wire 内
以本地镜像函数逐行复刻其逻辑，并本地镜像了 `int_of_string_opt`
（OCaml 整数解析：十进制溢出→None、0x/0o/0b 幅值回绕、下划线须前有
数字）与 float `%g`/float_of_string（复用 generation crate 的
gn_format_g/gn_float_bits_of_string，G40 同源）。tool_schema_projection /
effort_updates 落地后须把本 crate 的镜像面与原 crate 差分对齐并删除
重复实现。oracle 侧编译真实 tool_schema_projection.ml /
effort_updates.ml 差分覆盖镜像逻辑。TODO 引用：pw_*_mirror 段落注释。

## G81 failwith 异常面以 {ok,raised} 结果镜像

`provider3_wire.ml` 的三处 `failwith`（hosted_of_tools 的 native
payload 缺失/非对象、validate_hosted 各协议类型校验、
project_namespace 的 namespace 校验）原版以 Failure 异常上抛，宿主
捕获点在调用方。SLA 子集无异常控制流，故本 crate 以
PwToolsOut/PwJsonOut{ok,raised} 结果类型镜像：ok=false 时 raised 为
Failure 消息逐字。语义差异：原版 failwith 中途丢弃已产出部分结果且
堆栈展开顺序由宿主决定；SLA 侧在同一检查点返回，差分口径只覆盖
消息文本与成功/失败判定。宿主异常面统一后（同 G169 形态）复核。
TODO 引用：PwToolsOut/PwJsonOut 注释。
## G173 - Codemode surface mirrored locally in codemode_schema (batch W)

lib/codemode_schema.ml uses Codemode.json_compact,
Codemode.trim and Codemode.tool_expression from
lib/codemode.ml, which is not ported yet (its dependency
cone includes Bun/Instructions/Tui_util). The three
functions are mirrored exactly in the codemode_schema
crate (cs_json_compact / cs_trim / cs_tool_expression,
including String.escaped and Printf "%g" via exact
bignum rounding). When codemode is ported, replace the
mirrors with the real surface. The oracle likewise
compiles a verbatim extract of the three functions.

## G174 - tool_grep host faces injected (batch W)

lib/tool_grep.ml delegates ripgrep discovery and execution
to Tool_glob.find_rg / Tool_glob.run_rg (fork/pipe/select,
30 s deadline, item cap), filesystem kind checks to
Tool_glob.path_type, home resolution to Global_paths, and
permission authorization to the caller's authorize callback.
Following tool_glob's TgHost model (G79), the port injects
these as TgrHost facts: rg presence, the run outcome
(exit code, capped stderr, raw stdout lines, timed_out),
the stat kind of the resolved search root, the external
directory resolution, and a deny-index authorize script.
The differential oracle runs the real run_rg against a
fake rg script and real fixture stats, so the injected
facts are the observed ones. When the host layer is
ported, wire TgrHost to it. The local JSON reader mirrors
tool_grep's own parse_json (including its surrogate-pair
trailing-hex-digit quirk and int_of_string hex rules), and
Number-to-int conversion mirrors float_of_string +
int_of_float exactly (bignum rounding, 63-bit wraparound).

## G175 - image_resize ffmpeg engine injected (batch W)

lib/image_resize.ml runs ffmpeg as a subprocess
(run_ffmpeg pipe/select pump, 120 s kill) for decodability
probes, RGBA decode, and PNG/JPEG encodes, and resolves
the binary via OPENCODE_FFMPEG_PATH / Which_util.which.
The port models the engine as IrHost facts: binary
presence, probe outcome, decode output pixels, and
per-encode candidate outcomes keyed by (mime, quality,
target dims) with a default length. The port still builds
the exact ffmpeg argv for every call (Lanczos scale
filter, Photon quality -> mjpeg qscale mapping, the
scale-omission rule when target equals source dims) and
records it in the result trace; the differential oracle
runs the real run_ffmpeg against a fake ffmpeg script
implementing the same candidate rules, so argv, exit-code
handling, and decision logic are all differentially
checked. Wire IrHost to a real subprocess face when the
host layer is ported.

## G176 - tui_theme oklch transcendentals via series (batch W)

lib/tui_theme.ml computes oklch hue/chroma with libm
pow/sqrt/atan2/cbrt (via ** and Float functions). The SLA
subset has f64 arithmetic but no transcendentals, so the
port implements them with f64-only methods: ln via
atanh series after exponent reduction, exp via Taylor
after ln2 reduction, x^2.4 as exp(2.4 ln x), sqrt/cbrt
via bit-seeded Newton iteration, atan via double
half-angle reduction plus Taylor, atan2 by quadrant.
Accuracy is a few ulp; the differential checks hue/chroma
at %.6f (exact bignum decimal rounding) across primaries,
theme colors, grays (chroma-only where hue is unstable),
and out-of-range channels, plus the discrete
terminal_hue/palette/OSC outcomes that consume them.
invalid_arg (of_hex) and Not_found (hue_get) are modelled
as result structs carrying the exact messages.

## G177 - stream terminal predicate as kind enum (batch W)

lib/stream.ml takes the terminal stop predicate as an
optional (string -> bool) closure. SLA has no first-class
closures in the ported subset, so the port models the
option as a kind enum naming the predicates the original
file itself defines: default (None: done + responses +
cohere + google sniffing), never, done, responses,
cohere, google_interactions. Protocol modules that pass
one of these named predicates map 1:1; a genuinely custom
closure would need a new kind. Framing_error is modelled
as a result field carrying the exact message, and the
parser buffer is a packed Str (the native Vec<u8> slot
size makes a 64MiB Vec buffer exhaust the arena; Str
storage keeps the 64MiB line/event caps reachable).
## G178. Formatter enabled closures as probe enum (batch Z, formatter)

info.enabled (unit -> string list option) has no
first-class closure form (G22/G30); formatter.sla models
each built-in probe as an FmProbe enum value evaluated by
fm_eval_probe against FmWorld facts. The guarded probes'
exception semantics (read_json raising Not_found on a
missing or unparseable file, caught by guarded) are
modeled as an immediate probe-None abort, including the
List.find_map fall-through when a dependency is present
but npm_which misses. Transform callbacks (editor -> unit)
are FmTransform op lists; editor.set inside a transform
allocates a fresh id at apply time, as make_info does.

## G179. Formatter subprocess spawn-failure arm unreached (batch Z)

run_in/run_capture return None only when openfile/fork
raises; on POSIX the oracle cannot reach that arm
(exec failure and chdir failure both surface as
WEXITED 127 from the child). The SLA run table models
kind=0 (spawn failure -> "failed to format file" log)
but no differential line exercises it; the ported branch
is verbatim. environment_array's filter_map drop of
environment entries without '=' is likewise untestable
through a real envp and is ported verbatim.

## G180. npm_pick readdir head order injected (batch Z, formatter)

npm_pick's fallback returns List.hd of Sys.readdir,
whose order is filesystem-defined. The SLA side takes
readdir entries in injected order; the runner
pre-creates the two head-fallback .bin directories,
probes their order, and regenerates tests/hd_order.sla
in its work copy. The committed hd_order.sla default
matches the probe on the authoring filesystem.

## G181. Global_paths passwd home fallback not modeled (batch Z)

fm_default_cache mirrors of_env's cache/bin derivation
over the process-environment facts, but os_home's
passwd fallback (HOME unset or empty) yields "" in the
SLA mirror instead of the passwd entry. The differential
always sets HOME. create's worktree default (the
directory itself) is an explicit harness argument on
both sides.

## G182. formatter.ml _is_executable is dead code (batch Z)

lib/formatter.ml defines _is_executable (stat kind <>
S_DIR plus access X_OK) but never calls it; the SLA port
omits it. Which_util's is_executable (S_REG plus X_OK)
is the live predicate and is modeled by per-candidate
executable facts in FmWorld (access(2) uid/gid
semantics are not modeled; the oracle runs the real
access). Filename.concat is mirrored for the slash-free
command shapes Which_util produces.

## G183. estimate_bytes mirrors reachable_words for the stub Message shape (batch Z, session_store)

The original estimate_bytes is Obj.reachable_words over
messages_rev times the word size. The SLA port computes
the same quantity for the mirrored Message shape
({id, typ, body} record): per message 3 cons words + 4
record words + per-string (1 + ceil((len+1)/8)) words,
times 8. The real Message.t graph (variants, parts,
metadata) has a different word count, and
reachable_words counts a shared string/message object
once where the SLA sum counts per occurrence; the
differential's stub Message.make copies strings so no
sharing occurs inside a history. Byte-cap eviction
decisions are differentially covered at this metering.

## G184. history_cache not modeled; messages stored chronologically (batch Z, session_store)

Session.messages_rev (newest first) is stored as the
chronological history; history_cache is unobservable
past history equality (its only effect is memoizing
List.rev, keyed by physical identity of messages_rev)
and is not modeled.

## G185. Backend, hooks, mutex and clock scripted (batch Z, session_store)

The backend record is a scripted in-memory database
over session rows (load/load_metadata/list/save/remove/
message_owner implementing the documented contract,
including a rogue-row mode proving list re-filters
backend rows). Remove hooks (Session_execution
interrupt/settle_asks/await_idle/notify_deleted,
Permission.reject_session, Background_jobs
cancel_session, Session_environment.clear) append to
the world log in call order; is_active/is_owner are
scripted sets. with_lock is the identity (single-
threaded differential). Message.now_ms,
create_session_id and cwd are scripted. Session fields
Session_store never reaches (fork, tokens, outcome,
revert, time_busy/idle/viewed) are not mirrored.

## G186. NaN cost sign through bits (batch Z, session_store)

The fingerprint %g reads the stored cost_bits directly
(ss_g6_bits), so a negative-NaN cost prints "-nan" and
a positive NaN "nan", matching OCaml Printf %g on the
same bits. A NaN cost set from an f64 value passes
through f64_to_bits, which canonicalizes NaN payloads
to the positive canonical NaN (float_bits_util), so
the sign of a value-set NaN is lost; the differential
sets NaN costs via bits.

## G187. find_message_owner cache scan order (batch Z, session_store)

The original folds the cache Hashtbl, whose iteration
order is unspecified; the SLA port scans entries in
insertion order. Results agree whenever a message id
lives in at most one cached session (the differential
keeps ids unique across cached sessions); the
cache-before-backend precedence is preserved.

## G188. Json mirror representation (batch Z, session_store)

SsJson is a tagged struct, not an enum (recursive-enum
copies exceeded the fn-size guard at push sites), and
Session.permissions is stored as its rendered JSON
text plus a has flag (the value passes through
Session_store uninspected). Rendering is the compact
form with only quote/backslash/control escapes;
Session_store itself never renders Json, so this is
observable only through the harness summaries.

## G189. Push_sender seal nonce pinned in differential (batch Z, push_sender)

Push_crypto.seal draws 12 random bytes per seal
(Machine_link.random_bytes); no differential can reproduce a
CSPRNG draw. The SLA port seals through pc_seal with an
injected nonce (PsWorld.nonce, 12 zero bytes in the harness)
and the oracle pins Machine_link.random_bytes to the same
zero bytes, so sealed boxes compare byte for byte and
open_sealed round-trips are covered. The random-nonce face
itself remains the push_crypto G40 gap; production wiring
must supply a real nonce source where ps_deliver is driven.

## G190. Tui_util.codepoints mirrored locally (batch Z, push_sender)

push_sender reaches only Tui_util.codepoints (strict UTF-8
decode with U+FFFD replacement). The full tui_util module is
not an importable crate face for this slice, so the port
carries a local mirror (ps_decode / ps_codepoint_strings)
transcribed from lib/tui_util.ml; the oracle compiles the
verbatim codepoint face (tui_util_stub.ml). Differentially
covered including invalid/overlong/surrogate/truncated
inputs.

## G191. Watcher hook scripted, not a plugin callback (batch Z, push_sender)

The watcher's push/send plugin hook is an injected callback
in the original. The port models it as scripted PsWorld
fields (hook_mode Ok-Some/Ok-None/Error, title/body/
attention/data edits, hook_clear triggering clear_ids
mid-hook); all three outcomes and the clear-during-hook
suppression are differentially covered. A real plugin
runtime face is out of scope for this slice.

## G192. int overflow width not mirrored (batch Z, push_sender)

OCaml int is 63-bit; SLA i64 arithmetic wraps at 64 bits.
viewed_after arithmetic (created - idle) and message time
printing agree across the harness range (including
9999999999 and -5); values within 2^62 of the OCaml wrap
point are not mirrored.

## G193. Plugin SDK stdin/stdout modeled as injected lines (batch Z, plugin_sdk)

- Construct: serve_server / serve_tui read NDJSON frames
  from stdin and emit frames on stdout (lib/plugin_sdk.ml).
- Repro (2026-12-20): SLA has no stdin line reader surface
  for the port; emit flushes stdout per frame.
- Expected: a stdin/stdout line surface, or the host wiring
  ported over the same injected-line face.
- Workaround: PdkServer/PdkTui take an inbound Vec<Str> and
  collect outbound frame texts (Json.to_string per emit);
  EOF, bad-frame termination (server) vs skip (tui), and
  call_host await/stash behavior are replayed exactly over
  the injected lines. The oracle feeds the same lines via a
  dup2'd temp file on real stdin.

## G194. Plugin callbacks as descriptor enums (batch Z, plugin_sdk)

- Construct: hook/tool/command/artifact/callback run
  closures, on_load/on_rpc/on_event/on_dispose closures and
  the transforms thunk (lib/plugin_sdk.ml server_plugin).
- Repro (2026-12-20): no first-class closures (G16/G53).
- Expected: first-class functions, or plugin authors ported
  behind the descriptor interface.
- Workaround: registries carry kind enums (set/drop/append/
  count/echo-field hooks, merge/field tools, cost-checked
  callbacks, typed rpc failures, snapshot/const transforms,
  ...); callback counters and last event/invocation live on
  PdkServer. The oracle's real closures mirror each kind
  and increment the same counters, so dispatch order,
  provider matching, abort deadlines and state reads match.

## G195. Callback exceptions as Printexc text arms (batch Z, plugin_sdk)

- Construct: serve_server recovers handle exceptions as
  reply_error (Printexc.to_string exn); rpc dispatch
  recovers on_rpc exceptions as rpc.internal; serve_tui
  lets dispatch/cleanup exceptions kill the process.
- Repro (2026-12-20): SLA has no exception surface.
- Expected: an exception mechanism with Printexc spelling.
- Workaround: scripted raises carry a PdkExn (Failure /
  Not_found / Invalid_argument) rendered with String.escaped
  decimal rules; the server loop and rpc dispatch recover at
  the same points as the original, and serve_tui halts
  (stdout compared; the oracle catches at its top level to
  print the END line). Exn kinds beyond the three scripted
  ones are not modeled.

## G196. call_host module-global stash per server (batch Z, plugin_sdk)

- Construct: stashed queue and next_reverse_id are
  module-global refs shared by every serve_server call in a
  process (lib/plugin_sdk.ml).
- Repro (2026-12-20): SLA port state is per-server value
  state; no module globals.
- Expected: module-level mutable state.
- Workaround: PdkServer owns stash/next_reverse_id
  initialized empty/1 per serve; the differential runs one
  oracle scenario per process, so global-vs-instance is
  unobservable. A host running two servers in one process
  would need the globals restored.

## G197. Codemode_agents_wire dependency mirrors are scripted (batch Z, codemode_agents_wire)

The port mirrors the dependency surfaces it touches instead of
linking the real modules: Codemode_exec (call_error, output
schemas, check_output with validate + String-value JSON reparse,
compile_output root keyword lifting, parse_prompt/parse_options/
agent_input_of_args, agents_handler_of_ops run gating, notice/
notice_id), Session_store/Session, Tool_task.Subagent
(depth_reached/model_ref_of_agent/inherited_model), the Agent
registry and Models_catalog find surfaces. The Codemode host,
journal and execute surfaces are not modeled; the differential
oracle runs the real lib/codemode_agents_wire.ml against stub
mirrors of the same surfaces, with Message/Json/Model_ref/
Tui_util real.

## G198. stopping Mutex omitted (batch Z, codemode_agents_wire)

The module-global stopping table is a plain count list on the
env; the OCaml Mutex guarding it has no single-threaded
counterpart and is not mirrored. stop_marked/is_stopping counts
and ordering are otherwise identical.

## G199. float_of_string Failure surface not mirrored (batch Z, codemode_agents_wire)

message_of_json on a raw number string that float_of_string
rejects (e.g. "12 " with a trailing space) raises
Failure("float_of_string") in OCaml; the SLA mirror parses via
generation's gn_float_of_string and does not reproduce the
exception. Such raws cannot arise from Json.parse output or %g
rendering, so the surface is unreachable from the ported call
paths.

## G200. deterministic session/message ids and clock (batch Z, codemode_agents_wire)

Session ids are deterministic ses_N (counter consumed per create
attempt, including failed parent lookups) and user message ids
msg_uN; now_ms is fixed. OCaml uses random/time-based ids.
The differential renders user messages without ids and never
observes wall-clock values, so this is unobservable in the
verdict; startedAt renders from scripted job start times.

## G201. Session/Session_store subset (batch Z, codemode_agents_wire)

Only the fields and operations the wire touches are modeled:
create (deterministic id, parent metadata/permissions
inheritance, Not_found parent error), get, children sorted by
numeric id suffix, idempotent add_message and chronological
history. Location/project/fork/revert, eviction and backend
persistence are not mirrored.

## G202. env callbacks are scripted sequences (batch Z, codemode_agents_wire)

authorize, run_turn, generate, persist, stop, resume and
Session_deep.repl_forget are scripted queues plus call logs on
the env. An exhausted generate script returns the error
"generate script exhausted" (the OCaml generate never exhausts);
the harness never drives it past the scripted sequences.

## G203. closures modeled as state structs (batch Z, codemode_agents_wire)

worker_ops, the agents handler and the durable agent closures
are explicit state structs (CaWorker closed/first flags,
CaHandler has_stopped/stopped/workers, durable start/wait/cancel
functions over the env) rather than first-class closures. Call
order, gating and observable state transitions match the OCaml
closures differentially.

## G204. running_jobs from a scripted job table (batch Z, codemode_agents_wire)

running_jobs reads a scripted job table on the env and sorts by
float started_at compare; the real job registry, notice
delivery into a live runner and resume side effects beyond the
resume判定 log are not modeled.

## G205. Plugin transport injected as scripted facts (batch Z, plugin_js)

fork/pipe/fd/select/clock and the child process are modeled
as injected PjStep facts: each step scripts one select
outcome (stderr/stdout readiness, stdout chunk, EOF,
select/read Unix_error text, deadline expiry), spawn facts
carry pid/program/args and the child exit behavior (exits
on stdin EOF / already exited / ignores EOF and is killed),
and writes are recorded in the outbound log. The oracle
runs the real fork/pipe transport against scripted fake
plugins and the differential covers frame splitting, id
allocation, stash order, reverse dispatch, stderr tail
truncation, the 16 MiB frame cap and the error texts
(including select EBADF and read EISDIR via manual hosts).
The fork-failure branch of spawn_program is implemented
(fork_error fact) but the oracle cannot force a fork
failure, so that branch is not differentially covered.
Frame-buffer scan resume state (scan_chunk/scan_off) and
pairwise piece joining are representation-only: the
observable buffer bytes and line splits are identical.

## G206. Writer-thread race modeled as not-yet-run (batch Z, plugin_js)

request spawns a writer thread per frame and checks
write_error immediately; with no blocking point between
Thread.create and the check, the observed value is None,
so the port proceeds to the await unconditionally and
write failures surface as EOF there. Cross-request frame
order in the original is writer-thread scheduling order;
the oracle settles 50 ms after stash/buffered/instant-
timeout returns so the observed order is request order,
which is what the port's synchronous writes produce.

## G207. Plugin / Ai_freeform closures mirrored locally (batch Z, plugin_js)

Plugin.entrypoint_not_found, Plugin.invalid_definition,
Plugin.is_hook_point (the 23 hook_points) and
Ai_freeform.format_of_json are mirrored verbatim in the
crate; the oracle runs the real plugin_js.ml against stub
modules carrying the same closures extracted from
lib/plugin.ml and lib/ai_freeform.ml.

## G208. Sys.file_exists injected in load (batch Z, plugin_js)

load takes a path_exists fact instead of stat-ing the
path; the oracle creates a real file (plug1) and a real
## G209 tui_plugin_js 的 Plugin_ocaml 本地镜像与 fs 事实注入

`tui_plugin_js.ml` 依赖 `Plugin_ocaml`（classify/resolve_tui_entry 与
错误文案）与真实文件系统（Sys.file_exists/is_directory、Unix.stat
exec 位、open_in 读 package.json）。plugin_ocaml crate 尚未落地，
故本 crate 内以 tpj_classify/tpj_resolve_tui_entry 等本地镜像逐行
复刻其逻辑（扩展名分类、exports "./tui" 字符串/条件对象解析、
main、index 回退），oracle 侧编译真实 plugin_ocaml.ml 差分覆盖。
文件系统以 TpjFs 事实表注入（kind 0=dir 1=reg 2=other
3=dangling、exec 位、内容）；符号链接跟随在事实表层预解，EACCES
等权限臂未建模（见 G212）。plugin_ocaml 落地后须对齐删除镜像。
TODO 引用：文件头与 Plugin_ocaml mirror 段落注释。

## G210 tui_plugin_js 的进程/管道/select/时钟脚本化

原版以 Unix.create_process_env 拉起 node/bun/ocaml 插件进程，
经管道做阻塞/非阻塞读（Unix.select + 截止时间）、写与
waitpid 回收。本 crate 以 TpjHost 脚本事件注入：chunk/EOF/
timeout/read-error 事件序列、pending 行队列、写失败点
（write_fails_at）与 Broken pipe 文案；host_read_line 的
remaining<=0 不读、pending 先行、EOF 语义与 host_poll_dialog
的单次 select+read、inbuf 不预查均逐控制流镜像。oracle 侧以
bash 假插件（tests/fake_plugin.sh）走真实管道并钉
Sys.sigpipe=Signal_ignore（默认 SIGPIPE 杀进程 rc141，模块内
Sys_error 捕获面要求忽略后写失败为 "Broken pipe"）。未建模：
stderr 排空与 waitpid 的时序观测、load 的 TOCTOU 复查臂
（resolve 后 file_exists 再查在事实表下恒真）、真实时钟的
截止时间算术（脚本以 timeout_positive 布尔注入）。进程面
统一后复核。TODO 引用：文件头注释。

## G211 tui_plugin_js 的 dialog 闭包描述符化

原版 dialog_request 携带 search_fn/action_fn 闭包，宿主在
handler 内调用并经 dialog_search/dialog_action 往返。SLA 子集
无一等闭包，故 TpjDialogRequest 以 has_search/has_action 布尔
描述，宿主侧以 TpjHandler 脚本步骤词汇注入（kind 0=poll
1=search 2=action、query/index/selected），handler 日志行由
crate 内 tpj_dump_* 格式化与 oracle 同文。嵌套 dialog 的递归
handler 调用与 dialog_result 应答顺序逐行镜像。闭包面统一后
复核。TODO 引用：文件头注释。

## G212 Sys.is_directory 仅建模 ENOENT 臂

OCaml Sys.is_directory 对不存在路径抛
Sys_error("<path>: No such file or directory")（resolve_entry
缺失路径抛错而非返回 None，差分已钉）。本 crate 的
tpj_fs_is_dir 以 TpjFs 事实表镜像：缺失条目返回 raised 与
逐字文案；EACCES/ENOTDIR 等其他 errno 臂在 root 差分环境下
不可观测，未建模。TODO 引用：文件头注释。

## G213 tool_task 的 Agent/Permission/Session 镜像与回调脚本化

lib/tool_task.ml 依赖 Agent（registry/get/list）、Permission
（from_rules/evaluate 的 wildcard 机器）、Session/Session_store
与 Message（id/clock）。agent 与 session_store crate 在其他批次
在飞，故本 crate 本地镜像同面：Permission 逐字复刻
code_units/fold_unit/match_tokens、" *" 后缀可选组、
artifact_publish explicit 怪癖与 ignores_case 的
windows/machine/workspace 判定（platform_ignores_case 在
Linux 差分宿主恒假、macOS /System 探针未建模）；Session 以
确定性计数器建模（ses_stub_N/msg_N/now_ms 自 1001），与
oracle 桩同口径。execute 的 authorize/resolve_model/
is_running/admit/switch/create_child 与 question 的 ask 以
脚本描述符注入（TtExecScript/TtQFormState），可观测调用以
log 行记录与 oracle 同文。真 crate 落地后复核替换。TODO
引用：文件头注释与各镜像段头。

## G214 Question.Cancelled 异常以结果 kind 镜像

原版 Question.execute 在 Cancelled None 时抛 Cancelled 异常
（无消息的驳回是 defect、非模型面输出）。SLA 子集无异常，
故 TtQResult 以 kind 2 表示 raised，harness 打印
"raised cancelled" 与 oracle 的 try/with 同文。异常面统一后
复核。TODO 引用：文件头注释与 TtQFormState 注释。

- G179 (codemode_ocaml): expr/value arenas with index handles and
  env snapshots (Vec<CoBinding>, newest last) model the OCaml
  recursive AST/value/closure types; closure capture copies the env
  vector (behavior-equal since bindings are immutable).
- G180 (codemode_ocaml): host surface (call_tool/search/log/host_call)
  is a scripted CoHost with the same rule table as the oracle driver
  (tool read/grep/echo/fail, fetch h1 handles, agent/worker/bun
  rules); re-verify when the real host layer unifies. Thread-based
  `all` is sequentialized (G181).
- G181 (codemode_ocaml): `all` runs thunks sequentially in index
  order instead of Thread.create per thunk; observable results and
  first-failure (lowest index) match, but hostlog interleaving under
  real concurrency is not modeled.
- G182 (codemode_ocaml): lexer crash arms modeled as parse errors:
  integer literal overflow (OCaml int_of_string Failure) yields
  error "int_of_string", and a trailing backslash in a string
  literal (OCaml out-of-bounds) yields "unterminated string"; the
  differential avoids both arms. JSON parse errors use a local
  mirror of lib/json.ml (jsonm has no error detail); float NaN
  results canonicalized to the x86 indefinite QNaN sign OCaml
  prints (-nan).

- G183 (variant): protocol/spell closures modeled as protocol and
  spell ids dispatched by va_protocol_run / va_spell_into /
  va_budget_spell_into (overlay written field-wise into &VaOverlay
  to stay under the fn-size limit). parse_digits overflow (OCaml
  int_of_string Failure on absurd digit runs in model ids) is
  modeled as no match; the differential avoids such ids.

- G184: server_seed mirrors the Config / Config_load /
  Instructions (frontmatter YAML incl. flow parsing, anchors,
  merge keys, block scalars) / Mcp / Mcp_wiring / Plugin
  (builtin gating + info JSON) / Permission
  (policy_blocked_message) / Auth_login / Server_gap surfaces
  locally (SsConfig/SsCfgEntry/SsYaml arena/SsPrompt/
  ss_plugin_builtin_enabled/SsFormField/SsState); the oracle
  compiles the real server_seed against stub surfaces extracted
  verbatim from the lib modules. Re-verify against the real
  modules once they land as crates. Config.info_to_json covers
  only the modeled Config fields (enterprise/automations/
  policies/watcher/lsp/media/tool_output/mcp/compaction/
  commands/references/websearch/plugins/worktree/warming/
  experimental, in real order); the remaining Config fields
  (shell/model/agents/...) are not modeled in SsConfig.
- G185: server_seed host surfaces are injected models:
  scan_markdown_commands runs over SsFs facts (readdir order =
  fact order; stat/read failures modeled as not-a-directory /
  skipped file), git_worktrees parses injected porcelain lines
  (the git subprocess, Filename.quote and Unix_error arms are
  not modeled), evaluate_template's run_shell is the scripted
  SsShell rule table, and resolve_flags takes the
  OPENCODE_FLAGS value directly instead of Sys.getenv_opt.
- G186: server_seed YAML double-quoted scalars mirror
  Scanf.unescaped (decimal/hex/octal escapes); on an invalid
  escape the original falls back to the raw inner text, which
  the port reproduces. YAML numbers mirror the original float
  accumulation (base/sexagesimal paths compute in f64, final
  path uses exact decimal parsing); %.15g / string_of_float
  use exact bignum rounding (ss_format_g_prec).
- G187: server_seed form-field/method/integration shapes are
  local mirrors (SsFormField with core/limits split and a
  form-field arena referenced by index from SsMethod, because
  by-value aggregate moves of the full record exceed the
  fn-size limit); connections reuse the auth_models crate
  types. Seed input is passed as split core/lists parts for
  the same fn-size reason.
- G188: provider_cohere dependency surfaces are local mirrors:
  Provider_openai (error type, JSON helpers, contains_ci,
  classify, framing_error), Provider_error (classify_failure
  and its regex pattern tables), Turn (finish_reason/usage/
  event types, with_raw), Stream (Json decoder, terminal
  predicates, SSE parser) and Ai_core (media source/asset
  types, base64_encode, Content_part). The oracle compiles
  the real provider_cohere against stub surfaces extracted
  verbatim from the lib modules. Re-verify against the real
  modules once they land as crates.
- G189: Provider_openai.request/body is reduced to a body
  carrier ({ body_json }) in the oracle stub, so
  compatibility_body's field filtering (max_completion_tokens
  rename, store/parallel_tool_calls/prompt_cache_key removal)
  is pinned exactly, but the real request-body construction
  inside Provider_openai is not modeled by this crate.
- G190: provider_cohere mirrors Provider_error's regex
  engine (parse_re quirks, greedy Rep with empty-iteration
  guard, capture completion order, lookahead/lookbehind via
  continuation frames); an unsupported group construct that
  the original rejects with failwith is modeled as Empty
  (the pattern tables never use it). int_of_float conversion
  clamps to the OCaml int range (out-of-range inputs are
  avoided by the differential). The SSE 64MiB line/event
  limits are modeled with the original framing messages but
  are not exercised by the differential.
- G191: Stream.Json numbers mirror int_of_string_opt
  (63-bit range, underscores after the first digit) with a
  float_of_string fallback via exact decimal parsing
  (gn_float_bits_of_string); hex-float and inf/nan word
  forms cannot occur inside the Stream number token charset.
  Provider_cohere's request record is passed as split
  core/tools/opts parts because by-value aggregate moves of
  the full record exceed the fn-size limit.
- G215 (codemode_ocaml): expr/value arenas with index handles and
  env snapshots (Vec<CoBinding>, newest last) model the OCaml
  recursive AST/value/closure types; closure capture copies the env
  vector (behavior-equal since bindings are immutable).
- G216 (codemode_ocaml): host surface (call_tool/search/log/host_call)
  is a scripted CoHost with the same rule table as the oracle driver
  (tool read/grep/echo/fail, fetch h1 handles, agent/worker/bun
  rules); re-verify when the real host layer unifies. Thread-based
  `all` is sequentialized (G217).
- G217 (codemode_ocaml): `all` runs thunks sequentially in index
  order instead of Thread.create per thunk; observable results and
  first-failure (lowest index) match, but hostlog interleaving under
  real concurrency is not modeled.
- G218 (codemode_ocaml): lexer crash arms modeled as parse errors:
  integer literal overflow (OCaml int_of_string Failure) yields
  error "int_of_string", and a trailing backslash in a string
  literal (OCaml out-of-bounds) yields "unterminated string"; the
  differential avoids both arms. JSON parse errors use a local
  mirror of lib/json.ml (jsonm has no error detail); float NaN
  results canonicalized to the x86 indefinite QNaN sign OCaml
  prints (-nan).

- G219 (variant): protocol/spell closures modeled as protocol and
  spell ids dispatched by va_protocol_run / va_spell_into /
  va_budget_spell_into (overlay written field-wise into &VaOverlay
  to stay under the fn-size limit). parse_digits overflow (OCaml
  int_of_string Failure on absurd digit runs in model ids) is
  modeled as no match; the differential avoids such ids.

- G220: server_seed mirrors the Config / Config_load /
  Instructions (frontmatter YAML incl. flow parsing, anchors,
  merge keys, block scalars) / Mcp / Mcp_wiring / Plugin
  (builtin gating + info JSON) / Permission
  (policy_blocked_message) / Auth_login / Server_gap surfaces
  locally (SsConfig/SsCfgEntry/SsYaml arena/SsPrompt/
  ss_plugin_builtin_enabled/SsFormField/SsState); the oracle
  compiles the real server_seed against stub surfaces extracted
  verbatim from the lib modules. Re-verify against the real
  modules once they land as crates. Config.info_to_json covers
  only the modeled Config fields (enterprise/automations/
  policies/watcher/lsp/media/tool_output/mcp/compaction/
  commands/references/websearch/plugins/worktree/warming/
  experimental, in real order); the remaining Config fields
  (shell/model/agents/...) are not modeled in SsConfig.
- G221: server_seed host surfaces are injected models:
  scan_markdown_commands runs over SsFs facts (readdir order =
  fact order; stat/read failures modeled as not-a-directory /
  skipped file), git_worktrees parses injected porcelain lines
  (the git subprocess, Filename.quote and Unix_error arms are
  not modeled), evaluate_template's run_shell is the scripted
  SsShell rule table, and resolve_flags takes the
  OPENCODE_FLAGS value directly instead of Sys.getenv_opt.
- G222: server_seed YAML double-quoted scalars mirror
  Scanf.unescaped (decimal/hex/octal escapes); on an invalid
  escape the original falls back to the raw inner text, which
  the port reproduces. YAML numbers mirror the original float
  accumulation (base/sexagesimal paths compute in f64, final
  path uses exact decimal parsing); %.15g / string_of_float
  use exact bignum rounding (ss_format_g_prec).
- G223: server_seed form-field/method/integration shapes are
  local mirrors (SsFormField with core/limits split and a
  form-field arena referenced by index from SsMethod, because
  by-value aggregate moves of the full record exceed the
  fn-size limit); connections reuse the auth_models crate
  types. Seed input is passed as split core/lists parts for
  the same fn-size reason.
- G224: provider_cohere dependency surfaces are local mirrors:
  Provider_openai (error type, JSON helpers, contains_ci,
  classify, framing_error), Provider_error (classify_failure
  and its regex pattern tables), Turn (finish_reason/usage/
  event types, with_raw), Stream (Json decoder, terminal
  predicates, SSE parser) and Ai_core (media source/asset
  types, base64_encode, Content_part). The oracle compiles
  the real provider_cohere against stub surfaces extracted
  verbatim from the lib modules. Re-verify against the real
  modules once they land as crates.
- G225: Provider_openai.request/body is reduced to a body
  carrier ({ body_json }) in the oracle stub, so
  compatibility_body's field filtering (max_completion_tokens
  rename, store/parallel_tool_calls/prompt_cache_key removal)
  is pinned exactly, but the real request-body construction
  inside Provider_openai is not modeled by this crate.
- G226: provider_cohere mirrors Provider_error's regex
  engine (parse_re quirks, greedy Rep with empty-iteration
  guard, capture completion order, lookahead/lookbehind via
  continuation frames); an unsupported group construct that
  the original rejects with failwith is modeled as Empty
  (the pattern tables never use it). int_of_float conversion
  clamps to the OCaml int range (out-of-range inputs are
  avoided by the differential). The SSE 64MiB line/event
  limits are modeled with the original framing messages but
  are not exercised by the differential.
- G227: Stream.Json numbers mirror int_of_string_opt
  (63-bit range, underscores after the first digit) with a
  float_of_string fallback via exact decimal parsing
  (gn_float_bits_of_string); hex-float and inf/nan word
  forms cannot occur inside the Stream number token charset.
  Provider_cohere's request record is passed as split
  core/tools/opts parts because by-value aggregate moves of
  the full record exceed the fn-size limit.
## G251 - tool_patch trim_diff crash arm as raised result (batch AB2)

trim_diff strips the shared indent from every content line of
a diff; a blank-trim content line shorter than the indent
(e.g. an added " " line next to an added "  x" line) makes
the original's String.sub raise Invalid_argument, which
propagates out of execute_locked during patch_file. The port
mirrors the arm as a raised result kind
(Invalid_argument "String.sub / Bytes.sub") rather than
clamping, bug-for-bug; the differential compares the raised
kind and message.
## G242 - permission policy algebra as arena indices (batch AB2)

lib/permission.ml's policy is a recursive variant
(Rules | Override of policy * rules | Fallback of
policy * policy). The SLA port stores policies in a
Vec<PermPolicyNode> arena addressed by index, with
constructors perm_policy_empty / perm_from_rules /
perm_policy_rules / perm_override / perm_fallback
reproducing the original's short-circuit shapes
(override merges into a Rules node and returns the base
for empty next rules; fallback short-circuits on
is_empty, which holds only for Rules []). PermRequest's
JSON payloads (metadata_json fields, tool_input, files)
are flattened into a per-request node arena for the
same reason: the native deep-copy glue for the nested
Json values exceeds the per-function instruction limit
when requests move by value, so the port keeps the
observable Json values reconstructible on demand.

## G243 - permission machine_case_insensitive closure as table (batch AB2)

evaluate_options carries a machine_case_insensitive
closure (machine prefix -> bool option). As in
managed_policy (G52 family), the port models it with
the MpOptions machine_rules table: the first matching
prefix decides, no match yields None. The differential
drives buildbox/quietbox/nullbox table entries against
the oracle's assoc-list closure.

## G244 - permission global refs as state structs (batch AB2)

The module globals (publish_authorizer, leaf_authorizer,
pending_tool_content, the waiter table and event hook)
are refs holding closures/options. The port gathers
them into PermGlobals and PermRegistry values passed
explicitly; authorizers become kind enums (none / always
ok / always err / exact-match table) and the event hook
a kind (no-op / recording / raising, with raises
swallowed exactly as the original's try-with does).

## G245 - permission blocking wait_reply modelled non-blockingly (batch AB2)

wait_reply registers the request and blocks on a
Condition until resolve_pending answers it. The port
models the two observable states: a fresh registration
returns answered=false (the point where the original
would block), and an already-answered waiter is removed
and returns its answer. The differential covers the
answered paths end-to-end and uses register_pending as
the observable equivalent of the blocking entry, so no
thread is spawned.

## G246 - permission identifier clock/random injected (batch AB2)

create_id reads the wall clock and a random suffix
(Message.Identifier.create). The port takes now_ms and
the 14-character random suffix as injected inputs to
perm_identifier_create / perm_create_id, reproducing
the timestamp/counter arithmetic exactly (counter reset
on timestamp change, pre-increment, descending = lognot
of the current value, 12 hex digits of the high 48
bits). The differential checks injected sequences
against an oracle replica and the real create_id only
by shape (per_ prefix, length 30, charset).

## G247 - permission platform_ignores_case fixed to Linux (batch AB2)

platform_ignores_case lazily probes Sys.os_type
(Win32/Cygwin). The port reuses managed_policy's
constant false for the Linux target; Windows resource
shapes are still detected syntactically (drive letters,
UNC, workspace/machine prefixes) exactly as the
original's path-shape heuristics do.

## G248 - permission waiter table iteration order (batch AB2)

The original keeps waiters in a Hashtbl, so
pending_requests and event emission iterate in hash
order. The port keeps waiters in a Vec with a monotone
sequence number and emits cascade replies in the
original's prepend-built order. The differential sorts
drained event lines before comparing (the set of events
is the observable contract) and compares
pending_requests in sequence order, which the original
also produces by sorting on its registration counter.

## G249 - permission %g float formatting implemented exactly (batch AB2)

json_of_message formats floats with Printf "%g". The
port implements C %g at precision 6 exactly: the f64 is
decomposed to m * 2^e, expanded to exact decimal digits
with a base-1e9 bignum, rounded half-to-even at 6
significant digits, and rendered in fixed or scientific
form per the %g exponent rules (including inf/nan/-0).
The differential checks bit-pattern cases and decimal
tie boundaries against the oracle's Printf.

## G250 - permission float_of_string_opt implemented exactly (batch AB2)

metadata_json converts a webfetch timeout string with
float_of_string_opt. The port reimplements OCaml's
float parser exactly: underscores are dropped globally
first, leading whitespace is skipped (trailing is
rejected), hex floats may omit the p exponent,
inf/infinity/nan are case-insensitive, nan(payload)
parses the payload as a base-0 integer (saturating at
2^64-1, invalid payloads yield 0) masked into the
mantissa with the quiet bit set, and decimal/hex values
convert with exact bignum arithmetic and
round-half-to-even (including subnormals and overflow
to infinity). The differential covers 197 syntax and
rounding cases against float_of_string_opt.
## G228 - plugin_transform State specialized to five domain pairs (batch AB2)

lib/plugin_transform.ml's State module is generic over
('state, 'editor) pairs with first-class closures (initial
thunks, transform callbacks, notify projections, group
report callbacks). The SLA subset has no generics over
record shapes or first-class closures, so the port
specializes State to the five domain state/editor pairs
(agent, command, skill, provider, model) plus one custom
no-notify slot. World storage is struct-of-arrays arenas
indexed by a world id; state seeds and committed values
are stored as bijective length-prefixed codec texts
(preserving duplicate object keys and Number raw text
byte-for-byte) and decoded through the same
*_state_of_json decoders the seed path uses, so codec
round-trips are exact by construction. Batch/group/
notification semantics (insertion-ordered deduped
notifications, run-error precedence, shutdown close,
version restart, disable+report+refresh in encounter
order) are mirrored directly on the arena scalars.
Generic State instantiation beyond the six modeled slots
would need a new slot kind.

## G229 - plugin_transform callbacks data-coded as op lists (batch AB2)

Editor update callbacks (Json.t -> Json.t), transform
callbacks (editor -> unit), the simple registry's
replayable callbacks, and State batch/group bodies are
closures in the original. The port data-codes them:
editor updates as PtUpdateOp lists (set_field /
remove_field / replace / raise), transforms as
PtEditorOp lists (kinds 0-21, recursive payloads via
op-set arena indices), and batch/group bodies as
PtWorldAction lists in action-set arenas. Registration,
disposal, snapshot application and cross-state control
ops (RegisterOn/ReloadOn/DisposeTransform) execute the
data-coded ops in order, mirroring the original
evaluation order including raised-callback arms (entry
persistence, registration survival, no-op disposers for
failed groups). A genuinely arbitrary closure would need
a new op kind.

## G230 - plugin_transform client scripted as rule table + call log (batch AB2)

The reverse-RPC client record's method closures are
host faces (session/provider/model/command services).
The port models the client as a scripted rule table
(PtClient {rules, log}): each rule is default-Ok,
Ok(value), Error(message), or Ok(params), matched by the
same call labels the original client dispatches on
(session:<name>, session:form.<name>,
session:instructions.entry.<name>, credential.activate,
agent.list/get, provider.list/get, model.list/default,
command.list, reload). Every call appends
"label|params-json" to the log so routing, parameter
rewriting (session.command name->command), and error
surfaces are differentially checked against the real
client record in the oracle. Wire PtClient to the real
host services when the host layer is ported.

## G231 - plugin_transform raised outcomes as PtRaised text (batch AB2)

OCaml exceptions (Failure from update/transform/notify/
report callbacks) propagate through State machinery in
the original. The port carries them as PtRaised
{raised, text} with text in Printexc.to_string form
(Failure("<msg>")). Scripted raise messages are
restricted to simple ASCII without quotes or backslashes
so the %S-quoted Failure rendering matches byte-for-byte;
a message needing %S escapes would need a full OCaml
string-literal quoter. Crash arms (stack-overflow class
recursion in the original, e.g. self-re-registering
transforms) are mirrored as raised results and excluded
from the differential per the porting rules.
## G232 - cli_wire host face as scripted world (batch AB2)

lib/cli_wire.ml wires already-ported subsystems to real
host inputs (config entries, credential store, session
store, sqlite db, plugin host, timers, clock, env,
subprocesses). The SLA port models the whole host face as
one scripted CwWorld: entries/credentials/sessions/inbox
live in the world, host effects (save, refresh, command
runs, installs, loads, db opens, goal sweeps) are script
rows consumed in order, and every observable effect is
recorded as a trace line. The differential oracle compiles
the real cli_wire.ml against stub modules carrying the
same script data, so the wiring decisions are checked
against the original, not against the mirror. Wire the
world to the real subsystems when the whole-program link
lands.

## G233 - Server_seed.resolve_flags registry mirror (batch AB2)

cli_wire.flag_enabled delegates to
Server_seed.resolve_flags. The port mirrors the 30-flag
registry, opt-in/local-only sets, OPENCODE_FLAGS parsing
(trim, '-' negation, last-wins, 'all'), last-experimental
config values and all_flags, with channel defaults. The
oracle copies the real resolve_flags into its stub, so
flag outcomes are differentially checked.

## G234 - Session_deep inbox mirror (batch AB2)

Session_deep admit/commit_revert/admit_compaction/
set_wake_on_restart/inbox_item_json are mirrored over the
world inbox: idempotent admit by id, staged-revert
truncation at the boundary message with admitted_after
inbox drops, compaction pending/conflict/not-found
outcomes, wake flags and the db UPDATE statement text.
Tombstones (empty id) stand in for removals under the
native Vec discipline.

## G235 - Identity token service mirror (batch AB2)

Identity.create_service is mirrored: info_of_json
decoding, owns/rejected/invalidated, sign-in status and
label (JWT claims via a local base64url decoder), oidc
refresh/save scripting, command tokens (argv cache key,
ISO8601/Unix expires_at parsing, exact error strings),
header placeholder filling and bearer fallback.
Identity_wire configured/providers/register_connect and
Mcp_wiring.identity_provider are mirrored with the same
shared-connection ordering (rev_map) as the original.

## G236 - Models_catalog JSON round-trip mirror (batch AB2)

provider/model records keep their source JSON text and
to_json returns it verbatim; of_json requires id+name
(models also providerID), matching the catalog decode
the merge paths rely on. Full catalog normalization
belongs to the models_catalog port.

## G237 - Plugin_wiring plan/load/reload mirror (batch AB2)

plan items, install mapping (local vs installed), the
MD5 generation fingerprint (local Digest implementation),
load/reload/dispose/retain generation handling, transform
merge folding and the push/send hook (trigger chain,
skip/edit/error outcomes) are mirrored over script rows.
Hook registration state lives in the world wiring list.

## G238 - Sqlite_store pattern-matched tables (batch AB2)

goal_storage and worktree_project run over a
pattern-matched sqlite face: exec/query/query_one decode
CAST(x'..' AS TEXT) literals and apply kv/project table
semantics (upsert keeping time_created, range scan,
project commands lookup), tracing the exact SQL text
cli_wire builds. Real sqlite3 execution belongs to the
sqlite_store port.

## G239 - V1_migration scripted status/run (batch AB2)

resolve_directory (file/dir checks, git discover,
project id), run_v1_migration, the double-fork
start_v1_migration and v1_status_json are mirrored over
scripted fs maps and run/status outcomes; the oracle
runs the real fork path with grandchild traces reported
through a trace file.

## G240 - Session/Session_store/Message mirrors (batch AB2)

Sessions, message append/replace, history order,
find_message_owner and Message.create_id/now_ms are
mirrored in the world (msg_N counter, scripted clock).
Message.json conversion follows Runner_provider
(int_of_string_opt then float, %g rendering via the
exact form_elicitation formatter).

## G241 - Server_gap/Formatter/runner creation traces (batch AB2)

attach_serve_db (Server_gap.configure + deep attach
idempotence), formatter_of_config and the session /
multistep runner creations are modelled as trace
effects carrying directory/project/db identity and the
optional-argument presence flags the original forwards.
## G257 - identity mirrors the Mcp_remote pure surface (batch AB2)

lib/identity.ml calls Mcp_remote for discovery metadata
URLs/decode/issuer validation, form encoding, token client
auth negotiation, authorization URL building (incl. the
SHA-256 PKCE challenge), Google access_type preparation,
and OAuth error parsing. No mcp_remote crate exists yet,
so the identity crate mirrors that pure surface locally
as idm_* (parse_url, metadata URLs, decode, issuer
normalization, url_encode/form_encode, token auth,
authorization_url, prepare_authorization_url,
parse_oauth_error, SHA-256/base64url/base64). The
differential oracle compiles lib/identity.ml against a
Mcp_remote double whose pure parts are copied verbatim
from lib/mcp_remote.ml. Reconcile when mcp_remote is
ported.

## G258 - identity Oauth_exec host face injected (batch AB2)

Identity's transport, clock, loopback listener/poll/
respond, and state/verifier entropy (Mcp_remote.new_state
/new_code_verifier read /dev/urandom) are injected
scripts on IdEnv: a transport response queue with a
request log, a now_ms sequence (pop, clamp to last), a
listen outcome queue (bound / addr-in-use / other, the
in-use message computed by identity's own format), a
poll target queue whose requests carry params parsed by
the mirrored idx_query_params and a once-guarded respond
log, and scripted state/verifier values. The pure
Oauth_exec helpers identity uses (base64url_decode,
query_params/url_decode, pasted) are mirrored as idx_*;
callback pages come from the oauth_page crate. The
authorize pending's poll/submit/cancel closures become
IdAuthState driven by id_auth_poll/id_auth_submit/
id_auth_cancel, preserving the original's re-exchange on
repeated polls and first-received-wins submit semantics.
Wire IdEnv to a real transport/listener when the host
layer is ported.

## G259 - identity run_command subprocess host scripted (batch AB2)

run_command forks/execs argv with stdin from /dev/null,
captures stdout up to 1 MiB (a chunk that would cross the
cap is dropped and sets truncated), kills on timeout,
and maps signals to 128 + OCaml's abstract signal number
(SIGKILL yields 121, not 137). The port models it as
scripted outcomes keyed by the NUL-joined argv (exit
code, stdout, truncated, or start/timeout error); the
differential oracle runs the real commands (echo, exit
codes, a missing program's 127, the 1 MiB truncation, a
300 ms timeout, SIGKILL, and the service's real 60 s
timeout via sleep 61), so identity's consumption of
every outcome is differentially checked. Wire to a real
subprocess face when the host layer is ported.

## G260 - identity int_of_float overflow arm excluded (batch AB2)

expiry and command expires_at convert seconds with
int_of_float (exp *. 1000.). Overflow beyond OCaml's
63-bit int is unspecified in OCaml (the bytecode and
native runtimes disagree), so the differential covers
in-range values (including 1e15 s and fractional
truncation) and excludes the overflow arm; the port's
f64-to-i64 truncation matches in range.
## G252 - Models_catalog mirrored locally in subscription_models (batch AB2)

Models_catalog is still unported (see G122). The SLA side
mirrors the record shapes locally (SmModel / SmProvider /
SmSnapshot / SmCaps / SmVariant / SmCost / SmSpeed /
SmPromo) with empty_model / empty_provider reproduced
verbatim; the oracle compiles the real
lib/subscription_models.ml against models_catalog_stub.ml,
a verbatim extraction of the reachable closure (the types
plus empty_provider / empty_model). The Json.t option
fields (settings / body on models, variants, provider)
are i64 indices into a caller-owned Json arena
(Vec<JsonT> threaded through the model-building calls,
-1 = None), the free_models arena pattern: by-value JsonT
fields make every SmModel copy inline thousands of
instructions of clone glue and breach the SA fn-size
guard (a 22-field literal with two Option<JsonT> fields
measured 6213 instructions against the 5000 limit). All
models in one call share one arena; indices are only
meaningful against that arena. When models_catalog lands
as its own crate, these mirrors collapse onto it.

## G253 - Copilot_auto route cache is explicit state (batch AB2)

Copilot_auto.routes is a Hashtbl guarded by a Mutex. The
port models it as an explicit functional SmRouteCache
(Vec<SmRouteEntry>) threaded by the caller:
sm_cache_get / sm_cache_put / sm_cache_mark_reroute /
sm_session_token_header. Thread synchronization is not
modelled; the host must serialize access the way the
Mutex did. The expired-entry sweep on put removes every
entry with until_ms <= now_ms before replacing, exactly
as the Hashtbl fold does (fold order is unobservable
through get). Differentially pinned over a put / get /
mark / sweep / replace sequence.

## G254 - Json.as_float reproduced locally (batch AB2)

The JsonT face of the json crate has no as_float (only
the JsonE face carries one, and its number parse rounds
approximately). sm_as_float reproduces Json.as_float
(Number raw -> float_of_string_opt raw) over generation's
exact gn_float_of_string mirror; json.sla is unchanged.
Json.parse is consumed through jsonm_parse (Option
instead of (t, error) result): rewrite_error only
distinguishes Ok from Error, and parse accept/reject
fidelity is differentially pinned through the
rewrite_error bodies, including JSONC trailing commas
and comments.

## G255 - Result/variant carriers in subscription_models (batch AB2)

OCaml shapes with no direct SLA counterpart are modelled
as data: Copilot.endpoint as an i64 kind (0 Messages,
1 Responses, 2 Chat), Gitlab_discovery.headers'
polymorphic variant as a kind (0 Oauth, 1 Key),
Copilot_auto.decide's (session_route, string) result as
SmDecide { ok, route, error }, Google_quota.
rewrite_error's (int * string * float option) option as
SmRewrite { has, status, message, retry_has, retry_bits },
and float options as SmOptF { has, bits } (G6 pattern).
All are differentially pinned field by field.

## G256 - int_of_float / Float.round / ceil exact mirrors (batch AB2)

OCaml int_of_float is hand-mirrored with its Val_long
wrap: cvttsd2si to int64 (NaN / |f| >= 2^63 -> -2^63),
then wrap into 63 bits, so int_of_float(2^62) = min_int,
int_of_float(5e18) = 5e18 - 2^63, int_of_float(1e30) = 0
(all probed against the home OCaml). Float.round is
nearest-integer ties-away-from-zero and ceil is exact,
both via trunc + fraction compare below 2^52 and
identity above. Differentially pinned through
decode_remote token limits (1e30, 2^62, -2^62, 5e18,
2^62-1), duration rounding edges, and rewrite_error
Retry-After ceilings, with floats compared by bits.
## G261 - Tool_edit pure surface mirrored locally in tool_patch (batch AB2)

lib/tool_patch.ml depends on Tool_edit (codepoints,
normalize_codepoint, split_bom/join_bom, is_valid_utf8,
file_diff with its Hirschberg structured patch, target shape,
external_request) and Tool_read.dirname, none of which are
ported yet. The tool_patch port mirrors exactly the pure
functions it uses, with identical semantics (including
split_bom's recursive multi-BOM strip and codepoints'
continuation-blind length checks). When tool_edit is ported,
replace the mirrors with imports and rerun this crate's
differential.

## G262 - tool_patch File_access context facts injected (batch AB2)

Tool_read.access_context computes the File_access context from
the host: project root by walking up for .git/.hg with
Sys.file_exists, HOME from the environment, type_following
from Unix.stat, realpath facts. The port runs the ported
fa_resolve over FaFsFacts supplied as host facts (entries for
the seeded tree with realpath results) and takes HOME as a
host input; project_directory is fa_project_root over the
same facts, defaulting to the cwd exactly as the original.
Wire the facts to the real filesystem when the host layer is
ported.

## G263 - tool_patch filesystem face injected (batch AB2)

execute performs real filesystem effects (Unix.stat/lstat,
read_whole/write_whole with mkdir_p, unlink, rename). The
port models the filesystem as TpHost entries with kernel-style
lookup (intermediate symlink following, ENOTDIR/ELOOP/
ENAMETOOLONG rules, dangling-symlink write creation, rename
replacement and ENOTEMPTY/EISDIR arms) plus scripted error
overrides for permission arms the differential produces with
chmod under an unprivileged user. Unix_error vs Sys_error
faces and strerror texts mirror OCaml's. Wire TpHost to the
real filesystem when the host layer is ported.

## G264 - tool_patch authorize/formatter callbacks injected (batch AB2)

execute takes authorize (permission requests in the original's
order: external_directory per external target while preparing,
then one edit request with the diff preview) and format_file
(Formatter.file, may rewrite the file) as callbacks. SLA has
no first-class closures in the ported subset, so the port
models them as scripted host rules: authorize rules keyed by
(action, resource) with allow/deny/raise-Failure decisions,
and formatter rules keyed by path (write/unlink/raise arms).
Every authorize request is recorded in the host trace in
order, exactly as the differential oracle records them.
Callers that settle permission outcomes by raising map to the
raise decision.

## G265 - tool_patch mutation lock via File_mutation state machine (batch AB2)

execute wraps execute_locked in File_mutation.with_lock over
every target and move destination. The port computes the
same sorted-unique lock keys (file_mutation_sorted_keys_from)
and acquires/releases them through the ported File_mutation
state machine around the locked body, releasing on the
raised path too (Fun.protect). A WouldBlock acquisition -
impossible in the single-threaded differential, where the
original would block on the entry mutex - surfaces as a
raised Failure("WouldBlock") result instead of blocking.

## G266. Sqlite_store / Message.now_ms injected as scripted host (AE2 session_search)

SsDb carries scripted queues for Sqlite_store.exec / query /
query_one (Ok value or typed error kind 0 Sqlite_error,
1 Not_found, 2 Decode_error, 3 Invalid, with the real
error_to_string mapping) and for Message.now_ms, plus a log
of every call's exact SQL in call order. The oracle runs the
real lib/session_search.ml against stub Sqlite_store /
Message modules with the identical script model, so ensure /
build_chunk / fail / retry / build_all / list / search
control flow, error propagation and every generated SQL
string are differentially covered. The real sqlite3 CLI
subprocess store (process spawn, row encoding/decoding,
actual FTS5 execution) is not modeled; an exhausted script
yields "script exhausted: <op>", which the real store never
produces. sql_text hex encoding is mirrored byte for byte.

## G267. immediate closures as per-site begin/body/commit (AE2 session_search)

immediate's body closure becomes per-site code (creatable,
ensure, build_chunk, fail, retry over body helpers): BEGIN
IMMEDIATE failure propagates, body Ok then COMMIT (commit
failure replaces the result), body Error then ignored
ROLLBACK. Observable call order and results match.

## G268. Unix.gmtime computed arithmetically (AE2 session_search)

format_time converts ms with truncation toward zero (the C
gmtime sub-second behavior) and a civil-from-days algorithm
instead of Unix.gmtime. Differentially covered from year 0
to beyond 9999, including negative ms; ms magnitudes where
Int64.to_float loses integer precision (> 2^53) are not
covered.

## G269. Json.as_int / int_of_string_opt local mirrors (AE2 session_search)

Json.as_int is a local helper over the json crate's number
parser, extended to the float_of_string grammar (leading
whitespace, sign, underscores anywhere, hex floats,
inf/nan) for hand-built Json.Number values; decimal
rounding goes through jsone_parse_number_bits, whose
long-mantissa rounding is approximate. int_of_string_opt
(63-bit) and Int64.of_string_opt mirror the OCaml literal
grammars (sign, 0x/0o/0b prefixes, underscores, overflow).
## G222. Host blob read injected as path-entry facts (AE2 media_lowering)

read_file_base64 / attachment_paths host surface is modeled
by injection: MlPathEntry carries hash, path and an optional
data payload (has_data=false models a failed/missing read);
the port base64-encodes the injected bytes exactly as
read_file_base64 does. Real filesystem reads, permissions,
races and directory-as-file errors are not modeled. The
oracle reads a real blob file under $ML_BLOB_DIR; the harness
injects the same bytes as a fact.

## G223. Message/assistant projection (AE2 media_lowering)

MlMessage is a projection carrying only the fields
media_lowering reads or rewrites (kind, text, files, skills,
assistant tool content kind/state/content). User agents/base,
assistant identity/agent/model/native/cost/tokens/error/retry/
times and tool input/metadata/error payloads are not carried;
the differential prints the same projection on both sides, so
pass-through of those uncarried fields is not differentially
covered.

## G224. Ai_core.Media local mirror scope (AE2 media_lowering)

Only the Ai_core.Media / Content_part surface media_lowering
uses is mirrored locally (constructors, of_source media-type
resolution, inline, parse_data_url, from_tool_file, base64
encode). Media JSON codecs, make, image, kind/expires and
local-file rejection paths are not ported in this crate; the
oracle ai_core.ml is a verbatim extract of those definitions,
not the full module. Provider_bedrock is likewise mirrored
only for sha256_raw.

## G225. OCaml exceptions modeled as status values (AE2 media_lowering)

Raised OCaml exceptions are represented as status/kind values
rather than raised: Pdf parse/int-conversion failures, RC4
empty-key Division_by_zero, negative Length and exponent
indirect-reference raises in needs_password (status 2), and
the unsupported_media / unsupported_parts / unsupported_tool /
unsupported_history raise paths (kind/status 2, output may be
partial on raise, matching the original's partial mutation).

## G226. Float parsing exactness (AE2 media_lowering)

The local float_of_string_opt implements the observed OCaml
token grammar (underscores, inf/infinity/nan, hex floats,
fraction/exponent forms) and int_of_string_opt the observed
base-prefix/underscore/63-bit-range rules, and int_of_float
the observed truncation/wrap behavior. Decimal/hex float
conversion uses f64 accumulation and scaling, so adversarial
exact rounding at extreme magnitudes or subnormals, and NaN
payload/sign canonicalization through f64 bits, may differ
from OCaml; the differential does not rely on NaN payload
identity.

## G227. PDF parser recursion depth (AE2 media_lowering)

Dict/array parsing in the port is recursive (split into
dict/hex/array/token helpers for the fn-size guard) rather
than an iterative frame stack; the differential covers
nesting depth 40. Extremely deep nesting may hit native
stack limits at a different depth than OCaml.

## G228. mime_to_modality covered indirectly (AE2 media_lowering)

mime_to_modality has no direct differential cases; it is
exercised indirectly through the unsupported_media matrix
(text/zip/image/audio/video/pdf and capability/API gates).
## G209. Injected client modeled as scripted host holders (AE2, auth_login)

The original client record of callbacks (load_integrations,
wellknown_add, connect key/external/oauth/command, status
polling, cancel finalizers, select integration/method,
prompt secret/code/field, sleep, remove/activate perform)
becomes a scripted host: an AlClient holder with one result
queue per callback plus events/calls logs appended in call
order, a flat load pool with start/count ranges for
load_integrations results, and a prompt-field result queue.
Popping an empty queue yields Error "unscripted <callback>",
which the differential oracle's mock produces identically;
sleep is recorded, not performed, and logout/switch perform
is the remove/activate queue respectively. Real server,
browser, terminal prompt and timing behavior are not
modeled; the flow state machines, event order, spinner
messages, cancel finalizers and sleep points match
differentially. Holders are passed as &Vec<...> because
by-value Vec parameters do not propagate push/field
mutation to the caller in this frontend.

## G210. Index-returning resolution and shared aggregates (AE2, auth_login)

resolve_integration / resolve_method / choose_method /
choose_account_integration return the index into the
caller's list instead of a copy of the aggregate, and
connect_methods / sort_integrations return index lists in
the original order (stable sorts). Integrations, methods
and form fields are shared, not deep copied, between the
scripted host and the flow; the original values are
immutable and the port never mutates them. Deep-copying
the 33-field form_field aggregate exceeds the fn-size
limit (G9).

## G211. Json.t values ride as JSON text in form fields (AE2, auth_login)

A when condition's Json.t value and a field's default
Json.t are stored as Json.to_string text
(AlWhen.value_text / AlFormField.default_text, set via
al_when / al_field_set_default) and re-parsed at use, as
is the answer_form field value (AlFieldValueResult).
Carrying JsonT inside these aggregates inlines a deep
copy at every construction/push site over the fn-size
limit (G9; the config crate's text-storage pattern,
G62). The print/parse round trip is exact for
parser-produced values; a hand-built object with
duplicate keys would dedup on re-parse. minimum/maximum
are f64 bit patterns (u64) because f64 cannot live in
aggregates, and Json.as_float / Float.is_integer /
Printf "%g" reuse form_elicitation's fe_* helpers reached
through the credential import.

## G212. Import active-selection fixup over cr_create (AE2, auth_login)

cr_create with Some(true) does not move the active
selection when the integration already has an active
entry (verified directly against the credential crate:
creating c1 then c2, both Some(true), leaves c1 active
and c2 inactive), while the original Credential.create
activates the new entry and deactivates the others.
al_import_text therefore restores the selection directly
on the returned store after an activating create; the
observable entry set, active flags, summary and skip
semantics match the original differentially.
## G270. Random.int injected as a slug index queue (batch AC2, worktree)

slug_create's two Random.int draws are an injected
(adj, noun) index queue on WtWorld, calibrated to the
oracle's Random.init 12345 sequence (the oracle's
bytecode evaluates the noun draw first, which the queue
mirrors). The adjective/noun lists, the indexing and
the "-" join are ported behavior and differentially
covered; the stdlib PRNG itself is not reimplemented.

## G271. git subprocess scripted as keyed rules (batch AC2, worktree)

run_capture/git_run (fork/pipe/thread drain, waitpid
ECHILD arm) are modeled as scripted rules keyed by
"cwd|args" with code/stdout/stderr and mkdir/rmdir side
effects, logging every call. The oracle puts a fake
`git` first on PATH implementing the same rules over
real directories, so git_discover parsing, the
worktree add/remove/list argv shapes, porcelain parsing
and git_worktree_error wording/forceRequired are
differentially covered; real git's own message texts
are inputs, not ported behavior. The ECHILD and
pipe-deadlock arms of run_capture are not modeled.

## G272. Filesystem modeled as scripted fact tables (batch AC2, worktree)

stat/lstat/realpath/mkdir/rmdir/unlink/readdir are
scripted tables on WtWorld (dirs, files incl. symlinks,
a realpath map, a cwd fact) with a kernel-style path
walk (relative absolutization, "." / ".." folding,
intermediate symlink splicing, trailing-slash ENOTDIR).
The oracle runs the real filesystem under a temp root
with the same layout. Modeled exceptions (mkdir
ENOTDIR under a file) surface through WtWorld.exn.
Permission-denied arms, symlink loops past the walk's
40-restart cap detail, and hardlink identity are not
modeled.

## G273. Sqlite backend mirrored with a logical clock (batch AC2, worktree)

The Sqlite_store worktree ops are mirrored in the
crate (absolute-path validation incl. the Windows-drive
arm, claim-on-conflict semantics, list ordering,
transaction rollback with nested-join) and in the
oracle's sqlite_store stub over an in-memory table.
time_created uses a logical clock standing in for
now_ms(), so same-millisecond tie-breaking by directory
is ported in the comparator but unreachable under both
deterministic clocks. Scripted Sqlite_error failures
(incl. a skip count) surface through or_die as Failure;
the real store's SQL text, hex row encoding and
connection-death rollback are not modeled.

## G274. Strategy/settings/start-command closures scripted (batch AC2, worktree)

Strategy create/remove/list closures, the service's
load_settings and on_updated, resolve_project, and the
start command (fork/exec bash with OPENCODE_WORKTREE_*
env) are scripted tables/queues on WtWorld: strategy
outcomes pop per call with a call log, load_settings is
keyed by project worktree, on_updated appends to a log,
and start outcomes script exit-code vs signaled with
command/cwd/base/path logged. The oracle runs real
closures, the real git_strategy, and real bash (env
dumped to a file, exit codes, SIGKILL), so service
create/remove/refresh control flow, operation_error
wrapping, discard paths and start-failure cleanup are
differentially covered. store_transaction's closure
body is scripted by kind (create / create+raise / raise
/ nested+raise).
## G275. Config.t mirrored by its plugins field (batch AC2, plugin)

entries_of_config and builtin_enabled_of_config take the
Config.t plugins field (Option<Vec<JsonT>>) directly;
config_model does not model Config.t yet. The oracle runs
the real plugin.ml against a Config stub carrying the
same field, so entry decoding and builtin enablement are
differentially identical; only the record wrapper is
absent.

## G276. is_executable_file over stat-follow + exec bits (batch AC2, plugin)

Plugin_ocaml.is_executable_file is Unix.stat S_REG &&
access X_OK. The port uses fs_util stat-follow (S_REG)
plus any-exec-bit, because access(2) euid/egid class
selection has no surface (same class as G10/G25) and the
plugin_ocaml crate's sa_fs_metadata form is lstat-based,
which diverges on symlinks to executables. Under root
the two coincide; for a non-root owner whose class bits
deny X while another class allows it, the port can
report executable where the original does not.

## G277. Hook registry callbacks scripted as tag/fail (batch AC2, plugin)

The polymorphic 'event registry has no first-class
closures in the SLA subset: callbacks are scripted
(tag, optional failure) pairs over a trace-accumulating
PlEvent, register returns a registration id, and
pl_dispose removes it (the OCaml dispose closure with
its active ref). Registration order, provider scoping,
failure short-circuit and disposal are differentially
identical; arbitrary event mutation beyond the trace
append, and a callback registering/disposing during a
trigger (the original iterates the pre-trigger list),
are unmodeled.

## G278. package.json read capped at 256 MiB; fifo manifests excluded (batch AC2, plugin)

package_manifest / package_name distinguish open
failure (None) from read failure after a successful
open (a directory), carried as MRaised/ORaised/PRaised/
ERaised where OCaml raises Sys_error out of
In_channel.input_all. The whole-file read is capped at
256 MiB where input_all is unbounded, so a larger
package.json reads as raised instead of parsing. A
package.json that is a fifo blocks on open in both
implementations and is excluded from the differential
fixtures.

## G279. Host FS surface approximations (batch AC2, plugin)

Unix.stat is fs_util's manual symlink chain (depth 40,
the kernel ELOOP bound) rather than one syscall;
Sys.readdir is sa_std read_dir capped at 100000
entries where the original is unbounded; Sys.getcwd is
sa_env_current_dir with a "/" fallback where the
original raises on a deleted cwd. All three coincide
on the differential fixture tree; the divergences need
a >100000-child directory, a deleted cwd, or a symlink
chain whose intermediate ".." resolution differs
between the manual chain and the kernel (none observed:
the kernel still resolves every appended target).
## G285. Shell_analysis PowerShell scanner unreachable; passwd homes injected (batch AC2, tool_bash)

lib/tool_bash.ml calls Shell_analysis.requests without
?shell, so parse defaults to "bash" and the PowerShell
scanner/parse (~1400 lines, the only Permission.
wildcard_match caller) is unreachable from tool_bash.
The POSIX scanner, parse and requests logic are ported
in full in tool_bash.sla; the PowerShell surface is
excluded. passwd_homes() reading /etc/passwd becomes
the injected TbHost.passwd fact table in file order
(lookup from the end, matching the original's cons
order); the oracle reads the real /etc/passwd.
Tui_util.utf8_prefix/decode are mirrored locally; the
oracle stub carries them verbatim from lib/tui_util.ml.

## G286. Execute host transport injected; some spawn/wait arms not differentially forced (batch AC2, tool_bash)

fork/setsid/waitpid/clock/cancel/output-file access are
injected TbHost facts (spawn_kind, wait_kind, reap
outcomes, file_content/file_missing, cancel script,
authorize script); the oracle runs real /bin/sh
children in temp dirs and drives the same outcomes.
Mirrored but not differentially forced (cannot be
produced deterministically on the differential host):
the 10 s spawn-deadline Failure arm, chdir ENOTDIR/
EPERM spawn arms (the host runs as root, so chmod-000
chdir EACCES is not reproducible), the WSTOPPED poll
arm (waitpid without WUNTRACED never reports it),
temp_file/openfile failure arms, and the
Timeout+stops non-codemode Ok arm (unreachable in the
original: stops without codemode/automation implies
background, which never waits).

## G287. Tool_read/File_access and Shell_select host surfaces mirrored over facts (batch AC2, tool_bash)

Tool_read.access_context/resolve_target are mirrored
over the file_access crate with FaFsFacts (directory =
cwd, project_directory = project_root or cwd, home =
host home or cwd); the oracle stub carries the real
access_context over the real lib/file_access.ml.
Shell_select name/args/environment go through the
shell_select crate's SsFacts; the oracle face stub
copies the real name/meta/args/compatible/rooted logic
and reads SHELL/PATH/executables/files/realpaths from
refs mirroring SsFacts. Filesystem probing itself is
covered by the shell_select and file_access crates'
own differentials. os_name's Win32/Cygwin/Darwin arms
are mirrored but only the Unix arm is differentially
exercised (the oracle host is Linux).

## G288. Background_jobs registry modeled as reg log plus poll/cancel state machine (batch AC2, tool_bash)

Background_jobs.register/watch/register_blocking/
unregister_blocking become TbHost.reg_log entries with
the same observable arguments, and the poll/cancel
closures become the explicit TbBgJob state machine
(tb_bg_poll/tb_bg_cancel: deadline TERM, 3 s grace
KILL, ECHILD arm, timeout flag). The oracle stub
records the same log lines, captures the real poll/
cancel closures and drives them; watch-thread timing,
claim and notification delivery of the real registry
are not modeled. The Message.json surface used by
on_interrupted (Bool/String) is carried by the message
crate's Json constructors; the oracle stub mirrors the
type.

## G289. Wall/pid/temp-path nondeterminism normalized; float formatting exact (batch AC2, tool_bash)

wall_time_seconds, child pids, shell ids and temp
file paths differ run to run: the differential
normalizes them identically on both sides (wall-time
bucket, shell-id shape, PID and sh_*.out path
substitution, work-prefix substitution) while the
shell-id derivation itself is unit-tested with fixed
pids. Timeout caps above the observable range
(600000 / 7200000 ms) are validated by formula
construction on observable subranges; the literals are
ported verbatim. Float formatting is bignum-exact:
%.1f in format_size is round-half-even over the exact
rational bytes/1048576, KB is Float.round (half away
from zero) as (bytes+512)/1024, and %g timeout seconds
go through shell_result's sr_g6.
## G280. Auth_login surface mirrored locally (batch AC2, connect)

Auth_login is not ported yet. The surface connect uses —
the form_field/method_/integration shapes, connect_methods
(env dropped, key methods last, stable), field_active
(when eq/neq over assoc answers, array membership with
the string/number/bool coercions, Json.equal otherwise),
form_pattern_match (the JS pattern subset matcher: parse
to quantified atoms with groups/alternation, unanchored
existence search; the port computes reachable end
positions instead of continuations, which decides the
same existence question including the group-progress and
anchor single-step rules), form_valid_url,
form_valid_date_time, valid_email and valid_date — is
mirrored in the connect crate. The oracle runs the real
lib/auth_login.ml. Json.equal and Json.as_float
(float_of_string_opt) are likewise mirrored over JsonT
with exact bignum float parsing and Printf %g.

## G281. Tui_dialog create-time surface mirrored (batch AC2, connect)

Tui_dialog is not ported yet. The item/state shapes,
make_item and create defaults, group_order (categories
in first-seen order) and the visible_options semantics
for the states connect builds are mirrored in the
connect crate; the oracle runs the real connect.ml
against a stub carrying the same surface. Connect only
ever creates dialogs (filter is always ""), so the
fuzzy-filter branch of visible_options (non-empty
filter) is unreachable from connect and is not mirrored;
the mirror falls back to the grouped enabled order
there. The theme surface is the ported tui_theme crate
on the SLA side and a two-color stub (the destructive
focused hexes) on the oracle side.

## G282. Tui.truncate width tables ported in-crate (batch AC2, connect)

Tui.truncate goes through Tui_util.string_width /
take_width (grapheme segmentation, ANSI CSI/OSC
handling, East Asian wide and emoji widths). The port
carries the real range tables (Extend, SpacingMark,
Prepend, Extended_Pictographic, Wide) and the
decode/codepoints/graphemes/cp_width/grapheme_width/
strip_ansi/string_width/take_width logic in the connect
crate, generated from lib/tui_util.ml; the oracle runs
the real tui_util.ml. Tables are rebuilt per predicate
call (representation only; observable widths identical).

## G283. Provider_plugins registry data mirrored (batch AC2, connect)

Provider_plugins is not ported yet. builtin_integrations
reads only each plugin's integration_id and methods
(kind, method_id, label, env_names, form field
key/title/required); that registry data (all 23
plugins, including the Cloudflare form fields and the
Modal/LiteLLM env names) is mirrored in the connect
crate. The oracle runs the real lib/provider_plugins.ml
(with a compile-only Models_catalog stub for the gateway
matching connect never reaches).

## G284. Host facts injected: getenv, connections_of, List.hd (batch AC2, connect)

oauth_form reads GITLAB_INSTANCE_URL via Sys.getenv_opt;
the port takes an injected Vec<EnvPair> environment and
the oracle drives the real getenv with Unix.putenv.
builtin_integrations' connections_of callback becomes
an assoc table of per-integration connections (missing
ids yield []). accounts_dialog on empty members raises
Failure("hd") in OCaml (List.hd); the port falls back
to a blank integration (empty dialog title) — the only
divergence, confined to that raising arm, which the
differential does not exercise.
## G290. Provider_openai surface mirrored locally (batch AC2, provider_mistral)

provider_mistral touches Provider_openai.tool / tool_call /
tool_choice, the JSON helpers (obj/str/field/string_field/
float_field/int_field/opt_field), json_to_string and the
error type with classify. The port mirrors these verbatim;
classify delegates to the already-ported provider_error
crate (pe_classify_provider_failure / pe_problem_of_reason)
with http=None, matching mistral's classify call shape.
The oracle runs the real provider_mistral.ml against
tests/provider_openai_stub.ml carrying the same surface
extracted from lib/provider_openai.ml, delegating to the
real lib/provider_error.ml. When Provider_openai itself is
ported, the mirror should be replaced by an import.

## G291. Ai_core Media/Content_part mirrored locally (batch AC2, provider_mistral)

media_of_asset and the canonical-part conversions touch
Ai_core.Media.asset/source, Media.inline (base64 encode)
and Ai_core.Content_part.t. The port mirrors the asset
surface (Bytes/Base64/Url/Ref) and a local base64 encoder;
the oracle uses tests/ai_core_stub.ml with base64_encode
and inline verbatim from lib/ai_core.ml. The Ref variant's
provider/id fields are unobservable through mistral
(Ref maps to Url ""), so the mirror keeps a unit Ref.

## G292. Turn event/usage/finish surface mirrored locally (batch AC2, provider_mistral)

The stream parser emits Turn.event values and reports
Turn.usage / Turn.finish_details; Turn.with_raw prepends
the Raw event under include_raw. The port flattens events
into a tagged PmEvent struct (kinds 0-12) and mirrors
finish_reason names (stop/length/tool-calls/
content-filter/error/unknown), usage fields and the
with_raw prepend (parsed JSON, else the raw string
payload). The oracle runs against tests/turn_stub.ml
extracted verbatim from lib/turn.ml. Step_start /
Tool_result / Compaction events are never produced by
mistral and are not modeled.

## G293. Stream.Json mirrored locally (batch AC2, provider_mistral)

step parses payloads with Stream.Json.parse_opt. The
stream crate cannot be imported alongside generation
(duplicate u64_bitlen), so the port carries a local
Stream.Json mirror: same grammar (whitespace set,
string escapes incl. \u with OCaml int_of_string
underscore rules and surrogate handling, number scan
charset [0-9+-.eE] with int-first then float semantics,
duplicate keys preserved, trailing garbage rejected).
Float tokens go through generation's exactly-rounded
gn_float_bits_of_string. The OCaml recursive parser can
raise an uncaught Stack_overflow on deeply nested input;
the mirror is recursive too but the differential keeps
nesting modest, so that arm is not covered. The oracle
uses tests/stream_stub.ml (Stream.Json verbatim).

## G294. Float/int exactness and List.sort replication (batch AC2, provider_mistral)

json_to_string formats Float with %.1f when integral and
%g otherwise. The port implements %.1f exactly (integer-
valued floats only, digits via mantissa doubling) and
%g via generation's gn_format_g (bignum exact rounding),
with a local negative-NaN special case: OCaml %g prints
"-nan" for negative NaN, gn_format_g prints "nan".
int_of_float (error-code and float index coercion) is
modeled on OCaml 4.14 semantics: out-of-range, NaN and
infinities map to 0, in-range values truncate and wrap
modulo 2^63 into the 63-bit int range. The completed-
tool ordering replicates OCaml List.sort (stable merge
sort with n=2/n=3 sorting networks and rev_merge/
rev_merge_rev) exactly, because mistral's comparator
returns 0 for non-Index key pairs and the result is
algorithm-dependent; verified against OCaml probe
traces including comparison call sequences.
## G295. Plugin.resolve_entrypoints injected as a per-directory table (batch AC2, plugin_wiring)

Plugin.resolve_entrypoints reads package metadata from the
filesystem (package.json entrypoints, SDK resolution);
plugin_wiring only consumes the resulting entrypoints
record. The port takes a per-directory entrypoint table
as injected facts (default: all-None row), and the oracle
stub answers from the same table keyed by directory. The
real resolver's metadata rules stay with the Plugin crate
port; features_of/entrypoint_of wiring logic over the
table is differentially covered.

## G296. Plugin_js transport modeled as scripted hosts (batch AC2, plugin_wiring)

Plugin_js spawn/load/hook/tool/artifact/dispose outcomes
are scripted per program/plugin (queues of ok/err steps,
load-time reverse calls, hook event modes) on both sides:
the SLA port consumes injected steps, the oracle stub
carries the same tables while running the real
plugin_wiring.ml. The result-JSON parsing (hooks, tools,
rpcs, commands, artifact/callback providers, transforms)
is ported for real and differentially covered; only the
process/pipe transport is scripted, which is the
plugin_js crate's own surface (G205). Unscripted requests
fail deterministically with "unscripted ..." errors on
both sides. Timeout behavior is internal to Plugin_js
and only forwarded by the wiring; it is not observable
in this differential.

## G297. Tool_loop builtins scripted; execute_calls_with decline model sequential (batch AC2, plugin_wiring)

The builtin registry is a fixed three-definition set
(search/question/read) with scripted per-name outcome
queues on both sides; settle/failed settlement, the
declined/dismissed/result-missing/interrupted errors and
the reset_declined call are ported for real. The original
execute_calls_with runs siblings concurrently and fails
those finishing after the first Declined; the port models
this sequentially (execute in order, then re-settle
non-Declined outcomes after the first Declined as Failed
tools_interrupted), which matches the observable settled
list. Settled timestamps are fixed at 0 on both sides
(Message.now_ms stub) and excluded from the canonical
print.

## G298. Plugin_transform mirrored as seed + ordered snapshots (batch AC2, plugin_wiring)

The transform registry is modeled as a parsed seed state
plus an ordered list of applied snapshots; seed_json
folds the real editor operations over the seed and the
event stream follows the real State semantics (projection
compare for agent/command/skill, unconditional
provider/model publish, batched first-changed order,
reverse-order disposal). The oracle stub implements the
same editors and State-lite over the same inputs. The
original's group failure/report path is unreachable for
JSON snapshots (editors cannot fail on JSON values), so
it is not differentially exercised.

## G299. Nondeterministic arms excluded from the plugin_wiring differential (batch AC2, plugin_wiring)

Two arms cannot be reproduced deterministically and are
excluded: (1) revision computation when the entrypoint
file exists but is unreadable (Sys_error -> "") — a
race/root-dependent arm; entrypoint error -> "" is
covered. (2) activate's def_load raising an exception —
the original does not catch it, so it would crash the
caller; close-raise (which the original swallows) is
modeled and covered. Host operations against an already
shut-down host are likewise not exercised: the wiring
never requests a host after shutdown in these scenarios.
- G300: ai_media_jobs mirrors the Seedance expiry fallback
  `(Unix.gettimeofday () +. 86400.) *. 1000.` through an
  injected AmHost.now_bits clock; the differential masks that
  one case's expires value to presence (the updated_at arm is
  checked exactly). Re-verify against a real clock source once
  the host layer lands.
- G301: ai_media_jobs mirrors Provider_media.merge (identical
  recursive merge to this module's merge_json, including the
  List.map rewrite of every duplicate key) and the
  Provider_media.route fields it reads (id/name/provider/
  queued) as AmRoute. Re-verify against the real
  provider_media crate once it lands.
- G302: ai_media_jobs models the mutable promise_client as a
  value: promise_dispose returns the updated client beside
  the result. The OCaml default client is a shared singleton
  whose dispose always errors, so no observable aliasing is
  lost; a non-default client's disposal is visible only
  through the returned value.
- G303: ai_media_jobs bug-for-bug notes: the four Google
  Interactions inline-media error strings contain literal
  runs of 14-18 spaces (no line-continuation backslash in the
  original) and are copied verbatim; xAI's failed-status code
  table (invalid_argument/permission_denied/
  imagine:content-moderated) is reachable only through the
  google provider's errors-less fallback, while provider
  "xai" failures always map to Provider; google part mime
  defaults audio kinds to image/png; openrouter frame items
  ignore file_id (url or ""); merge_json rewrites every
  duplicate key via List.map. int_of_float in
  parse_video_status clamps via the SLA float->int cast
  (out-of-range inputs are avoided by the differential).
- G304: tui_feature mirrors the Message/Plugin/Session/
  Stats_debug/Tui_util surfaces it consumes (TfMessage,
  TfPluginInfo, TfSessionIn, TfActivity/TfCalendar, and a
  full Tui_util width port) because the message crate covers
  only Message.json, the session crate's SeMessage is a
  subset, and plugin/stats_debug/tui_util have no crates yet.
  The oracle compiles the real tui_feature.ml against stub
  surfaces extracted verbatim from the lib modules (Session
  keeps parentID/time_created/history only). stats_of_sessions'
  load_history callback is injected as TfSessionIn.has_loaded/
  loaded. Re-verify against the real modules once they land
  as crates.
- G305: Unix.localtime is modeled as TfHost.tz_offset_min, a
  fixed minute offset applied to epoch ms before the civil
  conversion (stats_dates, activity_calendar ordinals,
  stats_of_sessions day keys need only the local date). The
  differential pins TZ=UTC0 on the oracle side and offset 0
  on the SLA side; real timezone/DST rules are not modeled.
- G306: Tui_theme.terminal_palette's theme derivation is not
  modeled by the tui_feature oracle stub (its theme record
  carries the 16-color palette + fg/bg directly, and
  terminal_palette returns them). The SLA side takes a
  TtPalette (from the tui_theme crate's tt_terminal_palette)
  in tf_vt_apply_theme_palette; theme derivation itself is
  pinned by the tui_theme crate's own differential.
- G307: Notty.Unescape.event is modeled as TfKey (kind tag,
  code, mods bitmask ctrl=1/meta=2/shift=4). Mouse/Paste/
  Resize events collapse to kind 13, which key_to_bytes maps
  to "" exactly as the original's catch-all does. Uchar
  codepoints are assumed valid scalars (Uchar.t cannot hold
  anything else).
- G308: The JS TUI plugin setup/cleanup callbacks are
  injected as outcome values (TfSetup, cleanup_ok bool).
  tf_tui_plugin_deactivate returns true for both cleanup
  outcomes, bug-for-bug with the original's
  `match result with Ok () -> true | Error _ -> true`.
- G309: vt_csi parses digit-filtered parameters with
  int_of_string, which raises Failure on overflow past the
  63-bit range in the original; tf_int_of_digits saturates
  instead. Differential inputs stay in range, where both
  agree. The same applies to vt_parse_color's hex parse
  (overflow -> None, as the original's exception handler).
- G310: diff_body_lines with a negative visible index raises
  Invalid_argument in the original (List.nth_opt); the port
  skips out-of-range indexes instead. stats_number's
  int_of_float(floor (v +. 0.5)) is unspecified on overflow
  in the original; the port's i64 floor conversion agrees
  for all in-range inputs (the differential stays in range).
- G311: int_of_string_opt (SGR parameter parsing, OSC color
  indexes) mirrors the OCaml grammar (optional sign,
  0x/0o/0b prefixes, underscores after the first digit,
  63-bit overflow -> None). Trailing-underscore forms are
  accepted by the port's scanner; the differential does not
  exercise them.
- G312: The Tui_util grapheme range tables (Extend,
  SpacingMark, Prepend, Extended_Pictographic, Wide) are
  generated verbatim from lib/tui_util.ml and searched
  linearly; decode/codepoints/GB-rule segmentation,
  cp_width, grapheme_width, strip_ansi, string_width and
  take_width are ported in full, including the original's
  common-ranges GB9c virama approximation.
- G313: Bug-for-bug reproductions pinned by the
  differential: stats_number's trim_decimal strips a ".0"
  suffix after %.1f rounding, so 999950 renders "1000K"
  (no promotion to M); jump_hunk with offset other than 1
  and no matching selection falls into the
  previous-hunk branch, and a selected jump past the last
  hunk returns None with no fallback; flatten_file_tree
  tests expansion on the collapsed chain's head id while
  visiting the chain tail's children; vt_styled_lines
  returns the untrimmed styled line unless the plain line
  is all spaces.
- G314: tool_read's filesystem is injected as a TrHost node
  table (sorted by path, binary-search lookup): stat/lstat/
  readdir/open+read are modeled by kernel-style component
  resolution over the nodes with symlink substitution (depth
  cap 40 -> ELOOP class). st_size is carried per node;
  oversized media nodes store only the first 65536 bytes
  (read_prefix_fd is the only prefix consumer and
  read_bounded_fd short-circuits on size). Permission-class
  errors (EACCES) and open-after-stat races are not modeled
  (the differential oracle runs as root, so they are
  unobservable there); trailing-slash ENOTDIR is not modeled
  (no caller produces trailing-slash stat paths). Directory
  entry order is node order; every consumer (directory_page
  sort, similar sort, unique alternate match) is
  order-insensitive, matching Sys.readdir's unspecified
  order. Wire TrHost to the real filesystem face when the
  host layer is ported.
- G315: tool_read's callbacks are injected: authorize is a
  deny-rule script over (action, resource), allows_read an
  allow set, skill_lookup a skill table, and discover a
  record/raise mode whose calls are returned in
  TrExecResult alongside the permission-request trace the
  original performs as effects. HOME is a host has_home/home
  pair; the differential runs the oracle twice (HOME set to
  the fixture home, and HOME unset) to cover both
  expand_home and access_context defaults.
- G316: tool_read derives File_access FaFsFacts from the
  node table (tr_build_facts: every node path closed under
  ancestors and symlink-substitution steps, plus .git/.hg
  joins at directory levels) and caches them on the host;
  realpath is modeled by component resolution over the
  nodes. Queries on missing paths find no entry exactly as
  kernel lstat fails, and symlink-prefix queries resolve
  through the link entries as fa_real_prefix's walk does.
- G317: tool_read's streaming reader (line_reader over
  Unix.read 64KiB chunks) is modeled over in-memory
  content: chunk boundaries are unobservable because the
  first_nul/consumed/frontier outcomes depend only on line
  boundaries, and read_prefix_fd / read_bounded_fd /
  count_lines_fd reduce to size-based equivalents over the
  stored bytes.
- G318: size_text's Printf "%.1f" is exact rational
  round-half-even: bytes/2^20 is exact in binary, so
  tenths = round-half-even(bytes*5/524288) reproduces C
  printf on the exact double (tie cases verified:
  1310720 -> "1.2 MB", 1835008 -> "1.8 MB").
- G319: tool_read's exceptions are modeled as tags:
  Not_found_path / Unable_read become TrReadOutcome tag
  2 / 3, read_whole's Sys_error becomes an ok flag, and
  discover's swallowed exceptions become host
  discover_mode 2 (record the call, then treat it as
  raised-and-caught).
- G320: utf8_lossy's codepoint seed mirrors the
  original's (0x7f lsr len) formula bug-for-bug (the
  length-1 seed is garbage but the validity outcome is
  identical since min=0); excerpt's lead-byte step and
  codepoints' unchecked continuation masking are likewise
  mirrored exactly.
- G321: tui_live clock/id host seams: Message.now_ms,
  Unix.gettimeofday, msg/ses id generation and the Tui.create
  placeholder Random draw are injected TlHost state
  (now_ms, now_f bits, msg/ses counters producing
  msg_gen<n>/ses_gen<n>, placeholder_index). Callers must set
  the clock before every event feed, finish, fail, interrupt,
  settle and drive step, mirroring the original's ambient
  reads.
- G322: tui_live Message/Session faces are mirrors carrying
  only the fields tui_live observes (assistant
  finish/cost/tokens/error/times, tool states, user text;
  session id/parent/project/location/times/messages_rev).
  Sessions, themes, JSON payloads and turn states live in
  index-addressed stores; settled content indices are
  materialized into a persistent store because the turn
  store is replaced per turn.
- G323: tui_live structured_errors is a single-slot
  per-host model of the original mutex + Thread.id hash
  table; concurrent drives on other threads are not modeled.
  take semantics (slot removed, message must match) are
  preserved.
- G324: tui_live Tui_notty.step_app Key handling is a
  scripted host face (TlAppScriptEntry queue: action,
  set_input, set_mode, dialog set/clear, leader); the
  original dialog/leader/Tui.step key logic is not modeled.
  Non-Key branches (Resize/End/Mouse/Hover/Paste) are ported
  verbatim.
- G325: tui_live rendering delegates are a descriptor host
  face: Tui shell/prompt/footer lines, Tui_message chunk
  content (incl. cross-message grouping) and Tui_dialog
  lines render as deterministic descriptor lines of the
  exact arguments tui_live passes. The
  render_messages_window contract (chunk_height, offset
  clamp, slice, blank append) is implemented faithfully.
- G326: tui_live terminal run loop runs over scripted
  Term queues (size/pending/event, stdin lines, on_command
  answers); script exhaustion returns 0 where the original
  blocks, and the exception cleanup path (release_term +
  re-raise) is not modeled. Poll-side state mutations
  during drive are discarded, matching the original's
  render-overwrite behavior (esc arming never survives a
  stream event).
- G327: tui_live drive transport/ask/poll are scripted
  (TlDriveStep queue, ask replies, poll answers, draw log);
  the original's mutex-serialized concurrent tool folds and
  thread interleavings are not modeled. Render counting,
  ask footer put/clear and poll-after-render order match.
- G328: tui_live numeric edges: agent_color with
  out-of-range/negative agent_index raises in the original
  (List.nth / negative mod), the port falls back to a
  scale instead; Scanf %d overflow/sign in diff hunk
  parsing is modeled (63-bit overflow fails the parse),
  and a hunk whose line numbers wrap past the 63-bit max
  makes the original raise Invalid_argument in num's
  String.make where the port renders. The differential
  avoids the raising inputs.
- G329: tui_live Tui_message.wrap is ported verbatim
  including the original's non-termination when width=1
  and the first grapheme is wide (split_long makes no
  progress); the differential avoids that input. Grapheme
  range tables are copied verbatim from lib/tui_util.ml
  and must be re-verified when tui_util lands as a crate.
- G330: tui_live Permission.request mirror carries only
  the fields tui_live reads (id, session_id, action,
  resources, save, metadata, metadata_json, tool_input,
  files); source/message/required/tool_name/scope are
  unobserved. Provider_transport build/stream in
  transport_of_provider are scripted, with the built
  request rendered as a descriptor string.
- G331: session_deep mirrors Message.t/Session.t payloads it does not
  observe as a normalized aux descriptor (assistant finish/credential/
  content/cost/tokens/error/retry, agent/model previous, idle outcome,
  compaction status, location switch, skill and shell payloads);
  Session cost/tokens/outcome/busy/idle/viewed/archived/history_cache
  fields are not modeled. All fields session_deep branches on are
  modeled directly.
- G332: Sqlite_store is a scripted host surface: exec SQL is logged
  verbatim (sql_text hex quoting ported), query/query_one results are
  scripted rows, message_seq is a scripted table, and
  instruction_fork_seed is verified by call arguments only (its
  internal SQL is not modeled).
- G333: Snapshot is a scripted host surface: capture/diff results come
  from queues and restore is verified by its argument log; the real
  git-backed capture/diff/restore internals are not modeled. The
  empty-paths diff shortcut (Ok []) is modeled.
- G334: Filesystem probes (Sys.file_exists/is_directory/getcwd and
  Project_id.resolve git reads) are scripted SdFs facts; project ids
  resolve through the project_id crate's pi_resolve with the
  root-commit line injected (the real git rev-list branch is not
  exercised against a live repository).
- G335: Clock and id generators (Message.now_ms, create_id,
  create_session_id, Identifier.ascending) are counters; the
  differential symbolizes generated ids by first-seen order and
  now-derived times as NOW, so successive-touch timestamp equality
  granularity is not verified.
- G336: Host hooks are scripted logs: repl forget/cancel hooks, the
  form event hook (including a scripted raise mode mirroring
  emit_form_event's exception swallow), and the settle-asks
  registration flag. Real bus publication is not modeled.
- G337: pattern_test's grep -qE subprocess is a scripted
  (pattern, value) outcome table; the oracle runs the real grep, so
  table entries are verified against GNU grep -E semantics, but
  unscripted pattern/value pairs default to Invalid.
- G338: The inbox Mutex is a no-op in the single-threaded model;
  concurrent admit/promote interleavings are not modeled.
- G339: Session_store is modeled with no-backend table semantics
  (get/put/find_message_owner/remove over stored rows); backend
  hydration, eviction/LRU and persistence are not modeled, and
  find_message_owner iteration order is only observed as a boolean.
- G340: fork_title's int_of_string overflow is modeled as a raised
  flag (tag 4) rather than a real exception; the max_int+1 wrap is
  copied bug-for-bug. Other copied original quirks: external form
  fields are not added to the earlier-field set, matches_when with a
  missing key is false even for ne, validate_when accepts a Number
  with raw "abc", is_email allows tabs, is_date_time does not
  validate the time part, admit_compaction ignores a busy
  commit_revert error, promote removes text-less items, multiselect
  with no options rejects every item, and NaN passes number minimum
  checks.
- G341: Compaction_exec ports the Compaction planning
  surface it drives locally (estimate/ceiling/output-
  limit math, split_conversation, plan, build_prompt,
  checkpoint text/lists, window_entries, window_history
  non-native path, MD5 entries_fingerprint) pending the
  compaction crate; the port mirrors lib/compaction.ml
  branch-for-branch for the shapes compaction_exec
  reaches. Original quirks copied bug-for-bug: execute
  and admit_compaction mint a fresh id eagerly
  (Option.value ~default:(Message.create_id ())) even
  when an input id is supplied; settle-completed
  concatenates old@added metadata when replacing a
  running compaction message that already carries
  metadata; precompute's cycle_start reads the FIRST
  measured entry's prompt_tokens while start_summary
  anchors on the LAST measured entry; a kept held
  retains its old failures count (the recomputed count
  only lands on a replacement held).
- G342: Session_deep (inbox admission, staged reverts,
  active marks) and Session_store (session table,
  children ordering, message-owner lookup) are local
  in-memory models with the real semantics; sqlite
  persistence and cross-process visibility are not
  modeled. consume_boundary's catch publishes
  Compaction_failed before mark_active false, so a
  publish raise there leaves the deep active mark set
  (copied bug-for-bug); run_trigger takes the held
  before execute and restores it only on a Skipped
  outcome, so an exception loses the held (copied).
- G343: Message.t is projected to the fields
  compaction_exec and the Compaction surface read
  (CeMessage); assistant content projects to its text
  parts, and tool/media payloads ride per-id
  message_to_text/estimate_entry script overrides over
  defaults mirroring the real branches for this
  crate's message shapes. User files/agents/skills
  parts and assistant tool states are not represented
  structurally.
- G344: flatten_and_drop_oldest pops a script queue
  (transcript text is injected, not computed), the
  native window decode is a per-checkpoint script of
  messages, and dedupe_tool_calls is the identity;
  checkpoint lists rendering is ported faithfully.
- G345: OCaml exceptions ride the CeWorld exn field
  holding Printexc.to_string wording; only Failure
  payloads are modeled (publish/persist/call raises),
  and re-raise points return the path's Skipped/false
  outcome with the exn recorded, mirroring the
  oracle's catch-and-record wrappers.
- G346: Background summary threads run synchronously
  inside start_summary (join order and result/cancel
  visibility preserved, no true concurrency); idle
  timers fire through ce_fire_timers, which re-checks
  archived/model/location/idle_anchor exactly like the
  timer thread body. Timer delay timing itself is not
  modeled.
- G347: The clock (Message.now_ms) and id counter
  (Message.create_id) are injected counters on the
  world; session metadata uses the message Json shape
  and session.revert is read through the deep revert
  table mirror. still_stored physical identity is a
  per-put generation counter.
- G348: int_of_float conversions (prompt_tokens,
  ceiling/cap, shrink targets) clamp/truncate in the
  i64 range; OCaml's out-of-range and NaN results
  (undefined/platform) are not modeled and are avoided
  by the differential.
- G349: utf16_length/utf8 prefix helpers and
  clean/truncate text are local copies pending the
  tui_util crate; invalid UTF-8 advances by lead-byte
  width exactly like the original decoder.
- G350: The ops record's host callbacks (summarize /
  summarize_stream / native_compact / publish /
  persist / clear_media / model_of / limit_of /
  native_of / cache_ttl_of / credential_id_of /
  running_background / system_of / tools_of /
  classify_error / retry_sleep / retry_hook) are
  script tables and queues on the world, including
  re-entrant call effects (wake/auto/overflow, store
  swap/remove, background-set replacement) and
  publish/persist raise points.
## G351. Goal canonical crate alongside goal_wire mirror (batch Y)

lib/goal.ml is now ported canonically as sla/crates/goal
(Goal* shapes, templates verbatim, updated_at as f64 bits per
G6). goal_wire still carries its Gw* mirror of the same pure
layer from batch S; rewiring goal_wire onto the goal crate is
left to the merge/fix round (both are differentially pinned to
lib/goal.ml behavior).

## G352. Openapi_snapshot data face lives in openapi crate (batch Y)

sla/crates/openapi_snapshot re-exports the mechanically
extracted data face from
sla/crates/openapi/src/openapi_snapshot_face.sla (batch Q).
Moving the face file into this crate and rewiring openapi
onto it is left to the merge/fix round; payload identity is
pinned by FNV-1a over the full base64 text on both sides.

## G353 blob_store host face (batch Y)
Filesystem + sqlite + wall clock + Identifier randomness are
modeled as BsWorld in the SLA port (files map with modes,
rows, blob_ref_v2 refs, released set, injected now/id
counter, dir_is_file and fail_exec fault switches). The
oracle runs the real lib/blob_store.ml over a temp dir with
stub Sqlite_store (in-memory parser for exactly the statement
shapes blob_store generates, CAST(x'..' AS TEXT) sql_text
form), stub Message.Identifier.descending (fixed timestamp
1700000000000 + counter, base62 tail formula mirrored in
SLA), extracted Provider_bedrock sha256 face, real Json/Mime.
mkdir_p tolerates an existing non-directory path, so a stage
against a file-as-dir still consumes an id before write_part
fails ENOTDIR -- modeled. release's 5s reclaim thread is
modeled as register + flush_released/reclaim; transaction
rollback on publish failure is modeled by ordering (row
insert is the last fallible step before publish, publish
failure after insert is not injected). OS error texts are
canonicalized to the "Could not store blob(s) <id|hash>:"
prefix on both sides.

## G354 video_generation host face (batch Y)
The service's host faces are modeled in VgWorld: the
blob_store world (G353), the kv map (Vec of entries, scan
sorted by key), the leader lease (owner/until, claimable
when absent, same owner, or expired), the checking set
(newline-joined id list), and scripted provider callbacks:
status/download queues consumed FIFO, plus keyed statuses
that answer per job id without consumption (mirroring the
oracle's id-keyed tick callbacks so thread scheduling
cannot swap them). The clock is the explicit now argument
the original entry points already take. tick runs checks
inline instead of forking a thread per job; the observable
record state after the tick is the same. start_polling's
loop is modeled by poll_flags plus explicit tick calls;
retry_delay_s is accepted and ignored (delays are
unobservable in record state). cancel's threaded callback
is recorded as a canonical event; the differential sorts
events before printing because the original's cancel
callback order is thread-racy. Filename.extension's "." /
".." basename special case is modeled in the posix branch.

## G355 provider_meta dependency face (batch Y)
provider_meta's dependencies provider_openai,
provider_responses, provider_anthropic, turn, stream,
ai_freeform, provider_error and ai_core are not ported
yet, so their faces are mirrored locally in the
provider_meta crate (per G112): request/message/part
models (PmMessage/PmAnthMessage with kind+flags packing,
requests split into core + opts parts threaded in
parallel), the three body builders (chat, responses,
messages) with cache-policy and media lowering, the
freeform custom-tool face over JsonT, the error
classifier with its regex engine (gateway label
extraction hand-written), the stream JSON parser and
SSE framing, the turn event model (PmEvent kinds), and
the responses/meta/anthropic stream parsers. failwith
paths are modeled as PmRes kind=1 Failure values. The
process-global responses mint counter is threaded as an
explicit &i64 through parser construction. PmError
carries no http response (the original classify path
never sets one). Namespace tool entries are not
mirrored (unreachable from provider_meta's own face).
When the dependency crates land, rewire to them and
rerun the differential.

## AE4-credential_chain-1 host face (batch AE4)
credential_chain's host faces are injected through CcWorld:
getenv pairs, file contents (has=false models a read
failure, including read of a directory), directory listings
(ok=false models Sys.readdir raising; entry order is the
injected order, where the oracle's real readdir order is
filesystem-dependent -- the SSO cache scan result is
order-independent in the differential because exactly one
cache file matches), scripted Http_engine.request outcomes
(Error message, or collected raw/stderr/exited0), scripted
process outcomes (WEXITED 0 / other status / Unix_error
message), the clock (now_sec for Unix.time and
datetime_now's gmtime), and modeled temp files
(/tmp/opencode-cred-<n>.tmp, content recorded, removal
counted; the oracle verifies the real 0o600 mode and
removal). Popping an empty queue yields Error "" for both
http and run. The Http_engine deadline argument
(gettimeofday + timeout) is not recorded; the timeout
itself is observable in the curl argv (--max-time) and is
compared there. Http/run call logs are compared grouped
(http lines, then run lines), not interleaved.

## AE4-credential_chain-2 signing face (batch AE4)
Provider_bedrock.sign_request (with sha256_raw/hex,
hmac_sha256, split_url, uri_encode, canonical_query) is
ported locally in the credential_chain crate, since
provider_bedrock is not a ported crate yet; the oracle
compiles the verbatim extract. Pure sign_request cases
compare headers byte-exactly (including signature);
assume-role flow cases canonicalize the wall-clock
datetime, scope date and signature in the http log
because the oracle signs with real time while the SLA
world clock is fixed. When provider_bedrock lands, rewire
to it and rerun the differential.

## AE4-credential_chain-3 process/JWT face (batch AE4)
run's pipe/thread plumbing is modeled by the scripted
outcome; the oracle really executes /bin/sh
credential_process commands (recording the canonical run
line through the command itself) and a fake openssl on
PATH that records argv/stdin/key-file and prints fixed
signature bytes, so argv, stdin, key content/mode/removal
and exit-status handling are compared, while a real RSA
signature is not. The JWT signing input is compared via
its decoded header (exact) and claims (iss/scope/aud and
exp-iat=3600); the absolute iat/exp and the assertion in
the token POST body are canonicalized because the oracle
uses real time. write_temp failure modes (temp_file /
openfile raising) are not modeled; the original lets them
propagate.
## AE4-fuzzy-1 go callback injection (AE4)

lib/fuzzy.ml's `go` is polymorphic over targets with
`keys`/`score_fn` closures. The SLA port injects keys as
data (Vec<Vec<FzKeyOpt>>, one inner Vec per target) and
score_fn as a scripted kind (0..11, documented at
fz_score_fn_apply) plus an f64 parameter; fz_go returns
the matching indexes and a log of every score_fn call
(per-key normalized scores, combined score, target index)
so the callback's observable inputs are pinned by the
differential. Arbitrary user closures are not modeled;
callers with a new score_fn shape add a kind (and the
oracle closure) or compute from the returned call log
inputs. Target identity beyond its key list and index is
not modeled, matching everything `go` itself observes.

## AE4-fuzzy-2 normalize/denormalize transcendental ulp (AE4)

normalize/denormalize call C libm exp/log/pow through
OCaml in the original and the x87 sa_math_exp/log/pow
externs in SLA (same choice as the mini_service mirror).
The two can differ by a few ulp: normalize(-408.0) is
bits 4603161692354151789 in OCaml and 4603161692354151792
in SLA (correctly rounded is ...790, so neither side is
exact). Raw algorithm scores (single/spaces/algorithm,
heap order) are exact IEEE arithmetic and print as exact
bits in the differential; normalized/denormalized values
print quantized to 1e-12 (relative for large magnitudes).
A threshold or heap comparison landing exactly inside
that ulp window could in principle flip versus the
original; no corpus case does.

## AE4-fuzzy-3 raise sites become panics (AE4)

encode_cp on a codepoint whose Char.chr byte is out of
range and decode outside the string raise
Invalid_argument in the original; the port panics
(9401/9402) with no message. find_sub with a negative
`from`, and single/spaces on hand-built unit/next arrays
that violate the prepared shapes (next entries pointing
outside the target, partial shorter than the word count),
index out of bounds in both implementations but are not
differentially covered; the harness covers prepared
shapes plus well-formed raw arrays.

## AE4-fuzzy-4 representation threading (AE4)

Word searches keep only their lower units (the only field
algorithmSpaces reads; the original word records carry
bitflags 0 / contains_space false / spaces []). The heap
capacity is explicit (cap) mirroring the items array
length and doubling growth. Mutable partial arrays thread
by value: fz_spaces/fz_algorithm return the updated
partial, heap operations take and return FzHeap.
encode_cp returns the encoded chunk Str instead of
appending to a Buffer. remove_accents binary-searches the
fuzzy_accents packed table data directly instead of
materializing its Vec table per call (the original probes
the global fold array; rebuilding Vecs per call leaks
arena memory in proportion to call count) -- behavior is
pinned by the corpus remove_accents/lower_units,
locale_compare_base and single_score lines.

## AE4-fuzzy-5 pre-existing fuzzy mirrors (AE4)

mini_service (ms_fz_*) and worktree_wire still carry
their local fuzzysort mirrors from before this crate
existed. Rewiring them onto sla/crates/fuzzy is left to
the merge/fix round; both mirrors and this crate are
differentially pinned to lib/fuzzy.ml behavior.
## AE4-shell_analysis-1. Host faces injected (passwd / environment)

lib/shell_analysis.ml reads /etc/passwd in passwd_homes
(~user expansion) and the process environment via
Sys.getenv_opt in ps_replace_env ($env:NAME). The SLA port
takes both as SaHost { passwd, env } pair tables: passwd
rows in file order (lookup from the end, matching the
original's cons order; an unreadable file is the empty
table), env first-match like getenv. The differential
runner harvests the real /etc/passwd and the exported
test variables and injects the same tables into the
harness, so both sides observe identical host facts.

## AE4-shell_analysis-2. Permission.wildcard_match via managed_policy

parse_powershell's save-pattern check calls
Permission.wildcard_match (ignore_case=false). The port
reuses the managed_policy crate's mp_wildcard_match,
ported from the same lib/permission.ml Wildcard.match
section; the oracle compiles that section verbatim as
oracle_src/permission.ml. No other Permission surface is
used.

## AE4-shell_analysis-3. Exceptions and closure state as flags/structs

Opaque_exn / Ps_opaque become an opaque flag + reason on
the scanner state (POSIX) / budget holder (PowerShell);
Ps_continue / Ps_break become the step function's return
code; the ps_scan_list closure refs become the SaPsState
struct and its finish_word/finish_command functions;
Hashtbl skipped-index sets become Vec<i64> membership
lists. Variants are bool-tagged structs, int options are
has_<f> + <f> pairs, clause/hash/indexable are i64 codes
documented at the PowerShell section head. Observable
results (commands, words, raw_words, word_ends,
statement_head, declaration, redirect fields, opaque
reasons, parse/requests output) are unchanged.

## AE4-shell_analysis-4. POSIX half first ported inside tool_bash

The POSIX scanner/parse/requests were first ported inside
tool_bash (G285, PowerShell unreachable there). This
crate carries that port canonically (renamed sa_*,
extended with word_ends/statement_head, scan_statement
split for the fn-size guard) plus the full PowerShell
scanner and parse branch. tool_bash still carries its
mirror; rewiring it onto this crate is left to the
merge/fix round, as with goal/goal_wire (G351). Both are
differentially pinned to lib/shell_analysis.ml behavior
for the POSIX surface.

## AE4-shell_analysis-5. Differential coverage limits

The differential (1507 cases + generated-input specials,
3888 lines, whole and object mode) covers scan,
scan_powershell, parse (both shells, home/shell/cwd
variants), requests (once/deny variants), shell_name /
is_powershell_shell, and the prefix/is_static_word/
normalize_path/resolve_path/contains/ps_contains_sub/
unverifiable_message/trim helpers, including the inputs
of test/test_shell_analysis.ml and test/test_powershell.ml.
Not differentially forced: budget exhaustion at exactly
the boundary value (a here-string sub-expression storm
past the budget is covered), passwd rows whose home
contains ';' or '=' (the runner's spec encoding), and
environment values containing ';' (same encoding). The
port's own logic for those paths is the same code the
covered cases exercise.
## G356. libm exp/log/pow via double-double series (AE3 tui_dialog)

Fuzzysort normalize/denormalize call libm exp, log and pow,
which glibc rounds correctly. The port computes all three in
Dekker double-double precision (~106 bits): log by argument
reduction to [sqrt(2)/2, sqrt(2)) plus an atanh series, exp by
ln2 range reduction plus a Taylor series, pow as exp(y*log x),
each rounded once at the end. Differentially bit-exact on the
fuzzy score surface; a theoretical midpoint case within the
series truncation (~1e-32 relative) could still round one ulp
off libm.
## G360. Http_server trim/handler face mirrored locally (AE3 service)

http_server is ported in a parallel batch; service mirrors the
needed face locally (svc_trim copied from Http_server.trim;
request/response handling goes through the scripted handler
queue and svc_accept_one instead of Http_server.listen/accept/
parse_request). Reconcile with the http_server crate when it
lands.

## G361. Scripted Unix/Sys world SvcWorld with raise-flag exceptions (AE3 service)

All Unix filesystem/process/signal/clock/random and Sys
getenv/file_exists/remove/temp_file effects run against the
SvcWorld scripted world (SoA FS/fd/process/server tables,
integer-ms clock, formula rng) mirroring the oracle Host stub
line for line. OCaml exceptions (Unix_error, Failure, Sys_error,
Invalid_argument, Not_found, Exit) become a raise flag
(raised/raise_kind/raise_text/raise_err) checked at the same
points the OCaml code catches them.

## G362. Http_engine split_head closure quirk mirrored (AE3 service)

svc_split_head reproduces lib/http_engine.ml split_head
exactly, including its closure quirk: find_header_end closes
over the original raw while the 1xx/CONNECT recursion slices
the body by the original offset, raising Invalid_argument
("String.sub / Bytes.sub") when 2*(index+sep) exceeds the raw
length and otherwise slicing at the wrong offset. The https
path itself is the scripted queue (svc_host_https) standing in
for Http_engine.request/curl.

## G363. Global_paths.current/paths injected as SvcPaths (AE3 service)

Global_paths.current() and path joins are injected: SvcPaths
carries only state/config roots and svc_join mirrors
Global_paths.join; world.gp_state/gp_config stand in for
Global_paths.current. svc_default_channel mirrors
Global_paths.default_channel ("local").

## G364. Local JSON parser for error text; as_int/int_of_string_opt mirrors (AE3 service)

read_config_file's parse errors must match lib/json.ml
fail_at messages and line/column offsets exactly, so service
carries a local iterative JSON parser (svc_json_parse)
reproducing those messages, while value printing/dedup/find
reuse the json crate. svc_json_as_int mirrors Json.as_int
(|f| < 2^53 and integral) over jsone_parse_number_bits;
svc_int_of_string_opt mirrors the OCaml int_of_string_opt
grammar (sign, 0x/0o/0b, first digit required, underscores,
63-bit range). json.sla is unmodified.

## G365. Callbacks as scripted world rules (AE3 service)

ensure's on_start announce, get/set/unset's stop_service, the
CORS handler, interfaces enumeration, should_stop polling and
process-env reads are scripted SvcWorld rules (on_start flag,
stop_service log, handler queue, interfaces list/raise flag,
should_stop_after counter, env table) instead of real
closures; observable call order and results match the oracle.

## G366. Process-table semantics: polls-based exit, blocking waitpid modelled (AE3 service)

Child exits are polls-based (exit_after_polls on kill 0 /
waitpid WNOHANG); WSTOPPED is unreachable under WNOHANG as in
OCaml. Blocking waitpid in contender_finished/standalone
paths is modelled by the same poll loop the oracle Host uses,
advancing the scripted clock by poll intervals; no real
processes or sleeps run in the differential.

## G367. Clock/rng determinism (AE3 service)

Unix.gettimeofday becomes an integer-ms clock starting at
1700000000000 advanced only by scripted sleep/select steps;
random_bytes is the deterministic formula
(seed + pos*37 + (pos/8)*11 + (pos%8)*3) % 256 shared with the
oracle Host, so password/route/uuid/SHA1 outputs are
reproducible. Unix.error_message texts are the glibc strerror
table for the exercised errno names.

## G368. Spawn stderr/temp-file modelling (AE3 service)

spawn_contender/start_standalone stderr redirection is modelled
by temp_file in the scripted FS (opencode-service-stderr-
prefix, pid-suffixed counters) with scripted exit stderr
written at exit; the 8192-byte tail read, trim and status
string formation match service.ml. create_process environment
construction (process_env filter, XDG overrides, password
pass-through) is logged identically.

## G369. run_serve accept scripting; no real sockets (AE3 service)

run_serve's accept loop runs on the scripted accept queue
(svc_accept_one) reproducing the oracle Http_server stub's
accept log line (method/path/headers/route/params/password/
resp) and the 5s registration-ownership re-check on the
scripted clock; listen_serve's bind scan (explicit port,
EADDRINUSE, 4096-port scan from the channel default) runs on
the scripted bound-port table. No real sockets are opened.
## G357. Textual @import has no namespacing: stream/ai_freeform helper collision (AE3 provider_openai)

- Construct: importing both the stream crate and the
  ai_freeform crate into one SLA unit.
- Repro: both crates define a top-level helper `u64_bitlen`;
  textual @import splices definitions into one namespace, so
  co-importing them collides and the unit does not compile.
- Expected: per-crate namespacing (or collision-free helper
  naming) so any two crates can be co-imported.
- Workaround: provider_openai mirrors the two Stream surfaces
  it uses locally (Stream.Json.parse_opt as a minimal
  Message.json decoder, and parse_all with the default
  terminal predicate, include_done=true, no event filter),
  differentially covered against the real lib/stream.ml in
  the oracle. Behavior is unaffected.

## G358. Vec<u8> elements occupy 8-byte slots: large byte buffers cost 8x arena (AE3 provider_openai)

- Construct: building a large Str byte-by-byte through a
  Vec<u8> (the 64MiB SSE framing cases).
- Repro: SA Vec storage uses one 8-byte slot per element
  regardless of element type (push growth allocates cap*8
  bytes), so a 64MiB Vec<u8> buffer is 512MiB of arena and
  its doubling reallocations bump ~1GiB, exhausting the
  2.1GiB SA_HEAP arena before the case runs.
- Expected: packed byte storage for Vec<u8> (or a Str builder
  with amortized append), making large byte buffers cost
  their byte length.
- Workaround: the harness builds large strings by str_cat
  doubling from a 64KiB chunk (h_repeat_byte); src byte
  buffers stay small. Behavior is unaffected.

## G359. PoMessage parts/calls stored Json-encoded, PoRequest split (AE3 provider_openai, G9 pressure)

- Construct: Vec<PoMessage> pushes and by-value PoRequest
  aggregates in the provider_openai port.
- Repro: under G9, a Vec<PoMessage> push inlined ~5500
  instructions of deep-copy machinery for the natural
  aggregate (parts/tool_calls/reasoning_parts Vecs), and the
  25-field PoRequest aggregate pushed body/cache functions
  over the 5000 limit.
- Expected: shared deep-copy helpers (G9) or Box.
- Workaround: PoMessage stores parts/tool_calls/
  reasoning_parts as one Json-encoded `encoded` field
  (Obj{p,c,r}) with encode/decode accessors, and PoRequest
  is split into PoRequestCore/PoRequestTools/PoRequestMisc/
  PoSampling/PoCacheOpts/PoGroqOpts passed as separate
  parameters. Behavior is unaffected; only code shape is
  constrained.
## G384. defect refs from a deterministic counter (AE3 http_server)

new_defect_ref reads /dev/urandom in the OCaml original; the
SLA port derives err_%08x from a per-host counter
((n * 2654435761) & 0xffffffff). The differential runner
normalizes err_[0-9a-f]{8} on both sides; ref uniqueness and
format are covered, randomness is not.

## G385. serve accept loop bounded by the scripted queue (AE3 http_server)

serve's unbounded accept loop (thread per connection) runs
over the host's scripted accept queue and stops when it is
exhausted; connections are handled sequentially. Accept-error
and per-connection control flow match; real blocking accept
and thread scheduling are not modeled.

## G386. gzip subprocess modeled as stored-block gzip (AE3 http_server)

gzip_body spawns the gzip binary in the original. The port
computes deterministic stored-block gzip bytes locally
(<=65535-byte stored blocks, CRC32, ISIZE) and scripts the
which/spawn/exit-failure outcomes as host modes. The oracle
runs the real http_server.ml against an identical
stored-block gzip script, so accept/compress decisions,
headers and failure fallbacks are differentially covered;
real gzip compression ratios and byte output of the system
gzip are not.

## G387. socket fd surface as virtual-clock script queues (AE3 http_server)

Unix socket read/write/select are modeled per fd as timed
event queues (data chunks capped at 16384 bytes, eof,
100-continue-gated data) against a virtual millisecond
clock, plus a write-failure flag for EPIPE and a leftover
table. The oracle exercises the real socketpair surface,
including the real 60s headers timeout; the 300s body
timeout shares the same read_more mechanism but is only
covered virtually on the SLA side. Real socket long-runs
are excluded from the differential by design.

## G388. listen resolution and bind scripted (AE3 http_server)

listen's getaddrinfo/bind/listen are host rules mapping host
names to bound ports or Unix_error message strings
("Cannot assign requested address", "Address already in
use"). The oracle runs the real loopback listen surface;
message strings come from the host libc there and are
scripted verbatim on the SLA side.

## G389. handler and upgrade callbacks scripted (AE3 http_server)

The handler callback becomes per-operation host rules
(respond / Failure / Sys_error / Unix_error EPIPE) with
causes in Printexc.to_string form, and the upgrade hook
becomes scripted modes (pass / take over / raise); both
record call logs. The oracle installs real callbacks with
the identical rule model, so routing, defect, storage and
encode-failure paths are differentially covered.

## G390. filesystem, env and executable surface scripted (AE3 http_server)

Web disk roots resolve against a scripted file table
(stat kinds: missing / file / directory, prefix-directory
rule, read contents), OPENCODE_WEB_DIR is a host field,
and Sys.executable_name / Sys.argv.(0) / cwd are injected
strings. The oracle runs the real filesystem surface under
a temp root; fs errors beyond the modeled stat kinds are
not covered.

## G391. wall clock injected as a formatted date (AE3 http_server)

render_response's date header takes a host-provided
preformatted GMT string instead of Unix.gmtime/strftime.
The oracle emits the real date and the runner normalizes
date lines on both sides; date formatting itself is not
computed in this crate.

## G392. Openapi/Web_bundle/Global_paths/Which_util as host data (AE3 http_server)

The Openapi document/shell, Web_bundle asset lists
(plain and brotli), Global_paths.bin and the Which_util
gzip path are host-provided values instead of linked
modules; Provider_bedrock's sha256 comes from the
server_auth crate helpers. The oracle links same-face
stubs (Provider_bedrock crypto extracted verbatim), so
OpenAPI generation, web asset serving and CSP hashing are
differentially covered.

## G393. thread/mutex surface as plain host state (AE3 http_server)

The server_port mutex, stream counter and per-connection
threads are plain host fields; handling is sequential.
Observable ordering of port/stream/defect state matches;
concurrent interleavings are not modeled.
## G370. provider_transport host faces injected (AE3)

Unix/Thread/Mutex/Condition/Queue, subprocess pipes, select
timing, Random entropy and the resident sqrequest host process
have no SLA host equivalent here. PtWorld scripts the same
facts the oracle scripts against the real OCaml: virtual clock
advanced by poll delays, spawn poll steps (Data/Eof/Again/
Failed + exit status + stderr), pool host frame bytes with
arrival gating and an EOF marker, env values, Sqrequest
mode/find, Debug_log recording, compression outcome and
Simulated_provider outcome. OCaml Random is ported exactly
(lagged-Fibonacci state, MD5 seed expansion) so trace headers
match bit for bit under Random.init 42. TODO(G370) in
provider_transport.sla header.

## G371. parse_http_date computed as UTC epoch (AE3)

The OCaml mktime/gmtime correction cancels the local offset;
the SLA port computes the UTC epoch arithmetically
(civil-from-days with mktime-style overflow normalization).
DST-gap local times, where mktime normalization would shift
the result, are not modeled; the differential runs TZ=UTC.
TODO(G371) in provider_transport.sla.

## G372. Request_encoding.compress scripted (AE3)

prepare_request's compression outcome (gzip/zstd subprocess
success or failure) is a scripted world fact with the
deterministic ENC<enc>: transform both sides share; the real
compressor byte output and the >2MiB gzip level switch are
not modeled. TODO(G372) in provider_transport.sla.

## G373. Provider parser step/finish scripted (AE3)

Provider_openai / Provider_anthropic parser step and
finish_events are scripted by payload prefix (ERR: error,
[DONE] finished, otherwise one ev: event) identically in the
oracle stubs and the SLA port; the real protocol parsers are
their own crates' surface. stream_openai/stream_anthropic
settlement (body attachment, with_http, finish handling) is
ported exactly. TODO(G373) in provider_transport.sla.
## G374. Notty image/render grid model (AE3 tui_notty)

Notty.I is modeled as an observable cell grid (text, packed
fg/bg, style bitmask, continuation/void flags) with crop via
render offsets, hcat/vcat void padding, absolute-SGR run
rendering ending each row with reset + ESC[K, and dumb
rendering as plain text. Cell widths follow Tui_util.cp_width
per code point; zero-width code points attach to the previous
cell unless it is a wide continuation. The oracle stub
(notty.ml) implements the same model, so the differential
pins tui_notty's use of the surface, not Notty's internals
(e.g. Notty's own SGR delta encoding and image tree sharing
are not reproduced).

## G375. Unescape legacy decoder model (AE3 tui_notty)

Notty.Unescape is mirrored as a byte filter with the same
observable event stream: CR/LF/BS/DEL/NUL mappings, lone ESC
as immediate Escape, meta prefixing, CSI letter/tilde tables,
SGR and X10 mouse, bracketed paste toggling, CSI-u skipping,
NeedMore on incomplete sequences, U+FFFD on invalid UTF-8,
and End returned exactly once after EOF. The oracle stub
implements the identical model; real Notty's internal
buffering (e.g. ESC disambiguation timing) is not modeled.

## G376. Tui / Tui_dialog / Session scripted host (AE3 tui_notty)

Tui, Tui_dialog and Session are scripted same-face hosts on
both sides (step/global_step queues, render line scripts,
create/step/render logs). Tui_dialog's internals are ported
by the parallel AE3 batch; this crate mirrors only the
surface tui_notty calls (make_state, step, global_step,
command_palette, render, key constructors and show helpers).
Tui.text_width is the real Tui_util.string_width on both
sides.

## G377. env / clock / stdin / stdout / termios scripted host (AE3 tui_notty)

Sys.getenv_opt reads a scripted env table (cleared = empty
string, verified equivalent to unset for every use in
tui_notty); stdout writes append to a capture buffer with
scripted short writes (write_all's partial-write loop is
byte-equivalent; individual Unix.write call counts are not
observable through the real oracle's fd capture either);
termios get/set is modeled by icrnl/inlcr/igncr flags with
scripted tcget/tcset failures; the clock is an injected
millisecond counter. The oracle uses real Unix/Sys on pipes
and a pty, so host-visible bytes and flag transitions are
pinned, not syscall counts.

## G378. C term-restore externals + at_exit simulation (AE3 tui_notty)

ocaml_term_restore_install / ocaml_term_restore_set_active
are modeled by a scripted clog (install:<seq>, active:0|1)
with scripted failures; the oracle links real C stubs with
the same log/failure surface. at_exit is simulated by an
explicit fire_at_exit on the SLA side and by a real
process exit in a separate oracle run (create_term then
exit 0), comparing captured stdout and the C log. Signal
handler behavior of the real C code is out of scope.

## G379. line/dim cache eviction order (AE3 tui_notty)

image_of_line and dim caches evict in insertion order
instead of Hashtbl iteration order. Eviction choice is
output-transparent (a miss recomputes the same image), and
the differential covers cache hits across repeated lines;
only timing, not bytes, can differ.

## G380. leader float timestamp as integer ms (AE3 tui_notty)

Tui_dialog's Leader_pending carries a float timestamp in
OCaml; the SLA mirror carries integer milliseconds. The
oracle stub prints it as pending:<ms> via
int_of_float (at *. 1000.), and scripted timestamps are
whole milliseconds, so no observable difference arises for
the covered values; sub-millisecond float rounding is not
modeled.

## G381. reader select/read/clock scripting (AE3 tui_notty)

The input reader's select/read loop runs against a scripted
select outcome queue (timeout / readable / EINTR-with-winch)
and a scripted read-chunk queue on the SLA side, against
real pipes, SIGALRM/setitimer and Winch.fire on the oracle
side. EINTR is scripted rather than signal-delivered; the
observable event sequence (resize priority, partial-CSI
pending, EOF End) is pinned by the differential.

## G382. Tui_util width mirrors with generated tables (AE3 tui_notty)

Tui_util is compiled for real in the oracle and mirrored in
SLA: strict UTF-8 decode, sanitize, codepoints, grapheme
segmentation (GB rules incl. jamo classes, virama list,
emoji ZWJ), cp_width/grapheme_width/string_width with the
printable-ASCII fast path. The Unicode range tables
(extend, spacing_mark, prepend, extended_pictographic,
wide) are generated from lib/tui_util.ml into allocation-
free range-check functions; values are identical, lookup
strategy differs.

## G383. run re-raise as raised field (AE3 tui_notty)

run's exception path (cleanup then re-raise) surfaces as a
raised message field on the SLA result instead of an actual
raise; cleanup order and captured output are identical.
Notty.I.string's invalid-UTF-8 raise is unreachable behind
sanitize_segment on both sides and is not modeled.

## AD4. aisdk_native build-asm emit cost (batch AD)

The merge SA (ocaml-sci-merge main.exe) emit is quadratic in
function size: protocol harness 18.7k insts emits in 8.6s
(SA_NO_INLINE=1) vs 39s default; this crate's unit is ~400k
insts in ~380 functions (JsonT/Str struct copies expand each
SLA function to 1-5k SA insts; sum of squares 37x protocol),
so build-asm needs ~350s CPU (measured user time at a 1400s
wall timeout under multi-worker CPU contention) and the
runner caps that step at 1800s with SA_NO_INLINE=1
(semantics-preserving, ~4.6x emit cut). Old batch runners
used bear-bin SA, whose emit was far faster; if a fast SA
returns, drop both the env var and the long cap.
## AD4. Collapsed dependency type shapes in provider_alibaba mirrors (batch AD)

Stub shapes are verbatim only where Alibaba reaches them:
`Provider_openai.tool.freeform` is `string option`,
`error.http` is `string option`, `Ai_core.Media.asset.source`
is collapsed to its tag string, and the
`Provider_responses` request/options surface is the subset
Alibaba constructs (provider/model/system/messages/tools/
tool_choice/max_output_tokens/temperature plus
store/reasoning_effort/service_tier). Fields Alibaba never
reads are not modeled; widening them is part of replacing
the mirrors with the real protocol crates (AD1).
## AD4. generation bn_shl carry widened to u64 (batch AD)

build-asm (ocaml-sci-merge, 2026-12-20) rejects the generation
crate's bn_shl: the u32 carry initialized from a literal and
reassigned in the loop merges i64/u32 tracked types at the
(carry as u64) zext ("zext lhs tracked types conflict at branch
merge (u32/i64)"). carry is now u64 (value stays < 2^32, push
casts back to u32); semantics unchanged. This blocks every crate
importing generation via free_models, not just catalog_fetch.

## AD4 provider_zai_venice: classify face only

`Provider_openai.classify` (full provider-error classification)
is not ported. Both sides set only `message`,
`problem = "unknown"` and `body = raw_body`, mirroring what the
Venice call site supplies (`~message`, `~raw_body`); all other
error fields are None. Error-message construction from the
payload (including issues/path formatting) is differentially
pinned; classification beyond the unknown face is not covered.

## AD4. visible_options fuzzy-filter branch not mirrored (batch AD, tui_dialogs)

tui_dialogs-created states always have filter="" and this
module has no step function mutating it, so the Fuzzy.go
branches of visible_options are unreachable here and not
mirrored; td_visible_options with filter!="" returns the
ordered enabled list. The oracle stub keeps the real fuzzy
branch (real fuzzy.ml) but the harness never reaches it.

## AD4. base64/sha256 faces (batch AD, prompt_attach)

Tui_effects.base64 / Mime.base64_decode are mirrored locally
as pa_base64 / pa_base64_decode (verbatim algorithms) instead
of importing the whole tui_effects/mime crates;
Provider_bedrock.sha256_hex the shared_cache sha256_util face.
Oracle stubs are verbatim extractions. Json.t is the json
crate JsonT face (json_find/jsonm_parse/jsonm_to_string;
json.sla unchanged) and Message.json the message crate Json
face.

## AD4-acp-1. Host injection and callback modeling

Host effects are injected through AcHost/AcServer: virtual
filesystem (readable + contents per path), cwd, scripted
clock, generated-id counter, in-memory session store (the
session_store stub semantics), catalog/config/turn/steer/
cancel/persist seams as scripted rules + logs, request_client
as a script queue or the stdio input queue, db message_seq
table + repl_fork log. Callbacks have no closures in SLA:
turn/emit/catalog/config_options/steer/cancel/persist/
request_client are scripted state on AcServer plus logs;
ac_turn_dispatch interprets AcTurnRule entries. Threads are
synchronous: serve_stdio processes lines in order, a
server->client request scans the remaining input for its
response and queues interleaved messages (the reader-thread
routing, serialized); mutexes are no-ops; the dispatch sink
is single-current state. Concurrent ordering beyond the
pinned oracle order may differ from the original.

## AD4-acp-2. Representation mirrors

Json.t -> JsonT (json crate, json.sla unchanged).
Message.json -> AcMsgJson (floats as u64 IEEE bits).
Catalog_fetch.base64_decode, Tool_patch.parse/derive and
Tool_edit.file_diff/codepoints/normalize_codepoint are local
verbatim mirrors (ac_tp_*/ac_te_*); the oracle stubs carry
the same extractions, so those surfaces are pinned against
the extraction, not the full original modules. Generated
ses_/msg_ ids and ISO timestamps are scrubbed in both
outputs; the oracle fixture tree is /tmp/acp_fixture and the
harness mirrors it into AcHost.

## AD4-acp-3. Verification state (WIP, not PASS)

Oracle: 717 lines, two runs byte-identical. dump-sa: passes
(unit 2,204,792 SA lines / 82,668,556 bytes after the h_init
fix below). Interp leg (crate limits of AD4-acp-4:
--fn-size-error 150000, SA_MAX_SOURCE_BYTES=536870912,
self-check only): first 76 lines byte-identical to the
oracle, then PANIC code=108 call stack overflow at the init
cases (interp depth cap 1024). Located 2026-12-21: not a
deepcopy chain and not acp.sla recursion -- the harness
wrapper h_init unconditionally called itself
(`return h_init(version, params);`, tests/acp_harness.sla)
instead of ac_initialize_result, so init.empty recursed to
the depth cap before printing. Fixed to
`ac_initialize_result(version, &params)`; the duplicate
h_init_cases() call in h_run_pure (h_pure2 already runs it,
oracle order init -> auth -> is_abs) was also removed.
Post-fix interp: 79/717 lines byte-identical within the
120s step budget (init.empty/terminal_true/terminal_obj now
print and match), then timeout -- each init case costs
~30s of interp time on the wide-struct copy expansion, so
the interp leg cannot cover 717 lines in budget; that is
copy-expansion cost, not depth. Remaining self/mutual
recursion in the unit call graph is data-depth only
(json clone/write, __sla_deepcopy_*, ac_msg_clone). JS leg:
unit exceeds the 64MB source cap; with the cap raised
build-js OOMs. Native leg not run (bear SA rerun pending,
same crate limits per AD4-acp-4).

## AD4-acp-4. Fn-size guard: crate-level raise (relay 74991)

Xiaomao ruling relay 74991: crate-level fn-size raise is
allowed for acp (run script / crate config carry the raise,
value + 103-function list recorded here, self-check and
rerun use the same limits); representation rework is
deferred, not done in this batch.

Raise: --fn-size-error 150000 (max h_history_messages
119210, ~26% headroom) and SA_MAX_SOURCE_BYTES=536870912
(unit 82,668,556 bytes over the 64MiB cap). Carried in
tests/run_acp_objdiff.sh (FN_SIZE_ERROR / SA_MAX_SOURCE_BYTES
defaults, applied to runtime + chunk build-asm) and
crate.toml (fn_size_error / sa_max_source_bytes). Self-check
legs (interp run of acp_unit.sa) and the bear-SA native
rerun must use exactly these values; at the default guard
every leg hard-fails with FnSizeLimitExceeded.

The dumped unit (591 functions) has 103 functions over the
5000-instruction guard (80 ac_* in acp.sla, 23 h_* in the
harness; median over-limit 13518), although every SLA
function is <=188 lines. The expansion is struct-copy
lowering over flattened wide structs (AcTpReplacement 70
fields, AcStructured 54, AcCatalogEntry 49): each
construction/copy expands field-by-field. Counts below are
referee flattened instructions (fn-size-guard warnings,
2026-12-21 re-dump; supersedes the earlier +1 counts),
descending; evidence copy
~/workspace/v_extends/ococ-ad4/acp/acp_fn_size_over5000.txt:

h_history_messages 119210, h_pure1 74931, ac_config_options_of 42690
ac_turn_dispatch 40012, ac_fork_session 39908, ac_new_session 35758
ac_initialize_result 34201, ac_list_sessions 30289
ac_store_create 29964, ac_dispatch 29757, h_seed 29730
ac_request_client 29407, ac_set_config_option 27742
ac_store_remove 27466, ac_get_existing 26290, h_catalog_scenarios 24882
ac_prompt 24320, ac_session_add_message 23827, ac_set_mode 23822
ac_replay_compaction 22490, h_replay_cases 22234, ac_steer 21829
h_prompt_cases3 21807, ac_serve_stdio 21785, ac_clone_content 20917
ac_load_session 20716, ac_resume_session 20618
ac_permission_params 20445, ac_load_catalog 20111
ac_replay_file_chunk 19918, ac_create_server 19664, h_db_scenarios 19536
ac_reload_catalog 19112, ac_get_catalog 18325, ac_handle 18179
ac_queue_attach_updates 17738, ac_new_session_record 17649
ac_clone_tool_state 17479, ac_completed_tool_update 16619
ac_prompt_inner 16109, h_server_scenarios 16053
ac_set_config_attempt 15937, ac_error_tool_update 15817
ac_route_response 15326, ac_request_permission 14997, ac_elicit 14791
h_perm_cases 14702, ac_child_update_params 14083
ac_emit_notification 14040, ac_replay_tool 13927, h_child_cases 13725
ac_set_mode_attempt 13518, ac_with_completed_diffs 13272
ac_catalog_for_call 13076, ac_sink_update 13010, ac_handle_line 12062
ac_replay_updates 11950, ac_child_project 11749
ac_emit_child_live 11707, ac_config_reply 11611, ac_close_session 11330
ac_delete_session 11173, h_server_scenarios3 10933, h_make_server 10729
ac_attach 10256, ac_remove_attached 10222, h_handle_out 9931
ac_emit_session_update 9926, h_server_scenarios2 9848, ac_cancel 9818
h_handle_line_cases 9738, h_perm_reply_cases 9716, h_set_config 9715
ac_emit_title_update 9706, ac_next_id 9695, ac_tool_content_json 9686
h_prompt_cases2 9553, h_full_capabilities 9550, h_tool_content_part 9384
ac_pending_tool_call 9086, h_decode_cases 9070, ac_raw_input_option 8869
ac_supported_mcp_servers 8531, ac_usage_json 8329
ac_running_tool_update 8058, ac_compaction_marker 7813
ac_tp_parse_update 7754, ac_service_failure 7694, ac_authenticate 7567
ac_tool_call 7513, ac_tp_parse 7156, ac_message_clone 6978
ac_usage_update 6440, h_pure2 6334, ac_replay_pages 6106
ac_json_of_message 5954, ac_permission_locations 5836
ac_prepare_prompt 5797, ac_update_notification 5648
ac_tool_call_update 5592, ac_child_meta 5389, ac_parse_capabilities 5324
h_file_diff_msg 5016

## AD4-mcp-1. exec-fail exit-status race normalized

The oracle's exec-fail scenario (command
/nonexistent/mcp-server-xyz, child _exit(127)) flips between
"MCP server process exited with code 127" and "MCP server
process exited" across runs: whether waitpid has reaped the
127 status when the reader thread hits EOF and calls
exited_message (lib/mcp.ml) is a race. The oracle scrub now
removes " with code 127", normalizing to the bare form, and
the SLA harness models the un-reaped outcome (EOF rule with
no exit_kind), emitting the normalized form. stderr-exit
(code 3, deterministic) is not normalized.

## AD4-mcp-2. Host surface injected through McHost; timing races modeled

lib/mcp.ml's host effects (clock, environment, cwd, regular
files for resolve_config_path, Random.float listen jitter,
elicitation handler registry, authorize script, spawn) are
injected through McHost in sla/crates/mcp/src/mcp.sla. A
spawn script is a rule table for the fake server: a sent
method's matching rule queues inbound chunks ($ID/$METHOD
substituted) with optional stderr/EOF/exit status/waitpid
steps. The oracle runs the real lib/mcp.ml against
fake_server.py subprocesses (and attach_socket's
socketpair); the SLA harness mirrors the same scripts.
Threads are synchronous (mc_pump after every send,
callbacks inline in McHost.log, delays advance the scripted
clock, mutexes no-ops, unanswered requests time out by
advancing the clock and sending the cancellation).
Callbacks are presence flags plus scripted outcomes;
known_event matcher closures are stored as schemas.
Json.t maps to JsonT (json crate, json.sla unchanged;
Json.parse error text dropped, callers only branch on
Ok/Error); Jsonc_edit.modify is jsonc_modify;
Provider_bedrock.sha256_hex is ms_sha256_hex (mcp_skill);
Auth_login.form_field is McFormField; Config.t is modeled
by its extra field only. Floats in aggregates are u64 IEEE
bits; last_heard is clock ms.
Oracle timing races are modeled at their observed outcome:
late response (chunk withheld past the deadline, cancel
logged), frame cap (17 MiB frame withheld: the reader's
quadratic buffer growth loses to the 10s deadline in both
recorded oracle runs, and the cancellation is never logged
because the server is blocked writing, modeled as a send
failure after the tools/call), initialize timeout and the
events list_changed relist timeout (cancellation unlogged
because the server is killed first, modeled as send
failure at that point), broken pipe (EOF delivered after
on_close is installed). The harness log printer filters
the model's listen-reopen-delay:<ms> and cb:events-relist
entries, which have no oracle callback, and applies the
oracle's cb:close exited transform.

## AD4-mcp-3. Wide structs and fn-size / unit size

McClient has 56 fields, McFormField 21, McHost 17. The
dumped harness unit was ~1.91M SA lines / ~69MB with 80
functions over the fn-size-error 5000 instruction limit
(max mc_connect_local_ex 125399). Two split rounds
(relay 75047) brought it to 956589 SA lines / ~36MB,
912 functions, 3 over the limit, all seed-class value
copies of wide structs that cannot be decomposed further
without representation change: mc_client_blank 11475
(56-field literal), mc_host_new 6502 (17-field literal),
h_push_handler 5511 (push copy of McHandler; boxing its
answers/requests fields measured worse, 5739). Locals-
then-literal and helper-return field values also measured
worse for the constructors. These three need a crate-level
--fn-size-error raise (20000 suffices) or a representation
refactor; ruling requested from xiaomao. The unit is now
under the 64MiB SA source cap. JS differential after the
split: full run 561/561 lines 0 diff against the oracle
(including lines 508-531, previously OOM-unverified),
oracle re-run byte-identical. Native objdiff is pending
gate_20261221_0044 / bear SA rerun: oracle (561 lines),
dump-sa and JS are verified, the native leg has not run
and this is not a PASS.

## AD4-mcp-4. Differential-caught port fixes

The JS differential caught and fixed in mcp.sla:
mc_event_message_text error arm now renders
"error <code>|<message>|<data>" (oracle shape);
mc_server_disabled/mc_server_codemode and the connect
disabled check no longer use Some(true)/Some(false)
literal patterns, which do not discriminate in SLA
lowering (codemode=Some(true) matched the Some(false)
arm); mc_param_value_text takes the -0 sign from the raw
text, not bits>>63 (JS u64 shift loses it); handler
ask_raise surfaces as Failure("<msg>") (Printexc.to_string
of failwith).

## AD4-mcp_remote-1. Host surface injected through MrHost

lib/mcp_remote.ml's host effects are injected through
MrHost in sla/crates/mcp_remote/src/mcp_remote.sla:
scripted clock (gettimeofday = clock_ms, delays/sleeps
advance it), /dev/urandom byte script, Random.float
script, cwd (Mcp.file_uri), the Http_engine request/spawn
script queues (collected outcomes / byte streams with
eof-or-hold endings), the auth provider token +
on_unauthorized script, and the elicitation handler
script (ask outcomes, form ids). The oracle runs the real
lib/mcp_remote.ml + real lib/json.ml + real lib/stream.ml
over verbatim stub faces (mcp 1464 lines, credential,
auth_login, provider_bedrock, message) and a scripted
http_engine stub: collected request outcomes and pipe
spawn streams with forked sleeper pids, no real
network/curl. Callbacks are script values plus MrHost.log
entries (no closures); threads are synchronous
(elicitation/list-changed answers at dispatch,
subscriptions/listen and standalone GET streams are
pending jobs advanced by tick functions, events_stream
runs to completion or blocked-on-hold before draining);
mutexes are no-ops; deadlines are i64 ms on the scripted
clock; floats in aggregates are u64 IEEE bits. The Mcp
subset used is mirrored locally with the mr_mcp_ prefix
(lib/mcp.ml's own crate is sla/crates/mcp, not imported);
Credential reuses the credential crate's CrValue. Json.t
maps to JsonT (json crate, json.sla unchanged; Json.parse
error text dropped, callers only branch on Ok/Error).

## AD4-mcp_remote-2. Oracle coverage is the pure section only; no scrub

The oracle's current scenario set is section_pure only
(184 lines, byte-identical across two runs): error
rendering/status, WWW-Authenticate parsing, URL helpers,
dial/resource selection, url/form/query/percent codecs,
SHA-256/base64/PKCE and random shapes. The connect /
request / OAuth / stream paths of the 9027-line SLA port
are NOT yet differentially covered: the stub faces and
http_engine script queues for them exist, but no oracle
scenarios drive them yet, so a JS/native 0-diff here
must not be read as whole-module verification. No scrub
is applied: the oracle prints no pids, wall clock,
deadlines or urandom bytes (state/verifier/random_bytes
are shape-checked only: lengths 43/43/16 and the
base64url charset; the harness injects scripted urandom
bytes giving the same shapes). The oracle's duplicate
err_http.status label (int 503, then the status string)
is mirrored verbatim in the harness. The half-finished
probe_harness.sla/probe2.sla from the working copy were
deleted on import, not committed.

## AD4-mcp_remote-3. Wide structs and fn-size / unit size

The dumped harness unit is 1144863 SA lines / ~41MB,
735 functions, 42 over the fn-size-error 5000 instruction
limit (max mr_connect_remote_ex 59808), counted per
function in the dumped SA (mr_client_blank 10415 matches
sa's own FnSizeLimitExceeded count). The harness sections
are chained small functions with live values by reference;
the over-limit set is in the port itself (connect/request
/list/elicitation paths and wide-struct constructors such
as mr_client_blank), not the harness. run script carries
a crate-level --fn-size-error 70000 (acp precedent) plus
SA_MAX_SOURCE_BYTES=536870912, pending xiaomao's ruling /
a representation refactor / fn-size split round. build-js
on this unit also needs ulimit -s unlimited (plain run
stack-overflows). Over-limit functions (name, instructions):

mr_connect_remote_ex 59808
mr_events_stream 45000
mr_events_list_once 41579
mr_mcp_decode_event_notification 38626
mr_tools_list_once 36781
mr_mcp_handle_elicitation 32665
mr_mcp_decode_tool 30338
mr_mcp_decode_skill 23277
mr_request_internal 15763
mr_request_input 14729
mr_mcp_known_event_of 13542
mr_client_metadata 13504
mr_mcp_decode_event_type 13471
mr_tools_call 12997
mr_catalog_list_once 12416
mr_skills_get 12191
mr_connect_remote 12004
mr_connect_fail 11716
mr_prompt_get 11432
mr_mcp_to_elicitation_field 11081
mr_mcp_client_capabilities 10916
mr_client_blank 10415
mr_tools_list 10348
mr_answer_server_request 10071
mr_with_envelope 9442
mr_credential_of_tokens 8701
mr_skills_list 8454
mr_events_list 8448
mr_read_resource_once 7899
mr_tools_call_once 7436
mr_run_authorize 7276
mr_skills_list_once 7130
mr_mcp_event_error_of 7129
mr_catalog_list 6929
mr_initialize 6587
mr_listen_spawn 6548
mr_mcp_decode_skills 6471
mr_mcp_decode_resource_part 6311
mr_events_check 5534
mr_answer_reply_error 5425
mr_mcp_matcher_check_inner 5248
mr_mcp_decode_prompt 5248

## AD4-mcp_remote-4. Verification state; native pending

Verified locally: oracle 184 lines, two runs
byte-identical; dump-sa passes (unit above); JS
differential (dump-sa -> build-js at the 70000 raise ->
node) 184/184 lines, 0 diff against the oracle, via
tests/run_mcp_remote_objdiff.sh SKIP_NATIVE=1. Native
objdiff has NOT run locally (no bear SA build here; the
script's native leg is written with the raise above and
8-chunk object build, mcp precedent) and is pending
xiaomao's bear SA rerun. This is WIP, not PASS.

## AD4-ai_loop-1. Host-injected closure faces

lib/ai_loop.ml closures (request declarable/placeable,
loop_tool execute/to_model_output/output_valid, run_loop
until, map_tool_updates f) are scripted mode tags +
parameters in the SLA crate; the oracle scripts the same
modes. Ai_http_runtime.is_tool_result_value /
default_tool_result_value (the only Ai_http_runtime
functions ai_loop calls) are local helpers with verbatim
logic; the oracle uses ai_http_runtime_stub.ml copied
verbatim. No network/clock/randomness on either side.

## AD4-ai_loop-2. Representation

Float-option meters carry u64 IEEE-754 bits (Option<f64>
outside the subset). Large records (message / request /
response / event / collected / loop outcome / step input /
plan step) are single-slot JsonG wrappers with positional
Arr slots (Null = absent option, wrapped where Null is a
value); accessors decode the exact OCaml values. This
avoids the wide-struct copy expansion that blew fn-size
on acp/mcp (unit 662827 SA lines).

## AD4-ai_loop-3. fn-size raise 7000

5 functions over fn-size 5000, max h_sc_add_usage_full
6475 (al_loop_init 6459, al_plan_marker 6026,
al_exec_value 5412, al_collect_init 5088); crate-level
--fn-size-error 7000 in run_ai_loop_objdiff.sh (acp
precedent), pending xiaomao ruling or a split round.
al_add_usage (6052) was split under the limit this round.

## AD4-ai_loop-4. Verification state; native pending

Oracle 136 lines (8 sections: constructors, pending,
usage, collect, plan, validate, loop, text), two runs
byte-identical. dump-sa passes (unit above). JS
differential 136/136 lines 0 diff after fixing two
half-finished-port bugs found by the diff (cost bits
decoded from the Number slot as Text -> 0; collect
content appended then reversed). Node prints all 136
lines then is OOM-killed during exit cleanup on this VM;
the script warns and the diff is the JS verdict. Native
objdiff has NOT run locally (no bear SA build here;
script native leg written with the 7000 raise, 8-chunk
object build) and is pending xiaomao's bear SA rerun.
WIP, not PASS.
## G394. oauth_exec transport scripting and differential route (AH2 oauth_exec)

Oauth_exec.env's transport is a scripted step queue on the
SLA side (status/headers/body template, transport Error,
RS256/plain JWT minting from step claims, JWKS synthesis)
against a mock transport on the oracle side with the same
step order and template expansion ({state} {nonce}
{verifier} {challenge} {host_id} {jwt} {jwt_plain} {jwks}
{client_id}). Request order, headers and bodies are pinned
by the differential; real HTTP is not modeled. The native
differential runs object+runtime mode per scenario process:
whole-program `as` on this crate's ~110MB assembly OOMs in
the 6GB cell, and a single-process run exhausts the 2GB SA
heap arena across scenarios (str_cat/bignum churn); per-
scenario processes bound both. The oracle compiles the
54-module dependency closure with ocamlc and a one-function
Notty_unix stub (winsize -> None), since Notty is absent
from the home toolchain; only tui.ml's terminal_size
fallback consumes it.

## G395. oauth_exec virtual clock (AH2 oauth_exec)

now_ms/sleep_ms are a virtual clock: sleep advances the
clock and is logged; scenarios may also advance the clock
directly and a transport step may advance it mid-request
(refresh timeout). The oracle mirrors this with a ref clock
and recorded sleeps. Real elapsed time (loopback read
deadlines, child process scheduling) is not modeled; the
oracle's command scenarios use real sleeps only to make
child output deterministic.

## G396. oauth_exec loopback scripting (AH2 oauth_exec)

The loopback listener is a scripted raw-HTTP byte queue:
listen outcomes (bound port / in-use) are scripted, injected
callback bytes are parsed with the same request-line/header/
content-length rules as poll_loopback, and respond builds
the same HTTP/1.1 response bytes into a response log. The
oracle drives real sockets with the same raw bytes and
parses the real responses (status, Content-Type, body).
Port-in-use is forced by pre-binding on the oracle side.
One connection is accepted per poll on both sides; partial
reads, pipelining and connection resets are not modeled.

## G397. oauth_exec entropy and SHA-256 (AH2 oauth_exec)

Randomness (PKCE verifier, state, nonce, host-id UUID,
identifier suffix, DPoP key seed, ECDSA nonce) comes from a
scripted cyclic entropy byte queue; SHA-256 is a local
implementation. Generated values are masked in the
differential and PKCE challenge/verifier consistency is
recomputed, so entropy quality and the exact byte stream
are not pinned; identifier time prefixes are computed from
the virtual clock with the same counter rule.

## G398. oauth_exec openssl substitution (AH2 oauth_exec)

The openssl subprocesses (ecparam key generation, dgst
sign/verify for DPoP ES256 and RS256) are replaced by
in-SLA P-256 ECDSA (Montgomery bignum, Jacobian scalar
multiplication) and RSA PKCS#1 v1.5 verification. DPoP key
generation reduces scripted entropy into [1, n-1] instead
of parsing openssl PEM output; signatures are verified
cross-implementation in the differential (SLA verifies
oracle proofs and vice versa via show_proof). The openssl
failure surfaces collapse to the same error strings
("Couldn't create a device key", "Couldn't sign the
device proof"); distinct openssl stderr text is not
modeled. dpop_generate's PEM-parse failure path is not
differentially covered.

## G399. oauth_exec command subprocess scripting (AH2 oauth_exec)

Command methods run against a scripted step queue (stdout
chunk, stderr chunk, exit kind/code per poll) instead of
fork/exec and pipe draining. Spawn failure surfaces as
exit 127 through the same outcome path. The oracle runs
real /bin/sh commands; the pending message is the raw
stderr buffer on both sides. Signal deaths map to
128+signal; pipe-buffer backpressure and partial-line
timing are not modeled.

## G400. oauth_exec GitLab refresh cache placement (AH2 oauth_exec)

GitLab's 60-second single-flight refresh cache is a
module-level Hashtbl in OCaml; the SLA mirror keeps it in
the injected env. Observable behavior (cache hit within
60s, expiry, per-instance+token key) is pinned; cross-env
sharing within one process is not modeled (the
differential isolates scenarios per process on both sides).

## G401. oauth_exec credential store and refresh mirror (AH2 oauth_exec)

Credential store get/create/update/remove and
Oauth_refresh.resolve are mirrored locally (rows with seq
and active replacement, pending registry, lock-file log,
30s timeout, changed-meanwhile discard, lock filename
sanitization). The oracle uses the real Credential store
and file locks under a scratch directory; the SLA lock is
a log entry plus a lock_dir_exists flag. Cross-process
lock contention and on-disk store persistence are not
modeled. A transport step may mutate the stored tokens
mid-refresh to drive the discard path on both sides.

## G402. oauth_exec curl transport scripting (AH2 oauth_exec)

curl_transport's Http_engine.request is a scripted
collected result (raw stdout bytes + exit status); curl
argv construction and the raw response parsing (including
the CONNECT/1xx block skipping) are ported exactly. The
oracle pins the real engine to curl
(OPENCODE_TRANSPORT=curl) with a fake curl on PATH that
logs argv and replays canned raw output. sqrequest
selection and real network behavior are not modeled.

## G403. oauth_exec exceptions as raised fields (AH2 oauth_exec)

OCaml exceptions on host surfaces (Unix_error from lock
open, inet_addr_of_string failure, bind errors) surface as
a raised flag plus the Unix.error_message text on SLA
result records instead of an actual raise. The oracle
catches the real exceptions and prints the same shape.
Exception backtraces and non-Unix exceptions are not
modeled.
## G400. Turn.event detail/metadata not carried by PrEvent (AH2 provider_google_inter)

provider_google_inter emits Turn events through
provider_responses' PrEvent mirror, which carries neither
Finish.detail nor Tool_result.metadata. Both producers in this
composition always set them to None (Provider_responses Finish
constructions set detail = None and Tool_result metadata =
None; Provider_google_inter's own Finish sets detail = None
and its hosted Tool_result sets metadata = None), so the
omission is unobservable here; the differential renders both
fields from the real Turn events and would flag any future
non-None producer.

## G401. Stream.Json.parse_opt / parse_all via provider_openai mirror (AH2 provider_google_inter)

Stream.Json.parse_opt and Stream.parse_all (default terminal
predicate, include_done = false) are provider_openai's
po_st_json_parse_opt / po_st_parse_all_default_into mirrors
(cf. G357: the stream crate cannot be co-imported with
ai_freeform). Framing size caps (64MiB) are pinned by the




## AE11-S1. Assembly link smoke covers leaf group only (leaf-str-float-01)

ae11_s1.toml + ae11_s1_link_smoke.py assemble 7 leaf/pure-logic
crates (str_util, float_bits_util, filename_util, env_util,
model_ref, fuzzy_accents, tui_theme) into one program and link
whole+object native, 8 expected lines 0 diff. This does not yet
cover queued/large crates: merged fn-size limits (cf. cli +
config_load cl_nested_filter 5535 > 5000 in assembly/README.md),
duplicate-symbol collisions beyond this group, and host-surface
crates remain for later AE11 sections. Local bear-sa is 6c6a162;
bce7ff5 full-differential rerun is xiaomao's queue call.

## AE11-S2. Assembly link smoke covers second leaf group only (leaf-qr-mime-02)

ae11_s2.toml + ae11_s2_link_smoke.py assemble 7 leaf/pure-logic
crates (qr, unicode_norm, keyed_mutex, debug_log, mime,
which_util, bun_path; 12 files with transitive imports) into one
program and link whole+object native, 8 expected lines 0 diff.
Queued/large/host-surface crates and merged fn-size limits remain
for later AE11 sections. Local bear-sa is 6c6a162; bce7ff5
full-differential rerun is xiaomao's queue call.
