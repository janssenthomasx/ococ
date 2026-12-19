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
  over an owned buffer) in `sla/str_util.sla`, built with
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
  (`sla/float_bits_util.sla` converts f64 <-> bits exactly for
  all values except NaN payloads, which canonicalize to
  0x7ff8000000000000 -- the same bits OCaml's `nan` carries).
  Differential harness compares bit patterns.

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
