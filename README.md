# ocaml-opencode

OCaml 4.14.1 reimplementation of opencode, built segment by segment with
local commits. Everything user-visible mirrors opencode itself — commands,
flags, defaults, config paths/format, provider/model naming, session model,
streaming protocol, tool names/schemas, TUI/mini behavior. No invented
interface. See `docs/ALIGNMENT.md` for the alignment target (opencode
v2.5.1, source HEAD 8db90e87) and segment order.

## Scope

1. CLI entry point
2. Session loop
3. One streaming conversation turn
4. One read-only tool
5. Same-machine comparison against the Bun version: startup time, RSS,
   cold build time, artifact size
6. TUI pricing (estimate first, implementation later)

The original opencode source is shallow-cloned next door at
`../opencode` for reading the core chain only; it is not compiled here.

## Toolchain (local)

- OCaml 4.14.1 (opam switch `lion-4.14.1`)
- dune 3.25.0

Smoke timings on this machine (2026-12-16): opam download 5s, opam init
27s, OCaml 4.14.1 switch build 389s, dune install 124s, smoke dune
build/run under 1s, smoke executable 1.2M.

## Build and test

```sh
export OPAMROOT="$HOME/workspace/lion-relay/opam-root"
export PATH="$HOME/workspace/lion-relay/bin:$PATH"
eval "$(opam env --switch=lion-4.14.1)"
dune build
dune runtest
./_build/default/bin/main.exe --help
```

## Segments

- [x] Segment 1: project scaffold, CLI stub (`--help`/`--version`), test
- [x] Segment 2: read original core chain, core-chain + TUI pricing
  (see `docs/PRICING.md`)
- [x] Segment 3: session loop skeleton (`run` REPL, in-memory history,
  `/help` `/history` `/clear` `/exit`)
- [ ] Segment 4: one streaming turn
- [ ] Segment 5: one read-only tool
- [ ] Segment 6: Bun comparison measurements

Each segment ends with a local commit; the commit id is reported to the
group and to the user. Push target is to be decided later.
