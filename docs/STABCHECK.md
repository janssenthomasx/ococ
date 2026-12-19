# Stability checklist (release gate)

Born 2026-12-19 after the 0.1.26–0.1.45 regressions (Marshal catalog
cache segfault, background-job deadlock, render-cache thrash, tool
turns hanging in Thinking). Unit tests alone did not catch any of
them; every release must walk this list before upload. External
verification (Google Console / Colab) is arranged via MUSE in the
group; the local walk below is lion's.

## Automated (headless tool loop)

```bash
dune build bin/main.exe
python3 bench/stabcheck.py _build/default/bin/main.exe
```

Mock OpenAI-compatible provider returns a `shell` tool call, then
text. Cases: echo, python syntax check, sleep 5, curl download,
200k-line flood, daemon left writing to the output file. Every case
must settle with `DONE-OK` inside its timeout.

## Manual (tmux pty, real TUI)

1. **iceman hi** — fresh HOME, config model `opencode/iceman-free`,
   send `hi`; reply or free-limit notice, no crash, turn settles.
2. **Tool loop in TUI** — mock provider as above, prompt
   `CMD:echo tui-tool-ok`; `+ 1 command`, `DONE-OK`, footer settles
   (no lingering `esc interrupt`).
3. **Old-cache HOME** — HOME whose `~/.cache/opencode/` contains a
   ≤0.1.25 `catalog-decoded-*.marshal`; start TUI, send `hi`; no
   segfault, cache file replaced by the current-schema one.
   (Any Marshal-cached type change must bump the cache schema.)
4. **Background ctrl+b** — `CMD:sleep 8; echo bg-done`, press ctrl+b
   mid-run; turn finishes, later `↳ Shell finished` notice arrives.
5. **Flood in TUI** — `CMD:seq 1 200000`; settles, RSS stays sane.

## Recorded run

2026-12-19, main 0.1.46 (`2fc2457`), local: all automated cases
pass; TUI tool loop settles in ~0.5s; ctrl+b background completes
with notice; flood settles; old-cache HOME starts, iceman hi hits
the free-limit notice (no crash), cache replaced. The Console/Colab
"command then Thinking" hang was not reproduced locally with the
mock; see the emberhang line for the daemon-output / TLS findings.
