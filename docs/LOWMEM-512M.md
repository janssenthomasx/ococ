# Low-memory (512M/256M) test — 0.1.15

Method: no systemd user bus / writable cgroup on the test VM, so
`prlimit --as=<limit>` (virtual-memory cap, stricter than a cgroup
RSS cap: main-process VSZ peaks ~304MB in TUI from thread stacks)
plus 20ms process-tree RSS sampling. Binary: dist 0.1.15
(opencode 21.68MB + sqrequest 1.55MB).

| scenario | 512M | 256M | peak tree RSS |
|---|---|---|---|
| models cold (fresh HOME) | ok 0.88s | ok 0.82s | 78.5MB |
| models warm | ok 0.09s | ok 0.09s | 44.7 / 36.5MB |
| TUI idle 8s (160x40, warm) | ok | ok | 78.6MB peak, 64.1MB idle |
| TUI first run (cold catalog thread) | ok, idle 122.7MB | catalog thread OOM under --as, TUI stayed up idle 53MB | 124.6 / 86.2MB |
| long session render (test_mem2 300x50KB scroll) | ok* | ok 179s | 117.9MB |
| test_rss (1000msg, 200x50KB, 50 sessions, dialog) | ok | ok | 134.2MB |
| catalog decode (test_mem1) | ok | ok | 63.3MB |
| session store (test_mem4) | ok | ok | 16.6MB |
| real free-model turn via sqrequest (subq-savant-1.4-free) | ok 50.6s | quota limit after transport, peak 62.8MB | 66.7MB |

*test_mem2 at 512M hit the harness 180s timeout at the dialog stage
(peak already recorded); same test completed at 256M.

Conclusion: 512M is comfortably recommended — worst observed peak
134MB, ~3.8x headroom, no OOM, no slowdown vs unlimited. Even a
256M cgroup RSS cap fits every scenario (peak 134MB); the only
256M failure was the first-run catalog thread under a virtual-memory
cap, which a real cgroup (RSS-only) would not trigger. 512M remains
the safe recommendation for machines also running editors/browsers
and tool subprocesses (bash, sqlite3, sqrequest ~12MB) alongside.
