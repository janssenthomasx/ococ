# TODO

## Split view (分隔视图) — feasibility TBD

User asked (2026-12-18) whether a split view can be done, after
showing their web terminal app splitting panes (Split left/right/
up/down, maximize/close pane) with ococ in one pane.

Assessment: ococ itself is a single-session TUI; the original
opencode TUI has no split-pane session view (tabs only). A native
split view (two sessions side by side in one terminal) is
technically feasible with the existing renderer (layout already
composes tabs/transcript/sidebar regions; a second transcript
region + focus switching + per-pane input routing would be the
work), but it would be original design beyond the 1:1 target.
Do not start without explicit user direction; revisit after
public 1:1 parity is settled.

User clarified (2026-12-18): right-click context menu, then split
the currently open session (Split left/right/up/down from the
menu, as in their web terminal screenshots). Same feasibility
note applies; menu + split of current session is the requested
shape if/when directed.

User directed (2026-12-18): implement this as a plugin — our
first plugin example. That resolves the original-design concern:
core stays 1:1, split view ships as the OCaml plugin example
(right-click menu -> split current session). Plugin API gaps to
check first: TUI slot/panel bindings for a second transcript
region, mouse/context-menu hooks, focus routing.

## --lite mode (planned, user 2026-12-19, not started)

User plan: add --lite for low-memory machines — no animations,
no right sidebar, lower render cache caps, catalog lazy decode
(only configured/free providers at startup, full decode on
/models). Default behavior stays 1:1. Target toward 35MiB RSS
(current floor ~60MiB cold idle after lowmem; catalog live
13MiB + text 14MiB). Do not start until user directs.
