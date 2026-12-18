# Web UI bundle

The browser UI served by `opencode serve`. It is deliberately a
dependency-free bundle (plain HTML/CSS/JS, no build step, no CDN, no
web fonts): the whole bundle is tens of kilobytes, so it can be
embedded in the binary without hurting the lightweight/low-spec
positioning, and the server never downloads anything at runtime.

## How it reaches the browser

Two delivery paths, same bytes:

1. **Embedded** — `lib/web_bundle.ml` is generated from this
   directory by `release/embed_web.ml` and compiled into the binary.
   `serve` therefore always has a complete UI, with no sibling files
   required.
2. **web/ directory** — `release/build.sh` also copies this directory
   next to the binary (`package/bin/web`) when present, and the
   server discovers `web/` beside the executable (or
   `OPENCODE_WEB_DIR`) as before. An explicitly configured
   `OPENCODE_WEB_DIR` wins over the embedded bundle, so a custom or
   newer UI can be dropped in without rebuilding.

Regenerate the embedded copy after editing anything here:

```bash
ocaml release/embed_web.ml   # rewrites lib/web_bundle.ml
```

`test/test_par69.ml` fails if the embedded bundle drifts from these
sources, grows past its size budget, or references an external URL.

## Backend contract

Same-origin v2 serve API only (see the header comment in
`assets/app.js`): session list/create/delete, message history,
model/agent catalogs, prompt admission, the `/api/event` SSE feed
(subscribed before prompting; terminal `session.execution.*` events
trigger an authoritative message reload), interrupt, compact,
permission replies and form replies.
