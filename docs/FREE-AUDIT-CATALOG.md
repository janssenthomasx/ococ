# Free audit: catalog / config / companion requests

Audit of every startup companion request the original makes around the
catalog and config, against `lib/catalog_fetch.ml`, `lib/free_models.ml`
and `lib/cli.ml`. Original source read as plain text only; no free model
was contacted for this audit.

## Companion requests at startup (original)

| Request | When | Shape |
| --- | --- | --- |
| Catalog fetch | background, repeat every 5 min TTL; populate falls back file > pending > KV cache > bundled snapshot > fetch | `GET https://models.opencode.ai/experimental/v2.0/api.json?type=chat,decision,image,video,realtime,embedding,transcription,speech&include=openai-codex,openai-chatgpt`, headers `User-Agent: opencode/<channel>/<version>/<client>` and `If-None-Match` when revalidating with a digest-backed cache; 10s timeout, transient retry x2 (200ms exponential jittered); non-default source 404 falls back to `/api.json` |
| Console config | only with an active opencode credential (signed in); never signed out | `GET https://opencode.ai/console/api/v2/config`, `Authorization: Bearer <token>`, optional `x-org-id`, same User-Agent, 5s timeout; then `/api/v2/instructions` + `/api/v2/skills` only when the config response carries the lists header; poll every 5min + jitter while connected |
| Gateway discovery | only with `gateway_discovery` flag on (off in releases) and a provider `discovery` config | `GET <base>/models` (or litellm `/v1/model/info`) authenticated as chat |
| Update check | default TUI command only, not `run`; skipped when local build, `OPENCODE_DISABLE_AUTOUPDATE`, or policy disable | release lookup per install method |
| Telemetry / analytics | none found in core/cli source (no posthog/sentry/analytics client) | — |
| Flags | no request: `OPENCODE_FLAGS` / `experimental.<key>` config; flags default on in local/dev, off in releases except opt-in-only | — |

Env wiring (`server-process.ts`): `OPENCODE_MODELS_URL` source,
`OPENCODE_MODELS_PATH` file, `OPENCODE_DISABLE_MODELS_FETCH` fetch switch
(truthy = `1`/`true`), `OPENCODE_CLIENT` client name (default artifact
`cli`), channel/version embedded at build time.

## Differences found

Fixed in this section:

1. **Cache key hash**: non-default source key used MD5 (`Digest`); the
   original appends `Hash.fast(source)` = SHA-1 hex. Now uses the
   existing pure-OCaml `Service.sha1_hex`; test vector asserted.
2. **Catalog request shape**: curl sent no `Accept` and no compression
   negotiation, and capped redirects at 5. The original uses fetch
   (`Accept: */*`, gzip/br decoding, 20 redirects). Now sends
   `Accept: */*`, `--compressed`, `--max-redirs 20`; mock asserts the
   Accept header alongside User-Agent / If-None-Match.

Already aligned (verified, no change): catalog URL and type/include
query, default source `https://models.opencode.ai`, 5-minute TTL,
ETag-only-with-digest revalidation, 304/identical-body no-event refresh,
empty catalog ignored, populate precedence, KV keys
`models-dev:v8:catalog[:meta]` with base64-gzipped base, old-key eviction,
env wiring and truthy parsing, User-Agent construction, signed-out free
transform (public key injection, paid models disabled), no telemetry.

Remaining gaps (not fixed here):

- **Bundled snapshot not embedded**: first run offline with no cache has
  an empty catalog; the original serves the bundled snapshot. This is
  the largest catalog-side difference.
- **Refresh timing**: the original refreshes in the background on the
  TTL; this shell refreshes inline when the cache is stale, so a slow
  network can delay a command by the fetch timeout/retries.
- **Console config not fetched** when signed in (config/instructions/
  skills/polling); signed-out free use is unaffected because the
  original makes no console request without a credential.
- **App channel/artifact**: ours reports channel `stable`, client
  `opencode` (or `OPENCODE_CLIENT`); the original embeds its build
  channel and artifact (`cli`). The exact release channel string is a
  build-time value not present in source.
- KV is files under the cache dir, not SQLite KV; `dateCosts` is kept
  as shape only (no date-price expansion); gateway discovery and the
  TUI update check are not wired.
