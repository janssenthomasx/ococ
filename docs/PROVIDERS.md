# Third-party providers / integrations parity (2026-12-18)

Inventory against opencode v2.5.1 source (text only) and the
installed original binary.

## Bundled provider packages

`packages/core/src/provider-packages.generated.ts`: 130 entrypoints,
35 providers (alibaba, amazon-bedrock, anthropic,
anthropic-compatible, azure, baseten, byteplus, cerebras,
cloudflare-ai-gateway, cloudflare-workers-ai, cohere, deepgram,
deepinfra, deepseek, digitalocean, fireworks, google,
google-vertex, groq, meta, minimax, mistral, moonshotai, openai,
openai-compatible, opencode, openrouter, togetherai, typesafe-ai,
venice, vercel-ai-gateway, volcengine, xai, zai, zai-coding-plan),
36 api shapes, 4 auth kinds (api-key, auth-token, access-token,
sigv4). Our `lib/provider_packages.ml` table matches entrypoint /
provider / api / auth exactly (130/130, machine-diffed).

Media-only vendors without a chat package (assemblyai, cartesia,
elevenlabs) are covered by the transcription/speech job modules.

## Catalog providers

models.dev catalog (bundled snapshot + fetch/cache) drives the long
tail: provider ids, names, env var lists, npm package mapping.
Env-key detection verified live: CEREBRAS/FIREWORKS/TOGETHER/
AI_GATEWAY keys surface cerebras/fireworks-ai/togetherai/vercel in
`models`; no-auth `models` shows only opencode free models, same
as the original.

## Integrations / connect

Priority list and listed-under match dialog-integration.tsx
(opencode, opencode-go, google-ai-plan, openai, anthropic,
claude-agent under anthropic, github-copilot, google).
OAuth vendors present: opencode account (device), chatgpt
(browser/headless/token-sharing), claude-agent/claude-login,
github-copilot (device + enterprise), gitlab, google-ai-plan,
digitalocean (implicit flow), litellm, poe, snowflake-cortex, xai.
Special protocols: bedrock SigV4 + bearer, vertex access-token,
azure, cloudflare gateways, bifrost/kong/portkey/litellm/neon/
databricks/sap-ai-core/modal/vllm/ollama/lmstudio discovery,
attribution headers (HTTP-Referer/X-Title).

## Known gaps

- Live OAuth against real vendor accounts not re-verified this
  round (shapes/endpoints transcribed; opencode device flow
  verified earlier).
- Catalog contents follow the bundled snapshot date; the original
  refreshes from models.dev on its own cadence (ours fetches too,
  cache TTL may differ in edge cases).
