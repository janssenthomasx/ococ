# runner_provider gaps

- Provider bodies (openai/anthropic/mistral/cohere/alibaba) modeled as
  deterministic summary objects (route/provider/model/message kinds/tool
  names/key generation fields); oracle stubs mirror the same semantics.
- Transport send/stream modeled with scripted events/errors; no network.
- Catalog/tool registry/codemode registry modeled with a small deterministic
  registry; tool_schemas/tool_output_schemas names are real, schema bodies
  are summarized except shell/read/execute shapes exercised by the oracle.
- Compaction window/estimate, media lowering/limit, instructions catalog
  delta, identity/oauth/subscription/gateway host surface modeled in oracle
  stubs and mirrored in SLA for the exercised paths.
- Json.t settings/body represented as JSON text in SLA summaries; float
  generation values use %g rendering.
