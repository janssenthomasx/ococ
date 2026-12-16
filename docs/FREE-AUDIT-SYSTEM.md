# Free-model audit: system prompt, tools, IDs

Audit of the model-request surface that accompanies a free-model
inference request, against the original tree (read as plain text
only; original source was not compiled or run). This is the part of
the request a gateway can fingerprint beyond headers/body shape:
what system prompt is sent, which tools are advertised with which
schemas, and what session/project identifiers look like.

## Critical difference found and fixed: empty system prompt

Before this section every caller passed
`Agent.system_parts ~default_prompt:"" ~initial_instructions:[]`
(`lib/cli.ml` run/TUI/ACP and mini, `lib/session_runner.ml`), so the
default **build agent sent no system prompt at all** and no initial
instructions. The original always sends, per
`session/model-request.ts` `baseTranscript`:

1. `agent.system` if set, otherwise
   `SessionSystemPrompt.make(toolNames)` — the baseline prompt
   (`session/runner/prompt/system.txt`, "You are an AI agent running
   in OpenCode…") with `${OPENCODE_TOOL_GUIDANCE}` replaced by
   guidance lines that depend on the advertised tool names
   (shell/write/edit/question).
2. The rendered initial instructions joined as a second system
   part, in `session/context.ts` source order (most shared first):
   codemode catalog, codemode agents, MCP, references, skills,
   machines, discovery (AGENTS.md), builtins (date + environment),
   cwd, secrets, entries, agent instructions last.

On top of that, `plugin/optimize.ts` provider-prompt rules
transform the first system part once the model is known (skipped
when `agent.system` is set):

| Rule | Match | Mode |
| --- | --- | --- |
| OpenAI | gpt-astra-latest / gpt-6.2 family / gpt / gpt-*-astra version | override |
| Anthropic | id contains `claude` | append |
| Arcee | id contains `trinity` | override |
| Meta | id contains `muse-ember` | after-first-line |
| Meta | id contains `muse` | append |
| Kimi | family starts with `kimi`, else id+name contains `kimi` | append |

For the free test model `muse-ember-1.1-free` both Meta rules
fire: `meta-ember.txt` is inserted after the baseline's opening
line and `meta.txt` is appended. None of this was present before.

### Fix in this section

- New `lib/system_prompt.ml`: baseline + all nine provider prompt
  texts transcribed verbatim, `render` (tool guidance), the
  optimize rules in registration order with override/append/
  after-first-line combination, and the built-in initial
  instructions (`instructions/builtins.ts`): `Today's date: <JS
  toDateString>` and the `<env>` block (working directory,
  workspace root, git yes/no, platform, preferred tmp).
- `lib/cli.ml` `system_parts_for`: baseline with the advertised
  tool names (or `agent.system`), initial instructions =
  skills guidance (only when a describable, autoinvoke skill is
  available — the original renders the source as removed when the
  list is empty) + discovery (`Instructions.load`/`render`,
  AGENTS.md global/project/configured) + builtins + agent
  instructions active text. Used by run/TUI/ACP and mini.
- `lib/session_runner.ml`: baseline + builtins from the runner cwd
  (discovery/skills need config context the runner does not own).
- `Runner_provider.optimize_system`: applied in
  `Runner_provider.prepare` and `Runner_routing.prepare_extended`
  after model resolution, using the resolved model's id/name/family
  and the advertised tool names; skipped when `agent.system` is
  set, matching the plugin hook.
- `test/test_system_prompt.ml`: mock assertions (baseline verbatim
  markers, guidance by tool set, muse-ember insertion + meta
  append, claude append, gpt override, kimi family decision,
  builtins shape, agent.system precedence). Register in
  `test/dune` at integration.

## Tool list and schemas: still far from the original

Original built-in registrations (`plugin/internal.ts`, in order):
patch, edit, env-secret, glob, grep, image-generate,
video-generate, classify, opencode (namespace), mcp-events,
mcp-resources, question, read, artifact, automation, cancel, wait,
cd, machine, cross-session, session-interrupt, session-search,
shell, skill, subagent, todo, webfetch, websearch, write — many
flag-gated, namespaced (`<namespace>_<tool>`), or hidden by
`tool/model-policy.ts` (websearch hidden without a provider;
glob/grep/webfetch hidden in full Code Mode; GPT-5+ models get
`patch` instead of `edit`+`write`, every other model the reverse;
subagent hidden at depth limit / when denied).

Ours advertises exactly six tools from `Tool_loop.registry`, in
this order: `read, glob, grep, edit, write, shell`. Implemented
elsewhere but **not advertised**: `subagent`/`question`/`todowrite`
(`lib/tool_task.ml`), `webfetch`/`websearch` (`lib/tool_web.ml`),
`skill` (`lib/instructions.ml`), patch (`Tool_edit.Patch`).
Consequences a gateway/model can observe:

- No `question` tool, so the baseline's question guidance line is
  (correctly, given the tool set) absent; the original build agent
  advertises it and includes the line.
- No patch-vs-edit/write model policy: GPT models still get
  edit/write and never patch.
- Tool order differs from registration order (original snapshot
  order follows transform registration).
- Input schemas in `Runner_provider.tool_schemas` are rebuilt
  approximations: field sets match the executors, but property
  descriptions are invented short strings, not the original
  schema descriptions, and there are no `additionalProperties`,
  defaults, enums, or nested object schemas. Tool descriptions
  come from each tool module and were aligned in their sections.
- No Code Mode catalog instruction, MCP instructions, references,
  machines, cwd, secrets, or entries instruction sources; skills
  guidance now renders, but the `skill` tool itself is not
  advertised, so the guidance references a missing tool.

Wiring the already-implemented tools into the registry (with
model-policy hiding and verbatim schemas) is the next tool-surface
section; it changes request shape materially and should land
before the next live free-model test.

## Session / project ID formats

- Session ID: `ses_` + descending identifier (26 chars: 12 hex
  time/counter + 14 base62), message ID `msg_` + ascending — ours
  (`Message.Identifier`) matches `schema/identifier.ts` exactly,
  including the `~current` descending transform. Affinity is
  parent/fork/root session id in the original; ours sends the
  session id for every affinity header (parent/fork not modelled
  in the request path).
- Project ID: original is `global` for the global project,
  `Hash.fast("git-remote:<normalized>")` for a git remote,
  root-commit hash otherwise, `Hash.fast("directory:<abs path>")`
  for a plain directory, `scratch-<uuid>` for scratch. Ours sends
  `x-opencode-project: global:<directory>` (`cli.ml`
  `project_id_of`) — a format the original never emits, and it
  leaks the absolute path in a header. Fixing this needs the
  project-resolution section (git remote/root/directory hashing);
  noted here as a known fingerprint difference, not fixed in this
  section to avoid inventing a hash the original does not use.
- Environment block: workspace root folder is the project
  directory in the original; ours passes the cwd for both working
  directory and workspace root (no project-root resolution yet),
  and git detection is a `.git` ancestor walk (original uses VCS
  discovery). Platform string follows `process.platform` naming.

## Remaining gaps after this section

- Tool registry surface and verbatim schemas (above).
- Project ID resolution and affinity parent/fork.
- Instruction sources not yet produced: codemode catalog/agents,
  MCP, references, machines, cwd updates, env secrets, entries;
  instruction *updates* across turns (changed/removed rendering)
  are modelled in `instructions.ml` but not driven by the runner.
- Title/compaction/generate requests also pass through the
  optimize hook in the original; ours applies it on the primary
  turn path only.
- Full Code Mode replaces the parallel-tools line in the first
  system part (`replaceCodeModeParallel`); constants are in
  `system_prompt.ml`, not yet applied.
