(* Embedded web UI bundle, generated from web/ by
   release/embed_web.ml — do not edit by hand. Regenerate with:
     ocaml release/embed_web.ml
   Dependency-free HTML/CSS/JS (see web/README.md): the whole
   bundle is tens of kilobytes, served same-origin by
   Http_server.web_ui_response; nothing is downloaded at
   runtime. An explicit OPENCODE_WEB_DIR bundle wins over
   these bytes. *)

let total_bytes = 37717

let files : (string * string) list =
  [
    ("assets/app.css", {webbundle|:root{
  --bg:#0b0d10;--panel:#11141a;--panel2:#171b23;--border:#242a35;
  --text:#e6e9ef;--muted:#8b94a5;--accent:#f59e0b;--accent2:#38bdf8;
  --user:#1d2735;--danger:#f87171;--ok:#34d399;
  --mono:ui-monospace,SFMono-Regular,Menlo,Consolas,monospace;
  --sans:system-ui,-apple-system,"Segoe UI",Roboto,"Noto Sans",sans-serif;
}
*{box-sizing:border-box}
html,body,#root{height:100%}
body{margin:0;background:var(--bg);color:var(--text);font-family:var(--sans);font-size:14px}
button{font:inherit;color:inherit;background:var(--panel2);border:1px solid var(--border);
  border-radius:8px;padding:6px 12px;cursor:pointer}
button:hover{border-color:var(--muted)}
button:disabled{opacity:.45;cursor:default}
button.primary{background:var(--accent);border-color:var(--accent);color:#111;font-weight:600}
select,input[type=text],textarea{background:var(--panel2);color:var(--text);
  border:1px solid var(--border);border-radius:8px;padding:6px 8px;font:inherit}
a{color:var(--accent2)}
/* preload splash (shell paints before app.js runs) */
.preload{min-height:100vh;display:grid;place-items:center}
.preload-panel{display:grid;justify-items:center;gap:12px;padding:24px}
.preload-icon{width:44px;height:44px}
.preload-title{margin:0;font-size:20px;font-weight:700}
.preload-status{margin:0;color:var(--muted)}
.preload-bar{width:min(220px,58vw);height:4px;border-radius:999px;background:var(--panel2);overflow:hidden}
.preload-bar span{display:block;height:100%;width:42%;border-radius:inherit;background:var(--accent);
  animation:preload-slide 1.25s ease-in-out infinite}
@keyframes preload-slide{0%{transform:translateX(-115%)}50%{transform:translateX(70%)}100%{transform:translateX(255%)}}
/* layout */
.layout{display:grid;grid-template-columns:280px 1fr;height:100vh}
.sidebar{background:var(--panel);border-right:1px solid var(--border);
  display:flex;flex-direction:column;min-height:0}
.sidebar-head{padding:14px;border-bottom:1px solid var(--border);display:grid;gap:10px}
.brand{display:flex;align-items:center;gap:9px;font-weight:700;font-size:16px}
.brand img{width:24px;height:24px}
.brand .version{color:var(--muted);font-weight:400;font-size:12px}
.status{display:flex;align-items:center;gap:7px;color:var(--muted);font-size:12px}
.dot{width:8px;height:8px;border-radius:50%;background:var(--danger);flex:none}
.dot.on{background:var(--ok)}
.session-list{overflow-y:auto;padding:8px;flex:1;min-height:0}
.session-item{display:flex;gap:6px;align-items:center;width:100%;text-align:left;
  background:transparent;border:1px solid transparent;border-radius:9px;padding:8px 9px;margin-bottom:2px}
.session-item:hover{background:var(--panel2)}
.session-item.active{background:var(--panel2);border-color:var(--border)}
.session-item .title{flex:1;min-width:0;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
.session-item .when{color:var(--muted);font-size:11px;flex:none}
.session-item .del{flex:none;padding:2px 7px;border:none;background:transparent;color:var(--muted)}
.session-item .del:hover{color:var(--danger)}
.empty{color:var(--muted);padding:16px 10px;text-align:center}
.main{display:flex;flex-direction:column;min-width:0;min-height:0}
.topbar{display:flex;align-items:center;gap:10px;padding:10px 16px;
  border-bottom:1px solid var(--border);background:var(--panel);flex-wrap:wrap}
.topbar .session-title{font-weight:600;flex:1;min-width:120px;overflow:hidden;
  text-overflow:ellipsis;white-space:nowrap}
.topbar .meta{color:var(--muted);font-size:12px;font-family:var(--mono)}
.messages{flex:1;overflow-y:auto;padding:20px 16px;min-height:0}
.messages-inner{max-width:860px;margin:0 auto;display:grid;gap:14px}
.msg{border:1px solid var(--border);border-radius:12px;padding:12px 14px;background:var(--panel)}
.msg.user{background:var(--user)}
.msg .role{font-size:11px;text-transform:uppercase;letter-spacing:.08em;color:var(--muted);
  margin-bottom:7px;display:flex;gap:8px;align-items:center}
.msg .role .copy{margin-left:auto;padding:1px 8px;font-size:11px}
.msg .body{white-space:pre-wrap;word-break:break-word;line-height:1.55}
.msg .body code{font-family:var(--mono);font-size:.92em;background:var(--panel2);
  padding:1px 5px;border-radius:5px}
.msg .body pre{background:#0d1015;border:1px solid var(--border);border-radius:9px;
  padding:10px 12px;overflow-x:auto;white-space:pre}
.msg .body pre code{background:none;padding:0}
.part{margin-top:9px;border:1px solid var(--border);border-radius:9px;background:var(--panel2)}
.part summary{cursor:pointer;padding:7px 11px;color:var(--muted);font-family:var(--mono);font-size:12px}
.part .part-body{padding:0 11px 10px;white-space:pre-wrap;word-break:break-word;
  font-family:var(--mono);font-size:12px;line-height:1.5;max-height:320px;overflow:auto}
.part.reasoning{border-style:dashed}
.banner{max-width:860px;margin:0 auto 12px;border:1px solid var(--accent);border-radius:12px;
  padding:12px 14px;background:#221a0c;display:grid;gap:9px}
.banner .actions{display:flex;gap:8px;flex-wrap:wrap}
.banner code{font-family:var(--mono);font-size:12px;word-break:break-all}
.banner .diff-file{display:grid;gap:6px}
.banner .diff-head{display:flex;gap:8px;align-items:baseline;flex-wrap:wrap;
  font-family:var(--mono);font-size:12px}
.banner .diff{margin:0;background:#0d1015;border:1px solid var(--border);
  border-radius:9px;padding:8px 10px;overflow:auto;max-height:320px;
  font-family:var(--mono);font-size:12px;line-height:1.5}
.banner .diff-line{display:block;white-space:pre}
.banner .diff-add{color:var(--ok)}
.banner .diff-del{color:var(--danger)}
.banner .diff-hunk{color:var(--accent2)}
.error-banner{border-color:var(--danger);background:#251114}
.composer{border-top:1px solid var(--border);background:var(--panel);padding:12px 16px}
.composer-inner{max-width:860px;margin:0 auto;display:grid;gap:9px}
.composer textarea{width:100%;min-height:56px;max-height:200px;resize:vertical;line-height:1.5}
.composer-row{display:flex;gap:8px;align-items:center;flex-wrap:wrap}
.composer-row select{max-width:300px}
.composer-row .spacer{flex:1}
.hint{color:var(--muted);font-size:12px}
@media (max-width:760px){
  .layout{grid-template-columns:1fr}
  .sidebar{display:none}
  .sidebar.open{display:flex;position:fixed;inset:0 auto 0 0;width:280px;z-index:20}
}
|webbundle});
    ("assets/app.js", {webbundle|// OpenCode web UI — a dependency-free bundle served by `opencode serve`
// itself (embedded in the binary, or from a web/ directory beside it).
// No runtime downloads: every asset and API call is same-origin.
//
// Backend contract (opencode v2 serve API, the same flow external v2
// clients use):
//   POST /api/session                 create session {title, agent, model}
//   GET  /api/session                 list sessions
//   GET  /api/session/:id/message     authoritative history; the newest
//                                     page loads with ?order=desc&limit=200
//                                     and older pages follow cursor.next
//                                     (the cursor carries the order, so
//                                     next walks towards older messages)
//   POST /api/session/:id/model       switch model {model:{providerID,id}}
//   POST /api/session/:id/agent       switch agent {agent}
//   GET  /api/event                   SSE feed; subscribe BEFORE prompting
//   POST /api/session/:id/prompt      admit a prompt {text}; execution is
//                                     scheduled, progress arrives as
//                                     session.text.delta /
//                                     session.reasoning.delta /
//                                     session.tool.* /
//                                     session.message.content.updated and
//                                     the turn ends with
//                                     session.execution.succeeded|failed|
//                                     interrupted, after which the final
//                                     message is read back from
//                                     GET /api/session/:id/message.
//   POST /api/session/:id/interrupt   stop the running turn
//   POST /api/session/:id/compact     compact the session
//   POST /api/session/:id/permission/:requestID/reply  {decision}
//   POST /api/session/:id/form/:formID/reply           {answer}
//   GET  /api/model, /api/model/default, /api/agent, /api/info

const $ = (sel, root = document) => root.querySelector(sel);
const esc = (s) =>
  String(s ?? "").replace(/[&<>"']/g, (c) =>
    ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;", "'": "&#39;" }[c]));

const state = {
  sessions: [],
  sessionId: null,
  models: [],
  agents: [],
  // Loaded history for the open session, chronological. Older pages
  // prepend via historyCursor (cursor.next of the oldest loaded
  // page); hasOlder goes false on a short/empty page so scrolling
  // to the top never loops.
  messages: [],
  historySessionId: null,
  historyCursor: null,
  hasOlder: false,
  loadingOlder: false,
  running: false,
  sending: false,
  liveText: "",
  liveReasoning: "",
  liveTools: new Map(),
  connected: false,
  version: "",
  directory: "",
};

// --- auth: Basic "opencode:<password>" when the server requires it ---
function authToken() {
  const pw = sessionStorage.getItem("opencode-web-password");
  return pw ? btoa("opencode:" + pw) : null;
}
async function api(path, options = {}) {
  // raw: return the whole {data, cursor} envelope instead of
  // unwrapping data (paginated endpoints need the cursor).
  const { raw = false, ...init } = options;
  const headers = { ...(init.headers || {}) };
  const token = authToken();
  if (token) headers.Authorization = "Basic " + token;
  if (init.body !== undefined) headers["Content-Type"] = "application/json";
  let res = await fetch(path, {
    ...init,
    headers,
    body: init.body !== undefined ? JSON.stringify(init.body) : undefined,
  });
  if (res.status === 401) {
    const pw = window.prompt("This OpenCode server requires a password:");
    if (pw) {
      sessionStorage.setItem("opencode-web-password", pw);
      return api(path, options);
    }
  }
  if (!res.ok) {
    let detail = res.statusText;
    try {
      const body = await res.json();
      detail = body?.error?.message || body?.message || JSON.stringify(body);
    } catch { /* keep statusText */ }
    throw new Error(`${init.method || "GET"} ${path} failed (${res.status}): ${detail}`);
  }
  if (res.status === 204) return null;
  const body = await res.json().catch(() => null);
  if (raw) return body;
  // v2 responses wrap payloads in {data: ...} (list endpoints also
  // carry {location, data}); unwrap one level when present.
  return body && typeof body === "object" && "data" in body ? body.data : body;
}

// --- rendering -------------------------------------------------------
function renderMarkdown(text) {
  // Safe subset: fenced code, inline code, bold. Everything else is
  // escaped text; no raw HTML from model output ever reaches the DOM.
  const parts = String(text ?? "").split(/```/);
  return parts
    .map((part, i) => {
      if (i % 2 === 1) {
        const nl = part.indexOf("\n");
        const code = nl >= 0 ? part.slice(nl + 1) : part;
        return `<pre><code>${esc(code.replace(/\n$/, ""))}</code></pre>`;
      }
      return esc(part)
        .replace(/`([^`\n]+)`/g, "<code>$1</code>")
        .replace(/\*\*([^*\n]+)\*\*/g, "<strong>$1</strong>");
    })
    .join("");
}

function partHtml(part) {
  if (!part || typeof part !== "object") return "";
  if (part.type === "text") return `<div class="body">${renderMarkdown(part.text)}</div>`;
  if (part.type === "reasoning")
    return `<details class="part reasoning"><summary>reasoning</summary><div class="part-body">${esc(part.text)}</div></details>`;
  if (part.type === "tool") {
    const name = part.tool || part.name || part.state?.name || "tool";
    const input = part.state?.input ?? part.input;
    const output =
      part.state?.output ??
      (Array.isArray(part.state?.content)
        ? part.state.content.map((c) => c.text || "").join("\n")
        : undefined);
    const error = part.state?.error;
    const status = part.state?.status || "";
    let inner = "";
    if (input !== undefined)
      inner += `<div class="part-body">${esc(typeof input === "string" ? input : JSON.stringify(input, null, 2))}</div>`;
    if (output) inner += `<div class="part-body">${esc(typeof output === "string" ? output : JSON.stringify(output, null, 2))}</div>`;
    if (error) inner += `<div class="part-body">${esc(typeof error === "string" ? error : JSON.stringify(error, null, 2))}</div>`;
    return `<details class="part"><summary>${esc(name)}${status ? " · " + esc(status) : ""}</summary>${inner}</details>`;
  }
  if (part.type === "subtask")
    return `<details class="part"><summary>subtask · ${esc(part.agent || "agent")}</summary><div class="part-body">${esc(part.description || part.prompt || "")}</div></details>`;
  return "";
}

function messageHtml(message) {
  const role = message.type || message.role || "system";
  if (role === "user") {
    const text = message.text ?? (message.content || []).map((p) => p.text || "").join("");
    return `<div class="msg user"><div class="role">you</div><div class="body">${renderMarkdown(text)}</div></div>`;
  }
  if (role === "assistant") {
    const parts = Array.isArray(message.content) ? message.content : message.parts || [];
    const text = parts.filter((p) => p.type === "text").map((p) => p.text || "").join("");
    const model = message.model ? `${message.model.providerID}/${message.model.id}` : "";
    return `<div class="msg assistant"><div class="role">assistant${model ? `<span>${esc(model)}</span>` : ""}
      <button class="copy" data-copy="${esc(text)}" title="Copy answer">copy</button></div>
      ${parts.map(partHtml).join("") || '<div class="body"></div>'}</div>`;
  }
  if (role === "system" || role === "synthetic")
    return `<div class="msg"><div class="role">${esc(role)}</div><div class="body">${renderMarkdown(message.text || "")}</div></div>`;
  return "";
}

function shellHtml() {
  return `
  <div class="layout">
    <aside class="sidebar" id="sidebar">
      <div class="sidebar-head">
        <div class="brand"><img src="/icons/icon.svg" alt="" />OpenCode
          <span class="version" id="version"></span></div>
        <div class="status"><span class="dot" id="conn-dot"></span>
          <span id="conn-text">connecting…</span></div>
        <button class="primary" id="new-session">+ New session</button>
        <input type="text" id="session-search" placeholder="Filter sessions" />
      </div>
      <div class="session-list" id="session-list"></div>
    </aside>
    <main class="main">
      <div class="topbar">
        <button id="menu" aria-label="Sessions">☰</button>
        <span class="session-title" id="session-title">New session</span>
        <span class="meta" id="session-meta"></span>
        <button id="compact" title="Compact session context">Compact</button>
      </div>
      <div class="messages" id="messages"><div class="messages-inner" id="messages-inner"></div></div>
      <div class="composer"><div class="composer-inner">
        <div id="banners"></div>
        <textarea id="prompt" placeholder="Ask anything…  (Enter to send, Shift+Enter for a new line)"></textarea>
        <div class="composer-row">
          <select id="agent" title="Agent"></select>
          <select id="model" title="Model"></select>
          <span class="spacer"></span>
          <span class="hint" id="run-state"></span>
          <button id="interrupt" hidden>Stop</button>
          <button class="primary" id="send">Send</button>
        </div>
      </div></div>
    </main>
  </div>`;
}

function renderSessions() {
  const filter = ($("#session-search")?.value || "").toLowerCase();
  const list = state.sessions.filter(
    (s) => !filter || (s.title || s.id).toLowerCase().includes(filter));
  $("#session-list").innerHTML = list.length
    ? list.map((s) => `
      <div class="session-item ${s.id === state.sessionId ? "active" : ""}" data-session="${esc(s.id)}">
        <span class="title" title="${esc(s.title || s.id)}">${esc(s.title || "Untitled session")}</span>
        <span class="when">${s.time?.updated ? new Date(s.time.updated).toLocaleDateString() : ""}</span>
        <button class="del" data-delete="${esc(s.id)}" title="Delete session">✕</button>
      </div>`).join("")
    : `<div class="empty">No sessions yet.<br/>Send a prompt to start one.</div>`;
  const current = state.sessions.find((s) => s.id === state.sessionId);
  $("#session-title").textContent = current?.title || (state.sessionId ? "Session" : "New session");
  $("#session-meta").textContent = state.directory || "";
}

function renderMessages(messages) {
  $("#messages-inner").innerHTML =
    messages.map(messageHtml).join("") ||
    `<div class="empty">No messages yet. Ask the agent to do something in
     ${esc(state.directory || "this project")}.</div>`;
  scrollToBottom();
}

function renderLive() {
  let live = $("#live");
  if (!state.running && !state.liveText && !state.liveReasoning && state.liveTools.size === 0) {
    live?.remove();
    return;
  }
  if (!live) {
    live = document.createElement("div");
    live.id = "live";
    live.className = "msg assistant";
    $("#messages-inner").appendChild(live);
  }
  const tools = [...state.liveTools.values()]
    .map((t) => `<details class="part" open><summary>${esc(t.name)} · ${esc(t.status)}</summary>
      ${t.input ? `<div class="part-body">${esc(t.input)}</div>` : ""}</details>`)
    .join("");
  live.innerHTML = `<div class="role">assistant · working…</div>
    ${state.liveReasoning ? `<details class="part reasoning"><summary>reasoning</summary><div class="part-body">${esc(state.liveReasoning)}</div></details>` : ""}
    ${state.liveText ? `<div class="body">${renderMarkdown(state.liveText)}</div>` : ""}
    ${tools}`;
  scrollToBottom();
}

function scrollToBottom() {
  const box = $("#messages");
  if (box) box.scrollTop = box.scrollHeight;
}

function setRunning(running) {
  state.running = running;
  $("#interrupt").hidden = !running;
  $("#send").disabled = running;
  $("#run-state").textContent = running ? "running…" : "";
  if (!running) {
    state.liveText = "";
    state.liveReasoning = "";
    state.liveTools.clear();
    renderLive();
  }
}

function banner(html, kind = "") {
  const el = document.createElement("div");
  el.className = "banner " + kind;
  el.innerHTML = html;
  $("#banners").appendChild(el);
  return el;
}
function errorBanner(message) {
  const el = banner(`<div>${esc(message)}</div>
    <div class="actions"><button data-dismiss>Dismiss</button></div>`, "error-banner");
  el.querySelector("[data-dismiss]").onclick = () => el.remove();
}

// --- data ------------------------------------------------------------
async function loadSessions() {
  const sessions = await api("/api/session");
  state.sessions = Array.isArray(sessions) ? sessions : [];
  state.sessions.sort((a, b) => (b.time?.updated || 0) - (a.time?.updated || 0));
  renderSessions();
}

const PAGE_LIMIT = 200;

async function loadMessages() {
  if (!state.sessionId) {
    state.messages = [];
    state.historySessionId = null;
    state.historyCursor = null;
    state.hasOlder = false;
    return renderMessages([]);
  }
  const sessionId = state.sessionId;
  // Newest page first: order=desc returns the latest PAGE_LIMIT
  // messages (newest first); reverse for chronological rendering.
  // Older pages follow cursor.next, which walks towards older
  // messages under desc order (cursor.previous would walk newer).
  const page = await api(
    `/api/session/${encodeURIComponent(sessionId)}/message?order=desc&limit=${PAGE_LIMIT}`,
    { raw: true });
  if (state.sessionId !== sessionId) return; // switched meanwhile
  const data = Array.isArray(page?.data) ? page.data : [];
  state.messages = [...data].reverse();
  state.historySessionId = sessionId;
  state.historyCursor = page?.cursor?.next || null;
  // cursor.next is present on every non-empty page; only a full
  // page can have an older one behind it.
  state.hasOlder = data.length >= PAGE_LIMIT && !!state.historyCursor;
  renderMessages(state.messages);
}

async function loadOlderMessages() {
  if (!state.sessionId || state.sessionId !== state.historySessionId ||
      !state.hasOlder || state.loadingOlder || !state.historyCursor) return;
  const sessionId = state.sessionId;
  const cursor = state.historyCursor;
  state.loadingOlder = true;
  const box = $("#messages");
  const prevHeight = box.scrollHeight;
  const prevTop = box.scrollTop;
  try {
    const page = await api(
      `/api/session/${encodeURIComponent(sessionId)}/message?limit=${PAGE_LIMIT}&cursor=${encodeURIComponent(cursor)}`,
      { raw: true });
    if (state.sessionId !== sessionId) return;
    const data = Array.isArray(page?.data) ? page.data : [];
    const known = new Set(state.messages.map((m) => m.id).filter(Boolean));
    const older = [...data].reverse().filter((m) => !m.id || !known.has(m.id));
    state.historyCursor = page?.cursor?.next || null;
    // A short page, or one with nothing new after dedupe, is the
    // start of history: stop instead of re-requesting it forever.
    state.hasOlder =
      data.length >= PAGE_LIMIT && older.length > 0 && !!state.historyCursor;
    if (!older.length) return;
    state.messages = older.concat(state.messages);
    $("#messages-inner").insertAdjacentHTML(
      "afterbegin", older.map(messageHtml).join(""));
    // Keep the previously visible message where it was.
    box.scrollTop = prevTop + (box.scrollHeight - prevHeight);
  } catch (e) {
    state.hasOlder = false;
    errorBanner(e.message);
  } finally {
    state.loadingOlder = false;
  }
}

async function selectSession(id) {
  state.sessionId = id;
  setRunning(false);
  renderSessions();
  syncSelectorsFromSession();
  $("#sidebar").classList.remove("open");
  try { await loadMessages(); } catch (e) { errorBanner(e.message); }
}

async function loadCatalog() {
  const [info, models, defaultModel, agents] = await Promise.allSettled([
    api("/api/info"), api("/api/model"), api("/api/model/default"), api("/api/agent"),
  ]);
  if (info.status === "fulfilled" && info.value) {
    state.version = info.value.version || "";
    state.directory = info.value.directory || info.value.location?.directory || "";
    $("#version").textContent = state.version;
  }
  state.models = models.status === "fulfilled" && Array.isArray(models.value) ? models.value : [];
  const def = defaultModel.status === "fulfilled" ? defaultModel.value : null;
  $("#model").innerHTML = state.models.length
    ? state.models.map((m) => {
        const value = `${m.providerID}/${m.id}`;
        const selected = def && def.providerID === m.providerID && def.id === m.id ? " selected" : "";
        return `<option value="${esc(value)}"${selected}>${esc(m.name || value)}</option>`;
      }).join("")
    : `<option value="">default model</option>`;
  state.agents = agents.status === "fulfilled" && Array.isArray(agents.value) ? agents.value : [];
  $("#agent").innerHTML = state.agents.length
    ? state.agents.map((a) =>
        `<option value="${esc(a.id || a.name)}">${esc(a.name || a.id)}</option>`).join("")
    : `<option value="">build</option>`;
}

function selectedModel() {
  const value = $("#model").value;
  const slash = value.indexOf("/");
  if (slash < 0) return undefined;
  return { providerID: value.slice(0, slash), id: value.slice(slash + 1) };
}

// Point the dropdowns at the open session's agent/model, so they
// only diverge when the user actually changes them. A value with
// no matching option leaves the select empty, which sendPrompt
// treats as "keep the session's".
function syncSelectorsFromSession() {
  const session = state.sessions.find((s) => s.id === state.sessionId);
  if (!session) return;
  if (session.agent) $("#agent").value = session.agent;
  if (session.model) $("#model").value = `${session.model.providerID}/${session.model.id}`;
}

// Apply dropdown changes to an existing session before prompting
// (agent first, then model, like the CLI switch order). Throws on
// failure so the prompt is not sent with the old selection.
async function syncSessionSelection(sessionId) {
  const session = state.sessions.find((s) => s.id === sessionId);
  const agent = $("#agent").value;
  if (agent && session?.agent !== agent) {
    await api(`/api/session/${encodeURIComponent(sessionId)}/agent`,
      { method: "POST", body: { agent } });
    if (session) session.agent = agent;
  }
  const model = selectedModel();
  const current = session?.model;
  if (model && (!current || current.providerID !== model.providerID ||
                current.id !== model.id)) {
    await api(`/api/session/${encodeURIComponent(sessionId)}/model`,
      { method: "POST", body: { model } });
    if (session) session.model = model;
  }
}

async function ensureSession(firstPrompt) {
  if (state.sessionId) return state.sessionId;
  const body = { title: firstPrompt.slice(0, 60) || "New session" };
  const model = selectedModel();
  if (model) body.model = model;
  const agent = $("#agent").value;
  if (agent) body.agent = agent;
  const created = await api("/api/session", { method: "POST", body });
  if (!created?.id) throw new Error("session creation returned no id");
  state.sessionId = created.id;
  await loadSessions();
  return created.id;
}

async function sendPrompt() {
  const input = $("#prompt");
  const text = input.value.trim();
  if (!text || state.running || state.sending) return;
  input.value = "";
  state.sending = true;
  let promptStarted = false;
  try {
    const existing = !!state.sessionId;
    const sessionId = await ensureSession(text);
    // A newly created session already carries the dropdown values;
    // an existing one needs an explicit switch first.
    if (existing) await syncSessionSelection(sessionId);
    // Optimistic user bubble; the authoritative history replaces it
    // when the turn reaches a terminal execution event.
    const inner = $("#messages-inner");
    if (inner.querySelector(".empty")) inner.innerHTML = "";
    inner.insertAdjacentHTML("beforeend",
      `<div class="msg user"><div class="role">you</div><div class="body">${renderMarkdown(text)}</div></div>`);
    setRunning(true);
    renderLive();
    scrollToBottom();
    // The event feed is subscribed once at startup, i.e. always
    // before the prompt is admitted, so no delta can be missed.
    promptStarted = true;
    await api(`/api/session/${encodeURIComponent(sessionId)}/prompt`, {
      method: "POST",
      body: { text },
    });
  } catch (e) {
    setRunning(false);
    // Nothing was admitted (e.g. the model/agent switch failed):
    // give the text back instead of losing it.
    if (!promptStarted && !input.value) input.value = text;
    errorBanner(e.message);
  } finally {
    state.sending = false;
  }
}

// --- live events -----------------------------------------------------
function onEvent(event) {
  const type = event.type || "";
  const data = event.data || event.properties || {};
  const sessionId = data.sessionID || data.sessionId || data.form?.sessionID;
  if (type === "server.connected") return;
  if (type === "session.created" || type === "session.updated" || type === "session.deleted") {
    loadSessions().catch(() => {});
    return;
  }
  if (type === "permission.asked") return permissionBanner(data);
  if (type === "form.created") return formBanner(data.form || data);
  if (!state.sessionId || (sessionId && sessionId !== state.sessionId)) return;
  switch (type) {
    case "session.execution.started":
      if (!state.running) setRunning(true);
      break;
    case "session.text.delta":
      state.liveText += data.delta || "";
      renderLive();
      break;
    case "session.reasoning.delta":
      state.liveReasoning += data.delta || "";
      renderLive();
      break;
    case "session.message.content.updated": {
      const text = (data.content || [])
        .filter((p) => p.type === "text").map((p) => p.text || "").join("");
      if (text.length > state.liveText.length) state.liveText = text;
      renderLive();
      break;
    }
    case "session.tool.input.started":
      state.liveTools.set(data.id, { name: data.name || "tool", status: "running", input: "" });
      renderLive();
      break;
    case "session.tool.called": {
      const tool = state.liveTools.get(data.id) || { name: "tool" };
      tool.status = "running";
      tool.input = typeof data.input === "string" ? data.input : JSON.stringify(data.input ?? {}, null, 2);
      state.liveTools.set(data.id, tool);
      renderLive();
      break;
    }
    case "session.tool.success":
    case "session.tool.failed": {
      const tool = state.liveTools.get(data.id);
      if (tool) tool.status = type.endsWith("success") ? "completed" : "failed";
      renderLive();
      break;
    }
    case "session.execution.succeeded":
    case "session.execution.interrupted":
      finishTurn();
      break;
    case "session.execution.failed":
      finishTurn(data.error?.message || "The turn failed.");
      break;
  }
}

async function finishTurn(error) {
  setRunning(false);
  if (error) errorBanner(error);
  // Authoritative reconcile: streamed deltas are a preview, the
  // stored message list is the truth.
  try { await loadMessages(); } catch (e) { errorBanner(e.message); }
  loadSessions().catch(() => {});
}

// metadata.files (FileDiff.Info[]) rides along on edit-like
// permission asks: show each file's patch so the approval is
// informed. Absent/empty metadata renders nothing extra.
function permissionDiffHtml(data) {
  const files = data.metadata?.files;
  if (!Array.isArray(files) || files.length === 0) return "";
  return files.map((file) => {
    const patch = typeof file?.patch === "string" ? file.patch : "";
    const lines = patch
      ? patch.replace(/\n$/, "").split("\n").map((line) => {
          const kind =
            line.startsWith("+") && !line.startsWith("+++") ? "diff-add"
            : line.startsWith("-") && !line.startsWith("---") ? "diff-del"
            : line.startsWith("@@") ? "diff-hunk" : "";
          return `<span class="diff-line ${kind}">${esc(line) || " "}</span>`;
        }).join("")
      : "";
    return `<div class="diff-file">
      <div class="diff-head"><code>${esc(file?.file || "")}</code>
        <span class="diff-add">+${esc(file?.additions ?? 0)}</span>
        <span class="diff-del">-${esc(file?.deletions ?? 0)}</span></div>
      ${lines ? `<pre class="diff">${lines}</pre>` : ""}
    </div>`;
  }).join("");
}

function permissionBanner(data) {
  const requestId = data.id;
  const sessionId = data.sessionID || state.sessionId;
  if (!requestId || !sessionId) return;
  const what = data.action || data.permission || "tool call";
  const resources = (data.resources || []).join(", ");
  const el = banner(`<div><strong>Permission requested:</strong> ${esc(what)}
    ${resources ? `<br/><code>${esc(resources)}</code>` : ""}</div>
    ${permissionDiffHtml(data)}
    <div class="actions">
      <button class="primary" data-decision="once">Allow once</button>
      <button data-decision="always">Always allow</button>
      <button data-decision="reject">Reject</button>
    </div>`);
  el.querySelectorAll("[data-decision]").forEach((button) => {
    button.onclick = async () => {
      el.remove();
      try {
        await api(`/api/session/${encodeURIComponent(sessionId)}/permission/${encodeURIComponent(requestId)}/reply`,
          { method: "POST", body: { decision: button.dataset.decision } });
      } catch (e) { errorBanner(e.message); }
    };
  });
}

function formBanner(form) {
  const formId = form.id;
  const sessionId = form.sessionID || state.sessionId;
  const fields = Array.isArray(form.fields) ? form.fields : [];
  if (!formId || !sessionId || fields.length === 0) return;
  const el = banner(`<div><strong>${esc(form.title || "Question")}</strong></div>
    ${fields.map((f) => `<label>${esc(f.label || f.key)}
      <input type="text" data-field="${esc(f.key)}" style="width:100%"/></label>`).join("")}
    <div class="actions"><button class="primary" data-submit>Answer</button>
    <button data-cancel>Cancel</button></div>`);
  el.querySelector("[data-submit]").onclick = async () => {
    const answer = {};
    el.querySelectorAll("[data-field]").forEach((input) => { answer[input.dataset.field] = input.value; });
    el.remove();
    try {
      await api(`/api/session/${encodeURIComponent(sessionId)}/form/${encodeURIComponent(formId)}/reply`,
        { method: "POST", body: { answer } });
    } catch (e) { errorBanner(e.message); }
  };
  el.querySelector("[data-cancel]").onclick = async () => {
    el.remove();
    try {
      await api(`/api/session/${encodeURIComponent(sessionId)}/form/${encodeURIComponent(formId)}`,
        { method: "DELETE" });
    } catch (e) { errorBanner(e.message); }
  };
}

function subscribeEvents() {
  const token = authToken();
  const url = "/api/event" + (token ? `?auth_token=${encodeURIComponent(token)}` : "");
  const source = new EventSource(url);
  source.onopen = () => {
    state.connected = true;
    $("#conn-dot").classList.add("on");
    $("#conn-text").textContent = "connected";
  };
  source.onerror = () => {
    state.connected = false;
    $("#conn-dot").classList.remove("on");
    $("#conn-text").textContent = "reconnecting…";
    // EventSource retries on its own; if auth appeared meanwhile,
    // rebuild the subscription with the token attached.
    if (authToken() && !url.includes("auth_token")) {
      source.close();
      subscribeEvents();
    }
  };
  source.onmessage = (message) => {
    try { onEvent(JSON.parse(message.data)); } catch { /* keep-alive */ }
  };
}

// --- boot ------------------------------------------------------------
async function boot() {
  $("#root").innerHTML = shellHtml();
  $("#new-session").onclick = () => selectSession(null);
  $("#messages").addEventListener("scroll", () => {
    if ($("#messages").scrollTop < 240) loadOlderMessages();
  });
  $("#session-search").oninput = renderSessions;
  $("#menu").onclick = () => $("#sidebar").classList.toggle("open");
  $("#send").onclick = sendPrompt;
  $("#prompt").addEventListener("keydown", (e) => {
    if (e.key === "Enter" && !e.shiftKey && !e.isComposing) {
      e.preventDefault();
      sendPrompt();
    }
  });
  $("#interrupt").onclick = async () => {
    if (!state.sessionId) return;
    try {
      await api(`/api/session/${encodeURIComponent(state.sessionId)}/interrupt`,
        { method: "POST", body: {} });
    } catch (e) { errorBanner(e.message); }
  };
  $("#compact").onclick = async () => {
    if (!state.sessionId) return;
    try {
      await api(`/api/session/${encodeURIComponent(state.sessionId)}/compact`,
        { method: "POST", body: {} });
      await loadMessages();
    } catch (e) { errorBanner(e.message); }
  };
  $("#session-list").addEventListener("click", async (e) => {
    const del = e.target.closest("[data-delete]");
    if (del) {
      e.stopPropagation();
      try {
        await api(`/api/session/${encodeURIComponent(del.dataset.delete)}`, { method: "DELETE" });
        if (state.sessionId === del.dataset.delete) state.sessionId = null;
        await loadSessions();
        renderMessages([]);
      } catch (err) { errorBanner(err.message); }
      return;
    }
    const item = e.target.closest("[data-session]");
    if (item) selectSession(item.dataset.session);
  });
  $("#messages-inner").addEventListener("click", async (e) => {
    const copy = e.target.closest("[data-copy]");
    if (!copy) return;
    try {
      await navigator.clipboard.writeText(copy.dataset.copy);
      copy.textContent = "✓";
      setTimeout(() => { copy.textContent = "copy"; }, 1200);
    } catch { /* clipboard unavailable */ }
  });

  subscribeEvents();
  try {
    await loadCatalog();
    await loadSessions();
    if (state.sessions.length) await selectSession(state.sessions[0].id);
    else renderMessages([]);
  } catch (e) {
    errorBanner("Could not reach the OpenCode API: " + e.message);
    renderMessages([]);
  }
  $("#prompt").focus();
}

boot();
|webbundle});
    ("icons/icon.svg", {webbundle|<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 64 64"><rect width="64" height="64" rx="14" fill="#11141a"/><path d="M22 18v28h20V18H22zm6 6h8v16h-8V24z" fill="#f59e0b"/></svg>
|webbundle});
    ("index.html", {webbundle|<!doctype html>
<html lang="en">
  <head>
    <meta charset="utf-8" />
    <meta name="viewport" content="width=device-width, initial-scale=1" />
    <meta name="theme-color" content="#0b0d10" />
    <title>OpenCode</title>
    <link rel="manifest" href="/manifest.webmanifest" />
    <link rel="icon" href="/icons/icon.svg" type="image/svg+xml" />
    <link rel="stylesheet" href="/assets/app.css" />
  </head>
  <body>
    <div id="root">
      <div class="preload" role="status" aria-live="polite" aria-label="Loading OpenCode">
        <div class="preload-panel">
          <img class="preload-icon" src="/icons/icon.svg" alt="" />
          <p class="preload-title">OpenCode</p>
          <p class="preload-status">Connecting to the local server…</p>
          <div class="preload-bar"><span></span></div>
        </div>
      </div>
    </div>
    <noscript>OpenCode requires JavaScript to run.</noscript>
    <script type="module" src="/assets/app.js"></script>
  </body>
</html>
|webbundle});
    ("manifest.webmanifest", {webbundle|{"background_color":"#0b0d10","display":"standalone","icons":[{"sizes":"any","src":"/icons/icon.svg","type":"image/svg+xml"}],"name":"OpenCode","short_name":"OpenCode","start_url":"/","theme_color":"#0b0d10"}|webbundle});
  ]
