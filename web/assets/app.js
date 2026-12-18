// OpenCode web UI — a dependency-free bundle served by `opencode serve`
// itself (embedded in the binary, or from a web/ directory beside it).
// No runtime downloads: every asset and API call is same-origin.
//
// Backend contract (opencode v2 serve API, the same flow external v2
// clients use):
//   POST /api/session                 create session {title, agent, model}
//   GET  /api/session                 list sessions
//   GET  /api/session/:id/message     authoritative history (newest last
//                                     with ?order=asc)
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
  running: false,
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
  const headers = { ...(options.headers || {}) };
  const token = authToken();
  if (token) headers.Authorization = "Basic " + token;
  if (options.body !== undefined) headers["Content-Type"] = "application/json";
  let res = await fetch(path, {
    ...options,
    headers,
    body: options.body !== undefined ? JSON.stringify(options.body) : undefined,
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
    throw new Error(`${options.method || "GET"} ${path} failed (${res.status}): ${detail}`);
  }
  if (res.status === 204) return null;
  const body = await res.json().catch(() => null);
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

async function loadMessages() {
  if (!state.sessionId) return renderMessages([]);
  const messages = await api(
    `/api/session/${encodeURIComponent(state.sessionId)}/message?order=asc&limit=200`);
  renderMessages(Array.isArray(messages) ? messages : []);
}

async function selectSession(id) {
  state.sessionId = id;
  setRunning(false);
  renderSessions();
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
  if (!text || state.running) return;
  input.value = "";
  try {
    const sessionId = await ensureSession(text);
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
    await api(`/api/session/${encodeURIComponent(sessionId)}/prompt`, {
      method: "POST",
      body: { text },
    });
  } catch (e) {
    setRunning(false);
    errorBanner(e.message);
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

function permissionBanner(data) {
  const requestId = data.id;
  const sessionId = data.sessionID || state.sessionId;
  if (!requestId || !sessionId) return;
  const what = data.action || data.permission || "tool call";
  const resources = (data.resources || []).join(", ");
  const el = banner(`<div><strong>Permission requested:</strong> ${esc(what)}
    ${resources ? `<br/><code>${esc(resources)}</code>` : ""}</div>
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
