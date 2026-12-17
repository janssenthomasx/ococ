(* JS TUI plugin host (packages/plugin/src/tui/{plugin,context}.ts,
   packages/tui/src/plugin/context.tsx): external TUI plugins are
   real JS modules whose default export is {id, setup(context)}.
   The original runs them in-process on Bun/Solid; this build runs
   each in a system bun/node host subprocess (never bundled) and
   captures the non-JSX registrations over JSON lines: keymap
   layer commands (palette/slash/bind), toast/dialog requests,
   slot claims, router pages, markdown renderers, storage.
   JSX slot render output cannot cross the process boundary; the
   claim placement is recorded and the render function stays in
   the host. Command dispatch and cleanup round-trip to the host,
   so setup/run/cleanup side effects are real. *)

type command = {
  key : string;
  id : string option;
  title : string option;
  description : string option;
  group : string option;
  slash_name : string option;
  slash_aliases : string list;
  slash_arguments : bool;
  bind : string option;
  bind_disabled : bool; (* bind: false *)
  palette : bool;
  suggested : bool;
  enabled : bool;
  (* keymap layer fields (KeymapLayer): mode defaults to base,
     global opts out, priority resolves conflicts, target limits
     to a focused renderable *)
  layer_mode : string;
  layer_priority : int;
  layer_enabled : bool;
  layer_target : string option;
  layer_target_active : bool;
}

(* KeymapLayer.bindings: configured bindings for these command
   IDs are active in the layer *)
type layer_binding = {
  binding_id : string;
  binding_mode : string;
  binding_priority : int;
  binding_enabled : bool;
  binding_target_active : bool;
}

type toast = { title : string option; message : string; variant : string option }

(* ui.dialog request from the host: confirm/prompt/select/alert
   block the plugin until the TUI answers (dialog_result). *)
type dialog_option = {
  option_title : string;
  option_description : string option;
  option_footer : string option;
  option_category : string option;
  option_disabled : bool;
}

type dialog_action = {
  action_bind : string option;
  action_title : string;
  action_side : string option;
  action_selection : string; (* "required" | "none" *)
}

type dialog_request = {
  kind : string;
  title : string;
  message : string option;
  description : string option;
  placeholder : string option;
  value : string option;
  confirm_label : string option;
  cancel_label : string option;
  options : dialog_option list;
  current_index : int option;
  actions : dialog_action list;
  size : string; (* dialog.set size, medium default *)
  centered : bool;
  (* DialogSelectOptions.search round-trip to the host; None
     keeps the built-in fuzzy filter *)
  mutable search_fn : (string -> int list option) option;
  (* DialogSelectAction onTrigger round-trip: action index,
     selected option index *)
  mutable action_fn : (int -> int option -> unit) option;
  (* ui.dialog.clear/set arriving while the dialog is open
     (dialog.tsx clear/setCentered/setSize are live): polled by
     the presenting loop; Clear resolves the dialog undefined *)
  mutable clear_poll :
    unit -> [ `None | `Clear | `Set of string * bool ];
}

(* panel-host.tsx Slot input + focus/close/toggleFullscreen
   callbacks surfacing as events for the wiring loop. *)
type slot_input = {
  session_id : string;
  name : string;
  width : int;
  presentation : string;
  focused : bool;
}

type panel_event = Panel_focus | Panel_close | Panel_toggle of string

let default_slot_input =
  {
    session_id = "";
    name = "";
    width = 80;
    presentation = "panel";
    focused = false;
  }

type loaded = {
  plugin_id : string;
  entry : string;
  mutable commands : command list;
  mutable bindings : layer_binding list;
  mutable modes : string list;
  (* ui.dialog requests raised during setup, answered by the
     TUI after startup instead of blocking activation *)
  mutable pending_dialogs : (int * dialog_request) list;
  mutable dialog_size : string;
  mutable dialog_centered : bool;
  mutable panel_state : (string * string) option; (* name, presentation *)
  mutable panel_events : panel_event list;
  toasts : toast list;
  slots : string list; (* "placement:path" claims *)
  mutable slot_texts : (string * string * string) list;
  pages : string list;
  oc : out_channel;
  ic : in_channel;
  inbuf : string ref;
  pending_lines : string list ref;
  pid : int;
  mutable alive : bool;
}

let host_script =
  {|const entry = process.argv[2];
const version = process.argv[3] || "2.5.1";
const commands = new Map();
const layerBindings = [];
let toasts = [];
const slots = [];
const slotClaims = [];
let claimsSeq = 0;
const modeStack = [];
let dialogSeq = 0;
let panelState = undefined;
const dialogPending = new Map();
const dialogOpts = new Map();
const send = (obj) => process.stdout.write(JSON.stringify(obj) + "\n");
const dialogRequest = (kind, opts) => new Promise((resolve) => {
  const seq = ++dialogSeq;
  dialogPending.set(seq, resolve);
  dialogOpts.set(seq, { kind, opts });
  send({
    type: "dialog", seq, kind,
    title: opts?.title ?? "",
    message: opts?.message ?? null,
    description: opts?.description ?? null,
    placeholder: opts?.placeholder ?? null,
    value: opts?.value ?? null,
    confirmLabel: opts?.label?.confirm ?? null,
    cancelLabel: opts?.label?.cancel ?? null,
    currentIndex: (() => {
      if (kind !== "select" || opts?.current === undefined) return null;
      const index = (opts?.options || []).findIndex((o) => JSON.stringify(o.value) === JSON.stringify(opts.current));
      return index >= 0 ? index : null;
    })(),
    hasSearch: kind === "select" && typeof opts?.search === "function",
    actions: (opts?.actions || []).map((a) => ({
      bind: a.bind ?? null,
      title: String(a.title ?? ""),
      side: a.side ?? null,
      selection: a.selection ?? "required",
    })),
    options: (opts?.options || []).map((o) => ({
      title: String(o.title ?? o.value ?? ""),
      description: o.description ?? null,
      footer: typeof o.footer === "string" ? o.footer : null,
      category: o.category ?? null,
      disabled: o.disabled === true,
    })),
  });
});
// JSX layout/style extraction (plugin/render.tsx + opentui box/text
// semantics approximated as styled text lines): flexDirection row
// joins child blocks side by side with gap, column stacks them,
// padding/margin/width/height/justifyContent/alignItems apply,
// fg/bg/bold/italic/underline/dim/strikethrough/inverse and the
// TextAttributes bitmask become ANSI SGR.
const ANSI_COLORS = { black: 0, red: 1, green: 2, yellow: 3, blue: 4, magenta: 5, cyan: 6, white: 7, gray: 8, grey: 8, brightblack: 8, brightred: 9, brightgreen: 10, brightyellow: 11, brightblue: 12, brightmagenta: 13, brightcyan: 14, brightwhite: 15 };
const colorCode = (value, bg) => {
  if (value == null) return null;
  if (typeof value === "object") {
    if (typeof value.toInts === "function") { const [r, g, b] = value.toInts().map((v) => Math.max(0, Math.min(255, Math.round(v)))); return `${bg ? 48 : 38};2;${r};${g};${b}`; }
    if (Number.isFinite(value.r) && Number.isFinite(value.g) && Number.isFinite(value.b)) {
      const scale = value.r <= 1 && value.g <= 1 && value.b <= 1 ? 255 : 1;
      const ch = (v) => Math.max(0, Math.min(255, Math.round(v * scale)));
      return `${bg ? 48 : 38};2;${ch(value.r)};${ch(value.g)};${ch(value.b)}`;
    }
    if (typeof value.hex === "string") value = value.hex;
    else return null;
  }
  if (typeof value !== "string") return null;
  const text = value.trim().toLowerCase();
  const hex = text.match(/^#([0-9a-f]{6}|[0-9a-f]{3})$/);
  if (hex) {
    let h = hex[1];
    if (h.length === 3) h = h.split("").map((c) => c + c).join("");
    return `${bg ? 48 : 38};2;${parseInt(h.slice(0, 2), 16)};${parseInt(h.slice(2, 4), 16)};${parseInt(h.slice(4, 6), 16)}`;
  }
  const rgb = text.match(/^rgba?\((\d+)[, ]+(\d+)[, ]+(\d+)/);
  if (rgb) { const ch = (v) => Math.max(0, Math.min(255, parseInt(v, 10))); return `${bg ? 48 : 38};2;${ch(rgb[1])};${ch(rgb[2])};${ch(rgb[3])}`; }
  const ansi = ANSI_COLORS[text.replace(/[\s_-]/g, "")];
  if (ansi !== undefined) return ansi < 8 ? String((bg ? 40 : 30) + ansi) : String((bg ? 100 : 90) + ansi - 8);
  return null;
};
const styleCodes = (props) => {
  const style = (props && typeof props.style === "object" && props.style) || {};
  const get = (name) => props?.[name] ?? style[name];
  const codes = [];
  const fg = colorCode(get("fg") ?? get("color") ?? get("foregroundColor"), false);
  const bg = colorCode(get("bg") ?? get("backgroundColor") ?? get("background"), true);
  if (fg) codes.push(fg);
  if (bg) codes.push(bg);
  const attrs = get("attributes");
  if (get("bold") || (attrs & 1)) codes.push("1");
  if (get("dim") || (attrs & 2)) codes.push("2");
  if (get("italic") || (attrs & 4)) codes.push("3");
  if (get("underline") || (attrs & 8)) codes.push("4");
  if (get("blink") || (attrs & 16)) codes.push("5");
  if (get("inverse") || get("reverse") || (attrs & 32)) codes.push("7");
  if (get("strikethrough") || (attrs & 128)) codes.push("9");
  return codes;
};
const applyStyle = (text, codes) => (codes.length && text ? `\x1b[${codes.join(";")}m${text}\x1b[0m` : text);
const visibleWidth = (text) => [...String(text).replace(/\x1b\[[0-9;]*m/g, "")].reduce((sum, ch) => sum + (ch.codePointAt(0) >= 0x1100 ? 2 : 1), 0);
const padVisible = (text, width) => text + " ".repeat(Math.max(0, width - visibleWidth(text)));
const num = (value) => (Number.isFinite(value) ? Math.max(0, Math.floor(value)) : 0);
const layout = (node, depth = 0) => {
  if (node == null || node === false || node === true || depth > 16) return [];
  if (typeof node === "string" || typeof node === "number") return String(node).split("\n");
  if (Array.isArray(node)) return node.flatMap((child) => layout(child, depth + 1));
  if (typeof node === "function") { try { return layout(node(), depth + 1); } catch { return []; } }
  if (typeof node !== "object") return [];
  const props = node.props || node;
  const type = String(node.type ?? node.tagName ?? node.tag ?? "");
  // Solid control flow approximated by re-evaluating getters on
  // every render pass (the host re-renders slots on input change
  // and on the wiring tick, so signal reads stay current).
  const evalProp = (v) => (typeof v === "function" ? v() : v);
  if (type === "Show" || props.when !== undefined && (type === "" || type === "Show")) {
    const when = evalProp(props.when);
    if (!when) return layout(evalProp(props.fallback), depth + 1);
    const kids0 = props.children;
    return layout(typeof kids0 === "function" ? kids0(() => when) : kids0, depth + 1);
  }
  if (type === "For" || props.each !== undefined && (type === "" || type === "For")) {
    const each = evalProp(props.each) || [];
    const kids0 = props.children;
    if (!each.length) return layout(evalProp(props.fallback), depth + 1);
    return each.flatMap((item, i) => layout(typeof kids0 === "function" ? kids0(item, () => i) : kids0, depth + 1));
  }
  if (type === "Switch") {
    const kids0 = Array.isArray(props.children) ? props.children : [props.children];
    for (const child of kids0) {
      const cp = child?.props || child || {};
      if (evalProp(cp.when)) return layout(cp.children, depth + 1);
    }
    return layout(evalProp(props.fallback), depth + 1);
  }
  if (type === "Match") return evalProp(props.when) ? layout(props.children, depth + 1) : [];
  if (typeof node.textContent === "string" && node.textContent && props === node && !node.children) return node.textContent.split("\n");
  const kids = props.children ?? node.children;
  const childNodes = kids === undefined ? [] : Array.isArray(kids) ? kids : [kids];
  const codes = styleCodes(props);
  let lines;
  if (type === "text" || type === "span" || (childNodes.length && childNodes.every((c) => typeof c === "string" || typeof c === "number" || (c && (c.type === "span" || c.type === "text"))))) {
    const inline = childNodes.map((child) => {
      if (typeof child === "string" || typeof child === "number") return applyStyle(String(child), codes);
      return layout(child, depth + 1).join(" ");
    }).join("");
    lines = inline === "" && typeof props.children === "string" ? [applyStyle(props.children, codes)] : inline.split("\n");
  } else if (props.flexDirection === "row" || props.flex_direction === "row") {
    const blocks = childNodes.map((child) => layout(child, depth + 1)).filter((block) => block.length);
    const gap = num(props.gap ?? props.columnGap);
    const height = Math.max(0, ...blocks.map((block) => block.length));
    const widths = blocks.map((block) => Math.max(0, ...block.map(visibleWidth)));
    lines = Array.from({ length: height }, (_, row) =>
      blocks.map((block, i) => padVisible(block[row] ?? "", widths[i])).join(" ".repeat(gap)).replace(/\s+$/, ""));
    if (codes.length) lines = lines.map((line) => applyStyle(line, codes));
  } else {
    const gap = num(props.gap ?? props.rowGap);
    lines = [];
    childNodes.forEach((child, index) => {
      const block = layout(child, depth + 1);
      if (!block.length) return;
      if (lines.length && gap) lines.push(...Array(gap).fill(""));
      lines.push(...block);
    });
    if (codes.length) lines = lines.map((line) => (line ? applyStyle(line, codes) : line));
  }
  const width = num(props.width);
  if (width) {
    lines = lines.map((line) => {
      const plain = line.replace(/\x1b\[[0-9;]*m/g, "");
      if (visibleWidth(line) > width) {
        let out = "", used = 0;
        for (const ch of plain) { const w = ch.codePointAt(0) >= 0x1100 ? 2 : 1; if (used + w > width) break; out += ch; used += w; }
        return applyStyle(out, codes);
      }
      const justify = props.justifyContent;
      if (justify === "flex-end" || justify === "end") return " ".repeat(width - visibleWidth(line)) + line;
      if (justify === "center") return " ".repeat(Math.floor((width - visibleWidth(line)) / 2)) + line;
      return padVisible(line, width);
    });
  }
  const height = num(props.height);
  if (height) lines = lines.slice(0, height).concat(Array(Math.max(0, height - lines.length)).fill(""));
  const padL = num(props.paddingLeft ?? props.padding), padR = num(props.paddingRight ?? props.padding);
  const padT = num(props.paddingTop ?? props.padding), padB = num(props.paddingBottom ?? props.padding);
  const marL = num(props.marginLeft ?? props.margin), marT = num(props.marginTop ?? props.margin), marB = num(props.marginBottom ?? props.margin);
  if (padL || padR || marL) lines = lines.map((line) => " ".repeat(marL + padL) + line + " ".repeat(padR));
  if (padT || marT) lines = Array(padT + marT).fill("").concat(lines);
  if (padB || marB) lines = lines.concat(Array(padB + marB).fill(""));
  return lines;
};
let lastSlotInput = { sessionID: "", name: "", width: 80, presentation: "panel", focused: false };
const slotTexts = (input) => {
  if (input) lastSlotInput = { ...lastSlotInput, ...input };
  const current = lastSlotInput;
  return slotClaims.map((claim) => {
  let text = "";
  try {
    // panel-host.tsx Slot input: name/sessionID plain, width/
    // presentation/focused getters, focus/close/toggleFullscreen
    // callbacks into the host TUI.
    const rendered = claim.render({
      name: current.name ?? "",
      sessionID: current.sessionID ?? "",
      get width() { return current.width ?? 80; },
      get presentation() { return current.presentation ?? "panel"; },
      get focused() { return current.focused === true; },
      focus: () => send({ type: "panel_focus" }),
      close: () => { panelState = undefined; send({ type: "panel_close" }); },
      toggleFullscreen: () => {
        if (panelState) panelState = { ...panelState, presentation: panelState.presentation === "fullscreen" ? "panel" : "fullscreen" };
        send({ type: "panel_toggle", presentation: panelState?.presentation ?? "panel" });
      },
    });
    if (typeof rendered === "string" || typeof rendered === "number") {
      if (!claim.crashed) {
        claim.crashed = true;
        toasts.push({ variant: "error", title: "Plugin", message: `${claim.plugin || "plugin"} crashed in slot ${claim.path}: rendered bare text; wrap it in <text>` });
      }
    } else text = layout(rendered).join("\n").replace(/\n+$/, "");
  } catch (e) {
    if (!claim.crashed) {
      claim.crashed = true;
      toasts.push({ variant: "error", title: "Plugin", message: `${claim.plugin || "plugin"} crashed in slot ${claim.path}: ${String(e?.message || e)}` });
    }
  }
  return { placement: claim.placement, path: claim.path, text: text.trim() === "" ? "" : text };
  });
};
const pages = [];
const memoryStores = new Map();
const proxy = () => new Proxy(function () {}, {
  get: (t, k) => {
    if (k === Symbol.toPrimitive) return () => "";
    if (k === "then") return undefined;
    return proxy();
  },
  apply: () => Promise.resolve(undefined),
});
const storage = {
  store: (key, opts) => {
    if (!memoryStores.has(key)) memoryStores.set(key, structuredClone(opts?.initial ?? {}));
    const value = memoryStores.get(key);
    return [value, async (mutate) => { mutate(value); }];
  },
  memory: (key, opts) => {
    if (!memoryStores.has(key)) memoryStores.set(key, structuredClone(opts?.initial ?? {}));
    const value = memoryStores.get(key);
    return [value, (mutate) => { mutate(value); }];
  },
};
const evalEnabled = (value) => {
  if (value === undefined) return true;
  if (typeof value === "function") { try { return value() !== false; } catch { return false; } }
  return value !== false;
};
const layerMeta = (layer) => {
  let target = null, targetActive = true;
  if (typeof layer.target === "function") {
    try {
      const node = layer.target();
      targetActive = node != null;
      target = node?.id ?? node?.type ?? null;
    } catch { targetActive = false; }
  }
  return {
    mode: typeof layer.mode === "string" ? layer.mode : "base",
    priority: Number.isFinite(layer.priority) ? layer.priority : 0,
    enabled: evalEnabled(layer.enabled),
    target: target == null ? null : String(target),
    targetActive,
  };
};
const validateCommands = (list) => {
  for (const cmd of list || []) {
    if (cmd.id !== undefined) {
      if (!cmd.id) throw new Error("Keymap command IDs cannot be empty");
      if (typeof cmd.bind === "string" && !cmd.bind) throw new Error("Keymap command bindings cannot be empty");
    } else {
      if (cmd.palette) throw new Error("Palette commands require an ID");
      if (cmd.slash) throw new Error("Slash commands require an ID");
      if (typeof cmd.bind !== "string") throw new Error("Inline keymap commands require bind");
      if (!cmd.bind) throw new Error("Keymap command bindings cannot be empty");
    }
  }
};
const commandList = () => [...commands.entries()].map(([key, c]) => ({
  key,
  id: c.id ?? null,
  title: c.title ?? null,
  description: c.description ?? null,
  group: c.group ?? null,
  slash: c.slash?.name ?? null,
  aliases: c.slash?.aliases ?? [],
  arguments: c.slash?.arguments === true,
  bind: typeof c.bind === "string" ? c.bind : null,
  bindDisabled: c.bind === false,
  palette: c.palette === true,
  suggested: typeof c.suggested === "function" ? !!c.suggested() : c.suggested === true,
  enabled: evalEnabled(c.enabled),
  mode: c.__layer.mode,
  priority: c.__layer.priority,
  layerEnabled: c.__layer.enabled,
  target: c.__layer.target,
  targetActive: c.__layer.targetActive,
}));
let pluginID = entry;
const context = {
  options: {},
  location: undefined,
  app: { version, channel: "latest" },
  renderer: proxy(),
  client: proxy(),
  data: proxy(),
  attention: {
    notify: async (opts) => ({ ok: false, notification: false, sound: false, skipped: "attention_disabled" }),
  },
  theme: proxy(),
  themeMode: "dark",
  markdown: {
    registerCodeBlockRenderer: () => () => {},
    registerInlineMathRenderer: () => () => {},
  },
  keymap: {
    layer: (factory) => {
      const layer = factory() || {};
      validateCommands(layer.commands);
      const meta = layerMeta(layer);
      for (const cmd of layer.commands || []) {
        const key = cmd.id || cmd.slash?.name || cmd.title || cmd.bind || String(commands.size);
        commands.set(key, { ...cmd, __layer: meta });
      }
      for (const id of layer.bindings || []) layerBindings.push({ id, ...meta });
    },
    dispatch: (id, input) => { const c = commands.get(id); if (c) return c.run?.(input); },
    shortcuts: () => [],
    commands: () => [...commands.values()],
    pending: () => [],
    active: () => [],
    mode: {
      current: () => modeStack[modeStack.length - 1] || "base",
      push: (mode) => { modeStack.push(mode); return () => { const i = modeStack.lastIndexOf(mode); if (i >= 0) modeStack.splice(i, 1); }; },
    },
  },
  storage,
  ui: {
    dialog: {
      show: (render, onClose) => {
        let text = "";
        try {
          const rendered = typeof render === "function" ? render() : render;
          text = layout(rendered).join("\n");
        } catch {}
        dialogRequest("show", { title: "", message: text }).then(() => { try { onClose?.(); } catch {} });
      },
      set: (opts) => { send({ type: "dialog_set", size: opts?.size ?? "medium", centered: opts?.centered === true }); },
      clear: () => { send({ type: "dialog_clear" }); },
      alert: async (opts) => { await dialogRequest("alert", opts); },
      confirm: async (opts) => {
        const answer = await dialogRequest("confirm", opts);
        return answer === null || answer === undefined ? undefined : answer === true;
      },
      prompt: async (opts) => {
        const answer = await dialogRequest("prompt", opts);
        return typeof answer === "string" ? answer : undefined;
      },
      select: async (opts) => {
        const answer = await dialogRequest("select", opts);
        if (typeof answer !== "number") return undefined;
        return (opts?.options || [])[answer]?.value;
      },
    },
    toast: { show: (opts) => toasts.push(opts) },
    format: { path: (v) => v },
    router: {
      register: (page) => { pages.push(page.name); return () => {}; },
      navigate: () => {},
      current: () => ({ type: "home" }),
    },
    panel: {
      open: (name, options) => { panelState = { name, presentation: options?.presentation ?? "panel" }; send({ type: "panel_open", name, presentation: panelState.presentation }); return true; },
      close: () => { panelState = undefined; send({ type: "panel_close" }); },
      current: () => panelState ? { name: panelState.name, sessionID: lastSlotInput.sessionID ?? "" } : undefined,
    },
    tabs: {
      enabled: () => true,
      list: () => [],
      open: () => false,
      focus: () => false,
      move: () => false,
      close: () => false,
    },
    model: {
      current: () => undefined,
      variant: { list: () => [], set: () => false },
    },
    slot: (claim) => {
      const kinds = ["prepend", "append", "before", "after", "replace"].filter((k) => claim[k] !== undefined);
      if (kinds.length !== 1) throw new Error("Slot claim requires exactly one placement key");
      const kind = kinds[0];
      const key = `slot#${claimsSeq++}`;
      slots.push(kind + ":" + claim[kind]);
      const record = { key, placement: kind, path: claim[kind], render: claim.render, plugin: pluginID };
      if (typeof claim.render === "function") slotClaims.push(record);
      let registered = true;
      return () => {
        if (!registered) return;
        registered = false;
        const i = slotClaims.indexOf(record);
        if (i >= 0) slotClaims.splice(i, 1);
        const j = slots.indexOf(kind + ":" + claim[kind]);
        if (j >= 0) slots.splice(j, 1);
      };
    },
  },
};
let cleanup;
try {
  const mod = await import(entry);
  const def = mod.default || mod.plugin || mod;
  if (!def || typeof def.setup !== "function") throw new Error("plugin has no setup");
  pluginID = def.id || entry;
  cleanup = await def.setup(context);
  send({
    type: "ready",
    id: pluginID,
    commands: commandList(),
    bindings: layerBindings,
    modes: modeStack,
    toasts, slots, slotTexts: slotTexts(), pages,
  });
  toasts = [];
} catch (e) {
  send({ type: "error", message: String(e?.message || e) });
  process.exit(1);
}
let buffer = "";
process.stdin.setEncoding("utf8");
process.stdin.on("data", async (chunk) => {
  buffer += chunk;
  let at;
  while ((at = buffer.indexOf("\n")) >= 0) {
    const line = buffer.slice(0, at);
    buffer = buffer.slice(at + 1);
    if (!line.trim()) continue;
    let msg;
    try { msg = JSON.parse(line); } catch { continue; }
    if (msg.type === "dialog_result") {
      const resolve = dialogPending.get(msg.seq);
      if (resolve) { dialogPending.delete(msg.seq); dialogOpts.delete(msg.seq); resolve(msg.value ?? null); }
    } else if (msg.type === "dialog_search") {
      const entry2 = dialogOpts.get(msg.seq);
      let indices = null;
      try {
        const opts = entry2?.opts;
        if (opts && typeof opts.search === "function") {
          const enabled = (opts.options || []).map((o, i) => [o, i]).filter(([o]) => !o.disabled);
          const results = opts.search(msg.query ?? "", enabled.map(([o]) => o)) || [];
          indices = results.map((result) => {
            const found = enabled.find(([o]) => o === result || JSON.stringify(o.value) === JSON.stringify(result?.value));
            return found ? found[1] : -1;
          }).filter((i) => i >= 0);
        }
      } catch { indices = null; }
      send({ type: "dialog_search_result", seq: msg.seq, indices });
    } else if (msg.type === "dialog_action") {
      const entry2 = dialogOpts.get(msg.seq);
      let error = null;
      try {
        const action = (entry2?.opts?.actions || [])[msg.index];
        if (action) {
          if (action.selection === "none") await action.onTrigger();
          else await action.onTrigger((entry2.opts.options || [])[msg.selected]?.value);
        }
      } catch (e) { error = String(e?.message || e); }
      send({ type: "dialog_action_result", seq: msg.seq, error });
    } else if (msg.type === "slot_render") {
      send({ type: "slot_texts_result", slotTexts: slotTexts(msg.input || {}), toasts });
      toasts = [];
    } else if (msg.type === "dispatch") {
      const cmd = commands.get(msg.id)
        || [...commands.values()].find((c) => c.slash?.name === msg.id || c.slash?.aliases?.includes(msg.id));
      let error = null;
      try { await cmd?.run?.(msg.input); } catch (e) { error = String(e?.message || e); }
      send({ type: "result", toasts, slotTexts: slotTexts(), commands: commandList(), bindings: layerBindings, modes: modeStack, error });
      toasts = [];
    } else if (msg.type === "cleanup") {
      try { await cleanup?.(); } catch {}
      send({ type: "cleaned", toasts });
      process.exit(0);
    }
  }
});
|}

let find_runtime () =
  match Bun_path.find () with
  | Some bun -> Some bun
  | None ->
      let dirs =
        match Sys.getenv_opt "PATH" with
        | Some path -> String.split_on_char ':' path
        | None -> []
      in
      List.find_map
        (fun dir ->
          let candidate = Filename.concat dir "node" in
          try
            Unix.access candidate [ Unix.X_OK ];
            Some candidate
          with Unix.Unix_error _ -> None)
        dirs

let string_field fields name =
  match List.assoc_opt name fields with
  | Some (Json.String value) -> Some value
  | _ -> None

let toasts_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Option.map
                (fun message ->
                  {
                    title = string_field fields "title";
                    message;
                    variant = string_field fields "variant";
                  })
                (string_field fields "message")
          | _ -> None)
        items
  | _ -> []

let commands_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Some
                {
                  key =
                    Option.value (string_field fields "key")
                      ~default:
                        (Option.value (string_field fields "id")
                           ~default:"");
                  id = string_field fields "id";
                  title = string_field fields "title";
                  description = string_field fields "description";
                  group = string_field fields "group";
                  slash_name = string_field fields "slash";
                  slash_aliases =
                    (match List.assoc_opt "aliases" fields with
                     | Some (Json.Array aliases) ->
                         List.filter_map
                           (function Json.String a -> Some a | _ -> None)
                           aliases
                     | _ -> []);
                  slash_arguments =
                    (match List.assoc_opt "arguments" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  bind = string_field fields "bind";
                  bind_disabled =
                    (match List.assoc_opt "bindDisabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  enabled =
                    (match List.assoc_opt "enabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  layer_mode =
                    Option.value (string_field fields "mode")
                      ~default:"base";
                  layer_priority =
                    (match List.assoc_opt "priority" fields with
                     | Some (Json.Number n) ->
                         int_of_string_opt n |> Option.value ~default:0
                     | _ -> 0);
                  layer_enabled =
                    (match List.assoc_opt "layerEnabled" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  layer_target = string_field fields "target";
                  layer_target_active =
                    (match List.assoc_opt "targetActive" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> true);
                  palette =
                    (match List.assoc_opt "palette" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                  suggested =
                    (match List.assoc_opt "suggested" fields with
                     | Some (Json.Bool b) -> b
                     | _ -> false);
                }
          | _ -> None)
        items
  | _ -> []

let bindings_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields ->
              Option.map
                (fun binding_id ->
                  {
                    binding_id;
                    binding_mode =
                      Option.value (string_field fields "mode")
                        ~default:"base";
                    binding_priority =
                      (match List.assoc_opt "priority" fields with
                       | Some (Json.Number n) ->
                           int_of_string_opt n |> Option.value ~default:0
                       | _ -> 0);
                    binding_enabled =
                      (match List.assoc_opt "enabled" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> true);
                    binding_target_active =
                      (match List.assoc_opt "targetActive" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> true);
                  })
                (string_field fields "id")
          | _ -> None)
        items
  | _ -> []

let slot_texts_of_json = function
  | Json.Array items ->
      List.filter_map
        (function
          | Json.Object fields -> (
              match
                ( string_field fields "placement",
                  string_field fields "path",
                  string_field fields "text" )
              with
              | Some placement, Some path, Some text when text <> "" ->
                  Some (placement, path, text)
              | _ -> None)
          | _ -> None)
        items
  | _ -> []

let dialog_request_of_fields ?(size = "medium") ?(centered = false) fields =
  {
    kind = Option.value (string_field fields "kind") ~default:"alert";
    title = Option.value (string_field fields "title") ~default:"";
    message = string_field fields "message";
    description = string_field fields "description";
    placeholder = string_field fields "placeholder";
    value = string_field fields "value";
    confirm_label = string_field fields "confirmLabel";
    cancel_label = string_field fields "cancelLabel";
    current_index =
      (match List.assoc_opt "currentIndex" fields with
       | Some (Json.Number n) -> int_of_string_opt n
       | _ -> None);
    actions =
      (match List.assoc_opt "actions" fields with
       | Some (Json.Array items) ->
           List.filter_map
             (function
               | Json.Object action ->
                   Some
                     {
                       action_bind = string_field action "bind";
                       action_title =
                         Option.value (string_field action "title")
                           ~default:"";
                       action_side = string_field action "side";
                       action_selection =
                         Option.value (string_field action "selection")
                           ~default:"required";
                     }
               | _ -> None)
             items
       | _ -> []);
    size;
    centered;
    search_fn = None;
    action_fn = None;
    clear_poll = (fun () -> `None);
    options =
      (match List.assoc_opt "options" fields with
       | Some (Json.Array items) ->
           List.filter_map
             (function
               | Json.Object option ->
                   Some
                     {
                       option_title =
                         Option.value (string_field option "title")
                           ~default:"";
                       option_description =
                         string_field option "description";
                       option_footer = string_field option "footer";
                       option_category = string_field option "category";
                       option_disabled =
                         (match List.assoc_opt "disabled" option with
                          | Some (Json.Bool b) -> b
                          | _ -> false);
                     }
               | _ -> None)
             items
       | _ -> []);
  }

let strings_of_json = function
  | Json.Array items ->
      List.filter_map (function Json.String s -> Some s | _ -> None) items
  | _ -> []

(* Entry resolution: a directory plugin resolves package.json
   exports["./tui"] / main, else index.{ts,js,mjs}; a file entry
   is used as-is. *)
let resolve_entry path =
  if Sys.is_directory path then
    match Plugin_ocaml.resolve_tui_entry path with
    | Some _ as found -> found
    | None -> begin
    let manifest = Filename.concat path "package.json" in
    let from_manifest =
      try
        let ic = open_in manifest in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        match Json.parse text with
        | Ok (Json.Object fields) -> (
            let exports_tui =
              match List.assoc_opt "exports" fields with
              | Some (Json.Object exports) -> (
                  match List.assoc_opt "./tui" exports with
                  | Some (Json.String entry) -> Some entry
                  | Some (Json.Object conditions) ->
                      List.find_map
                        (fun key -> string_field conditions key)
                        [ "import"; "default"; "bun"; "node" ]
                  | _ -> None)
              | _ -> None
            in
            match exports_tui with
            | Some _ as found -> found
            | None -> string_field fields "main")
        | _ -> None
      with _ -> None
    in
    match from_manifest with
    | Some entry -> Some (Filename.concat path entry)
    | None ->
        List.find_map
          (fun name ->
            let candidate = Filename.concat path name in
            if Sys.file_exists candidate then Some candidate else None)
          [ "index.ts"; "index.js"; "index.mjs"; "tui.ts"; "tui.js" ]
    end
  else if Sys.file_exists path then Some path
  else None


(* Buffered host line reader over the raw fd: input_line would
   pre-buffer bytes the dialog clear/set poll must see. *)
let host_read_line ?(timeout_s = 120.) ic inbuf pending_lines =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let take_line () =
    match String.index_opt !inbuf '\n' with
    | Some at ->
        let line = String.sub !inbuf 0 at in
        inbuf :=
          String.sub !inbuf (at + 1) (String.length !inbuf - at - 1);
        Some line
    | None -> None
  in
  let rec go () =
    match !pending_lines with
    | line :: rest ->
        pending_lines := rest;
        Some line
    | [] -> (
        match take_line () with
        | Some _ as line -> line
        | None ->
            let chunk = Bytes.create 4096 in
            let fd = Unix.descr_of_in_channel ic in
            let remaining = deadline -. Unix.gettimeofday () in
            if remaining <= 0. then None
            else
              match Unix.select [ fd ] [] [] remaining with
              | [], _, _ -> None
              | _ -> (
                  match Unix.read fd chunk 0 4096 with
             | 0 -> None
             | count ->
                      inbuf := !inbuf ^ Bytes.sub_string chunk 0 count;
                      go ()
                  | exception Unix.Unix_error _ -> None))
  in
  go ()

(* Non-blocking drain of host lines while a dialog is open:
   dialog_clear/dialog_set are consumed live, anything else
   queues for the request loop. Host EOF clears (PluginBoundary
   onCrash dialog.clear). *)
let host_poll_dialog loaded =
  let fd = Unix.descr_of_in_channel loaded.ic in
  let rec drain () =
    match Unix.select [ fd ] [] [] 0. with
    | [], _, _ -> `None
    | _ ->
        let chunk = Bytes.create 4096 in
        (match Unix.read fd chunk 0 4096 with
         | 0 ->
             loaded.alive <- false;
             `Clear
         | count ->
             loaded.inbuf :=
               !(loaded.inbuf) ^ Bytes.sub_string chunk 0 count;
             let rec lines () =
               match String.index_opt !(loaded.inbuf) '\n' with
               | None -> drain ()
               | Some at ->
                   let line = String.sub !(loaded.inbuf) 0 at in
                   loaded.inbuf :=
                     String.sub !(loaded.inbuf) (at + 1)
                       (String.length !(loaded.inbuf) - at - 1);
                   (match Json.parse line with
                    | Ok (Json.Object fields)
                      when string_field fields "type"
                           = Some "dialog_clear" ->
                        `Clear
                    | Ok (Json.Object fields)
                      when string_field fields "type"
                           = Some "dialog_set" ->
                        let size =
                          Option.value (string_field fields "size")
                            ~default:"medium"
                        in
                        let centered =
                          match List.assoc_opt "centered" fields with
                          | Some (Json.Bool b) -> b
                          | _ -> false
                        in
                        loaded.dialog_size <- size;
                        loaded.dialog_centered <- centered;
                        `Set (size, centered)
                    | _ ->
                        loaded.pending_lines :=
                          !(loaded.pending_lines) @ [ line ];
                        lines ())
             in
             lines ()
         | exception Unix.Unix_error _ -> `None)
  in
  try drain () with Unix.Unix_error _ -> `None

let load ?(version = "2.5.1") entry =
  match resolve_entry entry with
  | None -> Error ("TUI plugin entry not found: " ^ entry)
  | Some resolved -> (
      (* OCaml TUI plugin: the executable itself speaks the
         ready/dispatch/slot_render/cleanup NDJSON protocol.
         JS entries need the legacy opt-in; otherwise an
         explicit migration error, never a silent skip and
         never a Bun/Node spawn. *)
      let program_args =
        match Plugin_ocaml.classify resolved with
        | Plugin_ocaml.Ocaml_executable ->
            Ok (resolved, [| resolved; version |])
        | Plugin_ocaml.Ocaml_source ->
            Error (Plugin_ocaml.source_error resolved)
        | _ when not (Plugin_ocaml.legacy_allowed ()) ->
            Error (Plugin_ocaml.migration_error resolved)
        | _ -> (
            match find_runtime () with
            | None -> Error "no bun or node runtime for TUI plugin host"
            | Some runtime ->
                let script =
                  Filename.temp_file "opencode-tui-plugin-host" ".mjs"
                in
                let oc_script = open_out script in
                output_string oc_script host_script;
                close_out oc_script;
                Ok (runtime, [| runtime; script; resolved; version |]))
      in
      match program_args with
      | Error _ as error -> error
      | Ok (runtime, argv) ->
      (* Not open_process_args_full: its parent ends are not
         close-on-exec, so the long-lived host (and any concurrent
         spawn) inherits the stdin write end and host stdin never
         reaches EOF. Cloexec pipes dup onto stdio in the child. *)
      let stdin_read, stdin_write = Unix.pipe ~cloexec:true () in
      let stdout_read, stdout_write = Unix.pipe ~cloexec:true () in
      let stderr_read, stderr_write = Unix.pipe ~cloexec:true () in
      let pid =
        Unix.create_process_env runtime argv
          (Unix.environment ()) stdin_read stdout_write stderr_write
      in
      List.iter Unix.close [ stdin_read; stdout_write; stderr_write ];
      let ic = Unix.in_channel_of_descr stdout_read in
      let oc = Unix.out_channel_of_descr stdin_write in
      let _ec = Unix.in_channel_of_descr stderr_read in
      (* drain stderr so a chatty/crashing host cannot block on a
         full pipe while we wait for its stdout protocol lines *)
      ignore
        (Thread.create
           (fun () ->
             try
               while true do
                 ignore (input_line _ec)
               done
             with End_of_file | Sys_error _ -> ())
           ());
      (* setup may ui.dialog.show before the TUI exists: queue
         the fire-and-forget show for the TUI to present after
         startup (the original shows it during activation).
         Awaited alert/confirm/prompt/select during setup would
         block host activation before ready, so answer undefined
         at once instead of deadlocking; dialog.set records
         presentation *)
      let pending_dialogs = ref [] in
      let inbuf = ref "" in
      let pending_lines = ref [] in
      let dialog_size = ref "medium" in
      let dialog_centered = ref false in
      let rec read_ready () =
        match host_read_line ic inbuf pending_lines with
        | Some line -> (
            match Json.parse line with
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog" ->
                let seq =
                  match List.assoc_opt "seq" fields with
                  | Some (Json.Number n) ->
                      int_of_string_opt n |> Option.value ~default:0
                  | _ -> 0
                in
                let request =
                  dialog_request_of_fields ~size:!dialog_size
                    ~centered:!dialog_centered fields
                in
                if request.kind = "show" then
                  pending_dialogs :=
                    !pending_dialogs @ [ (seq, request) ]
                else begin
                  output_string oc
                    (Json.to_string
                       (Json.Object
                          [
                            ("type", Json.String "dialog_result");
                            ("seq", Json.Number (string_of_int seq));
                            ("value", Json.Null);
                          ])
                    ^ "\n");
                  flush oc
                end;
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "panel_open"
                   || string_field fields "type" = Some "panel_close" ->
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog_set" ->
                dialog_size :=
                  Option.value (string_field fields "size")
                    ~default:"medium";
                dialog_centered :=
                  (match List.assoc_opt "centered" fields with
                   | Some (Json.Bool b) -> b
                   | _ -> false);
                read_ready ()
            | Ok (Json.Object fields)
              when string_field fields "type" = Some "dialog_clear" ->
                (* clear during setup closes the queued show *)
                (match List.rev !pending_dialogs with
                 | (seq, _) :: rest ->
                     pending_dialogs := List.rev rest;
                     output_string oc
                       (Json.to_string
                          (Json.Object
                             [
                               ("type", Json.String "dialog_result");
                               ("seq", Json.Number (string_of_int seq));
                               ("value", Json.Null);
                             ])
                       ^ "\n");
                     flush oc
                 | [] -> ());
                read_ready ()
            | _ -> Some line)
        | None -> None
      in
      (match read_ready () with
       | None ->
           Error ("TUI plugin host exited loading " ^ entry)
       | Some line -> (
           match Json.parse line with
           | Ok (Json.Object fields) -> (
               match string_field fields "type" with
               | Some "ready" ->
                   Ok
                     {
                       plugin_id =
                         Option.value (string_field fields "id")
                           ~default:entry;
                       entry;
                       commands =
                         commands_of_json
                           (Option.value
                              (List.assoc_opt "commands" fields)
                              ~default:Json.Null);
                       bindings =
                         bindings_of_json
                           (Option.value
                              (List.assoc_opt "bindings" fields)
                              ~default:Json.Null);
                       modes =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "modes" fields)
                              ~default:Json.Null);
                       pending_dialogs = !pending_dialogs;
                       dialog_size = !dialog_size;
                       dialog_centered = !dialog_centered;
                       panel_state = None;
                       panel_events = [];
                       toasts =
                         toasts_of_json
                           (Option.value
                              (List.assoc_opt "toasts" fields)
                              ~default:Json.Null);
                       slots =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "slots" fields)
                              ~default:Json.Null);
                       slot_texts =
                         slot_texts_of_json
                           (Option.value
                              (List.assoc_opt "slotTexts" fields)
                              ~default:Json.Null);
                       pages =
                         strings_of_json
                           (Option.value
                              (List.assoc_opt "pages" fields)
                              ~default:Json.Null);
                       oc;
                       ic;
                       inbuf;
                       pending_lines;
                       pid;
                       alive = true;
                     }
               | _ ->
                   Error
                     (Option.value (string_field fields "message")
                        ~default:("TUI plugin failed to load: " ^ entry)))
           | _ -> Error ("TUI plugin host protocol error: " ^ entry))))

(* One host round-trip; ui.dialog requests arriving mid-run are
   answered through [on_dialog] (None answers undefined) and the
   run continues until its result line. *)
let send_dialog_result loaded seq answer =
  output_string loaded.oc
    (Json.to_string
       (Json.Object
          [
            ("type", Json.String "dialog_result");
            ("seq", Json.Number (string_of_int seq));
            ("value", answer);
          ])
    ^ "\n");
  flush loaded.oc

(* Answer a setup-time dialog queued in [pending_dialogs]. *)
let answer_pending_dialog loaded seq answer =
  loaded.pending_dialogs <-
    List.filter (fun (pending, _) -> pending <> seq) loaded.pending_dialogs;
  if loaded.alive then
    try send_dialog_result loaded seq answer with Sys_error _ -> ()

let request ?on_dialog loaded payload =
  if not loaded.alive then Error "TUI plugin host is not running"
  else
    try
      output_string loaded.oc (Json.to_string payload ^ "\n");
      flush loaded.oc;
      let seq_of fields =
        match List.assoc_opt "seq" fields with
        | Some (Json.Number n) ->
            int_of_string_opt n |> Option.value ~default:0
        | _ -> 0
      in
      let rec read () =
        match host_read_line loaded.ic loaded.inbuf loaded.pending_lines with
        | None ->
            loaded.alive <- false;
            Error "TUI plugin host exited"
        | Some line -> (
            match Json.parse line with
            | Ok (Json.Object fields) -> (
                match string_field fields "type" with
                | Some "panel_open" ->
                    loaded.panel_state <-
                      Some
                        ( Option.value (string_field fields "name")
                            ~default:"",
                          Option.value
                            (string_field fields "presentation")
                            ~default:"panel" );
                    read ()
                | Some "panel_close" ->
                    loaded.panel_state <- None;
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_close ];
                    read ()
                | Some "panel_focus" ->
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_focus ];
                    read ()
                | Some "panel_toggle" ->
                    let presentation =
                      Option.value (string_field fields "presentation")
                        ~default:"panel"
                    in
                    (match loaded.panel_state with
                     | Some (name, _) ->
                         loaded.panel_state <- Some (name, presentation)
                     | None -> ());
                    loaded.panel_events <-
                      loaded.panel_events @ [ Panel_toggle presentation ];
                    read ()
                | Some "dialog_set" ->
                    loaded.dialog_size <-
                      Option.value (string_field fields "size")
                        ~default:"medium";
                    loaded.dialog_centered <-
                      (match List.assoc_opt "centered" fields with
                       | Some (Json.Bool b) -> b
                       | _ -> false);
                    read ()
                | Some "dialog_clear" -> read ()
                | Some "dialog" ->
                    let seq = seq_of fields in
                    let request =
                      dialog_request_of_fields ~size:loaded.dialog_size
                        ~centered:loaded.dialog_centered fields
                    in
                    (* DialogSelect search/action round-trips run
                       while the dialog is open: the host answers
                       on the same pipe before dialog_result *)
                    let round_trip payload result_type =
                      output_string loaded.oc
                        (Json.to_string payload ^ "\n");
                      flush loaded.oc;
                      let rec await () =
                        match
                          host_read_line loaded.ic loaded.inbuf
                            loaded.pending_lines
                        with
                        | None -> None
                        | Some line -> (
                            match Json.parse line with
                            | Ok (Json.Object reply)
                              when string_field reply "type"
                                   = Some result_type ->
                                Some reply
                            | Ok (Json.Object reply)
                              when string_field reply "type"
                                   = Some "dialog" ->
                                (* an action opened another dialog *)
                                let nested_seq = seq_of reply in
                                let nested =
                                  dialog_request_of_fields
                                    ~size:loaded.dialog_size
                                    ~centered:loaded.dialog_centered reply
                                in
                                nested.clear_poll <-
                                  (fun () -> host_poll_dialog loaded);
                                let answer =
                                  match on_dialog with
                                  | Some handler -> handler nested
                                  | None -> Json.Null
                                in
                                send_dialog_result loaded nested_seq
                                  answer;
                                await ()
                            | _ -> await ())
                      in
                      await ()
                    in
                    if
                      match List.assoc_opt "hasSearch" fields with
                      | Some (Json.Bool b) -> b
                      | _ -> false
                    then
                      request.search_fn <-
                        Some
                          (fun query ->
                            match
                              round_trip
                                (Json.Object
                                   [
                                     ("type", Json.String "dialog_search");
                                     ( "seq",
                                       Json.Number (string_of_int seq) );
                                     ("query", Json.String query);
                                   ])
                                "dialog_search_result"
                            with
                            | Some reply -> (
                                match List.assoc_opt "indices" reply with
                                | Some (Json.Array indices) ->
                                    Some
                                      (List.filter_map
                                         (function
                                           | Json.Number n ->
                                               int_of_string_opt n
                                           | _ -> None)
                                         indices)
                                | _ -> None)
                            | None -> None);
                    if request.actions <> [] then
                      request.action_fn <-
                        Some
                          (fun index selected ->
                            ignore
                              (round_trip
                                 (Json.Object
                                    ([
                                       ( "type",
                                         Json.String "dialog_action" );
                                       ( "seq",
                                         Json.Number (string_of_int seq) );
                                       ( "index",
                                         Json.Number
                                           (string_of_int index) );
                                     ]
                                    @
                                    match selected with
                                    | Some selected ->
                                        [
                                          ( "selected",
                                            Json.Number
                                              (string_of_int selected) );
                                        ]
                                    | None -> []))
                                 "dialog_action_result"));
                    request.clear_poll <-
                      (fun () -> host_poll_dialog loaded);
                    let answer =
                      match on_dialog with
                      | Some handler -> handler request
                      | None -> Json.Null
                    in
                    send_dialog_result loaded seq answer;
                    read ()
                | _ -> Ok fields)
            | _ -> Error "TUI plugin host protocol error")
      in
      read ()
    with Sys_error message -> Error message

(* Re-render slot claims with the real panel-host input
   (name/sessionID/width/presentation/focused). The host
   re-invokes render functions and re-evaluates Solid getters
   (Show/For/Switch approximated in layout), so signal-driven
   JSX stays current across wiring ticks. Returns fresh texts
   plus focus/close/toggle events raised during render. *)
let render_slots loaded (input : slot_input) =
  let payload =
    Json.Object
      [
        ("type", Json.String "slot_render");
        ( "input",
          Json.Object
            [
              ("sessionID", Json.String input.session_id);
              ("name", Json.String input.name);
              ("width", Json.Number (string_of_int input.width));
              ("presentation", Json.String input.presentation);
              ("focused", Json.Bool input.focused);
            ] );
      ]
  in
  match request loaded payload with
  | Error _ -> (loaded.slot_texts, [])
  | Ok fields ->
      (match List.assoc_opt "slotTexts" fields with
       | Some texts -> loaded.slot_texts <- slot_texts_of_json texts
       | None -> ());
      let events = loaded.panel_events in
      loaded.panel_events <- [];
      (loaded.slot_texts, events)

(* keymap.dispatch: run a registered command in the host,
   returning toasts it showed and any error. *)
let dispatch ?on_dialog loaded ~id ?input () =
  let payload =
    Json.Object
      ([ ("type", Json.String "dispatch"); ("id", Json.String id) ]
      @
      match input with
      | Some input -> [ ("input", Json.String input) ]
      | None -> [])
  in
  match request ?on_dialog loaded payload with
  | Error _ as error -> error
  | Ok fields ->
      (match List.assoc_opt "slotTexts" fields with
       | Some texts -> loaded.slot_texts <- slot_texts_of_json texts
       | None -> ());
      (match List.assoc_opt "commands" fields with
       | Some commands -> loaded.commands <- commands_of_json commands
       | None -> ());
      (match List.assoc_opt "bindings" fields with
       | Some bindings -> loaded.bindings <- bindings_of_json bindings
       | None -> ());
      (match List.assoc_opt "modes" fields with
       | Some modes -> loaded.modes <- strings_of_json modes
       | None -> ());
      let toasts =
        toasts_of_json
          (Option.value (List.assoc_opt "toasts" fields) ~default:Json.Null)
      in
      (match string_field fields "error" with
       | Some message -> Error message
       | None -> Ok toasts)

(* deactivate: run the setup cleanup in the host, then reap it. *)
let deactivate loaded =
  if loaded.alive then begin
    ignore
      (request loaded (Json.Object [ ("type", Json.String "cleanup") ]));
    loaded.alive <- false;
    (try ignore (Unix.waitpid [] loaded.pid) with Unix.Unix_error _ -> ())
  end
