//! opencode plugin SDK for Rust (single file, no crates).
//!
//! A plugin is an executable named `server` and/or `tui`
//! speaking NDJSON on stdin/stdout (see ../README.md).
//! Include with `mod opencode_plugin;` or copy into your crate.

use std::collections::VecDeque;
use std::io::{BufRead, Write};

// ---------- JSON value ----------

#[derive(Clone, Debug, PartialEq)]
pub enum Json {
    Null,
    Bool(bool),
    Number(f64),
    String(String),
    Array(Vec<Json>),
    Object(Vec<(String, Json)>),
}

impl Json {
    pub fn object() -> Json {
        Json::Object(Vec::new())
    }
    pub fn get(&self, key: &str) -> Option<&Json> {
        match self {
            Json::Object(fields) => fields.iter().rev().find(|(k, _)| k == key).map(|(_, v)| v),
            _ => None,
        }
    }
    pub fn set(&mut self, key: &str, value: Json) {
        if let Json::Object(fields) = self {
            if let Some(slot) = fields.iter_mut().find(|(k, _)| k == key) {
                slot.1 = value;
                return;
            }
            fields.push((key.to_string(), value));
        }
    }
    pub fn as_str(&self) -> Option<&str> {
        match self {
            Json::String(s) => Some(s),
            _ => None,
        }
    }
    pub fn parse(text: &str) -> Result<Json, String> {
        let bytes: Vec<char> = text.chars().collect();
        let mut pos = 0;
        let value = parse_value(&bytes, &mut pos)?;
        skip_ws(&bytes, &mut pos);
        if pos != bytes.len() {
            return Err("trailing characters".into());
        }
        Ok(value)
    }
    pub fn stringify(&self) -> String {
        let mut out = String::new();
        write_json(&mut out, self);
        out
    }
}

impl From<&str> for Json {
    fn from(v: &str) -> Json {
        Json::String(v.to_string())
    }
}
impl From<String> for Json {
    fn from(v: String) -> Json {
        Json::String(v)
    }
}
impl From<bool> for Json {
    fn from(v: bool) -> Json {
        Json::Bool(v)
    }
}
impl From<f64> for Json {
    fn from(v: f64) -> Json {
        Json::Number(v)
    }
}
impl From<i64> for Json {
    fn from(v: i64) -> Json {
        Json::Number(v as f64)
    }
}

fn skip_ws(bytes: &[char], pos: &mut usize) {
    while *pos < bytes.len() && bytes[*pos].is_whitespace() {
        *pos += 1;
    }
}

fn parse_value(bytes: &[char], pos: &mut usize) -> Result<Json, String> {
    skip_ws(bytes, pos);
    match bytes.get(*pos) {
        Some('{') => {
            *pos += 1;
            let mut fields = Vec::new();
            skip_ws(bytes, pos);
            if bytes.get(*pos) == Some(&'}') {
                *pos += 1;
                return Ok(Json::Object(fields));
            }
            loop {
                skip_ws(bytes, pos);
                let key = match parse_value(bytes, pos)? {
                    Json::String(s) => s,
                    _ => return Err("object key must be string".into()),
                };
                skip_ws(bytes, pos);
                if bytes.get(*pos) != Some(&':') {
                    return Err("expected :".into());
                }
                *pos += 1;
                let value = parse_value(bytes, pos)?;
                fields.push((key, value));
                skip_ws(bytes, pos);
                match bytes.get(*pos) {
                    Some(',') => *pos += 1,
                    Some('}') => {
                        *pos += 1;
                        return Ok(Json::Object(fields));
                    }
                    _ => return Err("expected , or }".into()),
                }
            }
        }
        Some('[') => {
            *pos += 1;
            let mut items = Vec::new();
            skip_ws(bytes, pos);
            if bytes.get(*pos) == Some(&']') {
                *pos += 1;
                return Ok(Json::Array(items));
            }
            loop {
                items.push(parse_value(bytes, pos)?);
                skip_ws(bytes, pos);
                match bytes.get(*pos) {
                    Some(',') => *pos += 1,
                    Some(']') => {
                        *pos += 1;
                        return Ok(Json::Array(items));
                    }
                    _ => return Err("expected , or ]".into()),
                }
            }
        }
        Some('"') => Ok(Json::String(parse_string(bytes, pos)?)),
        Some('t') if starts_with(bytes, *pos, "true") => {
            *pos += 4;
            Ok(Json::Bool(true))
        }
        Some('f') if starts_with(bytes, *pos, "false") => {
            *pos += 5;
            Ok(Json::Bool(false))
        }
        Some('n') if starts_with(bytes, *pos, "null") => {
            *pos += 4;
            Ok(Json::Null)
        }
        Some(_) => {
            let start = *pos;
            while *pos < bytes.len()
                && (bytes[*pos].is_ascii_digit()
                    || matches!(bytes[*pos], '-' | '+' | '.' | 'e' | 'E'))
            {
                *pos += 1;
            }
            let text: String = bytes[start..*pos].iter().collect();
            text.parse::<f64>()
                .map(Json::Number)
                .map_err(|_| "invalid number".to_string())
        }
        None => Err("unexpected end".into()),
    }
}

fn starts_with(bytes: &[char], pos: usize, word: &str) -> bool {
    word.chars()
        .enumerate()
        .all(|(i, c)| bytes.get(pos + i) == Some(&c))
}

fn parse_string(bytes: &[char], pos: &mut usize) -> Result<String, String> {
    *pos += 1; // opening quote
    let mut out = String::new();
    loop {
        match bytes.get(*pos) {
            None => return Err("unterminated string".into()),
            Some('"') => {
                *pos += 1;
                return Ok(out);
            }
            Some('\\') => {
                *pos += 1;
                match bytes.get(*pos) {
                    Some('n') => out.push('\n'),
                    Some('t') => out.push('\t'),
                    Some('r') => out.push('\r'),
                    Some('b') => out.push('\u{8}'),
                    Some('f') => out.push('\u{c}'),
                    Some('u') => {
                        let hex: String = bytes
                            .get(*pos + 1..*pos + 5)
                            .ok_or("bad \\u escape")?
                            .iter()
                            .collect();
                        let mut cp =
                            u32::from_str_radix(&hex, 16).map_err(|_| "bad \\u escape")?;
                        *pos += 4;
                        if (0xD800..0xDC00).contains(&cp)
                            && bytes.get(*pos + 1) == Some(&'\\')
                            && bytes.get(*pos + 2) == Some(&'u')
                        {
                            let hex2: String = bytes
                                .get(*pos + 3..*pos + 7)
                                .ok_or("bad \\u escape")?
                                .iter()
                                .collect();
                            let lo = u32::from_str_radix(&hex2, 16)
                                .map_err(|_| "bad \\u escape")?;
                            if (0xDC00..0xE000).contains(&lo) {
                                cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00);
                                *pos += 6;
                            }
                        }
                        out.push(char::from_u32(cp).unwrap_or('\u{fffd}'));
                    }
                    Some(c) => out.push(*c),
                    None => return Err("unterminated escape".into()),
                }
                *pos += 1;
            }
            Some(c) => {
                out.push(*c);
                *pos += 1;
            }
        }
    }
}

fn write_json(out: &mut String, value: &Json) {
    match value {
        Json::Null => out.push_str("null"),
        Json::Bool(b) => out.push_str(if *b { "true" } else { "false" }),
        Json::Number(n) => {
            if n.fract() == 0.0 && n.abs() < 9e15 {
                out.push_str(&format!("{}", *n as i64));
            } else {
                out.push_str(&format!("{}", n));
            }
        }
        Json::String(s) => write_string(out, s),
        Json::Array(items) => {
            out.push('[');
            for (i, item) in items.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                write_json(out, item);
            }
            out.push(']');
        }
        Json::Object(fields) => {
            out.push('{');
            for (i, (key, v)) in fields.iter().enumerate() {
                if i > 0 {
                    out.push(',');
                }
                write_string(out, key);
                out.push(':');
                write_json(out, v);
            }
            out.push('}');
        }
    }
}

fn write_string(out: &mut String, s: &str) {
    out.push('"');
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
}

// ---------- base64 ----------

const B64: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

pub fn base64_encode(data: &[u8]) -> String {
    let mut out = String::new();
    for chunk in data.chunks(3) {
        let triple = (chunk[0] as u32) << 16
            | (*chunk.get(1).unwrap_or(&0) as u32) << 8
            | *chunk.get(2).unwrap_or(&0) as u32;
        out.push(B64[(triple >> 18) as usize & 63] as char);
        out.push(B64[(triple >> 12) as usize & 63] as char);
        out.push(if chunk.len() > 1 {
            B64[(triple >> 6) as usize & 63] as char
        } else {
            '='
        });
        out.push(if chunk.len() > 2 {
            B64[triple as usize & 63] as char
        } else {
            '='
        });
    }
    out
}

pub fn base64_decode(text: &str) -> Vec<u8> {
    let bytes = text.as_bytes();
    let mut out = Vec::new();
    for chunk in bytes.chunks(4) {
        if chunk.len() < 4 {
            break;
        }
        let val = |b: u8| B64.iter().position(|&c| c == b).unwrap_or(0) as u32;
        let triple = val(chunk[0]) << 18
            | val(chunk[1]) << 12
            | val(chunk[2]) << 6
            | val(chunk[3]);
        out.push((triple >> 16) as u8);
        if chunk[2] != b'=' {
            out.push((triple >> 8) as u8);
        }
        if chunk[3] != b'=' {
            out.push(triple as u8);
        }
    }
    out
}

// ---------- transport ----------

thread_local! {
    static STASHED: std::cell::RefCell<VecDeque<Json>> =
        std::cell::RefCell::new(VecDeque::new());
    static NEXT_REVERSE_ID: std::cell::Cell<i64> = std::cell::Cell::new(1);
}

fn emit(value: &Json) {
    let stdout = std::io::stdout();
    let mut lock = stdout.lock();
    let _ = writeln!(lock, "{}", value.stringify());
    let _ = lock.flush();
}

pub fn emit_rpc_event(rpc_id: &str, name: &str, data: Json) {
    let mut event = Json::object();
    event.set("event", "rpc.event".into());
    event.set("rpcID", rpc_id.into());
    event.set("name", name.into());
    event.set("type", format!("rpc.{}.{}", rpc_id, name).into());
    event.set("data", data);
    emit(&event);
}

fn read_line() -> Option<String> {
    let stdin = std::io::stdin();
    let mut line = String::new();
    match stdin.lock().read_line(&mut line) {
        Ok(0) | Err(_) => None,
        Ok(_) => Some(line),
    }
}

fn next_message() -> Option<Json> {
    if let Some(msg) = STASHED.with(|s| s.borrow_mut().pop_front()) {
        return Some(msg);
    }
    loop {
        let line = read_line()?;
        if let Ok(msg) = Json::parse(&line) {
            return Some(msg);
        }
    }
}

/// Reverse RPC into the host (storage.*, *.list, reloads...).
/// Requests arriving while awaiting the reply are stashed and
/// served after the current request completes.
pub fn call_host(method: &str, params: Json) -> Result<Json, String> {
    let id = NEXT_REVERSE_ID.with(|c| {
        let id = c.get();
        c.set(id + 1);
        id
    });
    let mut request = Json::object();
    request.set("reverse_id", id.into());
    request.set("method", method.into());
    request.set("params", params);
    emit(&request);
    loop {
        let line = read_line().ok_or("host closed")?;
        let msg = match Json::parse(&line) {
            Ok(m) => m,
            Err(_) => continue,
        };
        if msg.get("reverse_id") == Some(&Json::Number(id as f64)) {
            if let Some(message) = msg.get("error").and_then(|e| e.as_str()) {
                return Err(message.to_string());
            }
            return Ok(msg.get("result").cloned().unwrap_or(Json::Null));
        }
        STASHED.with(|s| s.borrow_mut().push_back(msg));
    }
}

/// Canonical transform snapshot for a seeded registry state.
pub fn snapshot_of_seed(state: &Json) -> Json {
    fn values(v: Option<&Json>) -> Json {
        match v {
            Some(Json::Array(items)) => Json::Array(items.clone()),
            Some(Json::Object(fields)) => {
                Json::Array(fields.iter().map(|(_, v)| v.clone()).collect())
            }
            _ => Json::Array(Vec::new()),
        }
    }
    fn field<'a>(obj: Option<&'a Json>, name: &str) -> Option<&'a Json> {
        obj.and_then(|o| o.get(name))
    }
    let agent = state.get("agent");
    let model = state.get("model");
    let mut snap_agent = Json::object();
    snap_agent.set("agents", values(field(agent, "agents")));
    if let Some(d) = field(agent, "default") {
        snap_agent.set("default", d.clone());
    }
    let mut commands = Vec::new();
    if let Json::Array(seed) = values(state.get("command")) {
        for cmd in &seed {
            let mut entry = Json::object();
            entry.set(
                "name",
                cmd.get("name").cloned().unwrap_or_else(Json::object),
            );
            if let Some(d) = cmd.get("description") {
                entry.set("description", d.clone());
            }
            commands.push(entry);
        }
    }
    let mut providers = Vec::new();
    if let Json::Array(seed) = values(state.get("provider")) {
        for rec in &seed {
            let mut entry = Json::object();
            entry.set(
                "provider",
                rec.get("provider").cloned().unwrap_or_else(Json::object),
            );
            entry.set("models", values(rec.get("models")));
            if let Some(c) = rec.get("sourceConnection") {
                entry.set("sourceConnection", c.clone());
            }
            providers.push(entry);
        }
    }
    let mut models = Json::object();
    if let Some(Json::Object(fields)) = field(model, "models") {
        for (pid, ms) in fields {
            models.set(pid, values(Some(ms)));
        }
    }
    let mut snap_model = Json::object();
    snap_model.set("models", models);
    if let Some(d) = field(model, "defaultModel") {
        snap_model.set("defaultModel", d.clone());
    }
    let mut snap = Json::object();
    snap.set("agent", snap_agent);
    snap.set("command", Json::Array(commands));
    snap.set("provider", Json::Array(providers));
    snap.set("model", snap_model);
    snap
}

// ---------- server plugin ----------

pub struct RpcError {
    pub type_: String,
    pub message: String,
    pub data: Option<Json>,
}

impl RpcError {
    pub fn new(type_: &str, message: &str) -> RpcError {
        RpcError {
            type_: type_.to_string(),
            message: message.to_string(),
            data: None,
        }
    }
}

pub struct Hook {
    pub domain: String,
    pub name: String,
    pub provider_id: Option<String>,
    pub run: Box<dyn FnMut(&Json) -> Result<Json, String>>,
}

pub struct Tool {
    pub name: String,
    pub description: String,
    pub input: Option<Json>,
    pub run: Box<dyn FnMut(&Json, &Json) -> Result<Json, String>>,
}

pub struct Command {
    pub name: String,
    pub description: Option<String>,
    pub run: Box<dyn FnMut(&Json) -> Result<(), String>>,
}

pub struct ArtifactProvider {
    pub id: String,
    pub name: String,
    pub capabilities: Vec<String>,
    pub audiences: Vec<String>,
    pub default_audience: String,
    pub prompt: String,
    pub has_read: bool,
    pub run: Box<dyn FnMut(&str, &Json) -> Result<Json, String>>,
}

pub struct CallbackProvider {
    pub id: String,
    pub name: Option<String>,
    pub has_init: bool,
    pub has_base: bool,
    pub run: Box<dyn FnMut(&str, &Json, Option<i64>) -> Result<Json, String>>,
}

pub struct ServerPlugin {
    pub id: String,
    pub hooks: Vec<Hook>,
    pub tools: Vec<Tool>,
    pub commands: Vec<Command>,
    pub rpcs: Vec<(String, Vec<String>)>,
    pub transforms: Box<dyn FnMut() -> Json>,
    pub artifact_providers: Vec<ArtifactProvider>,
    pub artifact_default: Option<String>,
    pub vcs_providers: Vec<CallbackProvider>,
    pub vcs_default: Option<String>,
    pub worktree_providers: Vec<CallbackProvider>,
    pub worktree_default: Option<String>,
    pub on_load: Box<dyn FnMut(&Json) -> Result<(), String>>,
    pub on_rpc: Box<dyn FnMut(&str, &str, &Json) -> Result<Json, RpcError>>,
    pub on_event: Box<dyn FnMut(&Json)>,
    pub on_dispose: Box<dyn FnMut()>,
}

impl ServerPlugin {
    pub fn new(id: &str) -> ServerPlugin {
        ServerPlugin {
            id: id.to_string(),
            hooks: Vec::new(),
            tools: Vec::new(),
            commands: Vec::new(),
            rpcs: Vec::new(),
            transforms: Box::new(Json::object),
            artifact_providers: Vec::new(),
            artifact_default: None,
            vcs_providers: Vec::new(),
            vcs_default: None,
            worktree_providers: Vec::new(),
            worktree_default: None,
            on_load: Box::new(|_| Ok(())),
            on_rpc: Box::new(|_, _, _| {
                Err(RpcError::new("rpc.internal", "RPC call failed"))
            }),
            on_event: Box::new(|_| {}),
            on_dispose: Box::new(|| {}),
        }
    }

    fn load_result(&mut self) -> Json {
        let strings = |values: &[String]| {
            Json::Array(values.iter().map(|s| Json::String(s.clone())).collect())
        };
        let callbacks = |table: &[CallbackProvider]| {
            Json::Array(
                table
                    .iter()
                    .map(|c| {
                        let mut entry = Json::object();
                        entry.set("id", c.id.clone().into());
                        entry.set("hasInit", c.has_init.into());
                        entry.set("hasBase", c.has_base.into());
                        if let Some(name) = &c.name {
                            entry.set("name", name.clone().into());
                        }
                        entry
                    })
                    .collect(),
            )
        };
        let mut result = Json::object();
        result.set("id", self.id.clone().into());
        result.set(
            "hooks",
            Json::Array(
                self.hooks
                    .iter()
                    .map(|h| {
                        let mut entry = Json::object();
                        entry.set("domain", h.domain.clone().into());
                        entry.set("name", h.name.clone().into());
                        if let Some(pid) = &h.provider_id {
                            entry.set("providerID", pid.clone().into());
                        }
                        entry
                    })
                    .collect(),
            ),
        );
        result.set(
            "tools",
            Json::Array(
                self.tools
                    .iter()
                    .map(|t| {
                        let mut entry = Json::object();
                        entry.set("name", t.name.clone().into());
                        entry.set("description", t.description.clone().into());
                        if let Some(input) = &t.input {
                            entry.set("input", input.clone());
                        }
                        entry
                    })
                    .collect(),
            ),
        );
        result.set(
            "commands",
            Json::Array(
                self.commands
                    .iter()
                    .map(|c| {
                        let mut entry = Json::object();
                        entry.set("name", c.name.clone().into());
                        if let Some(d) = &c.description {
                            entry.set("description", d.clone().into());
                        }
                        entry
                    })
                    .collect(),
            ),
        );
        result.set(
            "rpcs",
            Json::Array(
                self.rpcs
                    .iter()
                    .map(|(id, _)| Json::String(id.clone()))
                    .collect(),
            ),
        );
        result.set("transforms", (self.transforms)());
        result.set(
            "artifactProviders",
            Json::Array(
                self.artifact_providers
                    .iter()
                    .map(|a| {
                        let mut entry = Json::object();
                        entry.set("id", a.id.clone().into());
                        entry.set("name", a.name.clone().into());
                        entry.set("capabilities", strings(&a.capabilities));
                        entry.set("audiences", strings(&a.audiences));
                        entry.set(
                            "defaultAudience",
                            a.default_audience.clone().into(),
                        );
                        entry.set("prompt", a.prompt.clone().into());
                        entry.set("hasRead", a.has_read.into());
                        entry
                    })
                    .collect(),
            ),
        );
        result.set("vcsProviders", callbacks(&self.vcs_providers));
        result.set("worktreeProviders", callbacks(&self.worktree_providers));
        if let Some(d) = &self.artifact_default {
            result.set("artifactDefault", d.clone().into());
        }
        if let Some(d) = &self.vcs_default {
            result.set("vcsDefault", d.clone().into());
        }
        if let Some(d) = &self.worktree_default {
            result.set("worktreeDefault", d.clone().into());
        }
        result
    }
}

fn reply(id: &Json, result: Json) {
    let mut msg = Json::object();
    msg.set("id", id.clone());
    msg.set("result", result);
    emit(&msg);
}

fn reply_error(id: &Json, message: &str) {
    let mut msg = Json::object();
    msg.set("id", id.clone());
    msg.set("error", message.into());
    emit(&msg);
}

fn param_str<'a>(params: &'a Json, name: &str) -> &'a str {
    params.get(name).and_then(|v| v.as_str()).unwrap_or("")
}

pub fn serve_server(plugin: &mut ServerPlugin) {
    let mut disposed = false;
    loop {
        let msg = match next_message() {
            Some(m) => m,
            None => {
                if STASHED.with(|s| !s.borrow().is_empty()) {
                    continue;
                }
                return;
            }
        };
        let id = msg.get("id").cloned().unwrap_or(Json::Null);
        let params = msg.get("params").cloned().unwrap_or_else(Json::object);
        let input = params.get("input").cloned().unwrap_or(Json::Null);
        match msg.get("method").and_then(|m| m.as_str()) {
            Some("load") => match (plugin.on_load)(&params) {
                Ok(()) => {
                    let result = plugin.load_result();
                    reply(&id, result);
                }
                Err(e) => reply_error(&id, &e),
            },
            Some("ping") => reply(&id, Json::Null),
            Some("hook") => {
                let mut event = params
                    .get("event")
                    .cloned()
                    .unwrap_or_else(Json::object);
                let mut failure = None;
                for hook in plugin.hooks.iter_mut() {
                    if hook.domain == param_str(&params, "domain")
                        && hook.name == param_str(&params, "name")
                        && (hook.provider_id.is_none()
                            || hook.provider_id.as_deref()
                                == params.get("providerID").and_then(|v| v.as_str()))
                    {
                        match (hook.run)(&event) {
                            Ok(mutated) => event = mutated,
                            Err(e) => {
                                failure = Some(e);
                                break;
                            }
                        }
                    }
                }
                match failure {
                    Some(e) => reply_error(&id, &e),
                    None => reply(&id, event),
                }
            }
            Some("tool") => {
                let name = param_str(&params, "name").to_string();
                match plugin.tools.iter_mut().find(|t| t.name == name) {
                    None => {
                        reply_error(&id, &format!("Plugin tool not found: {}", name))
                    }
                    Some(tool) => {
                        let context = params
                            .get("context")
                            .cloned()
                            .unwrap_or_else(Json::object);
                        match (tool.run)(&input, &context) {
                            Ok(result) => reply(&id, result),
                            Err(e) => reply_error(&id, &e),
                        }
                    }
                }
            }
            Some("command_execute") => {
                let name = param_str(&params, "name").to_string();
                match plugin.commands.iter_mut().find(|c| c.name == name) {
                    None => reply_error(&id, &format!("Command not found: {}", name)),
                    Some(command) => {
                        let invocation = params
                            .get("invocation")
                            .cloned()
                            .unwrap_or_else(Json::object);
                        match (command.run)(&invocation) {
                            Ok(()) => reply(&id, Json::Null),
                            Err(e) => reply_error(&id, &e),
                        }
                    }
                }
            }
            Some("artifact_call") => {
                let pid = param_str(&params, "providerID").to_string();
                match plugin
                    .artifact_providers
                    .iter_mut()
                    .find(|p| p.id == pid)
                {
                    None => reply_error(
                        &id,
                        &format!("Artifact provider not found: {}", pid),
                    ),
                    Some(provider) => {
                        match (provider.run)(param_str(&params, "op"), &input) {
                            Ok(result) => reply(&id, result),
                            Err(e) => reply_error(&id, &e),
                        }
                    }
                }
            }
            Some(method @ ("vcs_call" | "worktree_call")) => {
                let pid = param_str(&params, "providerID").to_string();
                let table = if method == "vcs_call" {
                    &mut plugin.vcs_providers
                } else {
                    &mut plugin.worktree_providers
                };
                match table.iter_mut().find(|p| p.id == pid) {
                    None => {
                        reply_error(&id, &format!("Provider not found: {}", pid))
                    }
                    Some(provider) => {
                        let abort = match params.get("abortAfterMs") {
                            Some(Json::Number(n)) => Some(*n as i64),
                            _ => None,
                        };
                        match (provider.run)(param_str(&params, "op"), &input, abort)
                        {
                            Ok(result) => reply(&id, result),
                            Err(e) => reply_error(&id, &e),
                        }
                    }
                }
            }
            Some("rpc_call") => {
                let rpc_id = param_str(&params, "rpcID").to_string();
                let name = param_str(&params, "method").to_string();
                let failure = |e: RpcError| {
                    let mut body = Json::object();
                    body.set("type", e.type_.into());
                    body.set("message", e.message.into());
                    if let Some(data) = e.data {
                        body.set("data", data);
                    }
                    let mut out = Json::object();
                    out.set("ok", false.into());
                    out.set("failure", body);
                    reply(&id, out);
                };
                let methods = plugin
                    .rpcs
                    .iter()
                    .find(|(rid, _)| *rid == rpc_id)
                    .map(|(_, m)| m.clone());
                match methods {
                    _ if disposed => failure(RpcError::new(
                        "rpc.unavailable",
                        &format!("RPC is unavailable: {}", rpc_id),
                    )),
                    None => failure(RpcError::new(
                        "rpc.unavailable",
                        &format!("RPC is unavailable: {}", rpc_id),
                    )),
                    Some(methods) if !methods.iter().any(|m| *m == name) => {
                        failure(RpcError::new(
                            "rpc.method_not_found",
                            &format!("Unknown RPC method: {}.{}", rpc_id, name),
                        ))
                    }
                    Some(_) => {
                        let outcome = std::panic::catch_unwind(
                            std::panic::AssertUnwindSafe(|| {
                                (plugin.on_rpc)(&rpc_id, &name, &input)
                            }),
                        );
                        match outcome {
                            Ok(Ok(result)) => {
                                let mut out = Json::object();
                                out.set("ok", true.into());
                                out.set("result", result);
                                reply(&id, out);
                            }
                            Ok(Err(e)) => failure(e),
                            Err(_) => failure(RpcError::new(
                                "rpc.internal",
                                "RPC call failed",
                            )),
                        }
                    }
                }
            }
            Some("emit_event") => {
                if let Some(event) = params.get("event") {
                    (plugin.on_event)(event);
                }
                reply(&id, Json::Null);
            }
            Some("dispose") => {
                disposed = true;
                (plugin.on_dispose)();
                reply(&id, Json::Null);
            }
            Some(other) => {
                reply_error(&id, &format!("Unknown plugin method: {}", other))
            }
            None => {}
        }
    }
}

// ---------- TUI plugin ----------

pub struct TuiCommand {
    pub key: String,
    pub id: Option<String>,
    pub title: Option<String>,
    pub description: Option<String>,
    pub slash: Option<String>,
    pub run: Box<dyn FnMut(Option<&str>) -> Result<Vec<String>, String>>,
}

pub struct SlotText {
    pub placement: String,
    pub path: String,
    pub text: String,
}

pub struct TuiPlugin {
    pub id: String,
    pub commands: Vec<TuiCommand>,
    pub toasts: Vec<String>,
    pub slots: Vec<String>,
    pub slot_texts: Vec<SlotText>,
    pub on_cleanup: Box<dyn FnMut()>,
}

impl TuiPlugin {
    pub fn new(id: &str) -> TuiPlugin {
        TuiPlugin {
            id: id.to_string(),
            commands: Vec::new(),
            toasts: Vec::new(),
            slots: Vec::new(),
            slot_texts: Vec::new(),
            on_cleanup: Box::new(|| {}),
        }
    }
}

pub fn serve_tui(plugin: &mut TuiPlugin) {
    let slot_texts = Json::Array(
        plugin
            .slot_texts
            .iter()
            .map(|s| {
                let mut entry = Json::object();
                entry.set("placement", s.placement.clone().into());
                entry.set("path", s.path.clone().into());
                entry.set("text", s.text.clone().into());
                entry
            })
            .collect(),
    );
    let nullable = |v: &Option<String>| match v {
        Some(s) => Json::String(s.clone()),
        None => Json::Null,
    };
    let mut ready = Json::object();
    ready.set("type", "ready".into());
    ready.set("id", plugin.id.clone().into());
    ready.set(
        "commands",
        Json::Array(
            plugin
                .commands
                .iter()
                .map(|c| {
                    let mut entry = Json::object();
                    entry.set("key", c.key.clone().into());
                    entry.set("id", nullable(&c.id));
                    entry.set("title", nullable(&c.title));
                    entry.set("description", nullable(&c.description));
                    if let Some(slash) = &c.slash {
                        entry.set("slash", slash.clone().into());
                    }
                    entry
                })
                .collect(),
        ),
    );
    ready.set("bindings", Json::Array(Vec::new()));
    ready.set("modes", Json::Array(Vec::new()));
    ready.set(
        "toasts",
        Json::Array(
            plugin
                .toasts
                .iter()
                .map(|m| {
                    let mut entry = Json::object();
                    entry.set("message", m.clone().into());
                    entry
                })
                .collect(),
        ),
    );
    ready.set(
        "slots",
        Json::Array(
            plugin
                .slots
                .iter()
                .map(|s| Json::String(s.clone()))
                .collect(),
        ),
    );
    ready.set("slotTexts", slot_texts.clone());
    ready.set("pages", Json::Array(Vec::new()));
    emit(&ready);

    loop {
        let msg = match next_message() {
            Some(m) => m,
            None => return,
        };
        match msg.get("type").and_then(|t| t.as_str()) {
            Some("dispatch") => {
                let cid = msg
                    .get("id")
                    .and_then(|v| v.as_str())
                    .unwrap_or("")
                    .to_string();
                let input = msg
                    .get("input")
                    .and_then(|v| v.as_str())
                    .map(|s| s.to_string());
                let mut out = Json::object();
                out.set("type", "dispatch_result".into());
                match plugin.commands.iter_mut().find(|c| {
                    cid == c.key
                        || c.id.as_deref() == Some(cid.as_str())
                        || c.slash.as_deref() == Some(cid.as_str())
                }) {
                    None => {
                        out.set(
                            "error",
                            format!("Unknown command: {}", cid).into(),
                        );
                        out.set("toasts", Json::Array(Vec::new()));
                    }
                    Some(command) => match (command.run)(input.as_deref()) {
                        Ok(messages) => {
                            out.set(
                                "toasts",
                                Json::Array(
                                    messages
                                        .iter()
                                        .map(|m| {
                                            let mut entry = Json::object();
                                            entry.set(
                                                "message",
                                                m.clone().into(),
                                            );
                                            entry
                                        })
                                        .collect(),
                                ),
                            );
                        }
                        Err(e) => {
                            out.set("error", e.into());
                            out.set("toasts", Json::Array(Vec::new()));
                        }
                    },
                }
                out.set("slotTexts", slot_texts.clone());
                emit(&out);
            }
            Some("slot_render") => {
                let mut out = Json::object();
                out.set("type", "slot_render_result".into());
                out.set("slotTexts", slot_texts.clone());
                emit(&out);
            }
            Some("cleanup") => {
                (plugin.on_cleanup)();
                let mut out = Json::object();
                out.set("type", "cleanup_result".into());
                emit(&out);
                return;
            }
            _ => {}
        }
    }
}
