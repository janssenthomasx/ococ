#[path = "../opencode_plugin.rs"]
mod opencode_plugin;

use opencode_plugin::{serve_server, Hook, Json, ServerPlugin, Tool};

fn main() {
    let mut plugin = ServerPlugin::new("example.rust");
    plugin.hooks.push(Hook {
        domain: "session".into(),
        name: "prompt".into(),
        provider_id: None,
        run: Box::new(|event| {
            let mut out = event.clone();
            if let Some(text) = event.get("text").and_then(|t| t.as_str()) {
                out.set("text", format!("{} [rust-plugin]", text).into());
            }
            Ok(out)
        }),
    });
    plugin.tools.push(Tool {
        name: "echo".into(),
        description: "Echo input".into(),
        input: Some(Json::parse("{\"type\":\"object\"}").unwrap()),
        run: Box::new(|input, _context| {
            let text = input.get("text").and_then(|t| t.as_str()).unwrap_or("");
            let mut out = Json::object();
            out.set("output", input.clone());
            out.set("content", format!("echo:{}", text).into());
            Ok(out)
        }),
    });
    serve_server(&mut plugin);
}
