#[path = "../opencode_plugin.rs"]
mod opencode_plugin;

use opencode_plugin::{serve_tui, TuiCommand, TuiPlugin};

fn main() {
    let mut plugin = TuiPlugin::new("example.rust.tui");
    plugin.toasts = vec!["hello from rust plugin".into()];
    plugin.slots = vec!["append:sidebar.content".into()];
    plugin.commands.push(TuiCommand {
        key: "example.hello".into(),
        id: Some("example.hello".into()),
        title: Some("Hello".into()),
        description: None,
        slash: Some("hello".into()),
        run: Box::new(|input| Ok(vec![format!("ran:{}", input.unwrap_or(""))])),
    });
    serve_tui(&mut plugin);
}
