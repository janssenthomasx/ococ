(* config/keybind.ts Definitions transcribed 1:1 (name, default,
   description). prompt.paste default is the object form
   {key:"ctrl+v",preventDefault:false}; key shown here. *)
type definition = { name : string; default : string; description : string }

let leader_default = "ctrl+x"

let definitions =
  [
    { name = "leader"; default = "ctrl+x"; description = "Leader key for keybind combinations" };
    { name = "app.exit"; default = "ctrl+c,ctrl+d,<leader>q"; description = "Exit the application" };
    { name = "app.clear"; default = "ctrl+l"; description = "Clear the screen in mini" };
    { name = "app.debug"; default = "none"; description = "Toggle debug panel" };
    { name = "app.console"; default = "none"; description = "Toggle console" };
    { name = "app.scrap"; default = "none"; description = "Open scrap screen" };
    { name = "app.toggle.animations"; default = "none"; description = "Toggle animations" };
    { name = "app.toggle.file_context"; default = "none"; description = "Toggle file context" };
    { name = "app.toggle.diffwrap"; default = "none"; description = "Toggle diff wrapping" };
    { name = "app.toggle.paste_summary"; default = "none"; description = "Toggle paste summary" };
    { name = "command.palette.show"; default = "ctrl+p"; description = "List available commands" };
    { name = "help.show"; default = "none"; description = "Open help dialog" };
    { name = "docs.open"; default = "none"; description = "Open documentation" };
    { name = "opencode.settings"; default = "none"; description = "Open settings" };
    { name = "server.pair"; default = "none"; description = "Pair device" };
    { name = "service.restart"; default = "none"; description = "Restart service" };
    { name = "location.reload"; default = "none"; description = "Reload configuration" };
    { name = "diff.open"; default = "none"; description = "Open diff viewer" };
    { name = "diff.close"; default = "escape,q"; description = "Close diff viewer" };
    { name = "diff.down"; default = "j,down"; description = "Move diff viewer down" };
    { name = "diff.up"; default = "k,up"; description = "Move diff viewer up" };
    { name = "diff.page.down"; default = "pagedown,ctrl+f"; description = "Page diff viewer down" };
    { name = "diff.page.up"; default = "pageup,ctrl+b"; description = "Page diff viewer up" };
    { name = "diff.half_page.down"; default = "ctrl+d"; description = "Scroll diff viewer down half a page" };
    { name = "diff.half_page.up"; default = "ctrl+u"; description = "Scroll diff viewer up half a page" };
    { name = "diff.first"; default = "gg,home"; description = "Go to the start of the diff" };
    { name = "diff.last"; default = "shift+g,end"; description = "Go to the end of the diff" };
    { name = "diff.toggle"; default = "none"; description = "Deprecated: file tree is mouse-controlled" };
    { name = "diff.expand"; default = "none"; description = "Deprecated: file tree is mouse-controlled" };
    { name = "diff.expand_all"; default = "none"; description = "Deprecated: file tree is mouse-controlled" };
    { name = "diff.collapse"; default = "none"; description = "Deprecated: file tree is mouse-controlled" };
    { name = "diff.switch_focus"; default = "none"; description = "Deprecated: keyboard navigation always controls the diff" };
    { name = "diff.next_hunk"; default = "]"; description = "Jump to next diff hunk" };
    { name = "diff.previous_hunk"; default = "["; description = "Jump to previous diff hunk" };
    { name = "diff.next_file"; default = "n,alt+down"; description = "Jump to next diff file" };
    { name = "diff.previous_file"; default = "p,alt+up"; description = "Jump to previous diff file" };
    { name = "diff.toggle_file_tree"; default = "b"; description = "Toggle diff viewer file tree" };
    { name = "diff.single_patch"; default = "s"; description = "Toggle single patch view" };
    { name = "diff.switch_source"; default = "d"; description = "Switch diff viewer source" };
    { name = "diff.toggle_view"; default = "v"; description = "Toggle diff viewer split or unified view" };
    { name = "diff.toggle_fullscreen"; default = "f"; description = "Toggle diff viewer full screen" };
    { name = "diff.mark_reviewed"; default = "m"; description = "Toggle selected diff file reviewed" };
    { name = "diff.help"; default = "?,shift+?,shift+/"; description = "Show more diff viewer shortcuts" };
    { name = "prompt.editor"; default = "<leader>e"; description = "Open external editor" };
    { name = "theme.switch"; default = "none"; description = "List available themes" };
    { name = "theme.switch_mode"; default = "none"; description = "Switch between light and dark theme mode" };
    { name = "theme.mode.lock"; default = "none"; description = "Lock or unlock theme mode" };
    { name = "session.sidebar.toggle"; default = "<leader>b"; description = "Toggle sidebar" };
    { name = "pane.focus.left"; default = "<leader>left"; description = "Focus session pane" };
    { name = "pane.focus.right"; default = "<leader>right"; description = "Focus right pane" };
    { name = "terminal.select"; default = "<leader>down"; description = "Select terminal" };
    { name = "terminal.toggle"; default = "<leader>t"; description = "Toggle terminal pane" };
    { name = "terminal.close"; default = "<leader>up"; description = "Close terminal pane" };
    { name = "session.toggle.scrollbar"; default = "none"; description = "Toggle session scrollbar" };
    { name = "opencode.status"; default = "<leader>s"; description = "View status" };
    { name = "opencode.debug"; default = "none"; description = "View debug info" };
    { name = "session.export"; default = "<leader>x"; description = "Export session to editor" };
    { name = "session.copy"; default = "none"; description = "Copy session transcript" };
    { name = "session.copy.id"; default = "none"; description = "Copy session ID" };
    { name = "session.move"; default = "none"; description = "Manage workspaces" };
    { name = "session.new"; default = "<leader>n"; description = "Create a new session" };
    { name = "session.list"; default = "<leader>l"; description = "List all sessions" };
    { name = "open.menu"; default = "ctrl+o"; description = "Open recent sessions and projects" };
    { name = "session.tab.next"; default = "ctrl+tab,alt+down"; description = "Switch to next open session tab" };
    { name = "session.tab.previous"; default = "ctrl+shift+tab,alt+up"; description = "Switch to previous open session tab" };
    { name = "session.tab.history.back"; default = "none"; description = "Go back in session tab history" };
    { name = "session.tab.history.forward"; default = "ctrl+i"; description = "Go forward in session tab history" };
    { name = "session.tab.next_unread"; default = "alt+shift+down"; description = "Switch to next unread session tab" };
    { name = "session.tab.previous_unread"; default = "alt+shift+up"; description = "Switch to previous unread session tab" };
    { name = "session.tab.close"; default = "<leader>w"; description = "Close current session tab" };
    { name = "session.tab.reopen"; default = "ctrl+shift+t"; description = "Reopen last closed session tab" };
    { name = "session.timeline"; default = "<leader>g"; description = "Show session timeline" };
    { name = "session.find"; default = "<leader>f,super+f"; description = "Find in session" };
    { name = "session.media.view"; default = "<leader>i"; description = "View session media" };
    { name = "session.fork"; default = "none"; description = "Fork session from message" };
    { name = "session.rename"; default = "ctrl+r"; description = "Rename session" };
    { name = "session.delete"; default = "ctrl+d"; description = "Delete session" };
    { name = "session.share"; default = "none"; description = "Deprecated: session sharing was removed" };
    { name = "session.unshare"; default = "none"; description = "Deprecated: session sharing was removed" };
    { name = "session.interrupt"; default = "escape"; description = "Interrupt current session" };
    { name = "session.background"; default = "ctrl+b"; description = "Background blocking session tools" };
    { name = "session.compact"; default = "<leader>c"; description = "Compact the session" };
    { name = "session.aside"; default = "none"; description = "Ask a side question" };
    { name = "session.cd"; default = "none"; description = "Change working directory" };
    { name = "session.queued_prompts"; default = "<leader>q"; description = "Manage queued prompts" };
    { name = "queued_prompt.undo"; default = "ctrl+u"; description = "Undo queued prompt" };
    { name = "queued_prompt.delete"; default = "ctrl+d"; description = "Delete queued prompt" };
    { name = "session.toggle.exploration_grouping"; default = "none"; description = "Toggle related tool call grouping" };
    { name = "session.verbosity.cycle"; default = "none"; description = "Cycle transcript verbosity" };
    { name = "session.child.first"; default = "down"; description = "Toggle subagent picker" };
    { name = "session.child.next"; default = "right"; description = "Go to next child session" };
    { name = "session.child.previous"; default = "left"; description = "Go to previous child session" };
    { name = "session.parent"; default = "up"; description = "Go to parent session" };
    { name = "session.pin.toggle"; default = "ctrl+f"; description = "Pin or unpin session in the session list" };
    { name = "session.quick_switch.1"; default = "<leader>1"; description = "Switch to session in quick slot 1" };
    { name = "session.quick_switch.2"; default = "<leader>2"; description = "Switch to session in quick slot 2" };
    { name = "session.quick_switch.3"; default = "<leader>3"; description = "Switch to session in quick slot 3" };
    { name = "session.quick_switch.4"; default = "<leader>4"; description = "Switch to session in quick slot 4" };
    { name = "session.quick_switch.5"; default = "<leader>5"; description = "Switch to session in quick slot 5" };
    { name = "session.quick_switch.6"; default = "<leader>6"; description = "Switch to session in quick slot 6" };
    { name = "session.quick_switch.7"; default = "<leader>7"; description = "Switch to session in quick slot 7" };
    { name = "session.quick_switch.8"; default = "<leader>8"; description = "Switch to session in quick slot 8" };
    { name = "session.quick_switch.9"; default = "<leader>9"; description = "Switch to session in quick slot 9" };
    { name = "session.tab.select.1"; default = "<leader>1,ctrl+1"; description = "Switch to session tab 1" };
    { name = "session.tab.select.2"; default = "<leader>2,ctrl+2"; description = "Switch to session tab 2" };
    { name = "session.tab.select.3"; default = "<leader>3,ctrl+3"; description = "Switch to session tab 3" };
    { name = "session.tab.select.4"; default = "<leader>4,ctrl+4"; description = "Switch to session tab 4" };
    { name = "session.tab.select.5"; default = "<leader>5,ctrl+5"; description = "Switch to session tab 5" };
    { name = "session.tab.select.6"; default = "<leader>6,ctrl+6"; description = "Switch to session tab 6" };
    { name = "session.tab.select.7"; default = "<leader>7,ctrl+7"; description = "Switch to session tab 7" };
    { name = "session.tab.select.8"; default = "<leader>8,ctrl+8"; description = "Switch to session tab 8" };
    { name = "session.tab.select.9"; default = "<leader>9,ctrl+9"; description = "Switch to session tab 9" };
    { name = "session.tab.select.10"; default = "<leader>0,ctrl+0"; description = "Switch to session tab 10" };
    { name = "stash.delete"; default = "ctrl+d"; description = "Delete stash entry" };
    { name = "model.dialog.provider"; default = "ctrl+a"; description = "Open provider list from model dialog" };
    { name = "model.dialog.favorite"; default = "ctrl+f"; description = "Toggle model favorite status" };
    { name = "model.dialog.usage"; default = "ctrl+u"; description = "Open usage limits from model dialog" };
    { name = "model.list"; default = "<leader>m"; description = "List available models" };
    { name = "model.cycle_recent"; default = "f2"; description = "Next recently used model" };
    { name = "model.cycle_recent_reverse"; default = "shift+f2"; description = "Previous recently used model" };
    { name = "model.cycle_favorite"; default = "none"; description = "Next favorite model" };
    { name = "model.cycle_favorite_reverse"; default = "none"; description = "Previous favorite model" };
    { name = "mcp.list"; default = "none"; description = "List MCP servers" };
    { name = "usage.show"; default = "none"; description = "View usage limits" };
    { name = "provider.connect"; default = "none"; description = "Connect integration" };
    { name = "agent.list"; default = "<leader>a"; description = "List agents" };
    { name = "agent.cycle"; default = "shift+tab"; description = "Next agent" };
    { name = "agent.cycle.reverse"; default = "none"; description = "Previous agent" };
    { name = "variant.cycle"; default = "ctrl+t"; description = "Cycle model variants" };
    { name = "variant.list"; default = "none"; description = "List model variants" };
    { name = "session.page.up"; default = "pageup,ctrl+alt+b,kppageup"; description = "Scroll messages up by one page" };
    { name = "session.page.down"; default = "pagedown,ctrl+alt+f,kppagedown"; description = "Scroll messages down by one page" };
    { name = "session.line.up"; default = "ctrl+alt+y"; description = "Scroll messages up by one line" };
    { name = "session.line.down"; default = "ctrl+alt+e"; description = "Scroll messages down by one line" };
    { name = "session.half.page.up"; default = "ctrl+alt+u"; description = "Scroll messages up by half page" };
    { name = "session.half.page.down"; default = "ctrl+alt+d"; description = "Scroll messages down by half page" };
    { name = "session.first"; default = "ctrl+g,home,alt+home,kphome"; description = "Navigate to first message" };
    { name = "session.last"; default = "ctrl+alt+g,end,kpend"; description = "Navigate to last message" };
    { name = "session.message.next"; default = "none"; description = "Navigate to next message" };
    { name = "session.message.previous"; default = "none"; description = "Navigate to previous message" };
    { name = "session.message.user.next"; default = "none"; description = "Navigate to next user message" };
    { name = "session.message.user.previous"; default = "none"; description = "Navigate to previous user message" };
    { name = "session.messages_last_user"; default = "alt+end"; description = "Navigate to last user message" };
    { name = "messages.copy"; default = "<leader>y"; description = "Copy message" };
    { name = "session.undo"; default = "<leader>u"; description = "Undo message" };
    { name = "session.redo"; default = "<leader>r"; description = "Redo message" };
    { name = "session.toggle.thinking"; default = "none"; description = "Toggle thinking blocks visibility" };
    { name = "prompt.submit"; default = "none"; description = "Submit prompt" };
    { name = "prompt.queue"; default = "<leader>return"; description = "Queue prompt" };
    { name = "prompt.editor_context.clear"; default = "none"; description = "Clear editor context" };
    { name = "prompt.images.view"; default = "<leader>i"; description = "View image attachments" };
    { name = "prompt.skills"; default = "none"; description = "Open skill selector" };
    { name = "prompt.stash"; default = "none"; description = "Stash prompt" };
    { name = "prompt.stash.pop"; default = "none"; description = "Pop stashed prompt" };
    { name = "prompt.stash.list"; default = "none"; description = "List stashed prompts" };
    { name = "prompt.clear"; default = "ctrl+c"; description = "Clear input field" };
    { name = "prompt.paste"; default = "ctrl+v"; description = "Paste from clipboard" };
    { name = "input.submit"; default = "return"; description = "Submit input" };
    { name = "input.newline"; default = "shift+return,ctrl+return,alt+return,ctrl+j"; description = "Insert newline in input" };
    { name = "input.move.left"; default = "left,ctrl+b"; description = "Move cursor left in input" };
    { name = "input.move.right"; default = "right,ctrl+f"; description = "Move cursor right in input" };
    { name = "input.move.up"; default = "up"; description = "Move cursor up in input" };
    { name = "input.move.down"; default = "down"; description = "Move cursor down in input" };
    { name = "input.select.left"; default = "shift+left"; description = "Select left in input" };
    { name = "input.select.right"; default = "shift+right"; description = "Select right in input" };
    { name = "input.select.up"; default = "shift+up"; description = "Select up in input" };
    { name = "input.select.down"; default = "shift+down"; description = "Select down in input" };
    { name = "input.line.home"; default = "ctrl+a"; description = "Move to start of line in input" };
    { name = "input.line.end"; default = "ctrl+e"; description = "Move to end of line in input" };
    { name = "input.select.line.home"; default = "ctrl+shift+a"; description = "Select to start of line in input" };
    { name = "input.select.line.end"; default = "ctrl+shift+e"; description = "Select to end of line in input" };
    { name = "input.visual.line.home"; default = "alt+a"; description = "Move to start of visual line in input" };
    { name = "input.visual.line.end"; default = "alt+e"; description = "Move to end of visual line in input" };
    { name = "input.select.visual.line.home"; default = "alt+shift+a"; description = "Select to start of visual line in input" };
    { name = "input.select.visual.line.end"; default = "alt+shift+e"; description = "Select to end of visual line in input" };
    { name = "input.buffer.home"; default = "none"; description = "Move to start of buffer in input" };
    { name = "input.buffer.end"; default = "none"; description = "Move to end of buffer in input" };
    { name = "input.select.buffer.home"; default = "shift+home"; description = "Select to start of buffer in input" };
    { name = "input.select.buffer.end"; default = "shift+end"; description = "Select to end of buffer in input" };
    { name = "input.delete.line"; default = "ctrl+shift+d"; description = "Delete line in input" };
    { name = "input.delete.to.line.end"; default = "ctrl+k"; description = "Delete to end of line in input" };
    { name = "input.delete.to.line.start"; default = "ctrl+u"; description = "Delete to start of line in input" };
    { name = "input.backspace"; default = "backspace,shift+backspace"; description = "Backspace in input" };
    { name = "input.delete"; default = "ctrl+d,delete,shift+delete"; description = "Delete character in input" };
    { name = "input.undo"; default = "ctrl+-,super+z"; description = "Undo in input" };
    { name = "input.redo"; default = "ctrl+.,super+shift+z"; description = "Redo in input" };
    { name = "input.word.forward"; default = "alt+f,alt+right,ctrl+right"; description = "Move word forward in input" };
    { name = "input.word.backward"; default = "alt+b,alt+left,ctrl+left"; description = "Move word backward in input" };
    { name = "input.select.word.forward"; default = "alt+shift+f,alt+shift+right"; description = "Select word forward in input" };
    { name = "input.select.word.backward"; default = "alt+shift+b,alt+shift+left"; description = "Select word backward in input" };
    { name = "input.delete.word.forward"; default = "alt+d,alt+delete,ctrl+delete"; description = "Delete word forward in input" };
    { name = "input.delete.word.backward"; default = "ctrl+w,ctrl+backspace,alt+backspace"; description = "Delete word backward in input" };
    { name = "input.select.all"; default = "super+a"; description = "Select all in input" };
    { name = "prompt.history.previous"; default = "up"; description = "Previous history item" };
    { name = "prompt.history.next"; default = "down"; description = "Next history item" };
    { name = "composer.subagent.up"; default = "up"; description = "Previous subagent" };
    { name = "composer.subagent.down"; default = "down"; description = "Next subagent" };
    { name = "composer.subagent.select"; default = "return"; description = "Navigate to subagent" };
    { name = "composer.subagent.interrupt"; default = "ctrl+d"; description = "Interrupt subagent" };
    { name = "composer.shell.up"; default = "up"; description = "Previous shell" };
    { name = "composer.shell.down"; default = "down"; description = "Next shell" };
    { name = "composer.shell.select"; default = "return"; description = "View shell output" };
    { name = "composer.shell.kill"; default = "ctrl+d"; description = "Kill shell command" };
    { name = "composer.script.up"; default = "up"; description = "Previous script" };
    { name = "composer.script.down"; default = "down"; description = "Next script" };
    { name = "composer.script.cancel"; default = "ctrl+d"; description = "Cancel script" };
    { name = "composer.terminal.up"; default = "up,k"; description = "Previous terminal" };
    { name = "composer.terminal.down"; default = "down,j"; description = "Next terminal" };
    { name = "composer.terminal.select"; default = "return"; description = "Select terminal" };
    { name = "dialog.select.prev"; default = "up,ctrl+p"; description = "Move to previous dialog item" };
    { name = "dialog.select.next"; default = "down,ctrl+n"; description = "Move to next dialog item" };
    { name = "dialog.select.page_up"; default = "pageup"; description = "Move up one page in dialog" };
    { name = "dialog.select.page_down"; default = "pagedown"; description = "Move down one page in dialog" };
    { name = "dialog.select.home"; default = "home"; description = "Move to first dialog item" };
    { name = "dialog.select.end"; default = "end"; description = "Move to last dialog item" };
    { name = "dialog.select.submit"; default = "return"; description = "Submit selected dialog item" };
    { name = "dialog.prompt.submit"; default = "return"; description = "Submit dialog prompt" };
    { name = "dialog.integration.rename"; default = "ctrl+r"; description = "Rename integration account" };
    { name = "dialog.integration.delete"; default = "ctrl+d"; description = "Delete integration account" };
    { name = "dialog.integration.copy"; default = "tab"; description = "Copy authorization link" };
    { name = "dialog.worktree.generate"; default = "tab"; description = "Generate worktree name" };
    { name = "dialog.move_session.new"; default = "ctrl+a"; description = "New worktree" };
    { name = "dialog.move_session.move"; default = "ctrl+m"; description = "Move session to worktree" };
    { name = "dialog.move_session.delete"; default = "ctrl+d"; description = "Delete worktree" };
    { name = "dialog.move_session.refresh"; default = "ctrl+r"; description = "Refresh worktrees" };
    { name = "prompt.autocomplete.prev"; default = "up,ctrl+p"; description = "Move to previous autocomplete item" };
    { name = "prompt.autocomplete.next"; default = "down,ctrl+n"; description = "Move to next autocomplete item" };
    { name = "prompt.autocomplete.hide"; default = "escape"; description = "Hide autocomplete" };
    { name = "prompt.autocomplete.select"; default = "return"; description = "Select autocomplete item" };
    { name = "prompt.autocomplete.complete"; default = "tab"; description = "Complete autocomplete item" };
    { name = "permission.prompt.fullscreen"; default = "ctrl+f"; description = "Toggle permission prompt fullscreen" };
    { name = "plugins.toggle"; default = "return"; description = "Toggle plugin" };
    { name = "dialog.mcp.toggle"; default = "space"; description = "Toggle MCP server" };
    { name = "dialog.plugins.error"; default = "space"; description = "View plugin error" };
    { name = "dialog.plugins.update"; default = "ctrl+u"; description = "Update plugin from plugin dialog" };
    { name = "dialog.plugins.check"; default = "ctrl+r"; description = "Check for plugin updates from plugin dialog" };
    { name = "terminal.suspend"; default = "ctrl+z"; description = "Suspend terminal" };
    { name = "terminal.title.toggle"; default = "none"; description = "Toggle terminal title" };
    { name = "plugins.list"; default = "none"; description = "Open plugin manager dialog" };
    (* which-key names ship in Definitions (config schema/help)
       with no panel handler in the original tui either *)
    { name = "which-key.toggle"; default = "ctrl+alt+k"; description = "Toggle which-key panel" };
    { name = "which-key.layout.toggle"; default = "ctrl+alt+shift+k"; description = "Switch which-key layout" };
    { name = "which-key.pending.toggle"; default = "ctrl+alt+shift+p"; description = "Toggle which-key pending preview" };
    { name = "which-key.group.previous"; default = "ctrl+alt+left,ctrl+alt+["; description = "Previous which-key group" };
    { name = "which-key.group.next"; default = "ctrl+alt+right,ctrl+alt+]"; description = "Next which-key group" };
    { name = "which-key.scroll.up"; default = "ctrl+alt+up,ctrl+alt+p"; description = "Scroll which-key up" };
    { name = "which-key.scroll.down"; default = "ctrl+alt+down,ctrl+alt+n"; description = "Scroll which-key down" };
    { name = "which-key.page.up"; default = "ctrl+alt+pageup"; description = "Page which-key up" };
    { name = "which-key.page.down"; default = "ctrl+alt+pagedown"; description = "Page which-key down" };
    { name = "which-key.home"; default = "ctrl+alt+home"; description = "Jump to first which-key binding" };
    { name = "which-key.end"; default = "ctrl+alt+end"; description = "Jump to last which-key binding" };
    { name = "media.pip.toggle"; default = "<leader>p"; description = "Play or pause the picture-in-picture video" };
    { name = "media.pip.expand"; default = "<leader>o"; description = "Open the picture-in-picture video in the media viewer" };
    { name = "media.pip.close"; default = "none"; description = "Close the picture-in-picture video" };
  ]

let find name = List.find_opt (fun d -> d.name = name) definitions

(* BindingValueSchema: false | "none" | item | item array, where an
   item is a string, a KeyStroke object, or a binding object with
   a key field. Resolve to the effective key list; unknown names
   are ignored by the original config layer. *)
(* A binding string is comma-separated ("ctrl+p,ctrl+o" binds
   both); a KeyStroke object {name,ctrl,shift,meta,super,hyper}
   composes modifier prefixes; a binding object wraps either
   under its key field. *)
let split_keys key =
  if key = "none" then []
  else
    String.split_on_char ',' key
    |> List.map String.trim
    |> List.filter (fun key -> key <> "" && key <> "none")

let keystroke_key item =
  match Json.find "name" item with
  | Some (Json.String name) ->
      let flag field =
        Json.find field item = Some (Json.Bool true)
      in
      Some
        ((if flag "ctrl" then "ctrl+" else "")
        ^ (if flag "meta" then "alt+" else "")
        ^ (if flag "super" then "super+" else "")
        ^ (if flag "hyper" then "hyper+" else "")
        ^ (if flag "shift" then "shift+" else "")
        ^ name)
  | _ -> None

let keys_of_item = function
  | Json.String key -> split_keys key
  | Json.Object _ as item -> (
      match Json.find "key" item with
      | Some (Json.String key) -> split_keys key
      | Some (Json.Object _ as stroke) -> (
          match keystroke_key stroke with
          | Some key -> [ key ]
          | None -> [])
      | _ -> (
          match keystroke_key item with
          | Some key -> [ key ]
          | None -> []))
  | _ -> []

let keys_of_value = function
  | Json.Bool false -> Some []
  | Json.String "none" -> Some []
  | Json.Array items -> Some (List.concat_map keys_of_item items)
  | (Json.String _ | Json.Object _) as item -> Some (keys_of_item item)
  | _ -> None

let split_default default =
  if default = "none" then [] else String.split_on_char ',' default

(* Effective bindings: defaults overridden by the tui config
   keybinds object (config/keybind.ts + config/index.tsx). *)
let resolve config =
  let overrides =
    match Json.find "keybinds" config with
    | Some (Json.Object fields) -> fields
    | _ -> []
  in
  List.map
    (fun definition ->
      let keys =
        match List.assoc_opt definition.name overrides with
        | Some value -> (
            match keys_of_value value with
            | Some keys -> keys
            | None -> split_default definition.default)
        | None -> split_default definition.default
      in
      (definition.name, keys))
    definitions

let leader_of config =
  match List.assoc_opt "leader" (resolve config) with
  | Some (key :: _) -> key
  | _ -> ""

(* Expand <leader> in a binding key with the effective leader. *)
let expand_leader ~leader key =
  let token = "<leader>" in
  let rec go acc rest =
    let len = String.length rest and tlen = String.length token in
    if len >= tlen && String.sub rest 0 tlen = token then
      go (acc ^ leader) (String.sub rest tlen (len - tlen))
    else if len = 0 then acc
    else go (acc ^ String.sub rest 0 1) (String.sub rest 1 (len - 1))
  in
  go "" key

(* --- dispatch matching (config/keybind.ts consumers) --- *)

let keys_for bindings name =
  Option.value (List.assoc_opt name bindings) ~default:[]

(* leader false/"none" disables the leader layer entirely
   (context/keymap.tsx: no timed leader registered) *)
let leader_key bindings =
  match keys_for bindings "leader" with key :: _ -> key | [] -> ""

(* Shift is carried by the character itself on a plain keypress:
   the terminal reports "G" with no modifier, while bindings are
   written "shift+g" (diff.last) and "shift+?"/"shift+/" for the
   "?" key (diff.help lists all three spellings). Normalize both
   sides so every spelling of the same physical key compares
   equal; ctrl/alt/super combos already arrive canonical. *)
let normalize_key key =
  (* keymap.tsx binding expander aliases, also after modifiers:
     enter->return, esc->escape, pgup->pageup, pgdown->pagedown *)
  let key =
    let lower = String.lowercase_ascii key in
    let alias name value =
      if lower = name then Some value
      else if
        String.length lower > String.length name
        && String.sub lower
             (String.length lower - String.length name)
             (String.length name)
           = name
        && lower.[String.length lower - String.length name - 1] = '+'
      then
        Some
          (String.sub key 0
             (String.length key - String.length name)
          ^ value)
      else None
    in
    match alias "enter" "return" with
    | Some key -> key
    | None -> (
        match alias "esc" "escape" with
        | Some key -> key
        | None -> (
            match alias "pgup" "pageup" with
            | Some key -> key
            | None -> (
                match alias "pgdown" "pagedown" with
                | Some key -> key
                | None -> key)))
  in
  if String.length key = 1 && key.[0] >= 'A' && key.[0] <= 'Z' then
    "shift+" ^ String.make 1 (Char.lowercase_ascii key.[0])
  else if key = "shift+?" || key = "shift+/" then "?"
  else key

let key_equal a b = normalize_key a = normalize_key b

(* A binding key matches a canonical event key ("ctrl+p", "shift+tab",
   "return", "escape", "pageup", a plain character, ...). Leader
   bindings only match in the leader layer, via [leader_command]. *)
let matches bindings name key =
  List.exists
    (fun bound ->
      key_equal bound key
      && not (String.length bound >= 8 && String.sub bound 0 8 = "<leader>"))
    (keys_for bindings name)

(* Leader layer: the key after the leader resolves to the command
   whose binding is <leader><key> (first definition wins, matching
   registration order; session.tab.select.N precedes quick_switch
   in effect for digits via the tab layer in tui_app). *)
let leader_commands bindings key =
  List.filter_map
    (fun (definition : definition) ->
      if
        List.exists
          (fun bound ->
            String.length bound >= 8
            && String.sub bound 0 8 = "<leader>"
            && key_equal
                 (String.sub bound 8 (String.length bound - 8))
                 key)
          (keys_for bindings definition.name)
      then Some definition.name
      else None)
    definitions

let leader_command bindings key =
  match leader_commands bindings key with
  | command :: _ -> Some command
  | [] -> None

let is_leader_key bindings key = key_equal (leader_key bindings) key
