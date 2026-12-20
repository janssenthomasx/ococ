(* Stub Config: only the fields Server_seed touches, with
   info_to_json in the real lib/config.ml field order restricted
   to the modeled fields (all other real fields are None in the
   differential). *)

type t = {
  automations : bool option;
  policies : Json.t list option;
  commands : (string * Json.t) list option;
  plugins : Json.t list option;
  extra : (string * Json.t) list;
}

let empty =
  {
    automations = None;
    policies = None;
    commands = None;
    plugins = None;
    extra = [];
  }

let info_to_json info =
  let opt name value = match value with Some v -> [ (name, v) ] | None -> [] in
  let opt_bool name value = opt name (Option.map (fun v -> Json.Bool v) value) in
  let extra name = List.assoc_opt name info.extra in
  Json.Object
    (opt "enterprise" (extra "enterprise")
    @ opt_bool "automations" info.automations
    @ opt "policies"
        (Option.map (fun items -> Json.Array items) info.policies)
    @ opt "watcher" (extra "watcher")
    @ opt "lsp" (extra "lsp")
    @ opt "media" (extra "media")
    @ opt "tool_output" (extra "tool_output")
    @ opt "mcp" (extra "mcp")
    @ opt "compaction" (extra "compaction")
    @ opt "commands"
        (Option.map (fun entries -> Json.Object entries) info.commands)
    @ opt "references" (extra "references")
    @ opt "websearch" (extra "websearch")
    @ opt "plugins"
        (Option.map (fun items -> Json.Array items) info.plugins)
    @ opt "worktree" (extra "worktree")
    @ opt "warming" (extra "warming")
    @ opt "experimental" (extra "experimental"))
