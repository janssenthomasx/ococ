type registry = { names:string list }
let registry_s r = "themes=[" ^ Twlog.list_s r.names ^ "]"
let empty_registry = { names=[] }
let discover_result : (registry * bool) ref =
  ref ({ names=["opencode";"custom"] }, true)
let discover_registry ~config ~cwd =
  let registry, ok = !discover_result in
  Twlog.logf "tui_themes.discover_registry config=%s cwd=%s -> %s ok=%s"
    (Twlog.esc config) (Twlog.esc cwd) (registry_s registry)
    (Twlog.bool_s ok);
  (registry, ok)
let resolve registry name mode =
  let ok = List.mem name registry.names || name = "opencode" in
  Twlog.logf "tui_themes.resolve %s name=%s mode=%s -> %s"
    (registry_s registry) (Twlog.esc name) (Tui_theme.mode_s mode)
    (if ok then "ok" else "error");
  if ok then Ok { Tui_theme.name; mode } else Error ("unknown theme: " ^ name)
