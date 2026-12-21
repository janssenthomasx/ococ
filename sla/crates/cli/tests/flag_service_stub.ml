type registry = { id : string; registered : string list }
let make_registry _flags = { id = ""; registered = [] }
let refresh_registry _registry _flags = ()
let registry_gated registry = registry

