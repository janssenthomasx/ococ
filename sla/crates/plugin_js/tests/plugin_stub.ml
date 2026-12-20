(* Mirror stub for lib/plugin.ml: the closure plugin_js.ml
   reaches (entrypoint_not_found, invalid_definition,
   hook_points / is_hook_point), extracted verbatim. The
   full Plugin module carries the whole plugin registry;
   plugin_js only needs these diagnostics and the hook
   point table. *)

let entrypoint_not_found target = "Plugin entrypoint not found: " ^ target

let invalid_definition =
  "Plugin must export a default definition with an id and an effect or setup \
   function."

let hook_points =
  [
    ("aisdk", "sdk");
    ("aisdk", "language");
    ("session", "fork");
    ("session", "prompt");
    ("session", "context");
    ("session", "compaction");
    ("session", "generate");
    ("session", "title");
    ("session", "experimental.model.resolve");
    ("session", "model.request");
    ("session", "http.request");
    ("session", "http.response");
    ("session", "experimental.ws.handshake");
    ("session", "experimental.ws.send");
    ("session", "experimental.ws.receive");
    ("session", "retry");
    ("session", "experimental.step");
    ("session", "experimental.idle");
    ("permission", "evaluate");
    ("push", "send");
    ("shell", "create.before");
    ("tool", "execute.before");
    ("tool", "execute.after");
  ]

let is_hook_point domain name = List.mem (domain, name) hook_points
