type harness = { capture:(unit -> Json.t); state:(unit -> Json.t);
  snapshot:(unit -> Json.t); matches:(string -> bool);
  execute:(string -> Json.t -> (Json.t, string) result) }
type server = { endpoint:string }
let harness_slot : harness option ref = ref None
let start ~endpoint ~version harness =
  Twlog.logf "drive_ui.start endpoint=%s version=%s" (Twlog.esc endpoint)
    (Twlog.esc version);
  harness_slot := Some harness;
  { endpoint }
let url server =
  let result = server.endpoint ^ "/ui" in
  Twlog.logf "drive_ui.url endpoint=%s -> %s" (Twlog.esc server.endpoint)
    (Twlog.esc result);
  result
