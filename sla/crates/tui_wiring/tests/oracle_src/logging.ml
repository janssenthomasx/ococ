let recent_items : string list ref = ref []
let recent () =
  Twlog.logf "logging.recent n=%d" (List.length !recent_items);
  !recent_items
let set_sink sink =
  Twlog.logf "logging.set_sink %s" (if sink = None then "none" else "some")
