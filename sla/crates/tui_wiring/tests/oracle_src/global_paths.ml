type t = { state:string; config:string; data:string; cache:string }
let current_paths = ref { state="/state"; config="/config";
                          data="/data"; cache="/cache" }
let current () =
  Twlog.logf "global_paths.current state=%s config=%s data=%s"
    (Twlog.esc !current_paths.state) (Twlog.esc !current_paths.config)
    (Twlog.esc !current_paths.data);
  !current_paths
