(* Background_jobs face: register/settle log lines. *)
type kind = Shell | Image | Video
type status = Running | Completed | Error_status | Cancelled
let kind_name = function Shell -> "shell" | Image -> "image" | Video -> "video"
let status_name = function
  | Running -> "running"
  | Completed -> "completed"
  | Error_status -> "error"
  | Cancelled -> "cancelled"
let register ~session_id ~kind ~id ?path ?model () =
  Host_log.add
    (Printf.sprintf "bg register session=%s kind=%s id=%s path=%s model=%s"
       session_id (kind_name kind) id (Host_log.opt path) (Host_log.opt model));
  id
let settle_by_id id status body =
  Host_log.add
    (Printf.sprintf "bg settle id=%s status=%s body=%s" id
       (status_name status) (Host_log.escape body))
