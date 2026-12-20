type export_input = { session:Session.t; project_id:string;
                      directory:string }
let format_session_transcript ~thinking ~tools session history =
  let result = Printf.sprintf "transcript:%s:%d" session.Session.id
    (List.length history) in
  Twlog.logf
    "session_cmd.format_session_transcript thinking=%s tools=%s session=%s history=%d -> %s"
    (Twlog.bool_s thinking) (Twlog.bool_s tools)
    (Twlog.esc session.Session.id) (List.length history) (Twlog.esc result);
  result
let export input ~sanitize () =
  let result = Printf.sprintf "export:%s" input.session.Session.id in
  Twlog.logf "session_cmd.export session=%s proj=%s dir=%s sanitize=%s -> %s"
    (Twlog.esc input.session.Session.id) (Twlog.esc input.project_id)
    (Twlog.esc input.directory) (Twlog.bool_s sanitize) (Twlog.esc result);
  result
