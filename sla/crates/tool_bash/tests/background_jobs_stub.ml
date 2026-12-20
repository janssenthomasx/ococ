(* Recording mirror of lib/background_jobs.ml: same
   surface tool_bash uses, but register/watch only log
   and capture the poll/cancel closures plus the
   notice_metadata ref so the oracle can drive them
   deterministically (G288). Log line formats match the
   SLA harness reg_log entries. *)

type kind = Shell | Image | Video

type status = Running | Completed | Error_status | Cancelled

type job = { id : string }

let kind_to_string = function
  | Shell -> "shell"
  | Image -> "image"
  | Video -> "video"

let log_ref : string list ref = ref []
let last_poll : (unit -> (status * string) option) option ref = ref None
let last_cancel : (unit -> unit) option ref = ref None
let last_notice_metadata : (string * Json.t) list ref option ref = ref None
let flip_after : float ref = ref (-1.0)

let log line = log_ref := line :: !log_ref

let register ~session_id ~kind ?command ?path ?model:_ ?id ?cancel ?poll
    ?notice_metadata () =
  let job_id = match id with Some v -> v | None -> "" in
  log
    (Printf.sprintf "register session=%s kind=%s id=%s" session_id
       (kind_to_string kind) job_id);
  log
    (Printf.sprintf "register cmd=%s path=%s"
       (match command with Some v -> v | None -> "")
       (match path with Some v -> v | None -> ""));
  last_poll := poll;
  last_cancel := cancel;
  last_notice_metadata := notice_metadata;
  { id = job_id }

let watch job = log (Printf.sprintf "watch id=%s" job.id)

let register_blocking ~session_id ~id ~type_ ~title =
  let flag = ref false in
  log
    (Printf.sprintf "register_blocking session=%s id=%s type=%s title=%s"
       session_id id type_ title);
  if !flip_after >= 0.0 then begin
    let delay = !flip_after in
    ignore
      (Thread.create
         (fun () ->
           Thread.delay delay;
           flag := true)
         ())
  end;
  flag

let unregister_blocking id =
  log (Printf.sprintf "unregister_blocking id=%s" id)
