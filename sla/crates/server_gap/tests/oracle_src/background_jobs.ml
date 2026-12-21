(* Face: Background_jobs scripted registry (real record shape). *)
type kind = Shell | Image | Video
let kind_to_string = function Shell -> "shell" | Image -> "image" | Video -> "video"
type status = Running | Completed | Error_status | Cancelled
let status_to_string = function Running -> "running" | Completed -> "completed" | Error_status -> "error" | Cancelled -> "cancelled"
type job = { id : string; session_id : string; kind : kind; command : string option; path : string option; model : string option; mutable status : status; mutable body : string; mutable quiet_cancelled : bool; mutable claimed : bool; started_at : float; mutable completed_at : float option; cancel : unit -> unit; poll : unit -> (status * string) option; notice_metadata : (string * Json.t) list ref }
let jobs : job list ref = ref []
let register job = jobs := job :: !jobs
let all_jobs () = List.rev !jobs
type cancel_outcome = Cancelled_now | Already_finished | Missing
let cancel session_id id =
  match List.find_opt (fun j -> j.session_id = session_id && j.id = id) !jobs with
  | None -> Missing
  | Some job ->
      if job.status <> Running then Missing
      else begin
        (try job.cancel () with _ -> ());
        job.status <- Cancelled;
        job.completed_at <- Some (Unix.gettimeofday ());
        job.quiet_cancelled <- true;
        Cancelled_now
      end
let cancel_any id =
  match List.find_opt (fun j -> j.id = id) (all_jobs ()) with
  | None -> Missing
  | Some job -> cancel job.session_id id
