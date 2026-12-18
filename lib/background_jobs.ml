(* Session background-job registry for wait/cancel coverage of
   shell/image/video jobs (core job/list.ts + tool/plugin/
   {wait,cancel}.ts; codemode/subagent keep their own registries
   and merge in cli). A job settles running -> completed/error/
   cancelled; quiet-cancelled jobs send no background-result
   notice, finished jobs keep theirs until wait claims it inline
   (wait INLINE_CLAIM_KINDS: codemode/shell/image/video). *)

type kind = Shell | Image | Video

let kind_to_string = function
  | Shell -> "shell"
  | Image -> "image"
  | Video -> "video"

type status = Running | Completed | Error_status | Cancelled

let status_to_string = function
  | Running -> "running"
  | Completed -> "completed"
  | Error_status -> "error"
  | Cancelled -> "cancelled"

type job = {
  id : string;
  session_id : string;
  kind : kind;
  command : string option;
  path : string option;
  model : string option;
  mutable status : status;
  mutable body : string;
  mutable quiet_cancelled : bool;
  mutable claimed : bool;
  cancel : unit -> unit;
  poll : unit -> (status * string) option;
}

let jobs : job list ref = ref []
let mutex = Mutex.create ()
let counter = ref 0

let with_lock f =
  Mutex.lock mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutex) f

let register ~session_id ~kind ?command ?path ?model ?id
    ?(cancel = fun () -> ()) ?(poll = fun () -> None) () =
  with_lock (fun () ->
      let id =
        match id with
        | Some id -> id
        | None ->
            incr counter;
            Printf.sprintf "job_%s_%d" (kind_to_string kind) !counter
      in
      let job =
        {
          id;
          session_id;
          kind;
          command;
          path;
          model;
          status = Running;
          body = "";
          quiet_cancelled = false;
          claimed = false;
          cancel;
          poll;
        }
      in
      jobs := job :: List.filter (fun j -> j.id <> id) !jobs;
      job)

let refresh job =
  if job.status = Running then
    match job.poll () with
    | Some (status, body) ->
        job.status <- status;
        job.body <- body
    | None -> ()

let settle job status body =
  with_lock (fun () ->
      if job.status = Running then begin
        job.status <- status;
        job.body <- body
      end)

let list session_id =
  with_lock (fun () ->
      let mine = List.filter (fun j -> j.session_id = session_id) !jobs in
      List.iter refresh mine;
      List.rev mine)

let find session_id id =
  list session_id |> List.find_opt (fun j -> j.id = id)

(* cancel.ts: running -> quiet cancel (no notice); finished keeps
   its notice; unknown id is missing. *)
type cancel_outcome = Cancelled_now | Already_finished | Missing

let cancel session_id id =
  match find session_id id with
  | None -> Missing
  | Some job ->
      if job.status <> Running then Already_finished
      else begin
        (try job.cancel () with _ -> ());
        with_lock (fun () ->
            job.status <- Cancelled;
            job.quiet_cancelled <- true);
        Cancelled_now
      end

(* wait claim: settled, unclaimed, not quiet-cancelled. *)
let claimable session_id =
  list session_id
  |> List.filter (fun j ->
         j.status <> Running && not j.quiet_cancelled && not j.claimed)

let claim job = with_lock (fun () -> job.claimed <- true)

(* shell.ts: a settled background shell sends its background-result
   notice without waiting for a wait/list poll. The host installs
   [notify]; the watch thread claims atomically so wait-inline and
   notice never both deliver. *)
let notify_hook : (job -> unit) option ref = ref None

let watch job =
  ignore
    (Thread.create
       (fun () ->
         let rec loop () =
           let settled =
             with_lock (fun () ->
                 refresh job;
                 if job.status <> Running && not job.claimed
                    && not job.quiet_cancelled
                 then begin
                   job.claimed <- true;
                   true
                 end
                 else false)
           in
           if settled then
             Option.iter (fun notify -> try notify job with _ -> ()) !notify_hook
           else if job.status = Running then begin
             Thread.delay 0.2;
             loop ()
           end
         in
         loop ())
       ())

let clear () = with_lock (fun () -> jobs := [])

let settle_by_id id status body =
  with_lock (fun () ->
      match List.find_opt (fun j -> j.id = id) !jobs with
      | Some job when job.status = Running ->
          job.status <- status;
          job.body <- body
      | _ -> ())

(* Job.runningBackground: every session's running shell/image/video
   jobs, oldest first, refreshed. *)
let all_running () =
  with_lock (fun () ->
      let all = List.rev !jobs in
      List.iter refresh all;
      List.filter (fun j -> j.status = Running) all)

(* jobs.cancelSession: cancel every running job the session owns. *)
let cancel_session session_id =
  List.iter
    (fun job -> if job.status = Running then ignore (cancel session_id job.id))
    (list session_id)
