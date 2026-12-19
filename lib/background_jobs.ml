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
  started_at : float;
  mutable completed_at : float option;
  cancel : unit -> unit;
  poll : unit -> (status * string) option;
  (* ShellResult.notification metadata entries the poll settles
     with (truncated/exit/signal/timeout/killed/outputLength);
     the notice hook merges them after source/shellID/jobID/state. *)
  notice_metadata : (string * Json.t) list ref;
}

let jobs : job list ref = ref []

(* job.ts Event.Updated (experimental.job.updated): fired when a
   listed job starts, moves to background, or ends. The host
   publishes it on the serve SSE bus. *)
let updated_hook : (job -> unit) option ref = ref None

let notify_updated job =
  Option.iter (fun hook -> try hook job with _ -> ()) !updated_hook
let mutex = Mutex.create ()
let counter = ref 0

let with_lock f =
  Mutex.lock mutex;
  Fun.protect ~finally:(fun () -> Mutex.unlock mutex) f

let register ~session_id ~kind ?command ?path ?model ?id
    ?(cancel = fun () -> ()) ?(poll = fun () -> None)
    ?(notice_metadata = ref []) () =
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
          started_at = Unix.gettimeofday ();
          completed_at = None;
          cancel;
          poll;
          notice_metadata;
        }
      in
      jobs := job :: List.filter (fun j -> j.id <> id) !jobs;
      job)
  |> fun job ->
  notify_updated job;
  job

(* Poll and notify outside [mutex]: poll reads/truncates the output
   file and notify publishes on the event bus, either of which can
   block or re-enter this registry (list/find). Holding the lock
   across them deadlocks the watch thread against the TUI footer
   list and freezes the turn with esc interrupt showing. *)
let refresh job =
  if job.status = Running then
    match (try job.poll () with _ -> None) with
    | Some (status, body) ->
        let changed =
          with_lock (fun () ->
              if job.status = Running then begin
                job.status <- status;
                job.body <- body;
                job.completed_at <- Some (Unix.gettimeofday ());
                true
              end
              else false)
        in
        if changed then notify_updated job
    | None -> ()

let settle job status body =
  let changed =
    with_lock (fun () ->
        if job.status = Running then begin
          job.status <- status;
          job.body <- body;
          job.completed_at <- Some (Unix.gettimeofday ());
          true
        end
        else false)
  in
  if changed then notify_updated job

let list session_id =
  let mine =
    with_lock (fun () ->
        List.filter (fun j -> j.session_id = session_id) !jobs)
  in
  List.iter refresh mine;
  List.rev mine

let find session_id id =
  list session_id |> List.find_opt (fun j -> j.id = id)

(* cancel.ts: running -> quiet cancel (no notice); finished keeps
   its notice; unknown id is missing. *)
type cancel_outcome = Cancelled_now | Already_finished | Missing

let cancel session_id id =
  match find session_id id with
  | None -> Missing
  | Some job ->
      if job.status <> Running then Missing
      else begin
        (try job.cancel () with _ -> ());
        with_lock (fun () ->
            job.status <- Cancelled;
            job.completed_at <- Some (Unix.gettimeofday ());
            job.quiet_cancelled <- true);
        notify_updated job;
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
           refresh job;
           let settled =
             with_lock (fun () ->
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
  let changed =
    with_lock (fun () ->
        match List.find_opt (fun j -> j.id = id) !jobs with
        | Some job when job.status = Running ->
            job.status <- status;
            job.body <- body;
            job.completed_at <- Some (Unix.gettimeofday ());
            Some job
        | _ -> None)
  in
  Option.iter notify_updated changed

(* Job.runningBackground: every session's running shell/image/video
   jobs, oldest first, refreshed. *)
let all_running () =
  let all = with_lock (fun () -> List.rev !jobs) in
  List.iter refresh all;
  List.filter (fun j -> j.status = Running) all

(* jobs.cancelSession: cancel every running job the session owns. *)
let cancel_session session_id =
  List.iter
    (fun job -> if job.status = Running then ignore (cancel session_id job.id))
    (list session_id)

(* jobs.block/backgroundAll: foreground shell and codemode execute
   register as blocking; session.background (ctrl+b) flips every
   blocking entry for the session, the waiter polls and returns its
   background result. *)
type blocking = {
  b_session_id : string;
  b_id : string;
  b_type : string;
  b_title : string;
  b_flag : bool ref;
  b_started : float;
}

let blocking_entries : blocking list ref = ref []

let register_blocking ~session_id ~id ~type_ ~title =
  let flag = ref false in
  with_lock (fun () ->
      blocking_entries :=
        { b_session_id = session_id; b_id = id; b_type = type_;
          b_title = title; b_flag = flag;
          b_started = Unix.gettimeofday () }
        :: List.filter (fun b -> b.b_id <> id) !blocking_entries);
  flag

let unregister_blocking id =
  with_lock (fun () ->
      blocking_entries :=
        List.filter (fun b -> b.b_id <> id) !blocking_entries)

let background_all session_id =
  with_lock (fun () ->
      let mine, rest =
        List.partition
          (fun b -> b.b_session_id = session_id && not !(b.b_flag))
          !blocking_entries
      in
      List.iter (fun b -> b.b_flag := true) mine;
      blocking_entries := rest @ mine;
      List.rev mine
      |> List.map (fun b ->
             (b.b_type, if b.b_title = "" then b.b_id else b.b_title)))

let background_synthetic_text backgrounded =
  String.concat "\n"
    ([
       "User requested that active blocking work be moved to the background.";
       "";
       "Backgrounded work:";
     ]
    @ List.map (fun (type_, title) -> "- " ^ type_ ^ ": " ^ title) backgrounded
    @ [
        "";
        "The backgrounded work is still unfinished. Move on to other work if you can. If there is nothing else useful to do, finish your response. Do not wait, sleep, poll, or report the backgrounded work as complete until a later completion notification is added to the conversation.";
      ])

let all_jobs () =
  let all = with_lock (fun () -> List.rev !jobs) in
  List.iter refresh all;
  all

let cancel_any id =
  match List.find_opt (fun j -> j.id = id) (all_jobs ()) with
  | None -> Missing
  | Some job -> cancel job.session_id id

let blocking_hint session_id =
  with_lock (fun () ->
      List.find_opt
        (fun b ->
          b.b_session_id = session_id && not !(b.b_flag)
          && Unix.gettimeofday () -. b.b_started >= 3.0)
        !blocking_entries
      |> Option.map (fun b -> b.b_id))
