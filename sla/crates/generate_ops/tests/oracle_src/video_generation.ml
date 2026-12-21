(* Video_generation face: record/progress/callback types
   verbatim from lib/video_generation.ml; the service is
   scripted (queues for public_job/load/blob_bytes/cancel,
   tick drives the caller's callbacks through scripted
   actions, store/start_polling/wake log). *)
let poll_interval_s = 5.0
type record =
  | Running of {
      remote : string;
      session_id : string option;
      name : string option;
      model : Json.t;
      location : Json.t;
      created : int;
    }
  | Completed of {
      blobs : string list;
      finished : int;
      model : Json.t;
      location : Json.t;
      created : int;
    }
  | Error_record of {
      reason : string;
      error : string;
      finished : int;
      model : Json.t;
      location : Json.t;
      created : int;
    }
let model_of = function
  | Running r -> r.model
  | Completed r -> r.model
  | Error_record r -> r.model
type progress_fields = {
  queue_position : float option;
  queue_wait_seconds : float option;
  phase : string option;
  refine_step : float option;
  refine_total : float option;
  rendered_seconds : float option;
  window : float option;
  total_windows : float option;
  step : float option;
  total_steps : float option;
  progress : float option;
  eta_seconds : float option;
  preview_urls : string list;
}
type downloaded = {
  bytes : string;
  mime : string;
  duration_ms : int option;
}
type provider_status =
  | Status_running of progress_fields
  | Status_completed
  | Status_failed of string
  | Status_other of string
type callbacks = {
  status : id:string -> record -> (provider_status, string) result;
  download :
    id:string -> record -> (downloaded list, string * string) result;
  cancel : id:string -> record -> unit;
  progress : id:string -> Json.t -> unit;
}
type service = { db : Sqlite_store.t; blob_dir : string }
let make_service ~db ~blob_dir =
  Host_log.add ("vg make_service blob_dir=" ^ blob_dir);
  { db; blob_dir }
let render_record = function
  | Running r ->
      Printf.sprintf "running remote=%s session=%s name=%s model=%s location=%s created=%d"
        r.remote (Host_log.opt r.session_id) (Host_log.opt r.name)
        (Json.to_string r.model) (Json.to_string r.location) r.created
  | Completed r ->
      Printf.sprintf "completed blobs=[%s] finished=%d model=%s location=%s created=%d"
        (String.concat "," r.blobs) r.finished (Json.to_string r.model)
        (Json.to_string r.location) r.created
  | Error_record r ->
      Printf.sprintf "error reason=%s error=%s finished=%d model=%s location=%s created=%d"
        r.reason r.error r.finished (Json.to_string r.model)
        (Json.to_string r.location) r.created
let store _service id record =
  Host_log.add
    (Printf.sprintf "vg store id=%s %s" id (render_record record))
let load_queue : record option list ref = ref []
let load _service id =
  Host_log.add ("vg load id=" ^ id);
  match !load_queue with
  | value :: rest ->
      load_queue := rest;
      value
  | [] -> None
let public_queue : Json.t option list ref = ref []
let public_job _service id now =
  Host_log.add (Printf.sprintf "vg public_job id=%s now=%d" id now);
  match !public_queue with
  | value :: rest ->
      public_queue := rest;
      value
  | [] -> None
let blob_queue : string option list ref = ref []
let blob_bytes _service id =
  Host_log.add ("vg blob_bytes id=" ^ id);
  match !blob_queue with
  | value :: rest ->
      blob_queue := rest;
      value
  | [] -> None
let render_progress (p : progress_fields) =
  let f = function None -> "-" | Some v -> Printf.sprintf "%g" v in
  Printf.sprintf
    "queue=%s wait=%s phase=%s refine=%s/%s rendered=%s window=%s/%s step=%s/%s progress=%s eta=%s previews=[%s]"
    (f p.queue_position) (f p.queue_wait_seconds) (Host_log.opt p.phase)
    (f p.refine_step) (f p.refine_total) (f p.rendered_seconds)
    (f p.window) (f p.total_windows) (f p.step) (f p.total_steps)
    (f p.progress) (f p.eta_seconds)
    (String.concat "," p.preview_urls)
type tick_action =
  | Tick_status of string * record
  | Tick_download of string * record
  | Tick_cancel of string * record
let tick_queue : tick_action list list ref = ref []
let run_action callbacks = function
  | Tick_status (id, record) -> (
      match callbacks.status ~id record with
      | Ok (Status_running fields) ->
          Host_log.add ("vg cb status running " ^ render_progress fields)
      | Ok Status_completed -> Host_log.add "vg cb status completed"
      | Ok (Status_failed message) ->
          Host_log.add ("vg cb status failed " ^ message)
      | Ok (Status_other other) ->
          Host_log.add ("vg cb status other " ^ other)
      | Error message -> Host_log.add ("vg cb status error " ^ message))
  | Tick_download (id, record) -> (
      match callbacks.download ~id record with
      | Ok items ->
          List.iter
            (fun item ->
              Host_log.add
                (Printf.sprintf "vg cb download bytes=%s mime=%s duration=%s"
                   (Host_log.escape item.bytes) item.mime
                   (Host_log.opt_int item.duration_ms)))
            items
      | Error (reason, message) ->
          Host_log.add
            (Printf.sprintf "vg cb download error %s %s" reason message))
  | Tick_cancel (id, record) ->
      callbacks.cancel ~id record;
      Host_log.add ("vg cb cancel done id=" ^ id)
let tick _service callbacks ~retry_delay_s now =
  Host_log.add
    (Printf.sprintf "vg tick retry_delay=%g now=%d" retry_delay_s now);
  match !tick_queue with
  | actions :: rest ->
      tick_queue := rest;
      List.iter (run_action callbacks) actions
  | [] -> ()
let start_polling _service _callbacks ~retry_delay_s ~now_ms:_ =
  Host_log.add
    (Printf.sprintf "vg start_polling retry_delay=%g" retry_delay_s)
let wake _service = Host_log.add "vg wake"
let cancel_queue : bool list ref = ref []
let cancel _service callbacks id now =
  Host_log.add (Printf.sprintf "vg cancel id=%s now=%d" id now);
  (* The real service runs the cancel callback for a running
     record before answering; the script carries that record
     through tick actions, here only the verdict is scripted. *)
  ignore callbacks;
  match !cancel_queue with
  | value :: rest ->
      cancel_queue := rest;
      value
  | [] -> false
