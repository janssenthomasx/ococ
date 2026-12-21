(* Job status/result outcomes (opencode packages/ai
   src/route/media-protocol.ts identity.status/unfinished and the
   per-protocol STATUS/FAILURE tables, read as text only).

   An unknown state fails InvalidOutput rather than reading as
   running, which would poll until the deadline. A failed job's
   classification defaults to an internal Provider failure.
   result() on an unfinished job fails JobIncomplete, except a
   failed job, which fails with its own classified error. *)

type outcome =
  | Running
  | Completed
  | Cancelled
  | Expired
  | Failed of string (* error reason tag *)
  | Invalid_output of string

let state_of table raw =
  match List.assoc_opt raw table with
  | Some state -> state
  | None -> "unknown"

let failure_of table code =
  match code with
  | Some code -> (
      match List.assoc_opt code table with
      | Some failure -> failure
      | None -> "Provider")
  | None -> "Provider"

(* identity.status *)
let status ~name ~table ~raw ~failed_tag =
  match List.assoc_opt raw table with
  | None ->
      Invalid_output
        (Printf.sprintf "%s reported an unknown job status: %S" name raw)
  | Some "failed" -> Failed failed_tag
  | Some "running" -> Running
  | Some "completed" -> Completed
  | Some "cancelled" -> Cancelled
  | Some "expired" -> Expired
  | Some _ -> Invalid_output (name ^ " reported an unknown job status")

(* identity.unfinished: what result() fails with *)
let result_failure = function
  | Failed tag -> tag
  | Invalid_output _ -> "InvalidOutput"
  | Running | Cancelled | Expired -> "JobIncomplete"
  | Completed -> "Completed"

let unfinished_message ~name ~id outcome =
  let ended =
    match outcome with
    | Running -> "has not finished; await it before reading the result"
    | Cancelled -> "was cancelled"
    | Expired -> "expired"
    | _ -> ""
  in
  Printf.sprintf "%s generation %s %s" name id ended

(* --- xAI video (protocols/xai-video.ts) --- *)

let xai_video_status_table =
  [
    ("pending", "running");
    ("queued", "running");
    ("running", "running");
    ("processing", "running");
    ("in_progress", "running");
    ("done", "completed");
    ("completed", "completed");
    ("cancelled", "cancelled");
    ("canceled", "cancelled");
    ("failed", "failed");
    ("expired", "expired");
  ]

let xai_video_failure_table =
  [
    ("invalid_argument", "InvalidRequest");
    ("failed_precondition", "InvalidRequest");
    ("permission_denied", "Authentication");
    ("imagine:content-moderated", "ContentFilter");
  ]

let field_string body key =
  match body with
  | Json.Object fields -> (
      match List.assoc_opt key fields with
      | Some (Json.String value) -> Some value
      | _ -> None)
  | _ -> None

let field body key =
  match body with
  | Json.Object fields -> List.assoc_opt key fields
  | _ -> None

let xai_video_status body =
  match field_string body "status" with
  | None -> Invalid_output "xAI Video returned an invalid response"
  | Some raw ->
      let code =
        match field body "error" with
        | Some error -> field_string error "code"
        | None -> None
      in
      status ~name:"xAI Video" ~table:xai_video_status_table ~raw
        ~failed_tag:(failure_of xai_video_failure_table code)

(* --- MiniMax video (protocols/minimax-video.ts) --- *)

let minimax_video_status_table =
  [
    ("queued", "running");
    ("running", "running");
    ("succeeded", "completed");
    ("failed", "failed");
    ("cancelled", "cancelled");
    ("expired", "expired");
  ]

let minimax_video_failure_table =
  [
    ("1002", "RateLimit");
    ("1004", "Authentication");
    ("1026", "ContentFilter");
    ("1027", "ContentFilter");
    ("1039", "RateLimit");
    ("2013", "InvalidRequest");
    ("2049", "Authentication");
  ]

(* The task document nests under [task]; a task without a status is
   an invalid response, not a running job. *)
let minimax_video_status body =
  let task = match field body "task" with Some t -> t | None -> body in
  match field_string task "status" with
  | None -> Invalid_output "MiniMax Video returned an invalid response"
  | Some raw ->
      let code =
        match field task "error" with
        | Some error -> (
            match field error "code" with
            | Some (Json.Number n) -> Some n
            | Some (Json.String s) -> Some s
            | _ -> None)
        | None -> None
      in
      status ~name:"MiniMax Video" ~table:minimax_video_status_table ~raw
        ~failed_tag:(failure_of minimax_video_failure_table code)

(* --- Queued image (test/lib/queued-image.ts protocol shape) --- *)

let queued_image_status body =
  match field_string body "status" with
  | None -> Invalid_output "Queued Image returned an invalid response"
  | Some raw ->
      status ~name:"Queued Image"
        ~table:
          [
            ("pending", "running");
            ("done", "completed");
            ("failed", "failed");
          ]
        ~raw ~failed_tag:"Provider"

(* --- AssemblyAI transcription (protocols/assemblyai-transcription.ts) --- *)

let assemblyai_status body =
  match field_string body "status" with
  | None -> Invalid_output "AssemblyAI returned an invalid response"
  | Some raw ->
      status ~name:"AssemblyAI"
        ~table:
          [
            ("queued", "running");
            ("processing", "running");
            ("completed", "completed");
            ("error", "failed");
          ]
        ~raw ~failed_tag:"Provider"
