(* Differential oracle for ai_job_outcomes: drives the real
   lib/ai_job_outcomes.ml over the same cases as the SLA harness. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" b))
    s;
  Buffer.contents buf

let outcome_dump = function
  | Ai_job_outcomes.Running -> "Running"
  | Ai_job_outcomes.Completed -> "Completed"
  | Ai_job_outcomes.Cancelled -> "Cancelled"
  | Ai_job_outcomes.Expired -> "Expired"
  | Ai_job_outcomes.Failed tag -> "Failed(" ^ esc tag ^ ")"
  | Ai_job_outcomes.Invalid_output msg ->
      "Invalid_output(" ^ esc msg ^ ")"

let case_line label o =
  Printf.printf "%s=%s|rf=%s\n" label (outcome_dump o)
    (esc (Ai_job_outcomes.result_failure o))

let status_body raw = Json.Object [ ("status", Json.String raw) ]

let xai_err_body raw code =
  Json.Object
    [ ("status", Json.String raw); ("error", Json.Object [ ("code", code) ]) ]

let weird_raw = "a\"\\\x01\t\x7f\xc3\xa9\n\x08"

let mm_task_body raw code_opt =
  let task =
    ("status", Json.String raw)
    :: (match code_opt with
        | Some code -> [ ("error", Json.Object [ ("code", code) ]) ]
        | None -> [])
  in
  Json.Object [ ("task", Json.Object task) ]

let unfinished_case label o =
  Printf.printf "%s=%s\n" label
    (esc
       (Ai_job_outcomes.unfinished_message ~name:"XAI" ~id:"job-9" o))

let () =
  case_line "xai_pending" (Ai_job_outcomes.xai_video_status (status_body "pending"));
  case_line "xai_done" (Ai_job_outcomes.xai_video_status (status_body "done"));
  case_line "xai_canceled" (Ai_job_outcomes.xai_video_status (status_body "canceled"));
  case_line "xai_expired" (Ai_job_outcomes.xai_video_status (status_body "expired"));
  case_line "xai_failed_nocode" (Ai_job_outcomes.xai_video_status (status_body "failed"));
  case_line "xai_failed_mod"
    (Ai_job_outcomes.xai_video_status
       (xai_err_body "failed" (Json.String "imagine:content-moderated")));
  case_line "xai_failed_unknowncode"
    (Ai_job_outcomes.xai_video_status (xai_err_body "failed" (Json.String "weird")));
  case_line "xai_failed_numcode"
    (Ai_job_outcomes.xai_video_status (xai_err_body "failed" (Json.Number "42")));
  case_line "xai_unknown" (Ai_job_outcomes.xai_video_status (status_body "melting"));
  case_line "xai_unknown_weird" (Ai_job_outcomes.xai_video_status (status_body weird_raw));
  case_line "xai_nostatus"
    (Ai_job_outcomes.xai_video_status (Json.Object [ ("x", Json.String "y") ]));
  case_line "xai_status_num"
    (Ai_job_outcomes.xai_video_status (Json.Object [ ("status", Json.Number "3") ]));
  case_line "xai_nonobj" (Ai_job_outcomes.xai_video_status (Json.Array []));
  case_line "xai_dup_status"
    (Ai_job_outcomes.xai_video_status
       (Json.Object [ ("status", Json.String "done"); ("status", Json.String "failed") ]));
  case_line "mm_queued" (Ai_job_outcomes.minimax_video_status (mm_task_body "queued" None));
  case_line "mm_succeeded" (Ai_job_outcomes.minimax_video_status (mm_task_body "succeeded" None));
  case_line "mm_failed_num"
    (Ai_job_outcomes.minimax_video_status (mm_task_body "failed" (Some (Json.Number "1026"))));
  case_line "mm_failed_str"
    (Ai_job_outcomes.minimax_video_status (mm_task_body "failed" (Some (Json.String "2049"))));
  case_line "mm_failed_bool"
    (Ai_job_outcomes.minimax_video_status (mm_task_body "failed" (Some (Json.Bool true))));
  case_line "mm_flat" (Ai_job_outcomes.minimax_video_status (status_body "running"));
  case_line "mm_task_nonobj"
    (Ai_job_outcomes.minimax_video_status (Json.Object [ ("task", Json.String "nope") ]));
  case_line "mm_task_nostatus"
    (Ai_job_outcomes.minimax_video_status
       (Json.Object [ ("task", Json.Object [ ("x", Json.String "y") ]) ]));
  case_line "mm_unknown" (Ai_job_outcomes.minimax_video_status (mm_task_body "paused" None));
  case_line "qi_pending" (Ai_job_outcomes.queued_image_status (status_body "pending"));
  case_line "qi_done" (Ai_job_outcomes.queued_image_status (status_body "done"));
  case_line "qi_failed" (Ai_job_outcomes.queued_image_status (status_body "failed"));
  case_line "qi_running_unknown" (Ai_job_outcomes.queued_image_status (status_body "running"));
  case_line "qi_nostatus" (Ai_job_outcomes.queued_image_status Json.Null);
  case_line "aai_queued" (Ai_job_outcomes.assemblyai_status (status_body "queued"));
  case_line "aai_error" (Ai_job_outcomes.assemblyai_status (status_body "error"));
  case_line "aai_completed" (Ai_job_outcomes.assemblyai_status (status_body "completed"));
  case_line "aai_unknown" (Ai_job_outcomes.assemblyai_status (status_body "transcribing"));
  let weird_table = [ ("paused", "suspended"); ("dead", "failed") ] in
  case_line "direct_weird_state"
    (Ai_job_outcomes.status ~name:"Proto" ~table:weird_table ~raw:"paused"
       ~failed_tag:"Provider");
  case_line "direct_failed"
    (Ai_job_outcomes.status ~name:"Proto" ~table:weird_table ~raw:"dead"
       ~failed_tag:"Auth");
  Printf.printf "state_of_hit=%s\n"
    (esc (Ai_job_outcomes.state_of Ai_job_outcomes.xai_video_status_table "done"));
  Printf.printf "state_of_miss=%s\n"
    (esc (Ai_job_outcomes.state_of Ai_job_outcomes.xai_video_status_table "zzz"));
  Printf.printf "failure_of_none=%s\n"
    (esc (Ai_job_outcomes.failure_of Ai_job_outcomes.xai_video_failure_table None));
  Printf.printf "failure_of_hit=%s\n"
    (esc
       (Ai_job_outcomes.failure_of Ai_job_outcomes.xai_video_failure_table
          (Some "permission_denied")));
  Printf.printf "failure_of_miss=%s\n"
    (esc
       (Ai_job_outcomes.failure_of Ai_job_outcomes.xai_video_failure_table
          (Some "nope")));
  unfinished_case "unf_running" Ai_job_outcomes.Running;
  unfinished_case "unf_cancelled" Ai_job_outcomes.Cancelled;
  unfinished_case "unf_expired" Ai_job_outcomes.Expired;
  unfinished_case "unf_completed" Ai_job_outcomes.Completed;
  unfinished_case "unf_failed" (Ai_job_outcomes.Failed "Provider");
  unfinished_case "unf_invalid" (Ai_job_outcomes.Invalid_output "m")
