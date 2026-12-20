(* Oracle stub for Snapshot: scripted capture queue, diff results
   and restore; log lines mirror the SLA seams. *)

type error = { operation : string; message : string }

let error operation message = { operation; message }

type t = { scripted : unit }

let create ~directory:_ ~project_directory:_ ~data:_ ~project_id:_
    ~vcs_git:_ ?local:_ () =
  { scripted = () }

let script_captures : string option list ref = ref []
let script_diffs : (Tool_edit.file_diff list, error) result list ref = ref []

let capture _t =
  match !script_captures with
  | entry :: rest ->
      script_captures := rest;
      (match entry with
       | Some value -> Host_log.log ("snapshot_capture " ^ value)
       | None -> Host_log.log "snapshot_capture none");
      entry
  | [] ->
      Host_log.log "snapshot_capture none";
      None

let diff _t ~from ~to_ ?context ?paths () =
  let line =
    "snapshot_diff from=" ^ from ^ " to=" ^ to_
    ^ (match context with
       | Some context -> " context=" ^ string_of_int context
       | None -> "")
    ^ " paths="
    ^ String.concat "," (Option.value paths ~default:[])
  in
  Host_log.log line;
  match paths with
  | Some [] -> Ok []
  | _ -> (
      match !script_diffs with
      | entry :: rest ->
          script_diffs := rest;
          entry
      | [] -> Error (error "diff" "diff unavailable"))

let restore _t files_map =
  let line =
    "snapshot_restore"
    ^ String.concat ""
        (List.map (fun (path, hash) -> " " ^ path ^ "=" ^ hash) files_map)
  in
  Host_log.log line;
  Ok ()
