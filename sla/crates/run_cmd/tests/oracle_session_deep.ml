(* Session_deep stub: fork_title / is_settled / copy_message
   transcribed from lib/session_deep.ml; repl_fork is a log
   face (the SLA port appends the same line to db_fork_log).
   No SQL runs. *)

let fork_log : string list ref = ref []

let reset () = fork_log := []

let fork_title = function
  | None -> None
  | Some title -> (
      let suffix = " (fork #" in
      let rec find i =
        if i + String.length suffix > String.length title then None
        else if String.sub title i (String.length suffix) = suffix then
          Some i
        else find (i + 1)
      in
      match find 0 with
      | Some i
        when String.length title > i + String.length suffix
             && title.[String.length title - 1] = ')' ->
          let digits =
            String.sub title
              (i + String.length suffix)
              (String.length title - i - String.length suffix - 1)
          in
          if
            digits <> ""
            && String.for_all (fun c -> c >= '0' && c <= '9') digits
          then
            Some
              (String.sub title 0 i
              ^ " (fork #"
              ^ string_of_int (int_of_string digits + 1)
              ^ ")")
          else Some (title ^ " (fork #1)")
      | _ -> Some (title ^ " (fork #1)"))

let is_settled = function
  | Message.Assistant m -> m.time_completed <> None
  | _ -> true

let copy_message new_id message =
  let base (b : Message.base) = { b with Message.id = new_id } in
  match message with
  | Message.User m -> Message.User { m with base = base m.base }
  | Message.Assistant m -> Message.Assistant { m with base = base m.base }
  | Message.System m -> Message.System { m with base = base m.base }
  | Message.Synthetic m -> Message.Synthetic { m with base = base m.base }
  | Message.AgentSelected m ->
      Message.AgentSelected { m with base = base m.base }
  | Message.ModelSelected m ->
      Message.ModelSelected { m with base = base m.base }
  | Message.Idle m -> Message.Idle { m with base = base m.base }
  | Message.Compaction m -> Message.Compaction { m with base = base m.base }
  | Message.LocationSwitched m ->
      Message.LocationSwitched { m with base = base m.base }
  | Message.Skill m -> Message.Skill { m with base = base m.base }
  | Message.Shell m -> Message.Shell { m with base = base m.base }

let repl_fork _db ~source_id ~target_id ~through_seq =
  match through_seq with
  | None -> ()
  | Some seq ->
      fork_log :=
        !fork_log
        @ [
            Printf.sprintf "repl_fork source=%s target=%s through_seq=%d"
              source_id target_id seq;
          ]
