(* Oracle stub for Background_jobs: blocking entries and
   background_all copied from lib/background_jobs.ml; job registry
   reduced to the cancel_session seam Session_store calls. *)

type blocking = {
  b_session_id : string;
  b_id : string;
  b_type : string;
  b_title : string;
  mutable b_backgrounded : bool;
}

let blocking_entries : blocking list ref = ref []

let register_blocking ~session_id ~id ~type_ ~title =
  let entry =
    {
      b_session_id = session_id;
      b_id = id;
      b_type = type_;
      b_title = title;
      b_backgrounded = false;
    }
  in
  blocking_entries :=
    entry
    :: List.filter (fun other -> other.b_id <> id) !blocking_entries;
  ref false

let unregister_blocking id =
  blocking_entries :=
    List.filter (fun entry -> entry.b_id <> id) !blocking_entries

let background_all session_id =
  let mine, rest =
    List.partition
      (fun entry ->
        entry.b_session_id = session_id && not entry.b_backgrounded)
      !blocking_entries
  in
  List.iter (fun entry -> entry.b_backgrounded <- true) mine;
  blocking_entries := rest @ mine;
  List.rev_map
    (fun entry ->
      ( entry.b_type,
        if entry.b_title = "" then entry.b_id else entry.b_title ))
    mine

let background_synthetic_text backgrounded =
  let lines =
    List.map (fun (type_, title) -> "- " ^ type_ ^ ": " ^ title) backgrounded
  in
  "User requested that active blocking work be moved to the background.\n\n\
   Backgrounded work:\n"
  ^ String.concat "\n" lines
  ^ "\n\nThe backgrounded work is still unfinished. Move on to other work \
     if you can. If there is nothing else useful to do, finish your \
     response. Do not wait, sleep, poll, or report the backgrounded work \
     as complete until a later completion notification is added to the \
     conversation."

let cancel_session session_id =
  Host_log.log ("background_cancel " ^ session_id)

let clear () = blocking_entries := []
