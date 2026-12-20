(* Session surface needed by tui_feature: parentID, time_created,
   history. The real Session.t carries the full session record;
   history is List.rev messages_rev (cached). This stub keeps the
   same observable surface with the history list stored directly.
   [loaded] stands in for the load_history callback result used
   by the differential: Some h means load_history materializes a
   session whose history is h; None means it returns None. *)
type t = {
  parentID : string option;
  time_created : int64;
  history_list : Message.t list;
  loaded : Message.t list option;
}

let history session = session.history_list
