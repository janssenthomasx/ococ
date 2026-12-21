(* Scripted Compaction.window_history: default identity;
   queue "window" item "drop:<n>" drops the first n entries,
   "empty" yields []. *)
let window_history history =
  Rrlog.logf "call.compaction.window_history len=%d" (List.length history);
  match Rrlog.pop "window" with
  | Some "empty" -> []
  | Some item when Rrlog.starts_with "drop:" item ->
      let n =
        Rrlog.int_of_string_default 0 (Rrlog.drop_prefix "drop:" item)
      in
      let rec drop n = function
        | [] -> []
        | _ :: rest when n > 0 -> drop (n - 1) rest
        | items -> items
      in
      drop n history
  | _ -> history
