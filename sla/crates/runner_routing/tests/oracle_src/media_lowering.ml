type attachment_paths = { paths : (string * string) list }

let show_paths = function
  | None -> "-"
  | Some p -> Rrlog.pairs_s p.paths

(* Scripted unsupported_history: default identity; queue
   "unsupported" item "drop:<n>" / "empty" like window. *)
let unsupported_history ~capabilities_input ~provider ~api history =
  Rrlog.logf
    "call.media_lowering.unsupported_history input=[%s] provider=%s api=%s \
     len=%d"
    (Rrlog.list_s capabilities_input) (Rrlog.opt_s provider)
    (Rrlog.opt_s api) (List.length history);
  match Rrlog.pop "unsupported" with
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
