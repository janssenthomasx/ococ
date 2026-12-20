(* Oracle stub for Worktree_wire: scripted handle responses by
   operation. *)

type wiring = { scripted : unit }

let make_wiring () = { scripted = () }

let script_responses : (string * Http_server.response option) list ref =
  ref []

let handle _wiring (_request : Http_server.request)
    (route : Protocol.route) =
  match route.operation with
  | "worktree.list" | "worktree.create" | "worktree.remove"
  | "worktree.refresh" -> (
      match List.assoc_opt route.operation !script_responses with
      | Some response -> response
      | None -> None)
  | _ -> None
