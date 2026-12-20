(* Oracle stub for Codemode_agents_wire: marker_of / require_open
   copied from lib/codemode_agents_wire.ml. *)

let metadata_key = "codemodeAgent"

let marker_of (session : Session.t) =
  match Option.bind session.metadata (List.assoc_opt metadata_key) with
  | Some (Json.Object fields)
    when List.assoc_opt "childID" fields = Some (Json.String session.id)
         && (match List.assoc_opt "structured" fields with
             | Some (Json.Bool _) -> true
             | _ -> false) ->
      Some fields
  | _ -> None

let is_closed_worker (session : Session.t) =
  match marker_of session with
  | Some fields -> List.assoc_opt "closed" fields = Some (Json.Bool true)
  | None -> false

let stopping_counts : (string, int) Hashtbl.t = Hashtbl.create 8

let mark_stopping id =
  Hashtbl.replace stopping_counts id
    (Option.value (Hashtbl.find_opt stopping_counts id) ~default:0 + 1)

let unmark_stopping id =
  match Hashtbl.find_opt stopping_counts id with
  | Some count when count > 1 -> Hashtbl.replace stopping_counts id (count - 1)
  | _ -> Hashtbl.remove stopping_counts id

let is_stopping id =
  Option.value (Hashtbl.find_opt stopping_counts id) ~default:0 > 0

let require_open (session : Session.t) =
  not (is_closed_worker session) && not (is_stopping session.id)
