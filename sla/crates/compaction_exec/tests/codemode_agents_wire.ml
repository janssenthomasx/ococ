(* Oracle stub for lib/codemode_agents_wire.ml: marker_of,
   verbatim in logic over the stub Session metadata shape
   (Message.json fields instead of Json.t). *)

let metadata_key = "codemodeAgent"

let marker_of (session : Session.t) =
  match Option.bind session.metadata (List.assoc_opt metadata_key) with
  | Some (Message.Object fields)
    when List.assoc_opt "childID" fields = Some (Message.String session.id)
         && (match List.assoc_opt "structured" fields with
             | Some (Message.Bool _) -> true
             | _ -> false) ->
      Some fields
  | _ -> None
