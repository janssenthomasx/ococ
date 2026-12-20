type t = {
  id : string;
  mutable title : string option;
  mutable revert : string option;
  mutable messages_rev : Message.t list;
}

let create id = { id; title = None; revert = None; messages_rev = [] }

let touch session =
  match session.title with
  | Some title -> Trace.add ("title|" ^ session.id ^ "|" ^ title)
  | None -> ()

let add_message session message =
  Trace.add ("append|" ^ session.id ^ "|" ^ Message.id message);
  if List.exists (fun m -> Message.id m = Message.id message) session.messages_rev
  then
    session.messages_rev <-
      List.map
        (fun m -> if Message.id m = Message.id message then message else m)
        session.messages_rev
  else session.messages_rev <- message :: session.messages_rev;
  message

let history session = List.rev session.messages_rev
let count session = List.length session.messages_rev

let truncate_to session bidx =
  let kept =
    history session
    |> List.filteri (fun i _ -> i < bidx)
  in
  session.messages_rev <- List.rev kept
