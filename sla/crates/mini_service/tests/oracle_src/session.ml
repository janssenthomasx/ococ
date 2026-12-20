(* Stub: Session.model + Session.count as scripted facts.
   count_value stands in for List.length messages_rev;
   hist_tag scripts Mini.prompt_history_of_session. *)
type t = {
  model : Message.model_ref option;
  count_value : int;
  hist_tag : int;
}

let count session = session.count_value
