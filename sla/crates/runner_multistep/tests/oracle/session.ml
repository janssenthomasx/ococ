type t = { model : Message.model_ref option; history_list : Message.t list }

let history session = session.history_list
