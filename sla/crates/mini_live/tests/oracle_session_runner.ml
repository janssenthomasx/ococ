type request = { session_id : string; agent : string; model : Message.model_ref; step : int;
  attempt : int; last_step : bool; system : string list; history : Message.t list }
type error = { error : Message.error }
