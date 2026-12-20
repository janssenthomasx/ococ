(* Session_runner stub: delivery/inbox_item/event types. *)
type delivery = Steer | Queue

let delivery_to_string = function Steer -> "steer" | Queue -> "queue"

type inbox_item = {
  id : string;
  session_id : string;
  text : string;
  mutable delivery : delivery;
  seq : int;
  time_created : int64;
}

type event =
  | Prompt_admitted of inbox_item
  | Prompt_promoted of inbox_item
  | Step_started of { session_id : string; step : int; attempt : int }
  | Retry_scheduled of {
      session_id : string;
      attempt : int;
      delay_ms : int;
      error : Message.error;
    }
  | Assistant_message of { session_id : string; message : Message.t }
  | Title_generated of { session_id : string; title : string }
  | Idle of {
      session_id : string;
      outcome : string;
      error : Message.error option;
    }
