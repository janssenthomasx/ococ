(* Scripted Runner_routing face for transport_of_runner. *)
type config = { mutable script : (Turn.event list, Message.error) result;
  mutable last_request : Session_runner.request option }
let stream ~on_event config request =
  config.last_request <- Some request;
  match config.script with
  | Ok events -> List.iter on_event events; Ok events
  | Error e -> Error { Session_runner.error = e }
