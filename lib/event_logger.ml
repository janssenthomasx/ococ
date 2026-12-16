(* event-logger.ts: only the explicitly listed updated events are
   logged, as logInfo("event", { event }). *)

let event_types =
  [
    "agent.updated";
    "provider.updated";
    "model.updated";
    "command.updated";
    "config.updated";
  ]

let is_logged event_type = List.mem event_type event_types

type event = { type_ : string; data : Json.t }

(* Returns the structured log entry for a listed event:
   message ["event"; {event}] like Logger.formatStructured. *)
let log_entry event =
  if is_logged event.type_ then
    Some
      (Json.Array
         [
           Json.String "event";
           Json.Object
             [
               ( "event",
                 Json.Object
                   [ ("type", Json.String event.type_); ("data", event.data) ]
               );
             ];
         ])
  else None

type t = { mutable listeners : (event -> unit) list }

let create () = { listeners = [] }

(* bus.listen + finalizer unsubscribe, expressed directly. *)
let listen t listener =
  t.listeners <- t.listeners @ [ listener ];
  fun () -> t.listeners <- List.filter (fun l -> l != listener) t.listeners

let publish t event = List.iter (fun listener -> listener event) t.listeners

let attach ~bus ~log =
  listen bus (fun event ->
      match log_entry event with Some entry -> log entry | None -> ())
