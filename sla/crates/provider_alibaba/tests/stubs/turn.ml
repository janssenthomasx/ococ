(* Mirror stub for lib/turn.ml: the event variants
   provider_alibaba constructs (Tool_call / Tool_result /
   Raw, field shapes verbatim) plus raw_of_payload / with_raw
   (verbatim). Other Turn.event variants are outside this
   closure; the protocol parser stubs emit Raw events. *)

type native = (string * Message.json) list option

type event =
  | Tool_call of {
      id : string;
      name : string;
      namespace : string option;
      input : Message.json;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_result of {
      id : string;
      name : string;
      namespace : string option;
      result : Message.json;
      providerExecuted : bool option;
      native : native;
      metadata : (string * Message.json) list option;
    }
  | Raw of Message.json

let raw_of_payload payload =
  match Stream.Json.parse_opt payload with
  | Some json -> Raw json
  | None -> Raw (Message.String payload)

let with_raw include_raw payload = function
  | Ok events when include_raw -> Ok (raw_of_payload payload :: events)
  | result -> result
