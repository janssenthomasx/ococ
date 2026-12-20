(* Closure face of lib/turn.ml reached by
   lib/provider_zai_venice.ml: native, the event variants the
   Venice decorator pattern-matches or constructs, and
   raw_of_payload/with_raw verbatim (lines 167-174).
   finish_details/usage are simplified to string / Message.json
   (the dialect module never inspects them; AD3). *)
type native = (string * Message.json) list option
type finish_details = string
type usage = Message.json

type event =
  | Step_start of { index : int }
  | Text_start of { id : string; native : native }
  | Text_delta of { id : string; text : string; native : native }
  | Text_end of { id : string; text : string option; native : native }
  | Reasoning_start of { id : string; native : native }
  | Reasoning_delta of { id : string; text : string; native : native }
  | Reasoning_end of { id : string; text : string option; native : native }
  | Tool_input_start of {
      id : string;
      name : string;
      namespace : string option;
      providerExecuted : bool option;
      native : native;
    }
  | Tool_input_delta of {
      id : string;
      name : string;
      namespace : string option;
      text : string;
    }
  | Tool_input_end of {
      id : string;
      name : string;
      namespace : string option;
      native : native;
    }
  | Tool_input_error of {
      id : string;
      name : string;
      namespace : string option;
      raw : string;
    }
  | Tool_call of {
      id : string;
      name : string;
      namespace : string option;
      input : Message.json;
      providerExecuted : bool option;
      native : native;
    }
  | Step_finish of {
      index : int;
      finish : finish_details;
      usage : usage option;
      native : native;
    }
  | Finish of { finish : finish_details; usage : usage option; native : native }
  | Raw of Message.json

let raw_of_payload payload =
  match Stream.Json.parse_opt payload with
  | Some json -> Raw json
  | None -> Raw (Message.String payload)

let with_raw include_raw payload = function
  | Ok events when include_raw -> Ok (raw_of_payload payload :: events)
  | result -> result
