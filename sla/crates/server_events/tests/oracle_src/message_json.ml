(* Message_json stub: model_ref_to_json / error_to_json /
   tokens_to_json copied from lib/message_json.ml; to_json
   returns the scripted content projection the oracle stored
   on the message (the full codec is message_json's own
   differential). *)
let opt_field name value fields =
  match value with None -> fields | Some v -> (name, v) :: fields

let model_ref_to_json (ref : Message.model_ref) =
  Message.Object
    (("id", Message.String ref.id)
     :: ("providerID", Message.String ref.providerID)
     :: opt_field "variant"
          (Option.map (fun v -> Message.String v) ref.variant)
          [])

let error_to_json (error : Message.error) =
  Message.Object
    (("type", Message.String error.type_)
     :: ("message", Message.String error.message)
     :: opt_field "status"
          (Option.map (fun v -> Message.Int v) error.status)
          (opt_field "retryAfterMs"
             (Option.map (fun v -> Message.Int v) error.retryAfterMs)
             []))

let tokens_to_json (tokens : Message.tokens) =
  Message.Object
    [
      ("input", Message.Float tokens.input);
      ("output", Message.Float tokens.output);
      ("reasoning", Message.Float tokens.reasoning);
      ( "cache",
        Message.Object
          [
            ("read", Message.Float tokens.cache_read);
            ("write", Message.Float tokens.cache_write);
          ] );
    ]

let to_json (message : Message.t) =
  Message.Object [ ("content", message.content_json) ]
