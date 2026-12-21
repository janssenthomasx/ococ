(* Message_json stub: tokens_to_json transcribed from
   lib/message_json.ml (the only face run_cmd reads). *)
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
