(* Oracle stub for lib/session_usage.ml: recorded + add,
   verbatim. *)

type recorded = { tokens : Message.tokens; cost : float }

let add a b =
  {
    cost = a.cost +. b.cost;
    tokens =
      {
        Message.input = a.tokens.input +. b.tokens.input;
        output = a.tokens.output +. b.tokens.output;
        reasoning = a.tokens.reasoning +. b.tokens.reasoning;
        cache_read = a.tokens.cache_read +. b.tokens.cache_read;
        cache_write = a.tokens.cache_write +. b.tokens.cache_write;
      };
  }
