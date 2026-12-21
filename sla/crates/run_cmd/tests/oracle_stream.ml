(* Stream stub: lib/turn.ml references Stream.Json.parse_opt
   (raw_of_payload) and Stream.parse_all (of_sse), neither on
   the run_cmd path. *)
module Json = struct
  let parse_opt _payload : Message.json option = None
end

let parse_all ?include_done:_ _body : string list = []
