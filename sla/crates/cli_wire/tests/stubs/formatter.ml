type t = unit

let of_config ~directory (config : Config.t) =
  Trace.add ("formatter.of_config|" ^ directory ^ "|" ^ config.tag);
  ()
