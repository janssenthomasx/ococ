type state = unit
let default_state = ()
let pair_issue () : Http_server.response =
  { status = 500; headers = []; body = "{}" }
