type provider_error = {
  error : Message.error;
  retryable : bool;
  code : string option;
  body : string option;
  http : Provider_error.http_context option;
  raw_message : string option;
  delivery : string option;
}

let provider_error ?code ?raw_message ?(retryable = false) ?body ?http
    ?delivery error =
  { error; retryable; code; body; http; raw_message; delivery }

type request = {
  session_id : string;
  agent : Agent.info;
  model : Message.model_ref;
  step : int;
  system : string list;
  history : Message.t list;
}

let show_error (e : provider_error) =
  "type=" ^ Rrlog.esc e.error.type_ ^ " msg=" ^ Rrlog.esc e.error.message
  ^ " status=" ^ Rrlog.int_opt_s e.error.status ^ " retryAfterMs="
  ^ Rrlog.int_opt_s e.error.retryAfterMs ^ " retryable="
  ^ Rrlog.bool_s e.retryable ^ " code=" ^ Rrlog.opt_s e.code ^ " body="
  ^ Rrlog.opt_s e.body ^ " http=" ^ Provider_error.show_http e.http
  ^ " raw=" ^ Rrlog.opt_s e.raw_message ^ " delivery="
  ^ Rrlog.opt_s e.delivery
