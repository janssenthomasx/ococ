(* Provider_anthropic stub: sse_events verbatim; parser scripted
   by payload prefix, same script as the SLA port. *)
let sse_events =
  [
    "message";
    "message_start";
    "message_delta";
    "message_stop";
    "content_block_start";
    "content_block_delta";
    "content_block_stop";
    "ping";
    "error";
  ]

type parser = { mutable payloads_seen : int }

let log : string list ref = ref []

let create_parser ?(metadata_key = "anthropic") ?(include_raw = false) () =
  ignore (metadata_key, include_raw);
  { payloads_seen = 0 }

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let step parser payload =
  parser.payloads_seen <- parser.payloads_seen + 1;
  log := !log @ [ "an-step:" ^ payload ];
  if starts_with payload "ERR:" then
    Error (Provider_openai.script_error payload)
  else Ok [ "ev:" ^ payload ]
