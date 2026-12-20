(* Provider_openai stub: error type, contains_ci, field,
   string_field, classify, with_http verbatim from
   lib/provider_openai.ml; the stream parser is scripted by
   payload prefix (ERR: -> error, [DONE] -> finished,
   otherwise one ev: event), the same script the SLA port
   implements. *)
type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let contains_ci haystack needle =
  let h = String.lowercase_ascii haystack in
  let n = String.lowercase_ascii needle in
  let lh = String.length h and ln = String.length n in
  let rec go i =
    if i + ln > lh then false
    else if String.sub h i ln = n then true
    else go (i + 1)
  in
  ln = 0 || go 0

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let classify ~message ?status ?code ?raw_body ?url ?headers ?retry_after_ms
    ?cause () =
  let data = None in
  let http =
    match (status, headers) with
    | Some status, Some headers ->
        Some
          {
            Provider_error.url = Option.value url ~default:"";
            status;
            headers =
              List.map
                (fun (k, v) -> (String.lowercase_ascii k, v))
                headers;
          }
    | _ -> None
  in
  let reason =
    Provider_error.classify_provider_failure ~message ?status ?raw_body ?data
      ?http ?retry_after_ms ()
  in
  {
    message;
    problem = Provider_error.problem_of_reason reason;
    status;
    code = (match reason.code with Some _ -> reason.code | None -> code);
    retry_after_ms = reason.retry_after_ms;
    body = raw_body;
    http;
    cause;
  }

let with_http (e : error) ~url ~status ~headers =
  {
    e with
    http =
      Some
        {
          Provider_error.url;
          status;
          headers =
            List.map (fun (k, v) -> (String.lowercase_ascii k, v)) headers;
        };
    status = (match e.status with Some _ -> e.status | None -> Some status);
  }

type parser = {
  mutable finished : bool;
  mutable saw_event : bool;
  mutable payloads_seen : int;
}

let log : string list ref = ref []

let create_parser ?(metadata_key = "openai") ?(require_finish_reason = true)
    ?(include_raw = false) ?custom_tools () =
  ignore (metadata_key, require_finish_reason, include_raw, custom_tools);
  { finished = false; saw_event = false; payloads_seen = 0 }

let script_error payload =
  {
    message = String.sub payload 4 (String.length payload - 4);
    problem = "internal";
    status = Some 500;
    code = Some "scripted";
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
  }

let starts_with s prefix =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let step parser payload =
  parser.payloads_seen <- parser.payloads_seen + 1;
  log := !log @ [ "oa-step:" ^ payload ];
  if starts_with payload "ERR:" then Error (script_error payload)
  else if payload = "[DONE]" then begin
    parser.finished <- true;
    Ok [ "done" ]
  end
  else begin
    parser.saw_event <- true;
    Ok [ "ev:" ^ payload ]
  end

let finish_events parser =
  log := !log @ [ "oa-finish" ];
  if parser.saw_event then Ok [ "fin" ]
  else
    Error
      {
        message = "stream ended without a finish event";
        problem = "incomplete-stream";
        status = None;
        code = None;
        retry_after_ms = None;
        body = None;
        http = None;
        cause = None;
      }
