(* Stub of lib/provider_openai.ml: error type, JSON helpers, contains_ci, classify and framing_error verbatim; request/body reduced to a body carrier so compatibility_body's filter is pinned exactly. *)

let obj fields = Message.Object fields
let str s = Message.String s
let opt_field name value fields =
  match value with None -> fields | Some v -> fields @ [ (name, v) ]

let rec json_to_string = function
  | Message.Null -> "null"
  | Message.Bool b -> if b then "true" else "false"
  | Message.Int i -> string_of_int i
  | Message.Float f ->
      if Float.is_integer f then Printf.sprintf "%.1f" f
      else Printf.sprintf "%g" f
  | Message.String s -> Json.to_string (Json.String s)
  | Message.Array items ->
      "[" ^ String.concat "," (List.map json_to_string items) ^ "]"
  | Message.Object fields ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> Json.to_string (Json.String k) ^ ":" ^ json_to_string v)
             fields)
      ^ "}"

let field name = function
  | Message.Object fields -> List.assoc_opt name fields
  | _ -> None

let string_field name json =
  match field name json with Some (Message.String s) -> Some s | _ -> None

let float_field name json =
  match field name json with
  | Some (Message.Int i) -> Some (float_of_int i)
  | Some (Message.Float f) -> Some f
  | _ -> None

let int_field name json =
  match field name json with
  | Some (Message.Int i) -> Some i
  | Some (Message.Float f) -> Some (int_of_float f)
  | _ -> None

(* Message.json <-> Json.t for Ai_freeform (same shape). *)
let rec json_of_message = function
  | Message.Null -> Json.Null
  | Message.Bool b -> Json.Bool b
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.String s -> Json.String s
  | Message.Array items -> Json.Array (List.map json_of_message items)
  | Message.Object fields ->
      Json.Object (List.map (fun (k, v) -> (k, json_of_message v)) fields)

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  (* AIError.retryAfterMs: only QuotaExceeded / RateLimit /
     Provider-internal reasons carry it (provider-error.ts). *)
  retry_after_ms : int option;
  (* AIError.reason retention (error-retention.test.ts): the complete
     provider event/response body verbatim, the HTTP context it
     arrived on, and the decode cause for malformed frames. *)
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

(* framing.ts decoder failure on a whole SSE body: InvalidOutput,
   the same settlement send_sse gives the streaming path. *)
let framing_error message =
  {
    message;
    problem = "invalid-output";
    status = None;
    code = None;
    retry_after_ms = None;
    body = None;
    http = None;
    cause = None;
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

(* classifyProviderFailure with the full executor context: the raw
   response body, http status/headers (x-amzn-errortype,
   x-should-retry) and the parsed retry-after all feed the
   decision, as in executor.ts. Callers that only have a streamed
   error frame pass it as [raw_body]. *)
let classify ~message ?status ?code ?raw_body ?url ?headers ?retry_after_ms
    ?cause () =
  (* provider-codes.ts: reportedCode comes from the raw body alone;
     a caller-supplied code is display fallback, never a
     classification signal. *)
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


type request = { body_json : Message.json }

let body (request : request) = request.body_json
