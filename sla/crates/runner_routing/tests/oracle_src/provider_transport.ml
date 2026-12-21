(* Scripted-face Provider_transport: auth/request shapes real,
   sends scripted over Rrlog queues. Send script items:
     "payload:<text>" / "chunk:<text>"  deliver to callback
     "info:<status>|<k=v,...>"          on_info
     "ev:<event tokens>"                stream_openai/anthropic
     "err:<problem>|<message>|<status>" fail
     "ok"                               succeed (also default
                                        when the queue empties) *)

type timeouts = {
  total_ms : int option;
  headers_ms : int option;
  chunk_ms : int option;
}

let default_timeouts =
  { total_ms = None; headers_ms = Some 300_000; chunk_ms = Some 900_000 }

let show_timeouts t =
  Rrlog.int_opt_s t.total_ms ^ "/" ^ Rrlog.int_opt_s t.headers_ms ^ "/"
  ^ Rrlog.int_opt_s t.chunk_ms

type auth =
  | No_auth
  | Bearer of string
  | Header of string * string
  | Api_key of { header : string; prefix : string; key : string }

let api_key ?header ?prefix key =
  let header = Option.value header ~default:"authorization" in
  let prefix =
    match prefix with
    | Some p -> p
    | None ->
        if String.lowercase_ascii header = "authorization" then "Bearer "
        else ""
  in
  Api_key { header; prefix; key }

let openai_auth key = api_key key

let show_auth = function
  | No_auth -> "no_auth"
  | Bearer token -> "bearer:" ^ Rrlog.esc token
  | Header (name, value) -> "header:" ^ Rrlog.esc name ^ "=" ^ Rrlog.esc value
  | Api_key { header; prefix; key } ->
      "api_key:" ^ Rrlog.esc header ^ ":" ^ Rrlog.esc prefix ^ ":"
      ^ Rrlog.esc key

type request = {
  url : string;
  body : string;
  headers : (string * string) list;
  auth : auth;
  timeouts : timeouts;
  curl_path : string;
  method_ : string;
  content_type : string;
  encoding : Ai_core.Request_encoding.t option;
}

let make_request ~url ~body ?(headers = []) ?(auth = No_auth)
    ?(timeouts = default_timeouts) ?(curl_path = "curl")
    ?(method_ = "POST") ?(content_type = "application/json") ?encoding () =
  { url; body; headers; auth; timeouts; curl_path; method_; content_type; encoding }

let show_request r =
  "url=" ^ Rrlog.esc r.url ^ " body=" ^ Rrlog.esc r.body ^ " headers=["
  ^ Rrlog.pairs_s r.headers ^ "] auth=" ^ show_auth r.auth ^ " timeouts="
  ^ show_timeouts r.timeouts ^ " curl_path=" ^ Rrlog.esc r.curl_path
  ^ " method=" ^ Rrlog.esc r.method_ ^ " content_type="
  ^ Rrlog.esc r.content_type ^ " encoding="
  ^ Ai_core.Request_encoding.opt_s r.encoding

type error = {
  message : string;
  problem : string;
  status : int option;
  code : string option;
  retry_after_ms : int option;
  retryable : bool;
  headers : (string * string) list;
  body : string option;
  http : Provider_error.http_context option;
  cause : string option;
}

let make_error ~message ~problem ?status ?code ?retry_after_ms
    ?(retryable = false) ?(headers = []) ?body ?http ?cause () =
  {
    message;
    problem;
    status;
    code;
    retry_after_ms;
    retryable;
    headers;
    body;
    http;
    cause;
  }

let show_error e =
  "msg=" ^ Rrlog.esc e.message ^ " problem=" ^ Rrlog.esc e.problem
  ^ " status=" ^ Rrlog.int_opt_s e.status ^ " code=" ^ Rrlog.opt_s e.code
  ^ " retry_after_ms=" ^ Rrlog.int_opt_s e.retry_after_ms ^ " retryable="
  ^ Rrlog.bool_s e.retryable ^ " headers=[" ^ Rrlog.pairs_s e.headers
  ^ "] body=" ^ Rrlog.opt_s e.body ^ " http="
  ^ Provider_error.show_http e.http ^ " cause=" ^ Rrlog.opt_s e.cause

type response_info = { status : int; headers : (string * string) list }

let parse_pairs text =
  if text = "" then []
  else
    List.filter_map
      (fun pair ->
        match String.index_opt pair '=' with
        | Some i ->
            Some
              ( String.sub pair 0 i,
                String.sub pair (i + 1) (String.length pair - i - 1) )
        | None -> None)
      (String.split_on_char ',' text)

let scripted_error item =
  let rest = Rrlog.drop_prefix "err:" item in
  make_error ~message:(Rrlog.field rest 1) ~problem:(Rrlog.field rest 0)
    ?status:(int_of_string_opt (Rrlog.field rest 2))
    ()

(* Consume send-script items until ok/err/empty. [deliver]
   receives payload/chunk text, [info] response info,
   [events] event tokens (stream_openai/anthropic). *)
let run_script queue ~deliver ~info ~events =
  let rec go () =
    match Rrlog.pop queue with
    | None -> Ok { status = 200; headers = [] }
    | Some "ok" -> Ok { status = 200; headers = [] }
    | Some item when Rrlog.starts_with "err:" item ->
        Error (scripted_error item)
    | Some item when Rrlog.starts_with "payload:" item ->
        deliver (Rrlog.drop_prefix "payload:" item);
        go ()
    | Some item when Rrlog.starts_with "chunk:" item ->
        deliver (Rrlog.drop_prefix "chunk:" item);
        go ()
    | Some item when Rrlog.starts_with "info:" item ->
        let rest = Rrlog.drop_prefix "info:" item in
        info
          {
            status = Rrlog.int_of_string_default 200 (Rrlog.field rest 0);
            headers = parse_pairs (Rrlog.field rest 1);
          };
        go ()
    | Some item when Rrlog.starts_with "ev:" item ->
        events (Turn.of_tokens (Rrlog.drop_prefix "ev:" item));
        go ()
    | Some _ -> go ()
  in
  go ()

let terminal_s = function
  | None -> "-"
  | Some terminal ->
      (* terminal predicates are scripted faces themselves;
         identify by probing canonical payloads *)
      let probes =
        [ "[DONE]"; "{\"type\":\"response.completed\"}";
          "{\"event_type\":\"interaction.completed\"}" ]
      in
      String.concat ""
        (List.map (fun p -> if terminal p then "1" else "0") probes)

let send_sse ?include_done ?events ?terminal ?on_info request ~on_payload =
  Rrlog.logf
    "call.send_sse include_done=%s events=%s terminal=%s request={%s}"
    (Rrlog.bool_opt_s include_done)
    (match events with None -> "-" | Some e -> Rrlog.list_s e)
    (terminal_s terminal) (show_request request);
  run_script "send_sse" ~deliver:on_payload
    ~info:(fun received ->
      match on_info with Some f -> f received | None -> ())
    ~events:(fun _ -> ())

let send_stream ?on_info request ~on_chunk =
  Rrlog.logf "call.send_stream request={%s}" (show_request request);
  run_script "send_stream" ~deliver:on_chunk
    ~info:(fun received ->
      match on_info with Some f -> f received | None -> ())
    ~events:(fun _ -> ())

let stream_openai ?metadata_key ?require_finish_reason ?include_raw
    ?custom_tools request ~on_event =
  Rrlog.logf
    "call.stream_openai metadata_key=%s require_finish_reason=%s \
     include_raw=%s custom_tools=[%s] request={%s}"
    (Rrlog.opt_s metadata_key)
    (Rrlog.bool_opt_s require_finish_reason)
    (Rrlog.bool_opt_s include_raw)
    (match custom_tools with None -> "-" | Some t -> Rrlog.list_s t)
    (show_request request);
  match
    run_script "stream_openai" ~deliver:(fun _ -> ()) ~info:(fun _ -> ())
      ~events:(List.iter on_event)
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

let stream_anthropic ?metadata_key ?include_raw request ~on_event =
  Rrlog.logf
    "call.stream_anthropic metadata_key=%s include_raw=%s request={%s}"
    (Rrlog.opt_s metadata_key) (Rrlog.bool_opt_s include_raw)
    (show_request request);
  match
    run_script "stream_anthropic" ~deliver:(fun _ -> ()) ~info:(fun _ -> ())
      ~events:(List.iter on_event)
  with
  | Ok _ -> Ok ()
  | Error _ as error -> error

(* Scripted retryable_of: queue "retryable" item "1"/"0",
   default false. *)
let retryable_of ~problem ~status ~headers ~message ~code =
  Rrlog.logf
    "call.retryable_of problem=%s status=%s headers=[%s] message=%s code=%s"
    (Rrlog.esc problem) (Rrlog.int_opt_s status) (Rrlog.pairs_s headers)
    (Rrlog.esc message) (Rrlog.opt_s code);
  Rrlog.pop_or "retryable" "0" = "1"
