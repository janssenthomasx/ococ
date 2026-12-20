(* Host-injected face of lib/provider_error.ml (GAPS
   ADnext-provider_openai-1): http_context / reason record shapes
   verbatim (lines 420, 624-636); classify_provider_failure and
   problem_of_reason are scripted by the oracle, mirrored by the
   SLA harness injection. The classification logic itself is the
   provider_error module, not provider_openai's. *)
type http_context = { url : string; status : int; headers : (string * string) list }

type reason = {
  tag : string;
  message : string;
  body : string option;
  http : http_context option;
  cause : string option;
  code : string option;
  retry_after_ms : int option;
  problem : string option;
  operation : string option;
  scope : string option;
  timeout_ms : int option;
  transport : string option;
  delivery : string option;
  provider : string option;
  route : string option;
  state : string option;
  job_id : string option;
  parameter : string option;
}

let empty_reason =
  {
    tag = "";
    message = "";
    body = None;
    http = None;
    cause = None;
    code = None;
    retry_after_ms = None;
    problem = None;
    operation = None;
    scope = None;
    timeout_ms = None;
    transport = None;
    delivery = None;
    provider = None;
    route = None;
    state = None;
    job_id = None;
    parameter = None;
  }

(* Script: the reason classify_provider_failure returns, and the
   problem string problem_of_reason maps it to. The oracle sets
   these per case; the recorded call arguments are printed. *)
let script_reason : reason ref = ref empty_reason
let script_problem : string ref = ref "unknown"
let last_call : string ref = ref ""

let opt_s = function Some s -> s | None -> "-"
let opt_i = function Some i -> string_of_int i | None -> "-"

let classify_provider_failure ~message ?status ?raw_body ?data ?http
    ?retry_after_ms ?cause () =
  ignore data;
  last_call :=
    Printf.sprintf
      "pe-call msg=%s status=%s raw=%s http=%s retry=%s cause=%s" message
      (opt_i status) (opt_s raw_body)
      (match http with
       | None -> "-"
       | Some h ->
           Printf.sprintf "%s|%d|%s" h.url h.status
             (String.concat ","
                (List.map (fun (k, v) -> k ^ "=" ^ v) h.headers)))
      (opt_i retry_after_ms) (opt_s cause);
  !script_reason

let problem_of_reason _reason = !script_problem
