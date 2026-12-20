(* Oracle face for lib/http_engine.ml: only the surface
   lib/machine.ml uses. Outcomes are scripted by the oracle
   through [script]; every call is recorded in [calls] so the
   oracle can print the request plan machine.ml built. *)

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
}

type call = {
  method_ : string;
  url : string;
  headers : (string * string) list;
  body : string option;
  redirects : int;
  argv : string list;
}

let script : (collected, string) result list ref = ref []

let calls : call list ref = ref []

let request ~method_ ~url ~headers ~body ~redirects ~curl_argv () =
  calls :=
    !calls
    @ [ { method_; url; headers; body; redirects; argv = curl_argv "CFG" } ];
  match !script with
  | [] -> Error "script exhausted"
  | outcome :: rest ->
      script := rest;
      outcome
