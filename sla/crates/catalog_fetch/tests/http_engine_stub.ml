(* Test stub for Http_engine: scripted queue + request log,
   mirrored verbatim by the SLA CfHost http_queue/http_log.
   exit_code transcribed verbatim from lib/http_engine.ml.
   curl_argv is invoked with "/dev/fd/9" (the config-pipe path
   shape) and logged, as on the SLA side. *)

type engine = Curl

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : engine;
}

type log_entry = {
  curl_path : string;
  method_ : string;
  url : string;
  headers : (string * string) list;
  has_body : bool;
  redirects : int;
  argv : string list;
  deadline_delta_ms : int;
}

let queue : (collected, string) result list ref = ref []
let log : log_entry list ref = ref []

let reset () =
  queue := [];
  log := []

let push item = queue := !queue @ [ item ]

let push_error message = push (Error message)

let push_ok ~raw ~stderr ~status =
  push
    (Ok
       {
         raw;
         stderr;
         status;
         timed_out = false;
         too_large = false;
         engine = Curl;
       })

let request ?(curl_path = "curl") ?stdin_text:_ ?deadline ?cap:_
    ~method_ ~url ~headers ~body ~redirects ~curl_argv () =
  let argv = curl_argv "/dev/fd/9" in
  let deadline_delta_ms =
    match deadline with
    | Some deadline ->
        int_of_float (((deadline -. Unix.gettimeofday ()) *. 1000.) +. 0.5)
    | None -> -1
  in
  log :=
    !log
    @ [
        {
          curl_path;
          method_;
          url;
          headers;
          has_body = body <> None;
          redirects;
          argv;
          deadline_delta_ms;
        };
      ];
  match !queue with
  | [] -> Error "http queue empty"
  | item :: rest ->
      queue := rest;
      item

let exit_code status =
  match status with
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED signal -> 128 + signal
