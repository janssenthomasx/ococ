(* codemode/fetch.ts (CodeModeFetch): the fetch extension's pure
   decisions. The request execution itself (permission ask, redirect
   following, streaming response) lives with the Code Mode host; the
   per-call idempotency predicate and the display shape are here. *)

let timeout_ms = 30_000
let max_redirects = 20
let redirect_statuses = [ 301; 302; 303; 307; 308 ]

let is_record = function Json.Object _ -> true | _ -> false

(* Only a GET or HEAD in flight is aborted and sent again when the run
   resumes; anything else is not retried, so a run with one in flight
   cannot be suspended. fetch only accepts a string method, and a
   request with anything else may be a write it would reject: never
   treat one as a read, or the suspend would abort it and a resume
   would send it again. [args] is the host call's argument list:
   [input] or [input; init]. *)
let idempotent args =
  let init = match args with _ :: init :: _ -> Some init | _ -> None in
  match init with
  | Some (Json.Object _ as init) -> (
      match Json.find "method" init with
      | None -> true
      | Some (Json.String method_) ->
          let method_ = String.uppercase_ascii method_ in
          method_ = "GET" || method_ = "HEAD"
      | Some _ -> false)
  | _ -> true

(* What to show for a fetch call: its method and URL. The original
   stringifies a non-string method (String(init.method)); Json values
   render the way JS String() would for the shapes a script can pass. *)
let display args =
  let input, init =
    match args with
    | input :: init :: _ -> (input, Some init)
    | [ input ] -> (input, None)
    | [] -> (Json.Null, None)
  in
  let js_string = function
    | Json.String s -> s
    | Json.Number raw -> raw
    | Json.Bool b -> if b then "true" else "false"
    | Json.Null -> "null"
    | Json.Array items ->
        String.concat ","
          (List.map
             (function
               | Json.String s -> s
               | Json.Number raw -> raw
               | Json.Bool b -> if b then "true" else "false"
               | Json.Null -> ""
               | Json.Array _ | Json.Object _ -> "[object Object]")
             items)
    | Json.Object _ -> "[object Object]"
  in
  let method_ =
    match init with
    | Some (Json.Object _ as init) -> (
        match Json.find "method" init with
        | Some value -> String.uppercase_ascii (js_string value)
        | None -> "GET")
    | _ -> "GET"
  in
  (method_, js_string input)
