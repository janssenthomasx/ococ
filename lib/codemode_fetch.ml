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

(* ---- fetch.ts request decisions ---- *)

let strip_fragment url =
  match String.index_opt url '#' with
  | Some i -> String.sub url 0 i
  | None -> url

let scheme_of url =
  match String.index_opt url ':' with
  | Some i when i > 0 ->
      Some (String.lowercase_ascii (String.sub url 0 i) ^ ":")
  | _ -> None

let has_credentials url =
  match String.index_opt url ':' with
  | None -> false
  | Some i ->
      let rest = String.sub url (i + 1) (String.length url - i - 1) in
      if String.length rest >= 2 && String.sub rest 0 2 = "//" then
        let authority = String.sub rest 2 (String.length rest - 2) in
        let authority =
          match String.index_opt authority '/' with
          | Some j -> String.sub authority 0 j
          | None -> authority
        in
        String.contains authority '@'
      else false

(* Initial URL validation (fetch.ts): file: and credential URLs are
   refused before permission; opencode: is handled by the api path. *)
let validate_initial url =
  let url = strip_fragment url in
  match scheme_of url with
  | Some "file:" ->
      Error "fetch cannot be used for filesystem access."
  | _ when has_credentials url ->
      Error "fetch cannot be used with credentials in the URL."
  | _ -> Ok url

let validate_redirect ~from:_ next =
  match scheme_of next with
  | Some ("http:" | "https:") ->
      if has_credentials next then
        Error "fetch cannot follow a redirect with credentials in the URL."
      else Ok (strip_fragment next)
  | Some protocol ->
      Error
        (Printf.sprintf "fetch cannot follow a redirect to %s URLs." protocol)
  | None -> Error "fetch cannot follow a redirect to  URLs."

let is_redirect_status status = List.mem status redirect_statuses

(* redirected(): 303 (except HEAD) and 301/302 after POST become GET
   without body/content headers; cross-origin drops credentials. *)
let redirected_method ~status ~method_ =
  let method_ = String.uppercase_ascii method_ in
  if status = 303 && method_ <> "HEAD" then ("GET", true)
  else if (status = 301 || status = 302) && method_ = "POST" then
    ("GET", true)
  else (method_, false)

let origin_of url =
  match String.index_opt url ':' with
  | None -> url
  | Some i ->
      let rest = String.sub url (i + 1) (String.length url - i - 1) in
      if String.length rest >= 2 && String.sub rest 0 2 = "//" then
        let authority = String.sub rest 2 (String.length rest - 2) in
        let authority =
          match String.index_opt authority '/' with
          | Some j -> String.sub authority 0 j
          | None -> authority
        in
        let authority =
          match String.rindex_opt authority '@' with
          | Some j ->
              String.sub authority (j + 1) (String.length authority - j - 1)
          | None -> authority
        in
        String.lowercase_ascii (String.sub url 0 i) ^ "://" ^ authority
      else url

(* fetch.ts fetchOpencode headers: user headers normalized the way
   Headers does (lowercase names, later wins), then
   x-opencode-directory is injected (encodeURIComponent of the
   session directory) unless already present or the path already
   carries location[directory]=. *)
let encode_uri_component value =
  let buf = Buffer.create (String.length value) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '!' | '~'
      | '*' | '\'' | '(' | ')' ->
          Buffer.add_char buf c
      | c -> Printf.bprintf buf "%%%02X" (Char.code c))
    value;
  Buffer.contents buf

let contains_sub text needle =
  let n = String.length needle and len = String.length text in
  let rec go i = i + n <= len && (String.sub text i n = needle || go (i + 1)) in
  n = 0 || go 0

let opencode_headers ~directory ~path headers =
  let normalized =
    List.fold_left
      (fun acc (name, value) ->
        let name = String.lowercase_ascii name in
        (name, value) :: List.remove_assoc name acc)
      [] headers
    |> List.rev
  in
  if
    List.mem_assoc "x-opencode-directory" normalized
    || contains_sub path "location[directory]="
  then normalized
  else
    normalized
    @ [ ("x-opencode-directory", encode_uri_component directory) ]
