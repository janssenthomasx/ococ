(* Scripted Oauth_exec double for the identity differential:
   the pure helpers lib/identity.ml uses, copied verbatim
   from lib/oauth_exec.ml; transport, clock, and the loopback
   listener are scripted queues the oracle drives. *)


type http_request = {
  meth : string;
  url : string;
  headers : (string * string) list;
  body : string;
}

type http_response = {
  status : int;
  headers : (string * string) list;
  body : string;
}

type env = {
  transport : http_request -> (http_response, string) result;
  user_agent : string;
  now_ms : unit -> int;
  sleep_ms : int -> unit;
  getenv : string -> string option;
  (* Persist a settled credential (Integration settle). *)
  save :
    integration_id:string ->
    label:string option ->
    Credential.value ->
    (unit, string) result;
  (* Plugin storage (chatgpt host id / expired clients, google
     reconsent flag). *)
  storage_get : string -> Json.t option;
  storage_set : string -> Json.t -> unit;
  (* Active stored credential, for chatgpt reconnect detection. *)
  active_credential : string -> Credential.value option;
  (* Command argv for a command method, from the integration list. *)
  command_of : integration_id:string -> method_id:string -> string list option;
  (* Configured LiteLLM baseURL (settings), if any. *)
  litellm_base_url : string option;
}


let trim = String.trim

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let ends_with ~suffix s =
  String.length s >= String.length suffix
  && String.sub s (String.length s - String.length suffix)
       (String.length suffix)
     = suffix

let strip_trailing_slashes s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = '/' do
    decr n
  done;
  String.sub s 0 !n

let contains ~needle haystack =
  let ln = String.length needle and lh = String.length haystack in
  let rec go i = i + ln <= lh && (String.sub haystack i ln = needle || go (i + 1)) in
  ln = 0 || go 0

(* URLSearchParams encoding: application/x-www-form-urlencoded. *)
let url_encode s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '*' | '-' | '.' | '_' ->
          Buffer.add_char buf c
      | ' ' -> Buffer.add_char buf '+'
      | c -> Printf.bprintf buf "%%%02X" (Char.code c))
    s;
  Buffer.contents buf

let url_decode s =
  let buf = Buffer.create (String.length s) in
  let hex c =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
    | _ -> -1
  in
  let rec loop i =
    if i < String.length s then
      match s.[i] with
      | '+' ->
          Buffer.add_char buf ' ';
          loop (i + 1)
      | '%' when i + 2 < String.length s && hex s.[i + 1] >= 0 && hex s.[i + 2] >= 0 ->
          Buffer.add_char buf (Char.chr ((hex s.[i + 1] * 16) + hex s.[i + 2]));
          loop (i + 3)
      | c ->
          Buffer.add_char buf c;
          loop (i + 1)
  in
  loop 0;
  Buffer.contents buf

let form_encode fields =
  fields
  |> List.map (fun (k, v) -> url_encode k ^ "=" ^ url_encode v)
  |> String.concat "&"

let query_params url =
  let query =
    match String.index_opt url '?' with
    | Some i ->
        let rest = String.sub url (i + 1) (String.length url - i - 1) in
        (match String.index_opt rest '#' with
         | Some j -> String.sub rest 0 j
         | None -> rest)
    | None -> (
        (* Implicit-flow fragments carry the token (digitalocean). *)
        match String.index_opt url '#' with
        | Some i -> String.sub url (i + 1) (String.length url - i - 1)
        | None -> "")
  in
  if query = "" then []
  else
    query |> String.split_on_char '&'
    |> List.filter_map (fun pair ->
           match String.index_opt pair '=' with
           | Some i ->
               Some
                 ( url_decode (String.sub pair 0 i),
                   url_decode
                     (String.sub pair (i + 1) (String.length pair - i - 1)) )
           | None -> Some (url_decode pair, ""))

let param params key = List.assoc_opt key params


let base64url_decode s =
  let value c =
    match c with
    | 'A' .. 'Z' -> Char.code c - Char.code 'A'
    | 'a' .. 'z' -> Char.code c - Char.code 'a' + 26
    | '0' .. '9' -> Char.code c - Char.code '0' + 52
    | '-' | '+' -> 62
    | '_' | '/' -> 63
    | _ -> -1
  in
  let buf = Buffer.create (String.length s * 3 / 4) in
  let acc = ref 0 and bits = ref 0 in
  String.iter
    (fun c ->
      let v = value c in
      if v >= 0 then begin
        acc := ((!acc lsl 6) lor v) land 0xffffff;
        bits := !bits + 6;
        if !bits >= 8 then begin
          bits := !bits - 8;
          Buffer.add_char buf (Char.chr ((!acc lsr !bits) land 0xff))
        end
      end)
    s;
  Buffer.contents buf


let page_success provider = Oauth_page.success ?provider ()

let page_error provider detail = Oauth_page.error ?provider detail

let page_cancelled provider = Oauth_page.cancelled ?provider ()

(* --- scripted host state --- *)

let transport_queue : (http_response, string) result list ref = ref []
let req_log : http_request list ref = ref []
let now_queue : int list ref = ref []
let now_calls = ref 0
let listen_queue : [ `Bound of int | `In_use | `Other of string ] list ref = ref []
let listen_log : (string * int) list ref = ref []
let close_count = ref 0
let poll_queue : string option list ref = ref []
let respond_log : (int * string * string) list ref = ref []

let reset () =
  transport_queue := [];
  req_log := [];
  now_queue := [];
  now_calls := 0;
  listen_queue := [];
  listen_log := [];
  close_count := 0;
  poll_queue := [];
  respond_log := []

let make_env () =
  {
    transport =
      (fun request ->
        req_log := !req_log @ [ request ];
        match !transport_queue with
        | [] -> Error "transport script exhausted"
        | response :: rest ->
            transport_queue := rest;
            response);
    user_agent = "identity-oracle";
    now_ms =
      (fun () ->
        incr now_calls;
        match !now_queue with
        | [] -> 0
        | [ last ] -> last
        | now :: rest ->
            now_queue := rest;
            now);
    sleep_ms = (fun _ -> ());
    getenv = (fun _ -> None);
    save = (fun ~integration_id:_ ~label:_ _ -> Ok ());
    storage_get = (fun _ -> None);
    storage_set = (fun _ _ -> ());
    active_credential = (fun _ -> None);
    command_of = (fun ~integration_id:_ ~method_id:_ -> None);
    litellm_base_url = None;
  }

type loopback = { port : int; mutable closed : bool }

let listen_loopback ~host ~port ~in_use =
  listen_log := !listen_log @ [ (host, port) ];
  match !listen_queue with
  | [] -> Error "listen script exhausted"
  | `Bound actual :: rest ->
      listen_queue := rest;
      Ok { port = actual; closed = false }
  | `In_use :: rest ->
      listen_queue := rest;
      Error
        (match in_use with
         | Some message -> message port
         | None -> Printf.sprintf "Address already in use: %d" port)
  | `Other message :: rest ->
      listen_queue := rest;
      Error message

let close_loopback server =
  if not server.closed then begin
    server.closed <- true;
    incr close_count
  end

type callback_request = {
  meth : string;
  path : string;
  params : (string * string) list;
  body : string;
  respond : int -> string -> string -> unit;
}

let poll_loopback _server =
  match !poll_queue with
  | [] -> None
  | None :: rest ->
      poll_queue := rest;
      None
  | Some target :: rest ->
      poll_queue := rest;
      let path =
        match String.index_opt target '?' with
        | Some i -> String.sub target 0 i
        | None -> target
      in
      let responded = ref false in
      Some
        {
          meth = "GET";
          path;
          params = query_params target;
          body = "";
          respond =
            (fun status content_type text ->
              if not !responded then begin
                responded := true;
                respond_log := !respond_log @ [ (status, content_type, text) ]
              end);
        }

type outcome =
  | Settled of string option * Credential.value
  | Failed of string


let pasted ~state text =
  let text = trim text in
  if not (contains ~needle:"://" text) then
    Error "Paste the full URL from the browser's address bar"
  else
    (* oauth/redirect.ts reads searchParams only: fragment params
       (implicit flow) do not count for a pasted redirect. *)
    let params =
      let text =
        match String.index_opt text '#' with
        | Some i -> String.sub text 0 i
        | None -> text
      in
      query_params text
    in
    if param params "state" <> Some state then
      Error "This URL belongs to a different sign-in"
    else
      match
        (match param params "error_description" with
         | Some error when error <> "" -> Some error
         | _ -> (
             match param params "error" with
             | Some error when error <> "" -> Some error
             | _ -> None))
      with
      | Some error -> Ok (`Provider_error (params, error))
      | None -> (
          match param params "code" with
          | Some code when code <> "" -> Ok (`Code (params, code))
          | _ -> Error "The URL does not contain an authorization code")


type authorization = {
  url : string;
  instructions : string;
  notice : string option;
  paste : bool;
  expires_at : int option;
  poll : unit -> outcome option;
  submit : (string -> (unit, string) result) option;
  cancel : unit -> unit;
}

let authorization ?notice ?(paste = false) ?expires_at ~url ~instructions
    ~poll ?submit ?(cancel = fun () -> ()) () =
  { url; instructions; notice; paste; expires_at; poll; submit; cancel }

