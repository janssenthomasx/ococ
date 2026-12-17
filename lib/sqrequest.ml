(* sqrequest: the standalone OCaml/SA request program that
   replaces the Bun fetch host (0.1.13 goal: no Bun/Node needed
   on the system; see AGENTS.md and docs/SQREQUEST.md).

   This module is the integration seam only. It resolves which
   transport engine a provider request runs on and defines the
   wire contract sqrequest must speak; the TLS/HTTP
   implementation lives in the sqrequest program itself
   (bear's ocaml-sci SA work), not here.

   Engine selection, [OPENCODE_TRANSPORT]:
   - [auto] (default): sqrequest when found, else Bun fetch
     host, else curl. A sqrequest failure before any response
     chunk is delivered falls back to Bun (then curl) in
     [Provider_transport.send_stream]; 0.1.13 removes the
     fallback once sqrequest is proven.
   - [sqrequest]: sqrequest only; missing binary is an error
     surfaced through the curl-shaped failure path, never a
     silent Bun/curl request (acceptance testing relies on
     this: a green run proves no Bun was involved).
   - [bun]: Bun fetch host only (curl if Bun is absent, as
     before sqrequest existed).
   - [curl]: system curl only.
   Unknown values behave as [auto]. A custom [curl_path] in
   the request still pins the curl engine, as before.

   sqrequest discovery, in order: [$OPENCODE_SQREQUEST],
   a [sqrequest] binary next to the running executable
   (release layout), then PATH.

   Wire contract (aligned with the resident Bun fetch host
   frame protocol, gap29-bunhost): sqrequest runs in two
   modes.
   - Host mode (no arguments): resident, multiplexed.
     OCaml -> sqrequest: one JSON meta line
     [{"id":N,"url":...,"method":...,"headers":{...},
     "body_len":M}] followed by M raw body bytes; a cancel
     frame is [{"id":N,"cancel":true}].
     sqrequest -> OCaml: JSON lines
     [{"id":N,"type":"head","status":S,"statusText":...,
     "headers":{...}}], [{"id":N,"type":"chunk","len":M}]
     followed by M raw bytes, [{"id":N,"type":"end"}], or
     [{"id":N,"type":"error","message":...,"code":...}].
     Demux by id, per-request bounded queues, head-frame
     fallback semantics: identical to the Bun host.
   - One-shot mode ([--curl-compat]): reads one meta line
     (url/method/headers, the shape [fetch_meta] already
     emits for the Bun host) plus the raw body on stdin and
     streams a [curl -i]-shaped response (status line,
     headers, blank line, body) on stdout; fetch-level
     failure writes the message to stderr and exits 1.
     This is what [Provider_transport] spawns today, so the
     response state machine, timeouts and error
     classification are shared across engines unchanged.
   Secrets never appear in argv in either mode. *)

type mode = Auto | Sqrequest_only | Bun_only | Curl_only

type engine = Sqrequest of string | Bun of string | Curl

let mode_of_string = function
  | Some value -> (
      match String.lowercase_ascii (String.trim value) with
      | "sqrequest" -> Sqrequest_only
      | "bun" -> Bun_only
      | "curl" -> Curl_only
      | _ -> Auto)
  | None -> Auto

let mode () = mode_of_string (Sys.getenv_opt "OPENCODE_TRANSPORT")

let executable path =
  try
    Unix.access path [ Unix.X_OK ];
    true
  with Unix.Unix_error _ -> false

let find_in_path name =
  match Sys.getenv_opt "PATH" with
  | None -> None
  | Some path ->
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             if dir = "" then None
             else
               let candidate = Filename.concat dir name in
               if executable candidate then Some candidate else None)

let find () =
  match Sys.getenv_opt "OPENCODE_SQREQUEST" with
  | Some path when path <> "" && executable path -> Some path
  | _ -> (
      let sibling =
        Filename.concat
          (Filename.dirname Sys.executable_name)
          "sqrequest"
      in
      if executable sibling then Some sibling
      else find_in_path "sqrequest")

(* Test/retry seam: [Provider_transport] forces the fallback
   engine for one retry after a pre-chunk sqrequest failure in
   auto mode. Not part of the user-facing contract. *)
let forced : engine option ref = ref None

let last_engine : engine option ref = ref None

let resolve ~curl_path ~find_bun =
  let engine =
    match !forced with
    | Some engine -> engine
    | None ->
        if curl_path <> "curl" then Curl
        else
          match mode () with
          | Curl_only -> Curl
          | Bun_only -> (
              match find_bun () with Some bun -> Bun bun | None -> Curl)
          | Sqrequest_only -> (
              match find () with
              | Some path -> Sqrequest path
              | None ->
                  (* Named but absent: still select sqrequest so
                     the spawn failure is loud, never a silent
                     Bun/curl request. *)
                  Sqrequest "sqrequest")
          | Auto -> (
              match find () with
              | Some path -> Sqrequest path
              | None -> (
                  match find_bun () with
                  | Some bun -> Bun bun
                  | None -> Curl))
  in
  last_engine := Some engine;
  engine

let engine_name = function
  | Sqrequest _ -> "sqrequest"
  | Bun _ -> "bun"
  | Curl -> "curl"

(* --- host-mode frame codec (pure; shared with the Bun host
   protocol so demux/fallback code can be reused verbatim) --- *)

let json_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 ->
          Buffer.add_string buf (Printf.sprintf "\\u%04x" (Char.code c))
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

let headers_json headers =
  headers
  |> List.filter (fun (_, value) -> value <> "")
  |> List.map (fun (name, value) ->
         Printf.sprintf "\"%s\":\"%s\"" (json_escape name)
           (json_escape value))
  |> String.concat ","

let request_frame ~id ~url ~method_ ~headers ~body =
  Printf.sprintf
    "{\"id\":%d,\"url\":\"%s\",\"method\":\"%s\",\"headers\":{%s},\
     \"body_len\":%d}\n%s"
    id (json_escape url) (json_escape method_) (headers_json headers)
    (String.length body) body

let cancel_frame ~id = Printf.sprintf "{\"id\":%d,\"cancel\":true}\n" id

type response_frame =
  | Head of { id : int; status : int; headers : (string * string) list }
  | Chunk of { id : int; len : int }
  | End of { id : int }
  | Error_frame of { id : int; message : string; code : string option }

(* Parse one host->OCaml JSON line. Chunk payload bytes follow
   the line on the wire and are read by the caller using [len];
   the per-request queue bound (4MB in the Bun host) applies
   unchanged, keeping RSS bounded well under the 1G red line. *)
let parse_response_frame line =
  match Json.parse line with
  | Ok (Json.Object fields) -> (
      let int_field name =
        match List.assoc_opt name fields with
        | Some (Json.Number n) -> (
            match int_of_string_opt n with Some i -> i | None -> 0)
        | _ -> 0
      in
      let string_field name =
        match List.assoc_opt name fields with
        | Some (Json.String s) -> Some s
        | _ -> None
      in
      let id = int_field "id" in
      match string_field "type" with
      | Some "head" ->
          let headers =
            (* Bun host and sqrequest emit [[k,v],..] pairs (a
               header may repeat); accept the object form too. *)
            match List.assoc_opt "headers" fields with
            | Some (Json.Array pairs) ->
                List.filter_map
                  (function
                    | Json.Array [ Json.String name; Json.String value ]
                      ->
                        Some (name, value)
                    | _ -> None)
                  pairs
            | Some (Json.Object pairs) ->
                List.filter_map
                  (function
                    | name, Json.String value -> Some (name, value)
                    | _ -> None)
                  pairs
            | _ -> []
          in
          Some (Head { id; status = int_field "status"; headers })
      | Some "chunk" -> Some (Chunk { id; len = int_field "len" })
      | Some "end" -> Some (End { id })
      | Some "error" ->
          Some
            (Error_frame
               {
                 id;
                 message =
                   Option.value (string_field "message") ~default:"";
                 code = string_field "code";
               })
      | _ -> None)
  | _ -> None
