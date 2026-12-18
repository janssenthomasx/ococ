(* sqrequest: the standalone OCaml/SA request program that
   replaces the Bun fetch host (0.1.13 goal: no Bun/Node needed
   on the system; see AGENTS.md and docs/SQREQUEST.md).

   This module is the integration seam only. It resolves which
   transport engine a provider request runs on and defines the
   wire contract sqrequest must speak; the TLS/HTTP
   implementation lives in the sqrequest program itself
   (bear's ocaml-sci SA work), not here.

   Engine selection, [OPENCODE_TRANSPORT]:
   - [auto] (default): sqrequest when found, else curl. A
     sqrequest failure is final; there is no fallback retry.
   - [sqrequest]: sqrequest only; missing binary is an error
     surfaced through the curl-shaped failure path, never a
     silent curl request (acceptance testing relies on this).
   - [curl]: system curl only.
   Unknown values (including the removed [bun]) behave as
   [auto]. A custom [curl_path] in the request still pins the
   curl engine, as before.

   sqrequest discovery, in order: [$OPENCODE_SQREQUEST],
   a [sqrequest] binary next to the running executable
   (release layout; the GitHub release asset name
   [sqrequest-linux-x64] and other [sqrequest-*] names in
   that directory are accepted too, so downloading both
   assets side by side works without renaming), then PATH.

   Wire contract: sqrequest runs in two modes.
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
     Demux by id, with per-request bounded queues.
   - One-shot mode ([--curl-compat]): reads one meta line
     (url/method/headers, the shape [fetch_meta] emits) plus
     the raw body on stdin and
     streams a [curl -i]-shaped response (status line,
     headers, blank line, body) on stdout; fetch-level
     failure writes the message to stderr and exits 1.
     [Provider_transport] runs the resident host mode by
     default (OPENCODE_SQREQUEST_HOST=0 disables it) and falls
     back to this one-shot mode pre-head / when the pool is
     full, so the response state machine, timeouts and error
     classification are shared across engines unchanged.
   Secrets never appear in argv in either mode. *)

type mode = Auto | Sqrequest_only | Curl_only

type engine = Sqrequest of string | Curl

let mode_of_string = function
  | Some value -> (
      match String.lowercase_ascii (String.trim value) with
      | "sqrequest" -> Sqrequest_only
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

(* Release asset names users download side by side without
   renaming (WSL report: sqrequest-linux-x64 next to
   opencode-fast-linux-x64 was missed and free models silently
   fell back to curl). *)
let candidate_names =
  [
    "sqrequest";
    "sqrequest-linux-x64";
    "sqrequest-linux-arm64";
    "sqrequest-darwin-x64";
    "sqrequest-darwin-arm64";
    "sqrequest.exe";
  ]

let has_prefix prefix value =
  String.length value >= String.length prefix
  && String.sub value 0 (String.length prefix) = prefix

let find_in_dir dir =
  match
    List.find_map
      (fun name ->
        let candidate = Filename.concat dir name in
        if executable candidate then Some candidate else None)
      candidate_names
  with
  | Some _ as found -> found
  | None -> (
      (* Any other sqrequest-* executable in the directory. *)
      match Sys.readdir dir with
      | exception Sys_error _ -> None
      | entries ->
          Array.to_list entries |> List.sort String.compare
          |> List.find_map (fun name ->
                 if has_prefix "sqrequest-" name then
                   let candidate = Filename.concat dir name in
                   if executable candidate then Some candidate else None
                 else None))

let missing_message =
  "sqrequest not found: free models need the bundled sqrequest \
   program (the free gateway rejects curl with a free usage \
   limit). Download sqrequest-linux-x64 from the same GitHub \
   release and put it next to the opencode executable (keeping \
   that name is fine), or set OPENCODE_SQREQUEST=/path/to/sqrequest. \
   Set OPENCODE_TRANSPORT=curl to force curl anyway."

let find () =
  let debug = Debug_log.enabled () in
  let env_path = Sys.getenv_opt "OPENCODE_SQREQUEST" in
  (if debug then
     match env_path with
     | Some path when path <> "" ->
         Debug_log.logf "sqrequest discovery: OPENCODE_SQREQUEST=%s executable=%b"
           path (executable path)
     | _ -> Debug_log.log "sqrequest discovery: OPENCODE_SQREQUEST unset");
  match env_path with
  | Some path when path <> "" && executable path ->
      if debug then
        Debug_log.logf "sqrequest discovery: selected %s (env)" path;
      Some path
  | _ -> (
      let exe_dir = Filename.dirname Sys.executable_name in
      (if debug then begin
         Debug_log.logf "sqrequest discovery: exe_dir=%s" exe_dir;
         List.iter
           (fun name ->
             let candidate = Filename.concat exe_dir name in
             Debug_log.logf "sqrequest candidate %s exists=%b executable=%b"
               candidate (Sys.file_exists candidate)
               (executable candidate))
           candidate_names
       end);
      match find_in_dir exe_dir with
      | Some path as found ->
          if debug then
            Debug_log.logf "sqrequest discovery: selected %s (exe dir)" path;
          found
      | None -> (
          match find_in_path "sqrequest" with
          | Some path as found ->
              if debug then
                Debug_log.logf "sqrequest discovery: selected %s (PATH)" path;
              found
          | None ->
              if debug then
                Debug_log.log
                  "sqrequest discovery: not found (env, exe dir                    candidates, PATH all missed)";
              None))

let last_engine : engine option ref = ref None

let engine_name = function
  | Sqrequest _ -> "sqrequest"
  | Curl -> "curl"

let resolve ~curl_path =
  let engine =
    if curl_path <> "curl" then Curl
    else
      match mode () with
      | Curl_only -> Curl
      | Sqrequest_only -> (
          match find () with
          | Some path -> Sqrequest path
          | None ->
              (* Named but absent: still select sqrequest so the
                 spawn failure is loud, never a silent curl
                 request. *)
              Sqrequest "sqrequest")
      | Auto -> (
          match find () with Some path -> Sqrequest path | None -> Curl)
  in
  last_engine := Some engine;
  (if Debug_log.enabled () then
     Debug_log.logf "transport selected=%s mode=%s curl_path=%s%s"
       (engine_name engine)
       (match mode () with
        | Auto -> "auto"
        | Sqrequest_only -> "sqrequest"
        | Curl_only -> "curl")
       curl_path
       (match engine with
        | Sqrequest path -> " sqrequest=" ^ path
        | Curl ->
            if curl_path <> "curl" then " reason=custom curl_path pins curl"
            else if mode () = Curl_only then
              " reason=OPENCODE_TRANSPORT=curl"
            else " reason=sqrequest not found, curl fallback"));
  engine

(* --- host-mode frame codec (pure) --- *)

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
   a per-request queue bound keeps RSS well under the 1G red
   line. *)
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
            (* sqrequest emits [[k,v],..] pairs (a header may
               repeat); accept the object form too. *)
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
