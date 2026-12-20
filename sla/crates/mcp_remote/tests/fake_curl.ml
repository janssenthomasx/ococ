(* Fake curl for the mcp_remote oracle: stands in for the curl
   binary Http_engine spawns (OPENCODE_TRANSPORT=curl). Parses the
   curl argv mcp_remote builds (-sS -N --no-buffer -i -X METHOD
   -K /dev/fd/N [--data-binary @-] URL), reads headers from the
   config pipe and the body from stdin, appends one canonical
   HTTP log line (byte-identical to the SLA model's mr_http_log),
   then plays the scripted response: chunks with real delays,
   wait_for gates on the shared log, stderr text and exit status.

   Env: FAKE_CURL_RULES (marshaled Fake_curl_proto.rule list),
   FAKE_CURL_STATE (marshaled int list counters), FAKE_CURL_LOG
   (append-only canonical log shared with the oracle driver). *)

open Fake_curl_proto

let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

let getenv name = try Sys.getenv name with Not_found -> ""

let read_all_fd fd =
  let buf = Buffer.create 4096 in
  let chunk = Bytes.create 8192 in
  let rec loop () =
    match Unix.read fd chunk 0 (Bytes.length chunk) with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes buf chunk 0 n;
        loop ()
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
  in
  loop ();
  Buffer.contents buf

let read_file path =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    let text = read_all_fd fd in
    Unix.close fd;
    text
  with _ -> ""

let write_all_fd fd text =
  let bytes = Bytes.of_string text in
  let rec loop off =
    if off < Bytes.length bytes then
      match Unix.write fd bytes off (Bytes.length bytes - off) with
      | n -> loop (off + n)
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop off
  in
  loop 0

(* Append one line to the shared log under an exclusive lock so
   concurrent curls and the oracle driver never interleave. *)
let log_line line =
  let path = getenv "FAKE_CURL_LOG" in
  if path <> "" then
    try
      let fd =
        Unix.openfile path [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_APPEND ] 0o644
      in
      Unix.lockf fd Unix.F_LOCK 0;
      write_all_fd fd (line ^ "\n");
      Unix.lockf fd Unix.F_ULOCK 0;
      Unix.close fd
    with _ -> ()

let unescape_config text =
  let buf = Buffer.create (String.length text) in
  let rec loop i =
    if i < String.length text then
      if text.[i] = '\\' && i + 1 < String.length text then begin
        Buffer.add_char buf text.[i + 1];
        loop (i + 2)
      end
      else begin
        Buffer.add_char buf text.[i];
        loop (i + 1)
      end
  in
  loop 0;
  Buffer.contents buf

let headers_of_config text =
  text |> String.split_on_char '\n'
  |> List.filter_map (fun line ->
         let line = String.trim line in
         let prefix = "header = \"" in
         if
           String.length line > String.length prefix
           && String.sub line 0 (String.length prefix) = prefix
           && line.[String.length line - 1] = '"'
         then
           let inner =
             String.sub line (String.length prefix)
               (String.length line - String.length prefix - 1)
             |> unescape_config
           in
           match String.index_opt inner ':' with
           | Some i ->
               let name = String.sub inner 0 i in
               let value =
                 String.sub inner (i + 1) (String.length inner - i - 1)
                 |> String.trim
               in
               Some (name, value)
           | None -> None
         else None)

let headers_render headers =
  headers
  |> List.map (fun (name, value) -> name ^ ": " ^ value)
  |> String.concat ";"

let load_rules () =
  let path = getenv "FAKE_CURL_RULES" in
  if path = "" then []
  else
    try
      let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
      let rules : rule list = Marshal.from_channel (Unix.in_channel_of_descr fd) in
      Unix.close fd;
      rules
    with _ -> []

(* Consume the first matching response; counters persist across
   curl processes in the state file, updated under lock. *)
let take_response ~method_ ~url ~headers ~body =
  let rules = load_rules () in
  let state_path = getenv "FAKE_CURL_STATE" in
  let rendered = headers_render headers in
  let matches rule =
    rule.method_ = method_ && rule.url = url
    && contains body rule.body_contains
    && contains rendered rule.header_contains
  in
  if state_path = "" then default_response
  else
    try
      let fd =
        Unix.openfile state_path [ Unix.O_RDWR; Unix.O_CREAT ] 0o644
      in
      Unix.lockf fd Unix.F_LOCK 0;
      let counters =
        try
          let text = read_all_fd fd in
          if text = "" then List.map (fun _ -> 0) rules
          else
            let saved : int list = Marshal.from_string text 0 in
            List.mapi
              (fun i _ -> try List.nth saved i with _ -> 0)
              rules
        with _ -> List.map (fun _ -> 0) rules
      in
      let rec find i = function
        | [] -> None
        | rule :: rest ->
            if List.nth counters i < List.length rule.responses && matches rule
            then Some i
            else find (i + 1) rest
      in
      let picked =
        match find 0 rules with
        | Some i ->
            let rule = List.nth rules i in
            let response = List.nth rule.responses (List.nth counters i) in
            let counters =
              List.mapi (fun j n -> if j = i then n + 1 else n) counters
            in
            ignore (Unix.lseek fd 0 Unix.SEEK_SET);
            Unix.ftruncate fd 0;
            write_all_fd fd (Marshal.to_string counters []);
            Some response
        | None -> None
      in
      Unix.lockf fd Unix.F_ULOCK 0;
      Unix.close fd;
      Option.value ~default:default_response picked
    with _ -> default_response

let wait_for_log needle =
  let path = getenv "FAKE_CURL_LOG" in
  let deadline = Unix.gettimeofday () +. 55.0 in
  let rec loop () =
    if contains (read_file path) needle then ()
    else if Unix.gettimeofday () > deadline then ()
    else begin
      Unix.sleepf 0.002;
      loop ()
    end
  in
  loop ()

let normalize_arg arg =
  if String.length arg > 8 && String.sub arg 0 8 = "/dev/fd/" then "/dev/fd/N"
  else if Filename.basename arg = "curl" then "curl"
  else arg

let () =
  let argv = Array.to_list Sys.argv in
  let rec scan method_ config has_data = function
    | [] -> (method_, config, has_data)
    | "-X" :: value :: rest -> scan value config has_data rest
    | "-K" :: value :: rest -> scan method_ value has_data rest
    | "--data-binary" :: _ :: rest -> scan method_ config true rest
    | _ :: rest -> scan method_ config has_data rest
  in
  let method_, config_path, has_data = scan "" "" false argv in
  let url =
    match List.rev argv with last :: _ -> last | [] -> ""
  in
  let headers =
    if config_path = "" then [] else headers_of_config (read_file config_path)
  in
  let body = if has_data then read_all_fd Unix.stdin else "" in
  let argv_rendered =
    argv |> List.map normalize_arg |> String.concat " "
  in
  log_line
    (Printf.sprintf "HTTP %s %s argv=%s headers=%s body=%s" method_ url
       argv_rendered (headers_render headers) body);
  let response = take_response ~method_ ~url ~headers ~body in
  List.iter
    (fun chunk ->
      if chunk.wait_for <> "" then wait_for_log chunk.wait_for;
      if chunk.delay_ms > 0 then
        Unix.sleepf (float_of_int chunk.delay_ms /. 1000.0);
      try write_all_fd Unix.stdout chunk.data with _ -> exit 0)
    response.chunks;
  if response.stderr <> "" then
    (try write_all_fd Unix.stderr response.stderr with _ -> ());
  if response.hang then
    while true do
      Unix.sleepf 3600.0
    done;
  if response.status_kind <> 0 then begin
    Unix.kill (Unix.getpid ()) Sys.sigkill;
    exit 1
  end;
  exit response.status_code
