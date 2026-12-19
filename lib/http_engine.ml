(* Generic HTTP subprocess engine: sqrequest first, curl fallback.

   Every non-provider HTTP call site (catalog, OAuth, credential
   chains, MCP remote, machine, webfetch/websearch, push, update
   check, ...) used to spawn system curl directly, which made curl
   a hard runtime dependency even though the bundled sqrequest
   program already speaks generic HTTP/HTTPS. This module is the
   single seam: callers describe the request once (method, URL,
   headers, body, redirect budget) plus the exact curl argv they
   used before, and the engine picks

   - sqrequest (--curl-compat one-shot) when found, or
   - the caller's curl argv otherwise,

   under the same OPENCODE_TRANSPORT selection as the provider
   transport (Sqrequest.resolve): a custom [curl_path] pins curl,
   OPENCODE_TRANSPORT=curl pins curl, =sqrequest makes a missing
   sqrequest a loud spawn error instead of a silent curl request.

   Both engines stream a curl -i shaped response (status line,
   headers, blank line, body) on stdout, so callers keep their
   existing response parsing and error classification; only the
   process behind the pipe changes. Secrets never reach argv:
   sqrequest takes headers/body on stdin, and curl callers keep
   their config-pipe / stdin shapes via the argv callback (the
   config pipe path is handed to it). *)

(* See bin/main: EPIPE, not SIGPIPE death, when a child
   exits early. Module init so library callers are covered. *)
let () = Sys.set_signal Sys.sigpipe Sys.Signal_ignore

type spawned = {
  pid : int;
  out : Unix.file_descr;
  err_fd : Unix.file_descr;
  engine : Sqrequest.engine;
  writer : Thread.t;
  writer_done : bool ref;
  (* curl -D header pipe (spawn_stream): curl buffers the -i head
     until the first body byte on Content-Length responses, so
     streaming callers read the head from its own pipe and the
     body from [out]. sqrequest streams head+body on [out] and
     leaves this unused. *)
  head_fd : Unix.file_descr option;
}

type collected = {
  raw : string;
  stderr : string;
  status : Unix.process_status;
  timed_out : bool;
  too_large : bool;
  engine : Sqrequest.engine;
  (* [collect ~split_head:true]: the curl -i header blocks (proxy
     CONNECT, redirects, final response; without the blank line
     after the last one) and [raw] is the body only, so a large
     body is never copied out of a head+body string. *)
  head : string option;
}

let curl_escape value =
  let buf = Buffer.create (String.length value + 8) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' | '\r' -> ()
      | c -> Buffer.add_char buf c)
    value;
  Buffer.contents buf

(* curl config text for [headers] (the -K pipe shape). *)
let curl_config headers =
  headers
  |> List.map (fun (name, value) ->
         Printf.sprintf "header = \"%s: %s\"\n" name (curl_escape value))
  |> String.concat ""

let write_all fd text =
  let rec loop pos =
    if pos < String.length text then
      loop
        (pos + Unix.write_substring fd text pos (String.length text - pos))
  in
  loop 0

(* Headers as sqrequest sees them: content-length is recomputed
   from the actual body (a bodyless POST still gets
   Content-Length: 0, fetch semantics), and an empty Expect is the
   curl idiom for suppressing Expect: 100-continue, not a header
   to send. Duplicates are preserved as [[name,value],...] pairs;
   sqrequest merges them case-insensitively like Bun fetch. *)
let sq_headers headers =
  List.filter
    (fun (name, value) ->
      let lower = String.lowercase_ascii name in
      lower <> "content-length"
      && not (lower = "expect" && String.trim value = ""))
    headers

let sq_meta ~method_ ~url ~headers ~redirects =
  let pairs =
    sq_headers headers
    |> List.map (fun (name, value) ->
           Printf.sprintf "[\"%s\",\"%s\"]" (Sqrequest.json_escape name)
             (Sqrequest.json_escape value))
    |> String.concat ","
  in
  Printf.sprintf
    "{\"url\":\"%s\",\"method\":\"%s\",\"headers\":[%s],\"redirects\":%d}\n"
    (Sqrequest.json_escape url) (Sqrequest.json_escape method_) pairs
    redirects

(* Spawn one request. [body] is the request body ([None] =
   bodyless); [stdin_text] is what the curl argv reads on stdin
   (defaults to the body). [curl_argv] receives the config-pipe
   path ("/dev/fd/N") and returns the full curl argv including
   argv[0]; it is only called on the curl engine. [redirects] is
   the redirect budget for sqrequest (0 = manual, like
   --max-redirs 0); the curl argv carries its own redirect flags. *)
let spawn_gen ?(curl_path = "curl") ?stdin_text ~method_ ~url ~headers ~body
    ~redirects ~curl_argv ~separate_head () =
  let engine = Sqrequest.resolve ~curl_path in
  let config_r, config_w = Unix.pipe ~cloexec:false () in
  Unix.set_close_on_exec config_w;
  let body_r, body_w = Unix.pipe ~cloexec:true () in
  let out_r, out_w = Unix.pipe ~cloexec:true () in
  let head_r, head_w =
    if separate_head then
      let r, w = Unix.pipe ~cloexec:false () in
      Unix.set_close_on_exec r;
      (Some r, Some w)
    else (None, None)
  in
  (* Every parent end is close-on-exec: a leaked write end keeps
     the child's stdin/config from EOF or the reader from EOF
     after the child exits (the hang class fixed per call site
     before this seam existed). *)
  List.iter Unix.set_close_on_exec [ body_r; body_w; out_r; out_w ];
  let err_path = Filename.temp_file "opencode-http-" ".err" in
  let err_fd =
    Unix.openfile err_path [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o600
  in
  Unix.unlink err_path;
  Unix.set_close_on_exec err_fd;
  let program, args, stdin_payload =
    match engine with
    | Sqrequest.Sqrequest path ->
        ( path,
          [| path; "--curl-compat" |],
          sq_meta ~method_ ~url ~headers ~redirects
          ^ Option.value body ~default:"" )
    | Sqrequest.Curl ->
        ( curl_path,
          Array.of_list
            (curl_argv
               (Printf.sprintf "/dev/fd/%d" (Obj.magic config_r : int))
               (match head_w with
                | Some fd ->
                    Printf.sprintf "/dev/fd/%d" (Obj.magic fd : int)
                | None -> "")),
          Option.value stdin_text
            ~default:(Option.value body ~default:"") )
  in
  match
    (try Ok (Unix.create_process program args body_r out_w err_fd)
     with Unix.Unix_error (err, _, _) -> Error (Unix.error_message err))
  with
  | Error message ->
      List.iter
        (fun fd -> try Unix.close fd with _ -> ())
        ([ config_r; config_w; body_r; body_w; out_r; out_w; err_fd ]
        @ List.filter_map Fun.id [ head_r; head_w ]);
      Error message
  | Ok pid ->
      Unix.close config_r;
      Unix.close body_r;
      Unix.close out_w;
      (match head_w with Some fd -> Unix.close fd | None -> ());
      (* Config first: curl reads it before sending. On the
         sqrequest engine nobody reads it; closing is enough. *)
      (match engine with
       | Sqrequest.Curl ->
           (try write_all config_w (curl_config headers) with _ -> ())
       | Sqrequest.Sqrequest _ -> ());
      Unix.close config_w;
      (* Writer thread: inline write-then-read deadlocks when the
         child fills stdout before consuming a >64KiB stdin. *)
      let writer_done = ref false in
      let writer =
        Thread.create
          (fun () ->
            (try write_all body_w stdin_payload with _ -> ());
            (try Unix.close body_w with _ -> ());
            writer_done := true)
          ()
      in
      Ok
        {
          pid;
          out = out_r;
          err_fd;
          engine;
          writer;
          writer_done;
          head_fd = head_r;
        }

let spawn ?curl_path ?stdin_text ~method_ ~url ~headers ~body ~redirects
    ~curl_argv () =
  spawn_gen ?curl_path ?stdin_text ~method_ ~url ~headers ~body ~redirects
    ~curl_argv:(fun config _head -> curl_argv config)
    ~separate_head:false ()

(* Streaming spawn: [curl_argv config head] should pass
   [-D head] (and no [-i]) so the head arrives before the body. *)
let spawn_stream ?curl_path ?stdin_text ~method_ ~url ~headers ~body
    ~redirects ~curl_argv () =
  spawn_gen ?curl_path ?stdin_text ~method_ ~url ~headers ~body ~redirects
    ~curl_argv ~separate_head:true ()

let read_stderr err_fd =
  try
    let size = (Unix.fstat err_fd).Unix.st_size in
    ignore (Unix.lseek err_fd 0 Unix.SEEK_SET);
    let bytes = Bytes.create size in
    let rec fill offset =
      if offset < size then
        let n = Unix.read err_fd bytes offset (size - offset) in
        if n = 0 then offset else fill (offset + n)
      else offset
    in
    let got = fill 0 in
    Bytes.sub_string bytes 0 got
  with _ -> ""

(* Bounded reap: a child that closed stdout but never exits
   (wedged sqrequest/curl, grandchild holding the session) used
   to block [collect] in waitpid forever -- the catalog refresh
   thread (and any caller joining it) froze with it. Poll
   WNOHANG for a short grace after EOF, then SIGKILL. *)
let reap_bounded ?(grace = 2.0) pid =
  let deadline = Unix.gettimeofday () +. grace in
  let rec loop () =
    match Unix.waitpid [ Unix.WNOHANG ] pid with
    | 0, _ ->
        if Unix.gettimeofday () >= deadline then begin
          (try Unix.kill pid Sys.sigkill with _ -> ());
          try snd (Unix.waitpid [] pid)
          with _ -> Unix.WEXITED 127
        end
        else begin
          Thread.delay 0.01;
          loop ()
        end
    | _, status -> status
    | exception Unix.Unix_error _ -> Unix.WEXITED 127
  in
  loop ()

(* Bounded writer join: the writer can block on a full stdin
   pipe whose read end a grandchild inherited; abandoning the
   thread after a grace beats freezing the caller forever. *)
let join_writer_bounded ?(grace = 2.0) spawned =
  let deadline = Unix.gettimeofday () +. grace in
  while
    (not !(spawned.writer_done)) && Unix.gettimeofday () < deadline
  do
    Thread.delay 0.01
  done;
  if !(spawned.writer_done) then
    try Thread.join spawned.writer with _ -> ()

let kill spawned =
  (try Unix.kill spawned.pid Sys.sigkill with _ -> ());
  ignore (reap_bounded spawned.pid);
  (try Unix.close spawned.out with _ -> ());
  (match spawned.head_fd with
   | Some fd -> (try Unix.close fd with _ -> ())
   | None -> ());
  (try Unix.close spawned.err_fd with _ -> ())

(* Collect a spawned response: raw curl -i bytes, stderr, exit
   status. [deadline] (gettimeofday) kills the child on expiry;
   [cap] keeps at most that many raw bytes and kills the child
   past it (too_large), so oversized bodies stay bounded. *)
(* End offset of the last curl -i header block in [text] (the
   index of its blank line) and where the body starts, when the
   whole head is inside [text]; a block followed by "HTTP/" is an
   interim/proxy/redirect block. *)
let final_head_end text =
  let length = String.length text in
  let rec blank from =
    if from + 4 > length then None
    else if
      text.[from] = '\r'
      && text.[from + 1] = '\n'
      && text.[from + 2] = '\r'
      && text.[from + 3] = '\n'
    then Some from
    else blank (from + 1)
  in
  let rec go from =
    match blank from with
    | None -> None
    | Some at ->
        let body = at + 4 in
        if body + 5 <= length && String.sub text body 5 = "HTTP/" then go body
        else if body + 5 > length && body < length then
          (* cannot tell yet whether another block follows *)
          None
        else Some (at, body)
  in
  go 0

let collect ?deadline ?cap ?(split_head = false) spawned =
  Unix.set_nonblock spawned.out;
  (* Read chunks kept as-is and joined once into an exactly sized
     string: a Buffer doubles past the body (8 MB capacity for the
     7 MB models.dev catalog, 4 + 8 MB live while it grows) and
     Buffer.contents then copies it again (~15.5 MB transient vs
     ~14.2 MB here, and no 4/8 MB major-heap holes). *)
  let parts = ref [] and total = ref 0 in
  let add_part chunk n =
    if n > 0 then begin
      parts := Bytes.sub chunk 0 n :: !parts;
      total := !total + n
    end
  in
  let chunk = Bytes.create 65536 in
  let timed_out = ref false in
  let too_large = ref false in
  let rec loop () =
    let wait =
      match deadline with
      | None -> -1.0
      | Some deadline ->
          let remaining = deadline -. Unix.gettimeofday () in
          if remaining <= 0.0 then begin
            timed_out := true;
            0.0
          end
          else remaining
    in
    if !timed_out then ()
    else
      match Unix.select [ spawned.out ] [] [] wait with
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      | [], _, _ ->
          timed_out := true
      | _ -> (
          match Unix.read spawned.out chunk 0 (Bytes.length chunk) with
          | 0 -> ()
          | n ->
              (match cap with
               | Some cap when !total + n > cap ->
                   too_large := true;
                   let keep = max 0 (cap - !total) in
                   add_part chunk keep
               | _ -> add_part chunk n);
              if !too_large then () else loop ()
          | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ()
          | exception Unix.Unix_error _ -> ())
  in
  loop ();
  if !timed_out || !too_large then
    (try Unix.kill spawned.pid Sys.sigkill with _ -> ());
  let status = reap_bounded spawned.pid in
  join_writer_bounded spawned;
  Unix.close spawned.out;
  let stderr = read_stderr spawned.err_fd in
  Unix.close spawned.err_fd;
  (* bytes [skip, total) of the chunks, joined into one string *)
  let join ~skip =
    let size = !total - skip in
    if size <= 0 then ""
    else
      match !parts with
      | [ only ] when skip = 0 -> Bytes.unsafe_to_string only
      | parts ->
          let out = Bytes.create size in
          ignore
            (List.fold_left
               (fun stop part ->
                 let start = stop - Bytes.length part in
                 let from = max start skip in
                 if from < stop then
                   Bytes.blit part (from - start) out (from - skip)
                     (stop - from);
                 start)
               !total parts);
          Bytes.unsafe_to_string out
  in
  let head, raw =
    if not split_head then (None, join ~skip:0)
    else
      (* heads are small: look for the final one in the first
         64 KB; anything else keeps the plain head+body shape *)
      let prefix_length = min !total 65536 in
      let prefix =
        let buf = Bytes.create prefix_length in
        ignore
          (List.fold_left
             (fun stop part ->
               let start = stop - Bytes.length part in
               (if start < prefix_length then
                  let len = min stop prefix_length - start in
                  Bytes.blit part 0 buf start len);
               start)
             !total !parts);
        Bytes.unsafe_to_string buf
      in
      match final_head_end prefix with
      | Some (at, body) -> (Some (String.sub prefix 0 at), join ~skip:body)
      | None -> (None, join ~skip:0)
  in
  parts := [];
  {
    head;
    raw;
    stderr;
    status;
    timed_out = !timed_out;
    too_large = !too_large;
    engine = spawned.engine;
  }

(* spawn + collect in one call. *)
let request ?curl_path ?stdin_text ?deadline ?cap ?split_head ~method_ ~url
    ~headers ~body ~redirects ~curl_argv () =
  match
    spawn ?curl_path ?stdin_text ~method_ ~url ~headers ~body ~redirects
      ~curl_argv ()
  with
  | Error _ as error -> error
  | Ok spawned -> Ok (collect ?deadline ?cap ?split_head spawned)

let exit_code status =
  match status with
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED signal -> 128 + signal
  | Unix.WSTOPPED signal -> 128 + signal

(* Split a curl -i shaped response into (status, headers, body),
   skipping interim 1xx and proxy CONNECT header blocks. For
   callers that only need status/body; sites with their own
   header semantics keep their parsers. *)
let split_head raw =
  let rec find_header_end i =
    if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n" then
      Some (i, 4)
    else if i + 2 <= String.length raw && String.sub raw i 2 = "\n\n" then
      Some (i, 2)
    else if i < String.length raw then find_header_end (i + 1)
    else None
  in
  let rec go raw =
    match find_header_end 0 with
    | None -> None
    | Some (index, sep) ->
        let head = String.sub raw 0 index in
        let body =
          String.sub raw (index + sep) (String.length raw - index - sep)
        in
        let lines =
          head |> String.split_on_char '\n' |> List.map String.trim
        in
        (match lines with
         | status_line :: header_lines -> (
             match String.split_on_char ' ' status_line with
             | _ :: code :: _ -> (
                 match int_of_string_opt code with
                 | Some code when code >= 100 && code < 200 -> go body
                 | Some 200
                   when String.lowercase_ascii status_line
                        |> fun s ->
                        let needle = "connection established" in
                        let rec contains i =
                          i + String.length needle <= String.length s
                          && (String.sub s i (String.length needle) = needle
                              || contains (i + 1))
                        in
                        contains 0 ->
                     go body
                 | Some code ->
                     let headers =
                       List.filter_map
                         (fun line ->
                           match String.index_opt line ':' with
                           | Some i ->
                               Some
                                 ( String.lowercase_ascii
                                     (String.trim (String.sub line 0 i)),
                                   String.trim
                                     (String.sub line (i + 1)
                                        (String.length line - i - 1)) )
                           | None -> None)
                         header_lines
                     in
                     Some (code, headers, body)
                 | None -> None)
             | _ -> None)
         | [] -> None)
  in
  go raw

(* ---------- streaming (codemode fetch.ts StreamingResponse) ---------- *)

type head = {
  status : int;
  reason : string;
  headers : (string * string) list;
  prefix : string; (* body bytes already read past the head *)
}

(* Parse one head block; [None] when more bytes are needed,
   [`Interim rest] for 1xx / proxy CONNECT blocks to skip. *)
let parse_head raw =
  let rec find_end i =
    if i + 4 <= String.length raw && String.sub raw i 4 = "\r\n\r\n" then
      Some (i, 4)
    else if i + 2 <= String.length raw && String.sub raw i 2 = "\n\n" then
      Some (i, 2)
    else if i < String.length raw then find_end (i + 1)
    else None
  in
  match find_end 0 with
  | None -> None
  | Some (index, sep) ->
      let head_text = String.sub raw 0 index in
      let rest =
        String.sub raw (index + sep) (String.length raw - index - sep)
      in
      let lines =
        head_text |> String.split_on_char '\n' |> List.map String.trim
      in
      (match lines with
       | status_line :: header_lines -> (
           let parts = String.split_on_char ' ' status_line in
           match parts with
           | _ :: code :: reason_parts -> (
               match int_of_string_opt code with
               | Some code when code >= 100 && code < 200 ->
                   Some (`Interim rest)
               | Some 200
                 when String.lowercase_ascii status_line
                      |> fun s ->
                      let needle = "connection established" in
                      let rec contains i =
                        i + String.length needle <= String.length s
                        && (String.sub s i (String.length needle) = needle
                            || contains (i + 1))
                      in
                      contains 0 ->
                   Some (`Interim rest)
               | Some code ->
                   let headers =
                     List.filter_map
                       (fun line ->
                         match String.index_opt line ':' with
                         | Some i ->
                             Some
                               ( String.lowercase_ascii
                                   (String.trim (String.sub line 0 i)),
                                 String.trim
                                   (String.sub line (i + 1)
                                      (String.length line - i - 1)) )
                         | None -> None)
                       header_lines
                   in
                   Some
                     (`Head
                        {
                          status = code;
                          reason = String.concat " " reason_parts;
                          headers;
                          prefix = rest;
                        })
               | None -> Some (`Bad status_line))
           | _ -> Some (`Bad status_line))
       | [] -> Some (`Bad ""))

type stream_error = Timeout | Eof_without_head of string

(* Read until the response head arrives (fetch.ts returns the
   StreamingResponse at headers, body still live). The child stays
   running; [read_chunk]/[finish_stream]/[abort_stream] own it. *)
let read_head ?deadline (spawned : spawned) =
  let source =
    match (spawned.engine, spawned.head_fd) with
    | Sqrequest.Curl, Some fd -> fd
    | _ -> spawned.out
  in
  Unix.set_nonblock source;
  let raw = Buffer.create 4096 in
  let chunk = Bytes.create 65536 in
  let rec loop () =
    match parse_head (Buffer.contents raw) with
    | Some (`Head head) -> Ok head
    | Some (`Interim rest) ->
        Buffer.clear raw;
        Buffer.add_string raw rest;
        loop ()
    | Some (`Bad line) -> Error (Eof_without_head line)
    | None ->
        let wait =
          match deadline with
          | None -> -1.0
          | Some deadline -> deadline -. Unix.gettimeofday ()
        in
        if wait <= 0.0 && deadline <> None then Error Timeout
        else
          match Unix.select [ source ] [] [] wait with
          | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
          | [], _, _ -> Error Timeout
          | _ -> (
              match Unix.read source chunk 0 (Bytes.length chunk) with
              | 0 ->
                  Error
                    (Eof_without_head
                       (String.trim (read_stderr spawned.err_fd)))
              | n ->
                  Buffer.add_subbytes raw chunk 0 n;
                  if Buffer.length raw > 1024 * 1024 then
                    Error (Eof_without_head "response head too large")
                  else loop ()
              | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ()
              | exception Unix.Unix_error (err, _, _) ->
                  Error (Eof_without_head (Unix.error_message err)))
  in
  loop ()

(* One body chunk: [Ok (Some bytes)], [Ok None] at EOF,
   [Error Timeout] past the deadline. *)
let read_chunk ?deadline ?(max = 65536) spawned =
  let chunk = Bytes.create (min max 65536) in
  let rec loop () =
    let wait =
      match deadline with
      | None -> -1.0
      | Some deadline -> deadline -. Unix.gettimeofday ()
    in
    if wait <= 0.0 && deadline <> None then Error Timeout
    else
      match Unix.select [ spawned.out ] [] [] wait with
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> loop ()
      | [], _, _ -> Error Timeout
      | _ -> (
          match Unix.read spawned.out chunk 0 (Bytes.length chunk) with
          | 0 -> Ok None
          | n -> Ok (Some (Bytes.sub_string chunk 0 n))
          | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> loop ()
          | exception Unix.Unix_error _ -> Ok None)
  in
  loop ()

(* Reap after EOF: exit status + stderr. *)
let finish_stream spawned =
  let status = reap_bounded spawned.pid in
  join_writer_bounded spawned;
  (try Unix.close spawned.out with _ -> ());
  let stderr = read_stderr spawned.err_fd in
  (try Unix.close spawned.err_fd with _ -> ());
  (status, stderr)

(* Cancel a live body (reader.cancel / redirect hop): kill the
   child so no further bytes are produced or downloaded. *)
let abort_stream spawned =
  kill spawned;
  join_writer_bounded spawned
