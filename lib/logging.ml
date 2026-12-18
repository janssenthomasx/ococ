(* Logging.file (util/src/observability/logging.ts): local installs
   log to a channel-specific file, others to opencode.log. *)

let file ?(local = true) ?(channel = "local") () =
  let log = (Global_paths.current ()).log in
  if not local then Filename.concat log "opencode.log"
  else
    let sanitized =
      String.map
        (fun c ->
          if
            (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9')
            || c = '.' || c = '_' || c = '-'
          then c
          else '-')
        channel
    in
    Filename.concat log ("opencode-" ^ sanitized ^ ".log")

(* Console capture (opentui renderer.console): the renderer
   intercepts console.* calls in-process and the app.console
   overlay shows them. The OCaml equivalent is this log sink:
   background log sites call [log] instead of writing stderr
   (which would corrupt the TUI frame), entries ring-buffer
   here, and the TUI wiring installs a sink feeding the console
   overlay, seeding it with [recent] so lines logged before the
   TUI mounted still show. Without a sink (serve/run), entries
   still ring-buffer and also go to stderr, as before. *)
type level = Debug | Info | Warn | Error

let level_name = function
  | Debug -> "DEBUG"
  | Info -> "INFO"
  | Warn -> "WARN"
  | Error -> "ERROR"

let capacity = 200
let entries : string list ref = ref []
let sink : (string -> unit) option ref = ref None
let mutex = Mutex.create ()

let set_sink value = Mutex.lock mutex; sink := value; Mutex.unlock mutex

let recent () =
  Mutex.lock mutex;
  let lines = !entries in
  Mutex.unlock mutex;
  lines

let log level message =
  let lines =
    String.split_on_char '\n' message
    |> List.filter (fun line -> line <> "")
    |> List.map (fun line -> level_name level ^ " " ^ line)
  in
  Mutex.lock mutex;
  let all = !entries @ lines in
  let excess = List.length all - capacity in
  entries :=
    (if excess <= 0 then all
     else
       let rec drop n = function
         | [] -> []
         | _ :: rest when n > 0 -> drop (n - 1) rest
         | kept -> kept
       in
       drop excess all);
  let current_sink = !sink in
  Mutex.unlock mutex;
  match current_sink with
  | Some feed -> List.iter feed lines
  | None ->
      List.iter (fun line -> Printf.eprintf "%s\n%!" line) lines

let debug message = log Debug message
let info message = log Info message
let warn message = log Warn message
let error message = log Error message

(* Logging.trim (util observability/logging.ts): one shared log
   file, compacted in place once past 50MB keeping roughly the
   last 25MB from the next line boundary; mkdir lock so racing
   processes skip, stale lock (>5min) broken for next round. *)
let log_max_bytes = 50 * 1024 * 1024
let log_keep_bytes = 25 * 1024 * 1024

(* LOG_TRIM_INTERVAL: fileLogger forks trim immediately and repeats
   it spaced one hour for the life of the process. *)
let log_trim_interval_seconds = 3600.

let trim_due ~last ~now = now -. last >= log_trim_interval_seconds

let trim ?(max = log_max_bytes) ?(keep = log_keep_bytes) target =
  let lock = target ^ ".trim" in
  let acquired =
    try
      Unix.mkdir lock 0o755;
      true
    with Unix.Unix_error (Unix.EEXIST, _, _) -> (
      (try
         let info = Unix.stat lock in
         if Unix.gettimeofday () -. info.Unix.st_mtime > 300. then
           Unix.rmdir lock
       with Unix.Unix_error _ -> ());
      false)
  in
  if acquired then
    Fun.protect
      ~finally:(fun () -> try Unix.rmdir lock with Unix.Unix_error _ -> ())
      (fun () ->
        try
          let size = (Unix.stat target).Unix.st_size in
          if size > max then begin
            let fd = Unix.openfile target [ Unix.O_RDWR ] 0 in
            Fun.protect
              ~finally:(fun () -> Unix.close fd)
              (fun () ->
                (* first byte after first newline at/after size-keep *)
                let from = if size > keep then size - keep else 0 in
                let chunk = Bytes.create 65536 in
                let rec line_start cursor =
                  ignore (Unix.lseek fd cursor Unix.SEEK_SET);
                  match Unix.read fd chunk 0 (Bytes.length chunk) with
                  | 0 -> cursor
                  | n -> (
                      let rec find i =
                        if i >= n then None
                        else if Bytes.get chunk i = '\n' then Some i
                        else find (i + 1)
                      in
                      match find 0 with
                      | Some i -> cursor + i + 1
                      | None -> line_start (cursor + n))
                in
                let start = line_start from in
                let read_pos = ref start and write_pos = ref 0 in
                let rec copy () =
                  ignore (Unix.lseek fd !read_pos Unix.SEEK_SET);
                  match Unix.read fd chunk 0 (Bytes.length chunk) with
                  | 0 -> ()
                  | n ->
                      read_pos := !read_pos + n;
                      ignore (Unix.lseek fd !write_pos Unix.SEEK_SET);
                      let rec write_all off =
                        if off < n then
                          write_all
                            (off + Unix.write fd chunk off (n - off))
                      in
                      write_all 0;
                      write_pos := !write_pos + n;
                      copy ()
                in
                copy ();
                Unix.ftruncate fd !write_pos)
          end
        with Unix.Unix_error _ -> ())
