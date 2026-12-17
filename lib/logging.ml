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
