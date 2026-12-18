(* The [shell] tool (the model-facing name; "bash" is the legacy
   permission alias renamed to "shell"), mirroring opencode's built-in
   shell tool. Source evidence: packages/core/src/tool/plugin/shell.ts,
   packages/core/src/shell/{result,permissions,select,capture}.ts and
   packages/core/src/tool-output.ts in the original tree.
   See docs/TOOL-BASH.md for the alignment record and remaining gaps. *)

let name = "shell"

let id = "opencode.tool.shell"

let default_timeout_ms = 2 * 60 * 1_000

let max_timeout_ms = 10 * 60 * 1_000

let max_lines = 2_000

let max_bytes = 50 * 1024

let os_name =
  match Sys.os_type with
  | "Unix" -> "Linux"
  | "Win32" -> "Windows"
  | other -> other

let description ?shell () =
  String.concat " "
    ([
       "Execute a shell command and return its output.";
     ]
    @ (match shell with
       | Some shell ->
           [ Printf.sprintf "Commands run on %s using %s." os_name shell ]
       | None -> [])
    @ [
        "Quote file paths containing spaces or special characters.";
        "Prefer dedicated tools over shell commands when possible.";
        "When output is large, the full result is saved to a file and a truncated preview is returned.";
        "Rely on automatic truncation unless filtering the output is more useful.";
        "Commands still running after their timeout move to the background.";
        "Background commands return immediately, and you will be notified when they complete.";
        "The current session ID is available in the OPENCODE_SESSION_ID environment variable.";
      ])

(* shell.ts description(shell, codeMode=true): no background
   wording; commands run until they exit (codemode_shell_timeout
   variant says a timed-out command is stopped and throws). *)
let codemode_description ?shell ?(timeout = false) () =
  String.concat " "
    ([
       "Execute a shell command and return its output.";
     ]
    @ (match shell with
       | Some shell ->
           [ Printf.sprintf "Commands run on %s using %s." os_name shell ]
       | None -> [])
    @ [
        "Quote file paths containing spaces or special characters.";
        "Prefer dedicated tools over shell commands when possible.";
        "When output is large, the full result is saved to a file and a truncated preview is returned.";
        "Rely on automatic truncation unless filtering the output is more useful.";
        (if timeout then
           "A command still running after its timeout is stopped and the call throws."
         else "Commands run until they exit.");
        "The current session ID is available in the OPENCODE_SESSION_ID environment variable.";
      ])

let background_parameter =
  "Run the command in the background and return immediately (useful for dev servers and long-running builds). You do not need to use '&' at the end of the command when using this parameter. You will be notified when it completes. DO NOT poll for completion."

let background_instruction =
  "You will be notified automatically when the command finishes. The notification will include the command's output. Unless the user explicitly asks otherwise, DO NOT poll for completion, even if you need the final result to continue. Repeatedly sleeping and reading or searching the output file is polling, not useful work. You may read the current output if it lets you do useful work now, but do not repeatedly check it while waiting for the command to finish. Keep working on anything that does not depend on the result. If you have nothing else to do, end your response; you will be resumed automatically when the command finishes."

type input = {
  command : string;
  workdir : string option;
  timeout : int option;
  background : bool option;
}

type status = Completed | Running

type output = {
  status : status;
  exit_code : int option;
  signal : string option;
  truncated : bool;
  full_output_path : string option;
  shell_id : string option;
  pid : int option;
  wall_time_seconds : float;
  output : string;
  timeout : bool;
}

type permission_request = {
  action : string;
  resources : string list;
  save : string list option;
  metadata : (string * string) list;
}

(* ---------- paths ---------- *)

let is_absolute path = String.length path > 0 && path.[0] = '/'

let normalize path =
  let absolute = is_absolute path in
  let rec go acc = function
    | [] -> List.rev acc
    | ("" | ".") :: rest -> go acc rest
    | ".." :: rest -> (
        match acc with _ :: tail -> go tail rest | [] -> go [] rest)
    | part :: rest -> go (part :: acc) rest
  in
  let joined = String.concat "/" (go [] (String.split_on_char '/' path)) in
  if absolute then "/" ^ joined else if joined = "" then "." else joined

let resolve ~cwd path =
  let path =
    if path = "~" || path = "~/" then
      Option.value (Sys.getenv_opt "HOME") ~default:path
    else if String.length path > 2 && String.sub path 0 2 = "~/" then
      match Sys.getenv_opt "HOME" with
      | Some home -> home ^ String.sub path 1 (String.length path - 1)
      | None -> path
    else if String.length path > 6 && String.sub path 0 6 = "local:" then
      String.sub path 6 (String.length path - 6)
    else path
  in
  if is_absolute path then normalize path else normalize (cwd ^ "/" ^ path)

let contains ~root path =
  root = path
  || (String.length path > String.length root
      && String.sub path 0 (String.length root) = root
      && path.[String.length root] = '/')

let dirname path =
  match String.rindex_opt path '/' with
  | Some 0 -> "/"
  | Some i -> String.sub path 0 i
  | None -> "."

(* ---------- permission requests ---------- *)

(* Split a command into subcommands on top-level ; && || | and newlines,
   respecting single/double quotes. The original uses a full portable
   shell scanner (shell/scan.ts); this covers the common shapes and the
   resource/save derivation of shell/parse.ts for simple commands. *)
let split_commands command =
  let n = String.length command in
  let parts = ref [] in
  let start = ref 0 in
  let quote = ref None in
  let i = ref 0 in
  let push upto =
    let part = String.trim (String.sub command !start (upto - !start)) in
    if part <> "" then parts := part :: !parts
  in
  while !i < n do
    let c = command.[!i] in
    match !quote with
    | Some q ->
        if c = q then quote := None;
        incr i
    | None -> (
        match c with
        | '\'' | '"' ->
            quote := Some c;
            incr i
        | ';' | '\n' ->
            push !i;
            incr i;
            start := !i
        | '&' when !i + 1 < n && command.[!i + 1] = '&' ->
            push !i;
            i := !i + 2;
            start := !i
        | '|' ->
            push !i;
            i := !i + if !i + 1 < n && command.[!i + 1] = '|' then 2 else 1;
            start := !i
        | _ -> incr i)
  done;
  push n;
  List.rev !parts

let save_pattern resource =
  let first =
    match String.index_opt resource ' ' with
    | Some i -> String.sub resource 0 i
    | None -> resource
  in
  first ^ " *"

let permission_requests_result ?(has_shell_deny = false) ~cwd (input : input) =
  let workdir = resolve ~cwd (Option.value input.workdir ~default:cwd) in
  let external_req =
    if contains ~root:(normalize cwd) workdir then []
    else
      [
        {
          action = "external_directory";
          resources = [ workdir ^ "/*" ];
          save = Some [ workdir ^ "/*" ];
          metadata = [];
        };
      ]
  in
  (* Static analysis (shell/scan+parse+permissions): nested
     substitutions and redirect targets are resources, declarations
     and fully-resolved cd need none, unanalyzable commands ask for
     the exact command and any directory without saving. *)
  let home = Sys.getenv_opt "HOME" in
  match
    Shell_analysis.requests ?home ~cwd:workdir ~has_shell_deny input.command
  with
  | Shell_analysis.Unverifiable message -> Error message
  | Shell_analysis.Requests requests ->
      Ok
        (external_req
        @ List.map
            (fun (request : Shell_analysis.request) ->
              {
                action = request.action;
                resources = request.resources;
                save = request.save;
                metadata =
                  (match request.reason with
                   | Some reason -> [ ("reason", reason) ]
                   | None -> []);
              })
            requests)

let permission_requests ?has_shell_deny ~cwd input =
  match permission_requests_result ?has_shell_deny ~cwd input with
  | Ok requests -> requests
  | Error _ ->
      (* Callers without an error channel keep the ask-exact shape. *)
      [
        { action = "external_directory"; resources = [ "*" ]; save = None; metadata = [] };
        { action = "shell"; resources = [ input.command ]; save = None; metadata = [] };
      ]

(* ---------- shell selection (shell/select.ts, Linux) ---------- *)

let shell_name path = Filename.basename path |> String.lowercase_ascii

let select_shell () =
  let acceptable path =
    List.mem (shell_name path)
      [ "bash"; "dash"; "ksh"; "sh"; "zsh"; "powershell"; "pwsh" ]
    && Sys.file_exists path
  in
  match Sys.getenv_opt "SHELL" with
  | Some shell when acceptable shell -> shell
  | _ ->
      if Sys.file_exists "/bin/bash" then "/bin/bash"
      else if Sys.file_exists "/bin/zsh" then "/bin/zsh"
      else "/bin/sh"

let shell_args shell command =
  match shell_name shell with
  | "zsh" -> [| shell; "+o"; "nomatch"; "-c"; command |]
  | "powershell" | "pwsh" ->
      [| shell; "-NoLogo"; "-NoProfile"; "-NonInteractive"; "-Command"; command |]
  | _ -> [| shell; "-c"; command |]

(* ---------- output truncation (tool-output limits, keepEnds) ---------- *)

let count_newlines s =
  let count = ref 0 in
  String.iter (fun c -> if c = '\n' then incr count) s;
  !count

let line_count s =
  if s = "" then 0
  else count_newlines s + if s.[String.length s - 1] = '\n' then 0 else 1

let format_size bytes =
  let kb = float_of_int bytes /. 1024. in
  if kb < 1. then if bytes = 1 then "1 byte" else Printf.sprintf "%d bytes" bytes
  else if kb > 1024. then Printf.sprintf "%.1f MB" (kb /. 1024.)
  else Printf.sprintf "%d KB" (int_of_float (Float.round kb))

(* Keep the start and end, each up to half of both limits, with the
   original cut note between them.  Only the head and tail slices
   are ever in memory: [head] is the first [head_budget] bytes,
   [tail] starts at [tail_offset] (one byte before the tail budget
   so the cut-boundary byte is available). *)
let truncate_slices ~full_output_path ~size ~total ~head ~tail ~tail_offset =
  if size <= max_bytes && total <= max_lines then (None, false)
  else
    let head_budget = (max_bytes + 1) / 2 in
    let tail_budget = max_bytes / 2 in
    let head_lines = (max_lines + 1) / 2 in
    let tail_lines = max_lines / 2 in
    let head_end =
      let rec go pos lines =
        if lines >= head_lines || pos >= min size head_budget then pos
        else
          match String.index_from_opt head pos '\n' with
          | Some i when i < head_budget -> go (i + 1) (lines + 1)
          | _ -> min size head_budget
      in
      go 0 0
    in
    let byte_at index = tail.[index - tail_offset] in
    let tail_start =
      let floor = max head_end (size - tail_budget) in
      let rec go pos lines =
        if lines >= tail_lines || pos <= floor then max pos floor
        else
          (* Last newline strictly before [pos]. *)
          let rec rfind i =
            if i < floor then None
            else if byte_at i = '\n' then Some i
            else rfind (i - 1)
          in
          match rfind (pos - 1) with
          | Some i -> go i (lines + 1)
          | None -> floor
      in
      let start = go size 0 in
      if start > floor && start < size && byte_at (start - 1) = '\n' then start
      else if start = floor then floor
      else min size (start + 1)
    in
    let head = String.sub head 0 head_end in
    let tail =
      String.sub tail (tail_start - tail_offset) (size - tail_start)
    in
    let cut = size - head_end - (size - tail_start) in
    let first = count_newlines head + 1 in
    let end_lines = line_count tail in
    let end_cuts = tail <> "" && tail_start > 0 && byte_at (tail_start - 1) <> '\n' in
    let last = total - end_lines + if end_cuts then 1 else 0 in
    let partly =
      (head <> "" && head.[String.length head - 1] <> '\n') || end_cuts
    in
    let range =
      if first = last then Printf.sprintf "line %d" first
      else Printf.sprintf "lines %d-%d" first last
    in
    let note =
      Printf.sprintf "[%s%s of %d cut (%s); full output saved to %s]"
        (if partly then "part of " else "")
        range total (format_size cut) full_output_path
    in
    let joiner s = if s = "" || s.[String.length s - 1] = '\n' then "" else "
" in
    (Some (head ^ joiner head ^ note ^ "
" ^ tail), true)

let truncate_output ~full_output_path text =
  let size = String.length text in
  let total = line_count text in
  let head_budget = (max_bytes + 1) / 2 in
  let tail_budget = max_bytes / 2 in
  let head = String.sub text 0 (min size head_budget) in
  let tail_offset = max 0 (size - tail_budget - 1) in
  let tail = String.sub text tail_offset (size - tail_offset) in
  match
    truncate_slices ~full_output_path ~size ~total ~head ~tail ~tail_offset
  with
  | Some truncated, true -> (truncated, true)
  | _ -> (text, false)

(* Bounded-memory truncation of the on-disk output file: count lines
   in chunks, then read only the head/tail slices.  The full output
   stays in the file (the ring-buffer head/tail the model sees). *)
let read_range fd offset length =
  ignore (Unix.lseek fd offset Unix.SEEK_SET);
  let buf = Buffer.create (min length 8192) in
  let chunk = Bytes.create 8192 in
  let rec loop remaining =
    if remaining > 0 then begin
      let read = Unix.read fd chunk 0 (min remaining (Bytes.length chunk)) in
      if read > 0 then begin
        Buffer.add_subbytes buf chunk 0 read;
        loop (remaining - read)
      end
    end
  in
  loop length;
  Buffer.contents buf

let truncate_file ~full_output_path path =
  try
    let fd = Unix.openfile path [ Unix.O_RDONLY ] 0 in
    let protect f =
      match f () with
      | result ->
          Unix.close fd;
          result
      | exception exn ->
          Unix.close fd;
          raise exn
    in
    protect (fun () ->
        let size = (Unix.fstat fd).Unix.st_size in
        (* Count lines in fixed-size chunks. *)
        let chunk = Bytes.create 65536 in
        let rec count_loop count last =
          let read = Unix.read fd chunk 0 (Bytes.length chunk) in
          if read = 0 then
            if last = -1 then 0
            else count + if last = Char.code '\n' then 0 else 1
          else begin
            let count = ref count in
            for i = 0 to read - 1 do
              if Bytes.get chunk i = '\n' then incr count
            done;
            count_loop !count (Char.code (Bytes.get chunk (read - 1)))
          end
        in
        let total = count_loop 0 (-1) in
        if size <= max_bytes && total <= max_lines then
          (read_range fd 0 size, false)
        else
          let head_budget = (max_bytes + 1) / 2 in
          let tail_budget = max_bytes / 2 in
          let head = read_range fd 0 (min size head_budget) in
          let tail_offset = max 0 (size - tail_budget - 1) in
          let tail = read_range fd tail_offset (size - tail_offset) in
          match
            truncate_slices ~full_output_path ~size ~total ~head ~tail
              ~tail_offset
          with
          | Some truncated, true -> (truncated, true)
          | _ -> (read_range fd 0 (min size max_bytes), true))
  with Unix.Unix_error _ | Sys_error _ -> ("", false)


(* ---------- execution ---------- *)

(* Unix.WSIGNALED carries OCaml Sys signal codes (negative for
   known signals on Unix), not OS numbers. *)
let signal_name signal =
  let table =
    [
      (Sys.sighup, "SIGHUP"); (Sys.sigint, "SIGINT");
      (Sys.sigquit, "SIGQUIT"); (Sys.sigill, "SIGILL");
      (Sys.sigtrap, "SIGTRAP"); (Sys.sigabrt, "SIGABRT");
      (Sys.sigbus, "SIGBUS"); (Sys.sigfpe, "SIGFPE");
      (Sys.sigkill, "SIGKILL"); (Sys.sigusr1, "SIGUSR1");
      (Sys.sigsegv, "SIGSEGV"); (Sys.sigusr2, "SIGUSR2");
      (Sys.sigpipe, "SIGPIPE"); (Sys.sigalrm, "SIGALRM");
      (Sys.sigterm, "SIGTERM"); (Sys.sigchld, "SIGCHLD");
      (Sys.sigcont, "SIGCONT"); (Sys.sigstop, "SIGSTOP");
      (Sys.sigtstp, "SIGTSTP"); (Sys.sigttin, "SIGTTIN");
      (Sys.sigttou, "SIGTTOU"); (Sys.sigurg, "SIGURG");
      (Sys.sigxcpu, "SIGXCPU"); (Sys.sigxfsz, "SIGXFSZ");
      (Sys.sigvtalrm, "SIGVTALRM"); (Sys.sigprof, "SIGPROF");
      
    ]
  in
  match List.assoc_opt signal table with
  | Some name -> name
  | None when signal > 0 -> Printf.sprintf "SIG%d" signal
  | None -> Printf.sprintf "SIG%d" (-signal)

let no_output exit_code =
  if exit_code = Some 0 then "(no output, exit code 0)" else "(no output)"

let notice (output : output) timeout_ms =
  if output.timeout then
    Some
      (Printf.sprintf
         "Command timed out after %s seconds. If it needs longer and isn't waiting for input, rerun with a larger timeout.\nExit code: %s"
         (let seconds = float_of_int timeout_ms /. 1000. in
          if Float.is_integer seconds then string_of_int (int_of_float seconds)
          else
            let text = Printf.sprintf "%g" seconds in
            text)
         (match (output.exit_code, output.signal) with
          | Some code, _ -> string_of_int code
          | None, Some signal -> signal
          | None, None -> "unknown"))
  else
    match (output.exit_code, output.signal) with
    | Some 0, None -> None
    | Some code, _ -> Some (Printf.sprintf "Exit code: %d" code)
    | None, Some signal ->
        let number =
          Option.value (Shell_result.signal_number signal) ~default:0
        in
        Some
          (if number > 0 then
             Printf.sprintf "Exit code: %d (%s)" (128 + number) signal
           else Printf.sprintf "Exit code: unknown (%s)" signal)
    | None, None -> None

let to_model_content (output : output) timeout_ms =
  match output.status with
  | Running -> [ output.output; background_instruction ]
  | Completed ->
      let text =
        if output.output = "" then no_output output.exit_code else output.output
      in
      text :: (match notice output timeout_ms with Some n -> [ n ] | None -> [])

let shell_id_counter = Atomic.make 0

let shell_id_of_pid pid =
  let counter = Atomic.fetch_and_add shell_id_counter 1 in
  Printf.sprintf "sh_%012x"
    ((pid land 0xffffff) lsl 24 lor (counter land 0xffffff))

let execute ~authorize ~cwd ?session_id ?(extra_env = []) ?shell
    ?(has_shell_deny = false)
    ?(cancelled = fun () -> false) (input : input) =
  let workdir = resolve ~cwd (Option.value input.workdir ~default:cwd) in
  let rec authorize_all = function
    | [] -> Ok ()
    | request :: rest -> (
        match authorize request with
        | Ok () -> authorize_all rest
        | Error _ as error -> error)
  in
  match
    match permission_requests_result ~has_shell_deny ~cwd input with
    | Error _ as error -> error
    | Ok requests -> authorize_all requests
  with
  | Error _ as error -> error
  | Ok () ->
      if cancelled () then
        Error "Command interrupted by the user before it started."
      else
      if not (Sys.file_exists workdir) then
        Error (Printf.sprintf "Working directory does not exist: %s" workdir)
      else if not (Sys.is_directory workdir) then
        Error (Printf.sprintf "Working directory is not a directory: %s" workdir)
      else
        let background = Option.value input.background ~default:false in
        let timeout_ms =
          if background then Option.value input.timeout ~default:0
          else
            min
              (match input.timeout with
               | Some t when t > 0 -> t
               | _ -> default_timeout_ms)
              max_timeout_ms
        in
        let shell = Option.value shell ~default:(select_shell ()) in
        let output_path =
          Filename.temp_file "sh_" ".out"
        in
        let started = Unix.gettimeofday () in
        let env =
          let base = Unix.environment () |> Array.to_list in
          let set key value env =
            (key ^ "=" ^ value)
            :: List.filter
                 (fun entry ->
                   not
                     (String.length entry > String.length key
                      && String.sub entry 0 (String.length key + 1) = key ^ "="))
                 env
          in
          base |> set "AGENT" "1" |> set "OPENCODE" "1"
          |> (fun env ->
               if Sys.getenv_opt "AI_AGENT" = None then set "AI_AGENT" "opencode" env
               else env)
          |> (fun env ->
               match session_id with
               | Some id -> set "OPENCODE_SESSION_ID" id env
               | None -> env)
          |> (fun env ->
               (* env-secret shell create.before injection. *)
               List.fold_left (fun env (key, value) -> set key value env) env
                 extra_env)
          |> Array.of_list
        in
        let fd =
          Unix.openfile output_path [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_TRUNC ] 0o600
        in
        let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
        (* Spawn in a forked child that setsid + chdir itself: the
           parent process cwd is never touched (no restore to lose
           on spawn failure, no process-wide chdir race), and the
           shell leads its own process group so cancel can kill
           the whole tree. Exec/chdir failures are reported back
           over a close-on-exec pipe so they still raise here,
           matching create_process_env. *)
        let pid =
          let err_read, err_write = Unix.pipe ~cloexec:true () in
          match Unix.fork () with
          | 0 ->
              Unix.close err_read;
              (try
                 ignore (Unix.setsid ());
                 Unix.chdir workdir;
                 Unix.dup2 devnull Unix.stdin;
                 Unix.dup2 fd Unix.stdout;
                 Unix.dup2 fd Unix.stderr;
                 Unix.execve shell (shell_args shell input.command) env
               with Unix.Unix_error (error, fn, arg) ->
                 let message =
                   Printf.sprintf "%s\t%s\t%s"
                     (match error with
                      | Unix.ENOENT -> "ENOENT"
                      | Unix.EACCES -> "EACCES"
                      | Unix.ENOTDIR -> "ENOTDIR"
                      | Unix.EPERM -> "EPERM"
                      | _ -> Unix.error_message error)
                     fn arg
                 in
                 ignore
                   (Unix.write err_write
                      (Bytes.unsafe_of_string message) 0
                      (String.length message)));
              Unix._exit 127
          | pid ->
              Unix.close err_write;
              let report =
                let buf = Bytes.create 512 in
                let rec read_all acc =
                  match Unix.read err_read buf 0 (Bytes.length buf) with
                  | 0 -> acc
                  | n -> read_all (acc ^ Bytes.sub_string buf 0 n)
                  | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                      read_all acc
                in
                read_all ""
              in
              Unix.close err_read;
              if report <> "" then begin
                ignore (Unix.waitpid [] pid);
                Unix.close fd;
                Unix.close devnull;
                match String.split_on_char '\t' report with
                | [ "ENOENT"; fn; arg ] ->
                    raise (Unix.Unix_error (Unix.ENOENT, fn, arg))
                | [ "EACCES"; fn; arg ] ->
                    raise (Unix.Unix_error (Unix.EACCES, fn, arg))
                | [ "ENOTDIR"; fn; arg ] ->
                    raise (Unix.Unix_error (Unix.ENOTDIR, fn, arg))
                | [ "EPERM"; fn; arg ] ->
                    raise (Unix.Unix_error (Unix.EPERM, fn, arg))
                | _ -> failwith ("shell spawn failed: " ^ report)
              end;
              pid
        in
        Unix.close fd;
        Unix.close devnull;
        let shell_id = shell_id_of_pid pid in
        let bg_deadline =
          if background && timeout_ms > 0 then
            Some (started +. (float_of_int timeout_ms /. 1000.))
          else None
        in
        let bg_timed_out = ref false in
        let kill_group signal =
          (try Unix.kill (-pid) signal with _ -> ());
          try Unix.kill pid signal with _ -> ()
        in
        let background_result timed_out =
          (* wait/cancel coverage: register the background shell job
             under its shell ID for this session. *)
          (match session_id with
           | Some session_id ->
               Background_jobs.watch
                 (Background_jobs.register ~session_id
                    ~kind:Background_jobs.Shell ~id:shell_id
                    ~command:input.command ~path:output_path
                    ~cancel:(fun () ->
                      (* setsid group kill; original grace is 3s
                         before SIGKILL, asynchronously so cancel
                         itself does not block the caller. *)
                      kill_group Sys.sigterm;
                      ignore
                        (Thread.create
                           (fun () ->
                             Unix.sleepf 3.0;
                             kill_group Sys.sigkill)
                           ()))
                    ~poll:(fun () ->
                      (match bg_deadline with
                       | Some deadline
                         when (not !bg_timed_out)
                              && Unix.gettimeofday () >= deadline ->
                           bg_timed_out := true;
                           kill_group Sys.sigterm;
                           ignore
                             (Thread.create
                                (fun () ->
                                  Unix.sleepf 3.0;
                                  kill_group Sys.sigkill)
                                ())
                       | _ -> ());
                      let finish exit_code signal =
                        let text =
                          fst
                            (truncate_file ~full_output_path:output_path
                               output_path)
                        in
                        let out : output =
                          {
                            status = Completed;
                            exit_code;
                            signal;
                            truncated = false;
                            full_output_path = Some output_path;
                            shell_id = Some shell_id;
                            pid = Some pid;
                            wall_time_seconds =
                              Unix.gettimeofday () -. started;
                            output = text;
                            timeout = !bg_timed_out;
                          }
                        in
                        Some
                          ( Background_jobs.Completed,
                            String.concat "\n\n"
                              (to_model_content out timeout_ms) )
                      in
                      match Unix.waitpid [ Unix.WNOHANG ] pid with
                      | 0, _ -> None
                      | _, Unix.WEXITED code -> finish (Some code) None
                      | _, Unix.WSIGNALED signal ->
                          finish None (Some (signal_name signal))
                      | _, Unix.WSTOPPED _ -> None
                      | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
                          Some
                            ( Background_jobs.Completed,
                              fst
                                (truncate_file ~full_output_path:output_path
                                   output_path) ))
                    ())
           | None -> ());
          let wall = Unix.gettimeofday () -. started in
          let text =
            String.concat "\n"
              ([
                 Printf.sprintf "Command moved to the background (shell ID: %s)."
                   shell_id;
                 Printf.sprintf "PID: %d" pid;
                 Printf.sprintf "Output is streaming to: %s" output_path;
               ]
              @
              if timed_out then
                [
                  "";
                  Printf.sprintf
                    "The command did not finish within its timeout of %s seconds and was moved to the background. Do not start another copy while it is running."
                    (let seconds = float_of_int timeout_ms /. 1000. in
                     if Float.is_integer seconds then
                       string_of_int (int_of_float seconds)
                     else Printf.sprintf "%g" seconds);
                ]
              else [])
          in
          Ok
            {
              status = Running;
              exit_code = None;
              signal = None;
              truncated = false;
              full_output_path = Some output_path;
              shell_id = Some shell_id;
              pid = Some pid;
              wall_time_seconds = wall;
              output = text;
              timeout = false;
            }
        in
        if background then background_result false
        else
          let bg_flag =
            match session_id with
            | Some session_id ->
                Some
                  (Background_jobs.register_blocking ~session_id
                     ~id:shell_id ~type_:"shell" ~title:input.command)
            | None -> None
          in
          let deadline = started +. (float_of_int timeout_ms /. 1000.) in
          let rec wait () =
            match Unix.waitpid [ Unix.WNOHANG ] pid with
            | 0, _ ->
                if cancelled () then begin
                  kill_group Sys.sigterm;
                  let stop_deadline = Unix.gettimeofday () +. 0.5 in
                  let rec reap () =
                    match Unix.waitpid [ Unix.WNOHANG ] pid with
                    | 0, _ ->
                        if Unix.gettimeofday () >= stop_deadline then begin
                          kill_group Sys.sigkill;
                          ignore (Unix.waitpid [] pid)
                        end
                        else begin
                          Unix.sleepf 0.02;
                          reap ()
                        end
                    | _ -> ()
                    | exception Unix.Unix_error (Unix.ECHILD, _, _) -> ()
                  in
                  reap ();
                  `Interrupted
                end
                else if
                  match bg_flag with Some flag -> !flag | None -> false
                then `Backgrounded
                else if Unix.gettimeofday () >= deadline then `Timeout
                else begin
                  Unix.sleepf 0.02;
                  wait ()
                end
            | _, Unix.WEXITED code -> `Exited (Some code, None)
            | _, Unix.WSIGNALED signal ->
                `Exited (None, Some (signal_name signal))
            | _, Unix.WSTOPPED _ -> wait ()
          in
          let wait_result = wait () in
          Background_jobs.unregister_blocking shell_id;
          match wait_result with
          | `Backgrounded -> background_result false
          | `Interrupted ->
              let text, truncated =
                truncate_file ~full_output_path:output_path output_path
              in
              Error
                (Shell_result.interrupted
                   {
                     Shell_result.info =
                       {
                         id = shell_id;
                         status = "killed";
                         command = input.command;
                         cwd = workdir;
                         shell;
                         file = output_path;
                         exit = None;
                         signal = Some "SIGTERM";
                       };
                     capture =
                       Some
                         {
                           output = text;
                           truncated;
                           killed = Some "interrupted";
                         };
                   })
                  .message
          | `Timeout -> background_result true
          | `Exited (exit_code, signal) ->
              let wall = Unix.gettimeofday () -. started in
              let text, truncated =
                truncate_file ~full_output_path:output_path output_path
              in
              if not truncated then Sys.remove output_path;
              Ok
                {
                  status = Completed;
                  exit_code;
                  signal;
                  truncated;
                  full_output_path =
                    (if truncated then Some output_path else None);
                  shell_id = None;
                  pid = None;
                  wall_time_seconds = wall;
                  output = text;
                  timeout = false;
                }
