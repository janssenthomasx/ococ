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

(* Code Mode: timeout stops the command, never backgrounds it. *)
let codemode_timeout_ms = 10 * 60 * 1_000

let codemode_max_timeout_ms = 2 * 60 * 60 * 1_000

(* schema/shell-persistent.ts wording. *)
let persistent_marker =
  "Set persistent: true only when someone will use the process after you finish your task; a process started only to help you complete the task is not persistent."

let persistent_cleanup =
  "Before your final message, stop any background process you started that nobody needs after you finish."

let persistent_automation_error =
  "Persistent shells cannot be started inside automations."

let max_lines = 2_000

let max_bytes = 50 * 1024

let os_name =
  match Sys.os_type with
  | "Win32" | "Cygwin" -> "Windows"
  | _ -> (
      match Shell_select.platform with
      | Shell_select.Darwin -> "macOS"
      | Shell_select.Win32 -> "Windows"
      | Shell_select.Unix -> "Linux")

let description ?shell ?(persistent = false) () =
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
      ]
    @ (if persistent then [ persistent_cleanup ] else [])
    @ [
        "The current session ID is available in the OPENCODE_SESSION_ID environment variable.";
      ])

(* shell.ts description(shell, codeMode=true): no background
   wording; commands run until they exit (codemode_shell_timeout
   variant says a timed-out command is stopped and throws). *)
let codemode_description ?shell ?(timeout = false) ?(persistent = false) () =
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
      ]
    @ (if persistent then [ persistent_cleanup ] else [])
    @ [
        "The current session ID is available in the OPENCODE_SESSION_ID environment variable.";
      ])

let background_parameter ?(wait = false) () =
  if wait then
    "Run the command in the background and return immediately (useful for dev servers and long-running builds). You do not need to use '&' at the end of the command when using this parameter. You will be notified when it completes; call `wait` if you need the result before continuing. Don't poll for completion."
  else
    "Run the command in the background and return immediately (useful for dev servers and long-running builds). You do not need to use '&' at the end of the command when using this parameter. You will be notified when it completes. DO NOT poll for completion."

let background_instruction_text =
  "You will be notified automatically when the command finishes. The notification will include the command's output. Unless the user explicitly asks otherwise, DO NOT poll for completion, even if you need the final result to continue. Repeatedly sleeping and reading or searching the output file is polling, not useful work. You may read the current output if it lets you do useful work now, but do not repeatedly check it while waiting for the command to finish. Keep working on anything that does not depend on the result. If you have nothing else to do, end your response; you will be resumed automatically when the command finishes."

let background_instruction ?(wait = false) () =
  if wait then
    "You will be notified when the command finishes, with its output. Keep working on anything that doesn't depend on it, and call `wait` when you have nothing else to do. Don't poll, sleep, or re-read its output while waiting."
  else background_instruction_text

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
  (* The workdir target resolves through FileAccess like the file
     tools (shell.ts resolve + ShellPermissions): internal is the
     session cwd or the project worktree, and a workdir symlink
     landing outside asks external_directory.  Command operands
     keep the original's lexical directory analysis below. *)
  let external_req =
    let target =
      Tool_read.resolve_target ~cwd ~kind:File_access.Directory workdir
    in
    match target.external_directory with
    | None -> []
    | Some external_ ->
        [
          {
            action = "external_directory";
            resources = [ external_.resource ];
            save =
              Some
                [ Option.value external_.save ~default:external_.resource ];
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

(* ---------- shell selection (shell/select.ts) ---------- *)

let shell_name path = Shell_select.name path

(* The shell tool resolves with priority "compat": fish/nu (deny in
   META) fall back, any other shell -- including a custom one the
   table does not name -- is compatible. *)
let select_shell () =
  let shell = Shell_select.environment ~compatible_only:true () in
  try Unix.realpath shell with _ -> shell

let shell_args shell command =
  Array.of_list (shell :: Shell_select.args shell command)

(* ---------- environment (shell.ts create + tool before hook) ---------- *)

(* The rg the grep/glob tools use, if already installed; the shell
   never downloads it (ripgrep/binary.ts [installed]). *)
let installed_rg () =
  let bin = (Global_paths.current ()).bin in
  match Which_util.which ~bin "rg" with
  | Some _ as found -> found
  | None -> (
      match Sys.getenv_opt "OPENCODE_RIPGREP_PATH" with
      | Some path when path <> "" && Sys.file_exists path -> Some path
      | _ -> Deps.downloaded_rg bin)

(* One environment for direct and Code Mode commands alike:
   TERM/OPENCODE_TERMINAL from Shell.create, AGENT/OPENCODE/
   AI_AGENT/OPENCODE_SESSION_ID and the rg PATH append from the
   shell tool's before hook. [extra_env] (env-secret injection)
   applies last, as plugin hooks run before the tool's own. *)
let shell_environment ?session_id ?(extra_env = []) () =
  let base =
    Unix.environment () |> Array.to_list
    |> List.filter_map (fun entry ->
           match String.index_opt entry '=' with
           | Some i ->
               Some
                 ( String.sub entry 0 i,
                   String.sub entry (i + 1) (String.length entry - i - 1) )
           | None -> None)
  in
  let set key value env =
    (key, value) :: List.filter (fun (k, _) -> k <> key) env
  in
  let env =
    base
    |> List.fold_left (fun env (k, v) -> set k v env) []
    |> set "TERM" "xterm-256color"
    |> set "OPENCODE_TERMINAL" "1"
    |> set "AGENT" "1" |> set "OPENCODE" "1"
    |> (fun env ->
         if List.mem_assoc "AI_AGENT" env then env
         else set "AI_AGENT" "opencode" env)
    |> (fun env ->
         match session_id with
         | Some id -> set "OPENCODE_SESSION_ID" id env
         | None -> env)
    |> (fun env ->
         match installed_rg () with
         | None -> env
         | Some rg ->
             (* Appended, so an rg already on PATH still wins. *)
             let key =
               match
                 List.find_opt
                   (fun (k, _) -> String.uppercase_ascii k = "PATH")
                   env
               with
               | Some (k, _) -> k
               | None -> "PATH"
             in
             let current =
               Option.value (List.assoc_opt key env) ~default:""
             in
             let dir = Filename.dirname rg in
             set key
               (if current = "" then dir else current ^ ":" ^ dir)
               env)
    |> fun env ->
    List.fold_left (fun env (k, v) -> set k v env) env extra_env
  in
  Array.of_list (List.map (fun (k, v) -> k ^ "=" ^ v) env)

(* ---------- UTF-8 replacement (Buffer.toString "utf8") ---------- *)

(* Invalid sequences become U+FFFD, one per maximal subpart: a
   truncated valid prefix at the end is one replacement, stray
   continuation bytes one each. *)
let utf8_lossy text =
  let n = String.length text in
  let byte i = Char.code text.[i] in
  let buf = Buffer.create n in
  let replacement = "\xef\xbf\xbd" in
  let rec go i =
    if i < n then begin
      let c = byte i in
      if c < 0x80 then begin
        Buffer.add_char buf text.[i];
        go (i + 1)
      end
      else
        let need, lo, hi =
          if c >= 0xC2 && c <= 0xDF then (2, 0x80, 0xBF)
          else if c = 0xE0 then (3, 0xA0, 0xBF)
          else if c >= 0xE1 && c <= 0xEC then (3, 0x80, 0xBF)
          else if c = 0xED then (3, 0x80, 0x9F)
          else if c >= 0xEE && c <= 0xEF then (3, 0x80, 0xBF)
          else if c = 0xF0 then (4, 0x90, 0xBF)
          else if c >= 0xF1 && c <= 0xF3 then (4, 0x80, 0xBF)
          else if c = 0xF4 then (4, 0x80, 0x8F)
          else (0, 0, 0)
        in
        if need = 0 then begin
          Buffer.add_string buf replacement;
          go (i + 1)
        end
        else
          (* Longest valid prefix of the sequence. *)
          let rec prefix j =
            if j >= need then need
            else if i + j >= n then j
            else
              let b = byte (i + j) in
              let ok =
                if j = 1 then b >= lo && b <= hi
                else b >= 0x80 && b <= 0xBF
              in
              if ok then prefix (j + 1) else j
          in
          let valid = prefix 1 in
          if valid = need then begin
            Buffer.add_substring buf text i need;
            go (i + need)
          end
          else begin
            Buffer.add_string buf replacement;
            go (i + max 1 valid)
          end
    end
  in
  go 0;
  Buffer.contents buf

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

(* shell.ts splitCharacter: a whole character crossing [cut] in
   [bytes], as (start, end option); a valid prefix at a live EOF
   has no end yet. *)
let split_character bytes cut running =
  let len = String.length bytes in
  let rec go start =
    if start < max 0 (cut - 3) then None
    else
      let lead = Char.code bytes.[start] in
      if lead land 0xC0 = 0x80 then go (start - 1)
      else if lead < 0xC2 || lead > 0xF4 then None
      else
        let finish =
          start + if lead < 0xE0 then 2 else if lead < 0xF0 then 3 else 4
        in
        if finish <= cut then None
        else if finish <= len then
          let slice = String.sub bytes start (finish - start) in
          if utf8_lossy slice = slice then Some (start, Some finish)
          else None
        else if
          running
          && utf8_lossy (String.sub bytes start (len - start))
             = "\xef\xbf\xbd"
          (* a lone truncated prefix decodes to one replacement;
             anything else here is already invalid *)
          && len - start < finish - start
        then Some (start, None)
        else None
  in
  if cut <= 0 then None else go (cut - 1)

(* shell.ts startEnd: where the kept start ends -- after its first
   [count] lines, within [limit] bytes. A longer start ends after
   a line break, or a whole character when that would drop more
   than half of it. [tail_start] is where the kept end can start. *)
let start_end bytes ~limit ~count ~whole ~tail_start =
  let bound = min limit (String.length bytes) in
  if bound <= 0 then 0
  else
    let rec lines end_ line =
      if line >= count then end_
      else
        match String.index_from_opt bytes end_ '\n' with
        | Some next when next < bound -> lines (next + 1) (line + 1)
        | _ ->
            if whole then bound
            else if
              bound < String.length bytes
              && bytes.[bound] = '\n' && bound + 1 < tail_start
            then bound + 1
            else
              let line_end =
                (match String.rindex_from_opt bytes (bound - 1) '\n' with
                 | Some i -> i
                 | None -> -1)
                + 1
              in
              if line_end > bound / 2 then line_end
              else if
                bound < String.length bytes
                && bytes.[bound - 1] = '\r' && bytes.[bound] = '\n'
              then bound - 1
              else
                match split_character bytes bound false with
                | Some (start, _) -> start
                | None -> bound
    in
    lines 0 0

(* shell.ts endStart: where the kept end starts, at [from] or
   later in [bytes]: before its last [count] lines. *)
let end_start bytes ~from ~count =
  let len = String.length bytes in
  let min_from = min (max 0 from) len in
  if count = 0 || min_from >= len then len
  else
    let start0 = len - if bytes.[len - 1] = '\n' then 1 else 0 in
    let rec lines start line =
      if line >= count then start + 1
      else
        let previous =
          if start > 0 then
            Option.value (String.rindex_from_opt bytes (start - 1) '\n')
              ~default:(-1)
          else -1
        in
        if previous < min_from - 1 then
          if min_from = 0 || bytes.[min_from - 1] = '\n' then min_from
          else
            let line_start =
              (match String.index_from_opt bytes min_from '\n' with
               | Some i -> i
               | None -> -1)
              + 1
            in
            if
              line_start > 0 && line_start < len
              && line_start - min_from < (len - min_from) / 2
            then line_start
            else
              match split_character bytes min_from false with
              | Some (_, Some finish) -> finish
              | _ -> min_from
        else lines previous (line + 1)
    in
    lines start0 0

(* shell.ts keepEnds + cutNote + the \n\n join (each part's one
   trailing line break stripped, empty parts dropped). [head]
   holds the first bytes (budget + up to 3), [tail] the last ones
   from [tail_from]; [total] is the whole line count. *)
let keep_ends ~full_output_path ~size ~total ~head ~tail ~tail_from
    ~max_bytes ~max_lines =
  let head_size = min size ((max_bytes + 1) / 2) in
  let tail_start = max 0 (size - (max_bytes / 2)) in
  let start_len =
    start_end head ~limit:head_size ~count:((max_lines + 1) / 2)
      ~whole:(head_size = size) ~tail_start
  in
  let from =
    end_start tail ~from:(tail_start - tail_from) ~count:(max_lines / 2)
  in
  let start_text = String.sub head 0 start_len in
  let end_text = String.sub tail from (String.length tail - from) in
  let end_cuts_line =
    end_text <> "" && tail_from + from > 0 && tail.[from - 1] <> '\n'
  in
  let cut = max 0 (size - start_len - String.length end_text) in
  let note =
    let first = count_newlines start_text + 1 in
    let end_lines = line_count end_text in
    let last = total - end_lines + if end_cuts_line then 1 else 0 in
    let partly =
      (start_text <> "" && start_text.[String.length start_text - 1] <> '\n')
      || end_cuts_line
    in
    let range =
      if first = last then Printf.sprintf "line %d" first
      else Printf.sprintf "lines %d-%d" first last
    in
    Printf.sprintf "[%s%s of %d cut (%s); full output saved to %s]"
      (if partly then "part of " else "")
      range total (format_size cut) full_output_path
  in
  let strip part =
    let len = String.length part in
    if len >= 2 && String.sub part (len - 2) 2 = "\r\n" then
      String.sub part 0 (len - 2)
    else if len >= 1 && part.[len - 1] = '\n' then String.sub part 0 (len - 1)
    else part
  in
  [ utf8_lossy start_text; note; utf8_lossy end_text ]
  |> List.filter (fun part -> part <> "")
  |> List.map strip |> String.concat "\n\n"

let truncate_output ?(max_lines = max_lines) ?(max_bytes = max_bytes)
    ~full_output_path text =
  let size = String.length text in
  let total = line_count text in
  if size <= max_bytes && total <= max_lines then (utf8_lossy text, false)
  else
    let tail_from = max 0 (size - (max_bytes / 2) - 3) in
    let head = String.sub text 0 (min size (((max_bytes + 1) / 2) + 3)) in
    let tail = String.sub text tail_from (size - tail_from) in
    ( keep_ends ~full_output_path ~size ~total ~head ~tail ~tail_from
        ~max_bytes ~max_lines,
      true )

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

let truncate_file ?(max_lines = max_lines) ?(max_bytes = max_bytes) ~full_output_path path =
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
        (* Count lines in fixed-size chunks, bounded to the size
           snapshot: a daemon the command left behind may keep
           appending to the output file after the shell exited,
           and chasing its writes here would never reach EOF --
           the tool call (and turn) hangs in Thinking. *)
        let chunk = Bytes.create 65536 in
        let rec count_loop count last remaining =
          if remaining <= 0 then
            if last = -1 then 0
            else count + if last = Char.code '\n' then 0 else 1
          else
            let read =
              Unix.read fd chunk 0 (min remaining (Bytes.length chunk))
            in
            if read = 0 then
              if last = -1 then 0
              else count + if last = Char.code '\n' then 0 else 1
            else begin
              let count = ref count in
              for i = 0 to read - 1 do
                if Bytes.get chunk i = '\n' then incr count
              done;
              count_loop !count
                (Char.code (Bytes.get chunk (read - 1)))
                (remaining - read)
            end
        in
        let total = count_loop 0 (-1) size in
        if size <= max_bytes && total <= max_lines then
          (utf8_lossy (read_range fd 0 size), false)
        else
          let tail_from = max 0 (size - (max_bytes / 2) - 3) in
          let head =
            read_range fd 0 (min size (((max_bytes + 1) / 2) + 3))
          in
          let tail = read_range fd tail_from (size - tail_from) in
          ( keep_ends ~full_output_path ~size ~total ~head ~tail ~tail_from
              ~max_bytes ~max_lines,
            true ))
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
      (Sys.sigpoll, "SIGPOLL"); (Sys.sigsys, "SIGSYS");
      
    ]
  in
  match List.assoc_opt signal table with
  | Some name -> name
  | None when signal > 0 ->
      (* An OS signal OCaml has no Sys code for arrives as its
         positive number; name it from the Linux table. *)
      let names =
        [
          "SIGHUP"; "SIGINT"; "SIGQUIT"; "SIGILL"; "SIGTRAP"; "SIGABRT";
          "SIGBUS"; "SIGFPE"; "SIGKILL"; "SIGUSR1"; "SIGSEGV"; "SIGUSR2";
          "SIGPIPE"; "SIGALRM"; "SIGTERM"; "SIGSTKFLT"; "SIGCHLD";
          "SIGCONT"; "SIGSTOP"; "SIGTSTP"; "SIGTTIN"; "SIGTTOU"; "SIGURG";
          "SIGXCPU"; "SIGXFSZ"; "SIGVTALRM"; "SIGPROF"; "SIGWINCH";
          "SIGIO"; "SIGPWR"; "SIGSYS";
        ]
      in
      (match List.nth_opt names (signal - 1) with
       | Some name -> name
       | None -> Printf.sprintf "SIG%d" signal)
  | None -> Printf.sprintf "SIG%d" (-signal)

let no_output exit_code =
  if exit_code = Some 0 then "(no output, exit code 0)" else "(no output)"

(* ShellResult.notice: killed wins, a timeout names its seconds
   (when known) and the 128+signal exit code, an unknown signal
   reads "unknown". *)
let notice ?killed (output : output) timeout_ms =
  Shell_result.notice ~timeout_ms
    {
      Shell_result.output = output.output;
      truncated = output.truncated;
      exit = output.exit_code;
      signal = output.signal;
      timeout = output.timeout;
      killed;
    }

let to_model_content ?(wait = false) ?killed (output : output) timeout_ms =
  match output.status with
  | Running -> [ output.output; background_instruction ~wait () ]
  | Completed ->
      let text =
        if output.output = "" then no_output output.exit_code else output.output
      in
      text
      :: (match notice ?killed output timeout_ms with
          | Some n -> [ n ]
          | None -> [])

let shell_id_counter = Atomic.make 0

let shell_id_of_pid pid =
  let counter = Atomic.fetch_and_add shell_id_counter 1 in
  Printf.sprintf "sh_%012x"
    ((pid land 0xffffff) lsl 24 lor (counter land 0xffffff))

(* shell.ts timedOut: the error a Code Mode or automation call
   throws once its timeout stopped the command. *)
let timed_out_message ~command ~timeout ~output ~full_output_path
    ~capped =
  let line =
    match String.split_on_char '\n' (String.trim command) with
    | first :: _ -> first
    | [] -> ""
  in
  let shown =
    if Shell_result.utf16_length line > 80 then
      Tui_util.utf8_prefix line 80 ^ "\xe2\x80\xa6"
    else line
  in
  String.concat "\n\n"
    ([
       (if not capped then
          Printf.sprintf
            "`%s` was stopped at its %d-second timeout. If it needs longer, pass a larger timeout."
            shown (timeout / 1000)
        else if timeout >= codemode_max_timeout_ms then
          Printf.sprintf "`%s` was stopped at its %d-second timeout, the maximum."
            shown (timeout / 1000)
        else
          Printf.sprintf
            "`%s` was stopped at its %d-second timeout. If it needs longer, pass a larger timeout (max %d)."
            shown (timeout / 1000) codemode_max_timeout_ms);
       (if output <> "" then
          "Output so far:\n"
          ^ (if output.[String.length output - 1] = '\n' then
               String.sub output 0 (String.length output - 1)
             else output)
        else "It printed nothing.");
     ]
    @
    match full_output_path with
    | Some path -> [ "Full output: " ^ path ]
    | None -> [])

let execute ~authorize ~cwd ?session_id ?(extra_env = []) ?shell
    ?(has_shell_deny = false) ?(persistent = false)
    ?(subagent_join = false) ?(automation = false) ?(codemode = false)
    ?(codemode_timeout = false) ?(wait = false)
    ?max_lines ?max_bytes
    ?(on_interrupted = fun _ -> ())
    ?(cancelled = fun () -> false) (input : input) =
  if subagent_join && automation && persistent then
    Error persistent_automation_error
  else begin
  ignore wait;
  let persistent = subagent_join && persistent in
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
        (* Code Mode input has no background parameter; persistent
           implies background on both surfaces. *)
        let background =
          persistent
          || ((not codemode)
              && Option.value input.background ~default:false)
        in
        (* A background or Code Mode timeout stops the command; a
           direct foreground timeout moves it to the background.
           Persistent shells have no timeout. *)
        let stops = background || codemode || automation in
        let timeout_ms =
          if persistent then 0
          else if codemode && codemode_timeout then
            min
              (match input.timeout with
               | Some t when t > 0 -> t
               | _ -> codemode_timeout_ms)
              codemode_max_timeout_ms
          else if stops then Option.value input.timeout ~default:0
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
        let env = shell_environment ?session_id ~extra_env () in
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
        let argv = shell_args shell input.command in
        let pid =
          let err_read, err_write = Unix.pipe ~cloexec:true () in
          match Unix.fork () with
          | 0 ->
              (* Multithreaded fork: the child must not allocate
                 (Printf/concat can deadlock on a malloc/GC lock
                 another thread held at fork, wedging the parent
                 on the error pipe forever -- esc cannot rescue
                 it). Only syscalls and literal writes here. *)
              Unix.close err_read;
              (try
                 ignore (Unix.setsid ());
                 Unix.chdir workdir;
                 Unix.dup2 devnull Unix.stdin;
                 Unix.dup2 fd Unix.stdout;
                 Unix.dup2 fd Unix.stderr;
                 Unix.execve shell argv env
               with Unix.Unix_error (error, _, _) ->
                 let message =
                   match error with
                   | Unix.ENOENT -> "ENOENT\texecve\t"
                   | Unix.EACCES -> "EACCES\texecve\t"
                   | Unix.ENOTDIR -> "ENOTDIR\tchdir\t"
                   | Unix.EPERM -> "EPERM\texecve\t"
                   | _ -> "EIO\texecve\t"
                 in
                 ignore
                   (Unix.write err_write
                      (Bytes.unsafe_of_string message) 0
                      (String.length message)));
              Unix._exit 127
          | pid ->
              Unix.close err_write;
              (* Bounded wait for the exec report: a wedged child
                 must surface as an error, never hang the tool
                 call (and with it the whole turn). *)
              let report =
                let buf = Bytes.create 512 in
                let deadline = Unix.gettimeofday () +. 10.0 in
                let rec read_all acc =
                  let remaining = deadline -. Unix.gettimeofday () in
                  if remaining <= 0. || cancelled () then begin
                    (try Unix.kill (-pid) Sys.sigkill with _ -> ());
                    (try Unix.kill pid Sys.sigkill with _ -> ());
                    "EIO\texecve\tspawn timed out"
                  end
                  else
                    match
                      Unix.select [ err_read ] [] []
                        (min remaining 0.1)
                    with
                    | [], _, _ -> read_all acc
                    | _ -> (
                        match
                          Unix.read err_read buf 0 (Bytes.length buf)
                        with
                        | 0 -> acc
                        | n ->
                            read_all (acc ^ Bytes.sub_string buf 0 n)
                        | exception Unix.Unix_error (Unix.EINTR, _, _) ->
                            read_all acc)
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
               let notice_metadata = ref [] in
               Background_jobs.watch
                 (Background_jobs.register ~session_id ~notice_metadata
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
                        let text, truncated =
                          truncate_file ?max_lines ?max_bytes
                            ~full_output_path:output_path output_path
                        in
                        let out : output =
                          {
                            status = Completed;
                            exit_code;
                            signal;
                            truncated;
                            full_output_path = Some output_path;
                            shell_id = Some shell_id;
                            pid = Some pid;
                            wall_time_seconds =
                              Unix.gettimeofday () -. started;
                            output = text;
                            timeout = !bg_timed_out;
                          }
                        in
                        notice_metadata :=
                          Shell_result.metadata
                            {
                              Shell_result.output = text;
                              truncated;
                              exit = exit_code;
                              signal;
                              timeout = !bg_timed_out;
                              killed = None;
                            }
                          @ Shell_result.background_metadata
                              {
                                Shell_result.output = text;
                                truncated;
                                exit = exit_code;
                                signal;
                                timeout = !bg_timed_out;
                                killed = None;
                              };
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
                          let text, truncated =
                            truncate_file ?max_lines ?max_bytes
                              ~full_output_path:output_path output_path
                          in
                          notice_metadata :=
                            [ ("truncated", Json.Bool truncated) ];
                          Some (Background_jobs.Completed, text))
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
                else if timeout_ms > 0 && Unix.gettimeofday () >= deadline
                then `Timeout
                else begin
                  Unix.sleepf 0.02;
                  wait ()
                end
            | _, Unix.WEXITED code -> `Exited (Some code, None)
            | _, Unix.WSIGNALED signal ->
                `Exited (None, Some (signal_name signal))
            | _, Unix.WSTOPPED _ ->
                Unix.sleepf 0.02;
                wait ()
            | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
                (* Already reaped elsewhere (concurrent poll /
                   SIGCHLD): settle instead of raising into the
                   turn, which left it stuck in Thinking. *)
                `Exited (None, None)
          in
          let wait_result = wait () in
          Background_jobs.unregister_blocking shell_id;
          match wait_result with
          | `Backgrounded -> background_result false
          | `Interrupted ->
              let text, truncated =
                truncate_file ?max_lines ?max_bytes
                  ~full_output_path:output_path output_path
              in
              let stopped =
                Shell_result.interrupted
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
                   }
              in
              on_interrupted
                [
                  ("interrupted", Message.Bool true);
                  ("truncated", Message.Bool truncated);
                  ("shellID", Message.String shell_id);
                  ("notice", Message.String stopped.notice);
                ];
              Error stopped.message
          | `Timeout ->
              if not stops then background_result true
              else begin
                (* A stopping timeout kills the command (SIGTERM,
                   SIGKILL after the grace) and settles with the
                   output so far. *)
                kill_group Sys.sigterm;
                let stop_deadline = Unix.gettimeofday () +. 3.0 in
                let rec reap () =
                  match Unix.waitpid [ Unix.WNOHANG ] pid with
                  | 0, _ ->
                      if Unix.gettimeofday () >= stop_deadline then begin
                        kill_group Sys.sigkill;
                        match Unix.waitpid [] pid with
                        | _, Unix.WEXITED code -> (Some code, None)
                        | _, Unix.WSIGNALED signal ->
                            (None, Some (signal_name signal))
                        | _ -> (None, Some "SIGKILL")
                      end
                      else begin
                        Unix.sleepf 0.02;
                        reap ()
                      end
                  | _, Unix.WEXITED code -> (Some code, None)
                  | _, Unix.WSIGNALED signal ->
                      (None, Some (signal_name signal))
                  | _, Unix.WSTOPPED _ -> reap ()
                  | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
                      (None, Some "SIGTERM")
                in
                let exit_code, signal = reap () in
                let text, truncated =
                  truncate_file ?max_lines ?max_bytes
                    ~full_output_path:output_path output_path
                in
                if codemode || automation then
                  Error
                    (timed_out_message ~command:input.command
                       ~timeout:timeout_ms ~output:text
                       ~full_output_path:
                         (if truncated then Some output_path else None)
                       ~capped:(codemode && codemode_timeout))
                else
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
                      wall_time_seconds = Unix.gettimeofday () -. started;
                      output = text;
                      timeout = true;
                    }
              end
          | `Exited (exit_code, signal) ->
              let wall = Unix.gettimeofday () -. started in
              let text, truncated =
                truncate_file ?max_lines ?max_bytes
                  ~full_output_path:output_path output_path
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
  end
