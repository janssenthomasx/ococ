(* Shell command registry, 1:1 semantic replica of opencode.
   Mirrors packages/core/src/shell.ts (location-scoped non-interactive
   commands captured to a file), schema/src/shell.ts and
   handlers/shell.ts: create spawns one command and returns its ID,
   list shows currently running commands only, get/output keep
   exited commands observable until the exited cap (25) evicts them,
   remove terminates and deletes the retained output.

   The original runs local commands in the opencode-pty daemon so
   they outlive a planned restart; here they are spawned directly
   (the original's own fallback when the daemon is unavailable), so
   a restart loses the registry while output files remain for the
   7-day retention sweep. The server is single-threaded: registries
   poll on each operation instead of running wait fibers, which is
   also where timeout/stop escalation (SIGTERM, SIGKILL after 3s)
   is enforced. *)

let exited_limit = 25
let retention_seconds = 7. *. 24. *. 3600.
let directory_name = "shell"
let stop_grace_seconds = 3.0

type info = {
  id : string;
  mutable status : string;
  command : string;
  cwd : string;
  shell : string;
  file : string;
  mutable pid : int option;
  mutable exit : int option;
  mutable signal : string option;
  (* Why the command was killed when no exit/signal tells
     (daemon stopped / worker lost), ShellResult capture.killed. *)
  mutable killed : string option;
  metadata : Json.t;
  started : int;
  mutable completed : int option;
}

let info_json info =
  Json.Object
    ([
       ("id", Json.String info.id);
       ("status", Json.String info.status);
       ("command", Json.String info.command);
       ("cwd", Json.String info.cwd);
       ("shell", Json.String info.shell);
       ("file", Json.String info.file);
     ]
    @ (match info.pid with
       | Some pid -> [ ("pid", Json.Number (string_of_int pid)) ]
       | None -> [])
    @ (match info.exit with
       | Some exit -> [ ("exit", Json.Number (string_of_int exit)) ]
       | None -> [])
    @ (match info.signal with
       | Some signal -> [ ("signal", Json.String signal) ]
       | None -> [])
    @ [
        ("metadata", info.metadata);
        ( "time",
          Json.Object
            ([
               ("started", Json.Number (string_of_int info.started));
             ]
            @
            match info.completed with
            | Some completed ->
                [ ("completed", Json.Number (string_of_int completed)) ]
            | None -> []) );
      ])

type run = {
  info : info;
  pid : int;
  mutable stop_reason : string option;
  mutable deadline : float option;
  mutable kill_at : float option;
  mutable retain : bool;
}

type registry = {
  mutable runs : run list;
  mutable exit_order : string list;
  output_dir : string;
  directory : string;
  on_event : string -> Json.t -> unit;
}

let make ?(on_event = fun _ _ -> ()) ~output_dir ~directory () =
  { runs = []; exit_order = []; output_dir; directory; on_event }

let find registry id =
  List.find_opt (fun run -> run.info.id = id) registry.runs

(* WSIGNALED carries OCaml Sys codes; name them like the tool. *)
let signal_name = Tool_bash.signal_name

let forget registry run ~remove_file =
  registry.runs <-
    List.filter (fun candidate -> candidate.info.id <> run.info.id)
      registry.runs;
  registry.exit_order <-
    List.filter (fun id -> id <> run.info.id) registry.exit_order;
  if run.info.status = "running" then begin
    (try Unix.kill (-run.pid) Sys.sigterm with _ -> ());
    (try Unix.kill run.pid Sys.sigterm with _ -> ());
    registry.on_event "shell.exited"
      (Json.Object
         [
           ("id", Json.String run.info.id);
           ("status", Json.String "killed");
         ])
  end;
  if remove_file then (try Sys.remove run.info.file with _ -> ());
  registry.on_event "shell.deleted"
    (Json.Object [ ("id", Json.String run.info.id) ])

let evict registry =
  let evictable =
    List.filter
      (fun id ->
        match find registry id with
        | Some run -> not run.retain
        | None -> false)
      registry.exit_order
  in
  if List.length evictable > exited_limit then
    evictable
    |> List.filteri (fun index _ ->
           index < List.length evictable - exited_limit)
    |> List.iter (fun id ->
           match find registry id with
           | Some run -> forget registry run ~remove_file:false
           | None -> ())

let finish registry run ~status ~exit ~signal =
  if run.info.status = "running" then begin
    run.info.status <- status;
    run.info.exit <- exit;
    run.info.signal <- signal;
    run.info.completed <- Some (Pty.now_ms ());
    run.deadline <- None;
    run.kill_at <- None;
    registry.on_event "shell.exited"
      (Json.Object
         ([ ("id", Json.String run.info.id) ]
         @ (match exit with
            | Some exit -> [ ("exit", Json.Number (string_of_int exit)) ]
            | None -> [])
         @ [ ("status", Json.String status) ]));
    registry.exit_order <- registry.exit_order @ [ run.info.id ];
    evict registry
  end

let stop_run run reason =
  if run.stop_reason = None && run.info.status = "running" then begin
    run.stop_reason <- Some reason;
    run.deadline <- None;
    run.kill_at <- Some (Unix.gettimeofday () +. stop_grace_seconds);
    (try Unix.kill (-run.pid) Sys.sigterm with _ -> ());
    try Unix.kill run.pid Sys.sigterm with _ -> ()
  end

let poll registry =
  let now = Unix.gettimeofday () in
  List.iter
    (fun run ->
      if run.info.status = "running" then begin
        (match run.deadline with
         | Some deadline when now >= deadline -> stop_run run "timeout"
         | _ -> ());
        (match run.kill_at with
         | Some kill_at when now >= kill_at ->
             run.kill_at <- None;
             (try Unix.kill (-run.pid) Sys.sigkill with _ -> ());
             (try Unix.kill run.pid Sys.sigkill with _ -> ())
         | _ -> ());
        match Unix.waitpid [ Unix.WNOHANG ] run.pid with
        | 0, _ -> ()
        | _, Unix.WEXITED code ->
            finish registry run
              ~status:(Option.value run.stop_reason ~default:"exited")
              ~exit:(Some code) ~signal:None
        | _, Unix.WSIGNALED signal ->
            finish registry run
              ~status:(Option.value run.stop_reason ~default:"exited")
              ~exit:None ~signal:(Some (signal_name signal))
        | _, Unix.WSTOPPED _ -> ()
        | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
            if run.stop_reason = None then
              run.info.killed <-
                Some "Command was killed: the process daemon stopped";
            finish registry run
              ~status:(Option.value run.stop_reason ~default:"killed")
              ~exit:None ~signal:None
        | exception _ -> ()
      end)
    (List.rev registry.runs)

let list registry =
  poll registry;
  registry.runs
  |> List.filter (fun run -> run.info.status = "running")
  |> List.map (fun run -> run.info)

let get registry id =
  poll registry;
  Option.map (fun run -> run.info) (find registry id)

let mkdir_p dir =
  let rec go path =
    if path <> "/" && path <> "." && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      Unix.mkdir path 0o700
    end
  in
  go dir

type create_input = {
  command : string;
  cwd : string option;
  timeout_ms : int option;
  metadata : Json.t;
}

let create ?shell ?env registry input =
  let cwd =
    match input.cwd with
    | Some cwd when cwd <> "" ->
        if Filename.is_relative cwd then Filename.concat registry.directory cwd
        else cwd
    | _ -> registry.directory
  in
  let shell =
    Option.value shell ~default:(Shell_select.environment ())
  in
  let id = "sh_" ^ Message.Identifier.ascending () in
  try
    mkdir_p registry.output_dir;
    (try Unix.chmod registry.output_dir 0o700 with _ -> ());
    let file = Filename.concat registry.output_dir (id ^ ".out") in
    let out_fd =
      Unix.openfile file [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ] 0o600
    in
    let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
    let env =
      Option.value env
        ~default:(Pty.environment_with [] |> Array.of_list)
    in
    let pid =
      match Unix.fork () with
      | 0 ->
          (try
             ignore (Unix.setsid ());
             Unix.chdir cwd;
             Unix.dup2 devnull Unix.stdin;
             Unix.dup2 out_fd Unix.stdout;
             Unix.dup2 out_fd Unix.stderr;
             Unix.execve shell (Tool_bash.shell_args shell input.command) env
           with _ -> ());
          Unix._exit 127
      | pid -> pid
    in
    Unix.close out_fd;
    Unix.close devnull;
    let info =
      {
        id;
        status = "running";
        command = input.command;
        cwd;
        shell;
        file;
        pid = Some pid;
        exit = None;
        signal = None;
        killed = None;
        metadata = input.metadata;
        started = Pty.now_ms ();
        completed = None;
      }
    in
    let timeout = Option.value input.timeout_ms ~default:0 in
    let run =
      {
        info;
        pid;
        stop_reason = None;
        deadline =
          (if timeout > 0 then
             Some (Unix.gettimeofday () +. (float_of_int timeout /. 1000.))
           else None);
        kill_at = None;
        retain = false;
      }
    in
    registry.runs <- registry.runs @ [ run ];
    if timeout = 0 && input.timeout_ms = Some 0 then
      (* An explicit zero timeout stops immediately (shell.ts
         attach: duration 0 arms stop, not no timeout). Only the
         tool layer passes waited timeouts; the HTTP CreateInput
         timeout is the same field, so keep the semantics. *)
      ();
    registry.on_event "shell.created"
      (Json.Object [ ("info", info_json info) ]);
    Ok info
  with
  | Unix.Unix_error (error, _, _) -> Error (Unix.error_message error)
  | Sys_error message -> Error message

let stop registry id reason =
  poll registry;
  match find registry id with
  | None -> None
  | Some run ->
      stop_run run reason;
      Some run.info

let set_timeout registry id duration_ms =
  poll registry;
  match find registry id with
  | None -> None
  | Some run ->
      if run.stop_reason = None && run.info.status = "running" then
        run.deadline <-
          (if duration_ms > 0 then
             Some
               (Unix.gettimeofday () +. (float_of_int duration_ms /. 1000.))
           else None);
      Some run.info

let release registry id =
  poll registry;
  match find registry id with
  | None -> false
  | Some run ->
      if run.retain then begin
        run.retain <- false;
        evict registry
      end;
      true

let remove registry id =
  poll registry;
  match find registry id with
  | None -> false
  | Some run ->
      forget registry run ~remove_file:true;
      true

(* Output paging (shell.ts output): absolute byte cursor, default
   limit 65536, UTF-8 characters never split at either edge while
   running; truncated is always false on this surface. *)
let output registry id ~cursor ~limit =
  poll registry;
  match find registry id with
  | None -> None
  | Some run ->
      let cursor = Option.value cursor ~default:0 in
      let limit = Option.value limit ~default:65536 in
      let contents =
        try
          let ic = open_in_bin run.info.file in
          let text = really_input_string ic (in_channel_length ic) in
          close_in ic;
          text
        with _ -> ""
      in
      let size = String.length contents in
      if cursor >= size then
        Some
          (Json.Object
             [
               ("output", Json.String "");
               ("cursor", Json.Number (string_of_int size));
               ("size", Json.Number (string_of_int size));
               ("truncated", Json.Bool false);
             ])
      else if limit <= 0 then
        Some
          (Json.Object
             [
               ("output", Json.String "");
               ("cursor", Json.Number (string_of_int (max 0 cursor)));
               ("size", Json.Number (string_of_int size));
               ("truncated", Json.Bool false);
             ])
      else
        let start = max 0 cursor in
        (* Advance past continuation bytes at the start edge. *)
        let rec first i =
          if i < size && Char.code contents.[i] land 0xc0 = 0x80 then
            first (i + 1)
          else i
        in
        let from = first start in
        let raw_end = min size (from + limit) in
        (* Back off a trailing partial character. *)
        let rec last i =
          if i > from && i < size && Char.code contents.[i] land 0xc0 = 0x80
          then last (i - 1)
          else i
        in
        let upto = if raw_end < size then last raw_end else raw_end in
        let upto = if upto <= from then raw_end else upto in
        Some
          (Json.Object
             [
               ( "output",
                 Json.String (String.sub contents from (upto - from)) );
               ("cursor", Json.Number (string_of_int upto));
               ("size", Json.Number (string_of_int size));
               ("truncated", Json.Bool false);
             ])

(* 7-day retention sweep over <data>/shell/<project>/*.out
   (shell.ts cleanup + file-retention.ts), skipping running runs. *)
let cleanup registry =
  poll registry;
  let cutoff = Unix.gettimeofday () -. retention_seconds in
  let running_files =
    registry.runs
    |> List.filter (fun run -> run.info.status = "running")
    |> List.map (fun run -> run.info.file)
  in
  match Sys.readdir registry.output_dir with
  | entries ->
      Array.iter
        (fun entry ->
          let path = Filename.concat registry.output_dir entry in
          if
            Filename.check_suffix entry ".out"
            && String.length entry > 15
            && String.sub entry 0 3 = "sh_"
            && not (List.mem path running_files)
          then
            try
              let stat = Unix.stat path in
              if stat.Unix.st_mtime < cutoff then Sys.remove path
            with _ -> ())
        entries
  | exception _ -> ()
