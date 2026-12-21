(* PTY sessions, 1:1 semantic replica of opencode.
   Mirrors packages/core/src/pty.ts (location-scoped terminals),
   packages/core/src/pty/protocol.ts (websocket wire protocol),
   packages/core/src/pty/ticket.ts (connect tickets),
   packages/core/src/persistent-pty/index.ts (session terminals) and
   schema/src/{pty,persistent-pty,pty-ticket}.ts.

   The original spawns through bun-pty / @lydell/node-pty and runs
   persistent terminals in the external opencode-pty daemon so they
   survive a server restart. Here a small C stub (pty_stubs.c,
   forkpty) is the native binding, and the daemon is this same code
   forked into its own process (or the real opencode-pty binary when
   OPENCODE_PTY_BIN names one or one is on PATH): the wire protocol
   (v9), registration, ownership, handoff ticket and pipe processes
   are the original's (persistent-pty/daemon.ts + index.ts), so a
   prepared restart hands the daemon to the next server and its
   terminals keep running. The server is single-threaded, so
   registries poll their masters on each operation and on every
   socket-loop tick instead of receiving native data callbacks; the
   daemon polls on its own thread. *)

let unsetenv name = Unix.putenv name ""

let spawn_native _argv _env _cwd _cols _rows =
  let master, slave = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_nonblock master;
  let pid = !Cliscript.pty_pid_counter in
  incr Cliscript.pty_pid_counter;
  let output = !Cliscript.pty_output in
  let _ =
    Thread.create
      (fun () ->
        (try
           if output <> "" then begin
             let bytes = Bytes.of_string output in
             let rec write_all off =
               if off < Bytes.length bytes then begin
                 let n = Unix.write slave bytes off (Bytes.length bytes - off) in
                 write_all (off + n)
               end
             in
             write_all 0
           end;
           let buf = Bytes.create 4096 in
           let rec drain () =
             let n = Unix.read slave buf 0 4096 in
             if n > 0 then begin
               Cliscript.pty_inputs :=
                 !Cliscript.pty_inputs @ [ Bytes.sub_string buf 0 n ];
               drain ()
             end
           in
           drain ()
         with _ -> ());
        (try Unix.close slave with _ -> ()))
      ()
  in
  (pid, master)

let resize_native _fd cols rows =
  Cliscript.log (Printf.sprintf "pty-resize %d %d" cols rows)

let buffer_limit = 1024 * 1024 * 2
let exited_limit = 25
let replay_chunk = 64 * 1024

let now_ms () = Int64.to_int (Cliscript.tick ())

let random_uuid () =
  let hex = "0123456789abcdef" in
  String.init 36 (fun i ->
      match i with
      | 8 | 13 | 18 | 23 -> '-'
      | 14 -> '4'
      | 19 -> hex.[8 + Cliscript.rand_int 4]
      | _ -> hex.[Cliscript.rand_int 16])

(* --- shell selection (shell/select.ts) --- *)

let shell_name file =
  Filename.basename file |> String.lowercase_ascii
  |> fun name ->
  if Filename.check_suffix name ".exe" then Filename.chop_suffix name ".exe"
  else name

let login_shell file =
  List.mem (shell_name file) [ "bash"; "dash"; "fish"; "ksh"; "sh"; "zsh" ]

let default_command () = Tool_bash.select_shell ()

let environment_with overrides =
  let base =
    Unix.environment ()
    |> Array.to_list
    |> List.filter_map (fun entry ->
           match String.index_opt entry '=' with
           | Some i ->
               Some
                 ( String.sub entry 0 i,
                   String.sub entry (i + 1)
                     (String.length entry - i - 1) )
           | None -> None)
  in
  let merged =
    List.fold_left
      (fun acc (key, value) ->
        (key, value) :: List.filter (fun (k, _) -> k <> key) acc)
      base overrides
  in
  let merged =
    List.fold_left
      (fun acc (key, value) ->
        (key, value) :: List.filter (fun (k, _) -> k <> key) acc)
      merged
      [ ("TERM", "xterm-256color"); ("OPENCODE_TERMINAL", "1") ]
  in
  List.map (fun (key, value) -> key ^ "=" ^ value) merged

(* --- process engine --- *)

type proc = {
  pid : int;
  master : Unix.file_descr;
  mutable buffer : string;
  mutable cursor : int;
  mutable exit_code : int option;
  mutable eof : bool;
  mutable closed : bool;
}

let spawn ~command ~args ~cwd ~env ~cols ~rows =
  let argv = Array.of_list (command :: args) in
  let env = Array.of_list (environment_with env) in
  let pid, master = spawn_native argv env cwd cols rows in
  Unix.set_nonblock master;
  Unix.set_close_on_exec master;
  { pid; master; buffer = ""; cursor = 0; exit_code = None; eof = false; closed = false }

let kill_proc proc =
  if proc.exit_code = None then begin
    (try Unix.kill (-proc.pid) Sys.sighup with _ -> ());
    try Unix.kill proc.pid Sys.sighup with _ -> ()
  end

let close_proc proc =
  if not proc.closed then begin
    proc.closed <- true;
    try Unix.close proc.master with _ -> ()
  end

let write_proc proc data =
  if proc.exit_code = None && not proc.closed then
    try
      let bytes = Bytes.of_string data in
      let rec go offset =
        if offset < Bytes.length bytes then
          match Unix.write proc.master bytes offset (Bytes.length bytes - offset) with
          | n -> go (offset + n)
          | exception Unix.Unix_error (Unix.EAGAIN, _, _) ->
              let _, writable, _ = Unix.select [] [ proc.master ] [] 1.0 in
              if writable <> [] then go offset
      in
      go 0
    with _ -> ()

let resize_proc proc ~cols ~rows =
  if not proc.closed then
    try resize_native proc.master cols rows with _ -> ()

(* Drain available output and reap exit. [on_data] fires per chunk
   before the buffer grows (the original notifies subscribers, then
   retains); [on_exit] fires once with the exit code. *)
let poll_proc proc ~on_data ~on_exit =
  if not proc.closed then begin
    let chunk = Bytes.create 65536 in
    let rec drain () =
      match Unix.read proc.master chunk 0 (Bytes.length chunk) with
      | 0 -> proc.eof <- true
      | n ->
          let data = Bytes.sub_string chunk 0 n in
          let start = proc.cursor in
          proc.cursor <- proc.cursor + n;
          on_data ~start ~end_:proc.cursor data;
          proc.buffer <- proc.buffer ^ data;
          if String.length proc.buffer > buffer_limit then
            proc.buffer <-
              String.sub proc.buffer
                (String.length proc.buffer - buffer_limit)
                buffer_limit;
          drain ()
      | exception Unix.Unix_error (Unix.EAGAIN, _, _) -> ()
      | exception Unix.Unix_error (Unix.EWOULDBLOCK, _, _) -> ()
      | exception Unix.Unix_error (Unix.EIO, _, _) -> proc.eof <- true
      | exception _ -> proc.eof <- true
    in
    if not proc.eof then drain ();
    if proc.exit_code = None then
      match Unix.waitpid [ Unix.WNOHANG ] proc.pid with
      | 0, _ -> ()
      | _, Unix.WEXITED code ->
          proc.exit_code <- Some code;
          if not proc.eof then drain ();
          on_exit code
      | _, Unix.WSIGNALED signal ->
          let code = 128 + signal in
          proc.exit_code <- Some code;
          if not proc.eof then drain ();
          on_exit code
      | _, Unix.WSTOPPED _ -> ()
      | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
          if proc.eof then begin
            proc.exit_code <- Some 0;
            on_exit 0
          end
      | exception _ -> ()
  end

let replay_from proc cursor =
  let end_ = proc.cursor in
  let from =
    match cursor with
    | Some (-1) -> end_
    | Some value when value >= 0 -> value
    | Some _ -> 0
    | None -> 0
  in
  let buffer_start = end_ - String.length proc.buffer in
  let offset = max 0 (from - buffer_start) in
  ( String.sub proc.buffer offset (String.length proc.buffer - offset),
    end_,
    max from buffer_start )

(* --- wire protocol (pty/protocol.ts) --- *)

let meta_frame cursor =
  "\x00" ^ Json.to_string (Json.Object [ ("cursor", Json.Number (string_of_int cursor)) ])

let chunks data =
  let rec go offset acc =
    if offset >= String.length data then List.rev acc
    else
      let take = min replay_chunk (String.length data - offset) in
      go (offset + take) (String.sub data offset take :: acc)
  in
  go 0 []

let valid_utf8 s =
  let len = String.length s in
  let rec go i =
    if i >= len then true
    else
      let c = Char.code s.[i] in
      if c < 0x80 then go (i + 1)
      else
        let width, min_value =
          if c >= 0xc2 && c <= 0xdf then (2, 0x80)
          else if c >= 0xe0 && c <= 0xef then (3, 0x800)
          else if c >= 0xf0 && c <= 0xf4 then (4, 0x10000)
          else (0, 0)
        in
        if width = 0 || i + width > len then false
        else
          let value = ref (c land (0x7f lsr width)) in
          let ok = ref true in
          for j = 1 to width - 1 do
            let cc = Char.code s.[i + j] in
            if cc land 0xc0 <> 0x80 then ok := false;
            value := (!value lsl 6) lor (cc land 0x3f)
          done;
          !ok && !value >= min_value && !value <= 0x10ffff
          && not (!value >= 0xd800 && !value <= 0xdfff)
          && go (i + width)
  in
  go 0

(* Inbound client frames are UTF-8 text or binary; invalid UTF-8
   input is dropped. *)
let decode_input data = if valid_utf8 data then Some data else None

(* --- connect tickets (pty/ticket.ts) --- *)

module Ticket = struct
  type scope = {
    pty_id : string option;
    mcp_client : string option;
    directory : string option;
    workspace_id : string option;
  }

  let scope ?directory ?workspace_id pty_id =
    { pty_id = Some pty_id; mcp_client = None; directory; workspace_id }

  type stored = { scope : scope; expires : float }

  type t = {
    tickets : (string, stored) Hashtbl.t;
    ttl_seconds : float;
    capacity : int;
  }

  let make ?(ttl_seconds = 60.) () =
    { tickets = Hashtbl.create 64; ttl_seconds; capacity = 10_000 }

  let issue t scope =
    if Hashtbl.length t.tickets >= t.capacity then begin
      let now = Unix.gettimeofday () in
      Hashtbl.filter_map_inplace
        (fun _ stored -> if stored.expires > now then Some stored else None)
        t.tickets
    end;
    let ticket = random_uuid () in
    Hashtbl.replace t.tickets ticket
      { scope; expires = Unix.gettimeofday () +. t.ttl_seconds };
    (ticket, max 1 (int_of_float (Float.round t.ttl_seconds)))

  let consume t scope ticket =
    match Hashtbl.find_opt t.tickets ticket with
    | Some stored
      when stored.scope = scope && stored.expires > Unix.gettimeofday () ->
        Hashtbl.remove t.tickets ticket;
        true
    | _ -> false

  let json (ticket, expires_in) =
    Json.Object
      [
        ("ticket", Json.String ticket);
        ("expires_in", Json.Number (string_of_int expires_in));
      ]
end

(* --- ordinary PTY registry (core/src/pty.ts) --- *)

type info = {
  id : string;
  mutable title : string;
  command : string;
  args : string list;
  cwd : string;
  mutable status : string;
  pid : int;
  mutable exit_code : int option;
}

let info_json info =
  Json.Object
    ([
       ("id", Json.String info.id);
       ("title", Json.String info.title);
       ("command", Json.String info.command);
       ("args", Json.Array (List.map (fun arg -> Json.String arg) info.args));
       ("cwd", Json.String info.cwd);
       ("status", Json.String info.status);
       ("pid", Json.Number (string_of_int info.pid));
     ]
    @
    match info.exit_code with
    | Some code -> [ ("exitCode", Json.Number (string_of_int code)) ]
    | None -> [])

type subscriber = {
  on_data : string -> unit;
  on_end : int option -> unit;
  mutable active : bool;
  mutable detached : bool;
  mutable pending : string list;
  mutable ended : int option option;
}

type session = {
  info : info;
  proc : proc;
  subscribers : (int, subscriber) Hashtbl.t;
  mutable next_token : int;
}

type attachment = {
  replay : string;
  cursor : int;
  write : string -> unit;
  activate : unit -> unit;
  detach : unit -> unit;
}

type registry = {
  mutable sessions : session list;
  mutable exit_order : string list;
  on_event : string -> Json.t -> unit;
  directory : string;
}

let make_registry ?(on_event = fun _ _ -> ()) ~directory () =
  { sessions = []; exit_order = []; on_event; directory }

let find_session registry id =
  List.find_opt (fun session -> session.info.id = id) registry.sessions

let notify_end session event =
  Hashtbl.iter
    (fun _ subscriber ->
      if not subscriber.active then subscriber.ended <- Some event
      else try subscriber.on_end event with _ -> ())
    session.subscribers;
  Hashtbl.clear session.subscribers

let teardown session =
  if session.info.status = "running" then kill_proc session.proc;
  notify_end session None

let remove_session registry id =
  match find_session registry id with
  | None -> ()
  | Some session ->
      registry.sessions <-
        List.filter (fun candidate -> candidate.info.id <> id) registry.sessions;
      registry.exit_order <-
        List.filter (fun candidate -> candidate <> id) registry.exit_order;
      teardown session;
      close_proc session.proc;
      registry.on_event "pty.deleted"
        (Json.Object [ ("id", Json.String id) ])

let poll_session registry session =
  poll_proc session.proc
    ~on_data:(fun ~start:_ ~end_:_ chunk ->
      let dead = ref [] in
      Hashtbl.iter
        (fun token subscriber ->
          if not subscriber.active then
            subscriber.pending <- subscriber.pending @ [ chunk ]
          else
            try subscriber.on_data chunk
            with _ -> dead := token :: !dead)
        session.subscribers;
      List.iter (Hashtbl.remove session.subscribers) !dead)
    ~on_exit:(fun code ->
      if session.info.status <> "exited" then begin
        session.info.status <- "exited";
        session.info.exit_code <- Some code;
        notify_end session (Some code);
        registry.exit_order <- registry.exit_order @ [ session.info.id ];
        registry.on_event "pty.exited"
          (Json.Object
             [
               ("id", Json.String session.info.id);
               ("exitCode", Json.Number (string_of_int code));
             ]);
        while List.length registry.exit_order > exited_limit do
          match registry.exit_order with
          | oldest :: _ -> remove_session registry oldest
          | [] -> ()
        done
      end)

let poll registry = List.iter (poll_session registry) registry.sessions

let list registry =
  poll registry;
  List.map (fun session -> session.info) registry.sessions

let get registry id =
  poll registry;
  Option.map (fun session -> session.info) (find_session registry id)

type create_input = {
  command : string option;
  args : string list;
  cwd : string option;
  title : string option;
  env : (string * string) list;
}

let create registry input =
  let id = "pty_" ^ Message.Identifier.ascending () in
  let command =
    match input.command with
    | Some command when command <> "" -> command
    | _ -> default_command ()
  in
  let args =
    if login_shell command then input.args @ [ "-l" ] else input.args
  in
  let cwd =
    match input.cwd with
    | Some cwd when cwd <> "" -> cwd
    | _ -> registry.directory
  in
  try
    let proc = spawn ~command ~args ~cwd ~env:input.env ~cols:80 ~rows:24 in
    let title =
      match input.title with
      | Some title when title <> "" -> title
      | _ ->
          "Terminal "
          ^ String.sub id (String.length id - 4) 4
    in
    let info =
      {
        id;
        title;
        command;
        args;
        cwd;
        status = "running";
        pid = proc.pid;
        exit_code = None;
      }
    in
    let session =
      { info; proc; subscribers = Hashtbl.create 4; next_token = 0 }
    in
    registry.sessions <- registry.sessions @ [ session ];
    registry.on_event "pty.created"
      (Json.Object [ ("info", info_json info) ]);
    Ok info
  with Unix.Unix_error (error, _, _) ->
    Error (Unix.error_message error)

let update registry id ~title ~size =
  poll registry;
  match find_session registry id with
  | None -> None
  | Some session ->
      (match title with
       | Some title when title <> "" -> session.info.title <- title
       | _ -> ());
      (match size with
       | Some (cols, rows) when session.info.status = "running" ->
           resize_proc session.proc ~cols ~rows
       | _ -> ());
      registry.on_event "pty.updated"
        (Json.Object [ ("info", info_json session.info) ]);
      Some session.info

let remove registry id =
  poll registry;
  if find_session registry id = None then false
  else begin
    remove_session registry id;
    true
  end

let write registry id data =
  poll registry;
  match find_session registry id with
  | None -> false
  | Some session ->
      if session.info.status = "running" then write_proc session.proc data;
      true

let attach registry id ~cursor ~on_data ~on_end =
  poll registry;
  match find_session registry id with
  | None -> Error `Not_found
  | Some session ->
      if session.info.status <> "running" then Error `Exited
      else begin
        let token = session.next_token in
        session.next_token <- token + 1;
        let subscriber =
          {
            on_data;
            on_end;
            active = false;
            detached = false;
            pending = [];
            ended = None;
          }
        in
        Hashtbl.replace session.subscribers token subscriber;
        let replay, end_cursor, _available = replay_from session.proc cursor in
        Ok
          {
            replay;
            cursor = end_cursor;
            write =
              (fun data ->
                if session.info.status = "running" then
                  write_proc session.proc data);
            activate =
              (fun () ->
                if not subscriber.active && not subscriber.detached then begin
                  subscriber.active <- true;
                  try
                    List.iter subscriber.on_data subscriber.pending;
                    subscriber.pending <- [];
                    match subscriber.ended with
                    | Some event -> subscriber.on_end event
                    | None -> ()
                  with _ -> Hashtbl.remove session.subscribers token
                end);
            detach =
              (fun () ->
                subscriber.detached <- true;
                subscriber.pending <- [];
                subscriber.ended <- None;
                Hashtbl.remove session.subscribers token);
          }
      end

let shutdown registry =
  List.iter teardown registry.sessions;
  List.iter (fun session -> close_proc session.proc) registry.sessions;
  registry.sessions <- [];
  registry.exit_order <- []

(* --- persistent PTY registry (core/src/persistent-pty/index.ts) --- *)

module Persistent = struct
  type role = Controller | Observer

  let role_string = function Controller -> "controller" | Observer -> "observer"

  type event =
    | Output of { start : int; end_ : int; data : string }
    | Resized of { cols : int; rows : int; generation : int; checkpoint : string }
    | Exited of { exit_code : int option; final_offset : int }
    | Controller_changed of { attachment_id : string option; generation : int }
    | Title_changed of string
    | Foreground_changed of string option

  type attachment = {
    info : Json.t;
    role : role;
    generation : int;
    replay_requested : int;
    replay_available : int;
    replay_end : int;
    replay_truncated : bool;
    replay_data : string;
    activate : unit -> unit;
    detach : unit -> unit;
  }

  type subscriber = {
    attachment_id : string;
    mutable role : role;
    on_event : event -> unit;
    on_end : unit -> unit;
    mutable active : bool;
    mutable detached : bool;
    mutable pending : event list;
    mutable ended : bool;
  }

  type terminal = {
    numeric_id : int;
    id : string;
    session_id : string;
    mutable shell_title : string;
    mutable user_title : string option;
    command : string;
    args : string list;
    cwd : string;
    proc : proc;
    mutable cols : int;
    mutable rows : int;
    mutable generation : int;
    mutable controller : string option;
    mutable subscribers : subscriber list;
    (* Physical lines for snapshot/read: completed lines plus the
       live partial line. *)
    mutable lines : string list;
    mutable current_line : string;
    mutable column : int;
    mutable foreground : string option;
    started_at : int;
    mutable exited_at : int option;
  }

  (* --- daemon transport (persistent-pty/daemon.ts) --- *)

  let protocol_version = 9
  let max_frame_bytes = 8 * 1024 * 1024
  let handoff_ttl_ms = 120_000

  type registration = {
    instance_id : string;
    pid : int;
    protocol : int;
    socket : string;
    token : string;
    features : string list;
  }

  (* [connect], [spawn], [registration] and [protocol] mean the daemon
     could not be reached or started and the request never ran.
     [response] means the request was sent but its reply was lost.
     [request] is the daemon's own error reply. *)
  type daemon_error = {
    kind : string;
    message : string;
    pid : int option;
  }

  exception Daemon_error of daemon_error

  let daemon_error kind message = Daemon_error { kind; message; pid = None }

  type transport = {
    root : string;
    mutable dir_id : string;
    mutable registration : registration option;
    mutable owner : Unix.file_descr option;
    owner_mutex : Mutex.t;
    startup_mutex : Mutex.t;
    mutable closed : bool;
    (* Set once a daemon we spawned turned out to speak another
       protocol. *)
    mutable incompatible : daemon_error option;
  }

  type pipe_process = {
    pipe_id : int;
    mutable pipe_pid : int option;
    pipe_command : string list;
    pipe_cwd : string;
    group_id : string;
    mutable lifecycle : string;
    mutable pipe_exit_code : int option;
    mutable pipe_signal : string option;
    mutable fail_message : string option;
    mutable output_tail : int;
    output_path : string;
    mutable output_lines : int;
    mutable output_error : string option;
    mutable metadata : Json.t;
    pipe_started_at : int;
    mutable pipe_exited_at : int option;
    mutable counted_offset : int;
  }

  type registry = {
    mutable terminals : terminal list;
    mutable pipes : pipe_process list;
    mutable next_id : int;
    current : (string, string) Hashtbl.t;
    on_event : string -> Json.t -> unit;
    (* [Some] on the server side: terminals live in the daemon.
       [None] inside the daemon itself (and in-process tests). *)
    daemon : transport option;
    mutable handoff_expires_at : int;
  }

  let make_local ?(on_event = fun _ _ -> ()) () =
    {
      terminals = [];
      pipes = [];
      next_id = 1;
      current = Hashtbl.create 16;
      on_event;
      daemon = None;
      handoff_expires_at = 0;
    }

  let find registry id =
    List.find_opt (fun terminal -> terminal.id = id) registry.terminals

  let title_of (terminal : terminal) =
    Option.value terminal.user_title ~default:terminal.shell_title

  let foreground_process (terminal : terminal) =
    if terminal.proc.exit_code <> None then None
    else
      let read path =
        try
          let ic = open_in_bin path in
          let buffer = Buffer.create 256 in
          let chunk = Bytes.create 256 in
          let rec go () =
            match input ic chunk 0 (Bytes.length chunk) with
            | 0 -> ()
            | n ->
                Buffer.add_subbytes buffer chunk 0 n;
                go ()
          in
          (try go () with _ -> ());
          close_in ic;
          Some (Buffer.contents buffer)
        with _ -> None
      in
      match read (Printf.sprintf "/proc/%d/stat" terminal.proc.pid) with
      | None -> terminal.foreground
      | Some stat -> (
          match String.rindex_opt stat ')' with
          | None -> terminal.foreground
          | Some close_paren ->
              let rest =
                String.sub stat (close_paren + 2)
                  (String.length stat - close_paren - 2)
                |> String.split_on_char ' '
              in
              (* After comm: state ppid pgrp session tty_nr tpgid *)
              match rest with
              | _ :: _ :: _ :: _ :: _ :: tpgid :: _ -> (
                  match int_of_string_opt tpgid with
                  | Some group when group > 0 -> (
                      match read (Printf.sprintf "/proc/%d/comm" group) with
                      | Some comm -> Some (Http_server.trim comm)
                      | None -> terminal.foreground)
                  | _ -> terminal.foreground)
              | _ -> terminal.foreground)

  let info_json (terminal : terminal) =
    let status =
      if terminal.proc.exit_code = None then "running" else "exited"
    in
    Json.Object
      ([
         ("id", Json.String terminal.id);
         ("title", Json.String (title_of terminal));
         ("command", Json.String terminal.command);
         ( "args",
           Json.Array (List.map (fun arg -> Json.String arg) terminal.args) );
         ("cwd", Json.String terminal.cwd);
         ("status", Json.String status);
         ("pid", Json.Number (string_of_int terminal.proc.pid));
       ]
      @ (match terminal.proc.exit_code with
         | Some code -> [ ("exitCode", Json.Number (string_of_int code)) ]
         | None -> [])
      @ [
          ("sessionID", Json.String terminal.session_id);
          ( "userTitle",
            match terminal.user_title with
            | Some title -> Json.String title
            | None -> Json.Null );
          ( "foregroundProcess",
            match foreground_process terminal with
            | Some name -> Json.String name
            | None -> Json.Null );
          ( "size",
            Json.Object
              [
                ("cols", Json.Number (string_of_int terminal.cols));
                ("rows", Json.Number (string_of_int terminal.rows));
              ] );
          ( "output",
            Json.Object
              [
                ( "head",
                  Json.Number
                    (string_of_int
                       (terminal.proc.cursor
                       - String.length terminal.proc.buffer)) );
                ("tail", Json.Number (string_of_int terminal.proc.cursor));
              ] );
        ])

  let emit (terminal : terminal) event =
    terminal.subscribers <-
      List.filter
        (fun subscriber ->
          if subscriber.detached then false
          else if not subscriber.active then begin
            subscriber.pending <- subscriber.pending @ [ event ];
            true
          end
          else
            try
              subscriber.on_event event;
              true
            with _ -> false)
        terminal.subscribers

  (* Feed raw output into the physical-line model, capturing OSC
     0/2 titles. Escape sequences are consumed, not rendered. *)
  let feed (terminal : terminal) data =
    let len = String.length data in
    let rec go i =
      if i < len then
        match data.[i] with
        | '\x1b' when i + 1 < len && data.[i + 1] = '[' ->
            let rec skip j =
              if j < len && not (data.[j] >= '@' && data.[j] <= '~') then
                skip (j + 1)
              else j + 1
            in
            go (skip (i + 2))
        | '\x1b' when i + 1 < len && data.[i + 1] = ']' ->
            let rec find_end j =
              if j >= len then len
              else if data.[j] = '\x07' then j
              else if data.[j] = '\x1b' && j + 1 < len && data.[j + 1] = '\\'
              then j
              else find_end (j + 1)
            in
            let stop = find_end (i + 2) in
            let body = String.sub data (i + 2) (stop - i - 2) in
            (match String.index_opt body ';' with
             | Some semi ->
                 let code = String.sub body 0 semi in
                 if code = "0" || code = "2" then begin
                   let title =
                     String.sub body (semi + 1)
                       (String.length body - semi - 1)
                   in
                   if title <> terminal.shell_title then begin
                     terminal.shell_title <- title;
                     if terminal.user_title = None then
                       emit terminal (Title_changed title)
                   end
                 end
             | None -> ());
            go (if stop < len && data.[stop] = '\x07' then stop + 1 else stop + 2)
        | '\x1b' -> go (i + 2)
        | '\n' ->
            terminal.lines <- terminal.lines @ [ terminal.current_line ];
            if List.length terminal.lines > 10000 then
              terminal.lines <-
                List.filteri (fun index _ -> index >= 1000) terminal.lines;
            terminal.current_line <- "";
            terminal.column <- 0;
            go (i + 1)
        | '\r' ->
            terminal.column <- 0;
            go (i + 1)
        | '\x08' ->
            if terminal.column > 0 then
              terminal.column <- terminal.column - 1;
            go (i + 1)
        | '\t' ->
            let spaces = 8 - (terminal.column mod 8) in
            terminal.current_line <-
              terminal.current_line ^ String.make spaces ' ';
            terminal.column <- terminal.column + spaces;
            go (i + 1)
        | c when c >= ' ' ->
            (* Copy a whole UTF-8 sequence as-is. *)
            let width =
              let code = Char.code c in
              if code < 0x80 then 1
              else if code >= 0xf0 then 4
              else if code >= 0xe0 then 3
              else 2
            in
            let take = min width (len - i) in
            let glyph = String.sub data i take in
            let line = terminal.current_line in
            terminal.current_line <-
              (if terminal.column >= String.length line then
                 line
                 ^ String.make (terminal.column - String.length line) ' '
                 ^ glyph
               else
                 String.sub line 0 terminal.column ^ glyph
                 ^ String.sub line
                     (min (String.length line) (terminal.column + take))
                     (max 0
                        (String.length line - terminal.column - take)));
            terminal.column <- terminal.column + 1;
            go (i + take)
        | _ -> go (i + 1)
    in
    go 0

  let screen_lines (terminal : terminal) count =
    let all = terminal.lines @ [ terminal.current_line ] in
    let total = List.length all in
    let kept =
      if total <= count then all
      else List.filteri (fun index _ -> index >= total - count) all
    in
    kept @ List.init (max 0 (count - List.length kept)) (fun _ -> "")

  let remove_terminal registry (terminal : terminal) ~publish =
    registry.terminals <-
      List.filter (fun candidate -> candidate.id <> terminal.id)
        registry.terminals;
    if Hashtbl.find_opt registry.current terminal.session_id = Some terminal.id
    then Hashtbl.remove registry.current terminal.session_id;
    List.iter
      (fun subscriber ->
        if subscriber.active then
          try subscriber.on_end () with _ -> ()
        else subscriber.ended <- true)
      terminal.subscribers;
    terminal.subscribers <- [];
    if terminal.proc.exit_code = None then kill_proc terminal.proc;
    close_proc terminal.proc;
    if publish then
      registry.on_event "persistent-pty.removed"
        (Json.Object
           [
             ("sessionID", Json.String terminal.session_id);
             ("ptyID", Json.String terminal.id);
           ])

  let poll_terminal registry (terminal : terminal) =
    let had_subscribers = terminal.subscribers <> [] in
    poll_proc terminal.proc
      ~on_data:(fun ~start ~end_ chunk ->
        feed terminal chunk;
        emit terminal (Output { start; end_; data = chunk }))
      ~on_exit:(fun code ->
        terminal.exited_at <- Some (now_ms ());
        emit terminal
          (Exited
             { exit_code = Some code; final_offset = terminal.proc.cursor });
        (* A visible exit removes the terminal (index.ts
           removeVisibleExit); an unwatched exit stays listed. *)
        if had_subscribers then remove_terminal registry terminal ~publish:true);
    let foreground = foreground_process terminal in
    if foreground <> terminal.foreground then begin
      terminal.foreground <- foreground;
      emit terminal (Foreground_changed foreground)
    end

  let poll_local registry =
    List.iter (poll_terminal registry) (List.rev registry.terminals)

  let list_local registry session_id =
    poll_local registry;
    registry.terminals
    |> List.filter (fun terminal ->
           match session_id with
           | None -> true
           | Some session_id -> terminal.session_id = session_id)
    |> List.map info_json

  let get_local registry id =
    poll_local registry;
    Option.map info_json (find registry id)

  type create_input = {
    command : string option;
    args : string list;
    cwd : string option;
    title : string;
    env : (string * string) list;
    cols : int option;
    rows : int option;
  }

  let create_local ?numeric_id registry ~session_id input =
    let cwd =
      match input.cwd with
      | Some cwd when cwd <> "" ->
          if Filename.is_relative cwd then
            Filename.concat (Sys.getcwd ()) cwd
          else cwd
      | _ -> "/"
    in
    let is_directory =
      try Sys.is_directory cwd with _ -> false
    in
    if not is_directory then
      Error (`Invalid_cwd (cwd, "cwd is not a directory: " ^ cwd))
    else
      let command =
        match input.command with
        | Some command when command <> "" -> command
        | _ -> default_command ()
      in
      let cols = Option.value input.cols ~default:80 in
      let rows = Option.value input.rows ~default:24 in
      try
        let proc =
          spawn ~command ~args:input.args ~cwd ~env:input.env ~cols ~rows
        in
        let numeric_id =
          match numeric_id with
          | Some id ->
              registry.next_id <- max registry.next_id (id + 1);
              id
          | None ->
              let id = registry.next_id in
              registry.next_id <- id + 1;
              id
        in
        let terminal =
          {
            numeric_id;
            id = Printf.sprintf "pty_persistent_%d" numeric_id;
            session_id;
            shell_title = input.title;
            user_title = None;
            command;
            args = input.args;
            cwd;
            proc;
            cols;
            rows;
            generation = 0;
            controller = None;
            subscribers = [];
            lines = [];
            current_line = "";
            column = 0;
            foreground = None;
            started_at = now_ms ();
            exited_at = None;
          }
        in
        registry.terminals <- registry.terminals @ [ terminal ];
        let info = info_json terminal in
        registry.on_event "persistent-pty.added"
          (Json.Object
             [
               ("sessionID", Json.String session_id);
               ("terminal", info);
             ]);
        Ok info
      with Unix.Unix_error (error, _, _) ->
        Error (`Unavailable (Unix.error_message error))

  let mark_current registry (terminal : terminal) =
    Hashtbl.replace registry.current terminal.session_id terminal.id

  let do_resize registry (terminal : terminal) ~cols ~rows =
    if cols <> terminal.cols || rows <> terminal.rows then begin
      terminal.cols <- cols;
      terminal.rows <- rows;
      terminal.generation <- terminal.generation + 1;
      resize_proc terminal.proc ~cols ~rows;
      emit terminal
        (Resized
           {
             cols;
             rows;
             generation = terminal.generation;
             checkpoint = terminal.proc.buffer;
           })
    end;
    mark_current registry terminal

  let resize_local registry id ~cols ~rows ~attachment_id:_ =
    poll_local registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        do_resize registry terminal ~cols ~rows;
        true

  let control_local registry id ~attachment_id ~cols ~rows =
    poll_local registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        if terminal.controller = Some attachment_id then
          do_resize registry terminal ~cols ~rows;
        true

  let input_local registry id ~attachment_id ~cols ~rows data =
    poll_local registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        if terminal.controller = Some attachment_id then begin
          do_resize registry terminal ~cols ~rows;
          if terminal.proc.exit_code = None then
            write_proc terminal.proc data
        end;
        true

  let rename_local registry id title =
    poll_local registry;
    match find registry id with
    | None -> None
    | Some terminal ->
        terminal.user_title <- title;
        let info = info_json terminal in
        registry.on_event "persistent-pty.updated"
          (Json.Object
             [
               ("sessionID", Json.String terminal.session_id);
               ("terminal", info);
             ]);
        Some info

  let snapshot_local registry id =
    poll_local registry;
    match find registry id with
    | None -> None
    | Some terminal ->
        let lines = screen_lines terminal terminal.rows in
        Some
          (Json.Object
             [
               ("info", info_json terminal);
               ("text", Json.String (String.concat "\n" lines));
               ( "checkpoint",
                 Json.String (Websocket.base64_encode terminal.proc.buffer) );
               ( "cursor",
                 Json.Object
                   [
                     ( "x",
                       Json.Number
                         (string_of_int
                            (String.length terminal.current_line)) );
                     ( "y",
                       Json.Number
                         (string_of_int
                            (min (terminal.rows - 1)
                               (List.length terminal.lines))) );
                   ] );
             ])

  let read_local registry ~session_id ~lines =
    poll_local registry;
    match Hashtbl.find_opt registry.current session_id with
    | None -> None
    | Some id -> (
        match find registry id with
        | Some terminal when terminal.session_id = session_id ->
            let count = Option.value lines ~default:terminal.rows in
            let rows = screen_lines terminal count in
            Some
              (Json.Object
                 [
                   ("ptyID", Json.String terminal.id);
                   ("title", Json.String (title_of terminal));
                   ("cwd", Json.String terminal.cwd);
                   ( "foregroundProcess",
                     match foreground_process terminal with
                     | Some name -> Json.String name
                     | None -> Json.Null );
                   ( "screen",
                     Json.Object
                       [
                         ("text", Json.String (String.concat "\n" rows));
                         ("cols", Json.Number (string_of_int terminal.cols));
                         ("rows", Json.Number (string_of_int terminal.rows));
                         ( "cursor",
                           Json.Object
                             [
                               ( "x",
                                 Json.Number
                                   (string_of_int
                                      (String.length
                                         terminal.current_line)) );
                               ( "y",
                                 Json.Number
                                   (string_of_int
                                      (min (terminal.rows - 1)
                                         (List.length terminal.lines))) );
                             ] );
                       ] );
                 ])
        | _ ->
            Hashtbl.remove registry.current session_id;
            None)

  let remove_local registry id =
    poll_local registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        remove_terminal registry terminal ~publish:true;
        true

  let shutdown_local registry =
    List.iter
      (fun terminal -> remove_terminal registry terminal ~publish:false)
      (List.rev registry.terminals);
    Hashtbl.clear registry.current

  let remove_session_local registry session_id =
    poll_local registry;
    registry.terminals
    |> List.filter (fun terminal -> terminal.session_id = session_id)
    |> List.iter (fun terminal ->
           remove_terminal registry terminal ~publish:true);
    Hashtbl.remove registry.current session_id

  let attach_local registry id ~cursor ~attachment_id ~role ~takeover ~on_event
      ~on_end =
    poll_local registry;
    match find registry id with
    | None -> Error `Not_found
    | Some terminal ->
        let granted =
          match role with
          | Observer -> Observer
          | Controller -> (
              match terminal.controller with
              | None -> Controller
              | Some current when current = attachment_id || takeover ->
                  Controller
              | Some _ -> Observer)
        in
        let subscriber =
          {
            attachment_id;
            role = granted;
            on_event;
            on_end;
            active = false;
            detached = false;
            pending = [];
            ended = false;
          }
        in
        terminal.subscribers <- terminal.subscribers @ [ subscriber ];
        if granted = Controller then begin
          let changed = terminal.controller <> Some attachment_id in
          terminal.controller <- Some attachment_id;
          if changed then begin
            terminal.generation <- terminal.generation + 1;
            emit terminal
              (Controller_changed
                 {
                   attachment_id = Some attachment_id;
                   generation = terminal.generation;
                 })
          end;
          mark_current registry terminal
        end;
        let replay, end_offset, available =
          replay_from terminal.proc (Some cursor)
        in
        Ok
          {
            info = info_json terminal;
            role = granted;
            generation = terminal.generation;
            replay_requested = cursor;
            replay_available = available;
            replay_end = end_offset;
            replay_truncated = available > cursor;
            replay_data = replay;
            activate =
              (fun () ->
                if not subscriber.active && not subscriber.detached then begin
                  subscriber.active <- true;
                  try
                    List.iter subscriber.on_event subscriber.pending;
                    subscriber.pending <- [];
                    if subscriber.ended then subscriber.on_end ()
                  with _ -> subscriber.detached <- true
                end);
            detach =
              (fun () ->
                subscriber.detached <- true;
                subscriber.pending <- [];
                terminal.subscribers <-
                  List.filter
                    (fun candidate -> candidate != subscriber)
                    terminal.subscribers;
                if terminal.controller = Some attachment_id then begin
                  terminal.controller <- None;
                  terminal.generation <- terminal.generation + 1;
                  emit terminal
                    (Controller_changed
                       {
                         attachment_id = None;
                         generation = terminal.generation;
                       })
                end);
          }

  (* --- daemon wire + client transport (daemon.ts) --- *)

  let jstr json name =
    match Json.find name json with Some (Json.String s) -> Some s | _ -> None

  let jint json name =
    match Json.find name json with
    | Some value -> Json.as_int value
    | None -> None

  let jnum n = Json.Number (string_of_int n)

  let mkdir_p path =
    let rec go path =
      if path <> "" && path <> "." && not (Sys.file_exists path) then begin
        go (Filename.dirname path);
        try Unix.mkdir path 0o700 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
      end
    in
    go path

  let random_token () =
    (* Unix fd, not a channel: the forked daemon child inherits
       channel locks other threads may hold and would deadlock. *)
    let fd = Unix.openfile "/dev/urandom" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0 in
    let buf = Bytes.create 32 in
    let rec fill offset =
      if offset < 32 then
        fill (offset + Unix.read fd buf offset (32 - offset))
    in
    fill 0;
    Unix.close fd;
    let bytes = Bytes.to_string buf in
    let hex = "0123456789abcdef" in
    String.init 64 (fun i ->
        let byte = Char.code bytes.[i / 2] in
        hex.[if i mod 2 = 0 then byte lsr 4 else byte land 15])

  let write_all fd bytes =
    let rec go offset =
      if offset < String.length bytes then
        let written =
          Unix.write fd (Bytes.of_string bytes) offset
            (String.length bytes - offset)
        in
        go (offset + written)
    in
    go 0

  let read_exact fd count =
    let buffer = Bytes.create count in
    let rec go offset =
      if offset = count then Some (Bytes.to_string buffer)
      else
        match Unix.read fd buffer offset (count - offset) with
        | 0 -> if offset = 0 then None else raise (daemon_error "response" "opencode-pty truncated frame")
        | n -> go (offset + n)
    in
    go 0

  let encode_frame payload =
    if String.length payload > max_frame_bytes then
      raise (daemon_error "protocol" "opencode-pty frame too large");
    let frame = Bytes.create (4 + String.length payload) in
    let length = String.length payload in
    Bytes.set frame 0 (Char.chr ((length lsr 24) land 0xff));
    Bytes.set frame 1 (Char.chr ((length lsr 16) land 0xff));
    Bytes.set frame 2 (Char.chr ((length lsr 8) land 0xff));
    Bytes.set frame 3 (Char.chr (length land 0xff));
    Bytes.blit_string payload 0 frame 4 length;
    Bytes.to_string frame

  let encode_envelope token request =
    encode_frame
      (Json.to_string
         (Json.Object [ ("token", Json.String token); ("request", request) ]))

  (* One frame payload; [None] on a clean close before a frame. *)
  let read_frame fd =
    match read_exact fd 4 with
    | None -> None
    | Some header ->
        let length =
          (Char.code header.[0] lsl 24)
          lor (Char.code header.[1] lsl 16)
          lor (Char.code header.[2] lsl 8)
          lor Char.code header.[3]
        in
        if length > max_frame_bytes then
          raise (daemon_error "response" "opencode-pty frame too large");
        (match read_exact fd length with
         | None ->
             raise (daemon_error "response" "opencode-pty truncated frame")
         | Some payload -> Some payload)

  let decode_response payload =
    match Json.parse payload with
    | Ok json -> json
    | Error message -> raise (daemon_error "response" (Json.error_to_string message))

  let response_error message =
    daemon_error
      (if message = "authentication failed" then "registration" else "request")
      message

  let check_response json =
    match jstr json "type" with
    | Some "error" ->
        raise
          (response_error (Option.value (jstr json "message") ~default:""))
    | _ -> json

  let connect_socket path =
    let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.set_close_on_exec fd;
    (try
       Unix.setsockopt_float fd Unix.SO_RCVTIMEO 5.0;
       Unix.setsockopt_float fd Unix.SO_SNDTIMEO 5.0;
       Unix.connect fd (Unix.ADDR_UNIX path)
     with exn ->
       (try Unix.close fd with _ -> ());
       raise exn);
    fd

  let failure kind exn =
    match exn with
    | Daemon_error _ as error -> error
    | Unix.Unix_error (error, _, _) ->
        daemon_error kind (Unix.error_message error)
    | exn -> daemon_error kind (Printexc.to_string exn)

  let one_shot (registration : registration) request =
    let payload =
      try encode_envelope registration.token request
      with exn -> raise (failure "protocol" exn)
    in
    let fd =
      try connect_socket registration.socket
      with exn -> raise (failure "connect" exn)
    in
    let dispatched = ref false in
    let result =
      try
        (try
           dispatched := true;
           write_all fd payload
         with exn -> raise (failure "response" exn));
        let payload =
          try
            match read_frame fd with
            | None ->
                raise
                  (daemon_error "response"
                     "opencode-pty closed without response")
            | Some payload -> payload
          with
          | Daemon_error _ as error -> raise error
          | Unix.Unix_error (Unix.EAGAIN, _, _)
          | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
              raise
                (daemon_error
                   (if !dispatched then "response" else "connect")
                   "opencode-pty request timed out")
          | exn -> raise (failure "response" exn)
        in
        Ok (check_response (decode_response payload))
      with exn -> Error exn
    in
    (try Unix.close fd with _ -> ());
    match result with Ok json -> json | Error exn -> raise exn

  let discover_in directory =
    let value =
      try
        let ic = open_in_bin (Filename.concat directory "service.json") in
        let text = really_input_string ic (in_channel_length ic) in
        close_in ic;
        text
      with exn -> raise (failure "connect" exn)
    in
    let json =
      match Json.parse value with
      | Ok json -> json
      | Error message -> raise (daemon_error "protocol" (Json.error_to_string message))
    in
    let registration =
      match
        ( jstr json "instance_id",
          jint json "pid",
          jint json "protocol",
          jstr json "socket",
          jstr json "token" )
      with
      | Some instance_id, Some pid, Some protocol, Some socket, Some token ->
          {
            instance_id;
            pid;
            protocol;
            socket;
            token;
            features =
              (match Json.find "features" json with
               | Some (Json.Array items) ->
                   List.filter_map
                     (function Json.String s -> Some s | _ -> None)
                     items
               | _ -> []);
          }
      | _ -> raise (daemon_error "protocol" "invalid opencode-pty registration")
    in
    if registration.protocol <> protocol_version then
      raise
        (Daemon_error
           {
             kind = "protocol";
             message =
               Printf.sprintf
                 "opencode-pty protocol mismatch: daemon=%d, client=%d"
                 registration.protocol protocol_version;
             pid = Some registration.pid;
           });
    let response =
      one_shot registration (Json.Object [ ("op", Json.String "ping") ])
    in
    if
      jstr response "type" <> Some "pong"
      || jstr response "instance_id" <> Some registration.instance_id
      || jint response "pid" <> Some registration.pid
      || jint response "protocol" <> Some protocol_version
    then
      raise (daemon_error "protocol" "opencode-pty registration mismatch");
    registration

  let discover transport =
    discover_in (Filename.concat transport.root transport.dir_id)

  let owner_exchange transport fd request =
    Mutex.lock transport.owner_mutex;
    let result =
      try
        let registration = Option.get transport.registration in
        write_all fd (encode_envelope registration.token request);
        match read_frame fd with
        | None ->
            raise
              (daemon_error "response"
                 "PTY daemon closed its ownership connection")
        | Some payload -> Ok (check_response (decode_response payload))
      with exn -> Error exn
    in
    Mutex.unlock transport.owner_mutex;
    match result with Ok json -> json | Error exn -> raise exn

  let claim transport (registration : registration) ticket =
    let fd =
      try connect_socket registration.socket
      with exn -> raise (failure "connect" exn)
    in
    let result =
      try
        let request =
          Json.Object
            ([
               ("op", Json.String "own");
               ("instance_id", Json.String registration.instance_id);
             ]
            @
            match ticket with
            | Some ticket -> [ ("ticket", Json.String ticket) ]
            | None -> [])
        in
        write_all fd (encode_envelope registration.token request);
        let response =
          match read_frame fd with
          | None ->
              raise
                (daemon_error "connect" "PTY ownership connection closed")
          | Some payload -> check_response (decode_response payload)
        in
        if jstr response "type" <> Some "owned" then
          raise
            (daemon_error "connect"
               "PTY daemon does not support server ownership");
        if transport.closed then
          raise (daemon_error "connect" "PTY owner scope is closed");
        Ok ()
      with
      | Unix.Unix_error (Unix.EAGAIN, _, _)
      | Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
          Error (daemon_error "connect" "PTY ownership claim timed out")
      | exn -> Error (failure "connect" exn)
    in
    match result with
    | Ok () ->
        Unix.clear_nonblock fd;
        (try Unix.setsockopt_float fd Unix.SO_RCVTIMEO 0.0 with _ -> ());
        (try Unix.setsockopt_float fd Unix.SO_SNDTIMEO 5.0 with _ -> ());
        transport.owner <- Some fd;
        transport.registration <- Some registration
    | Error exn ->
        (try Unix.close fd with _ -> ());
        raise exn

  (* The daemon server, defined below; the fork spawn reaches it
     through this hook. *)
  let daemon_server_hook = ref (fun ~root:_ ~name:_ -> ())

  let find_on_path program =
    if String.contains program '/' then
      if Sys.file_exists program then Some program else None
    else
      match Sys.getenv_opt "PATH" with
      | None -> None
      | Some path ->
          String.split_on_char ':' path
          |> List.find_map (fun dir ->
                 let candidate = Filename.concat dir program in
                 try
                   Unix.access candidate [ Unix.X_OK ];
                   Some candidate
                 with _ -> None)

  let spawn_daemon transport =
    let spawn_binary ?env binary =
      try
        let devnull = Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o666 in
        let argv =
          [|
            binary;
            "daemon";
            "--runtime-dir";
            transport.root;
            "--name";
            transport.dir_id;
          |]
        in
        let pid =
          match env with
          | Some env ->
              Unix.create_process_env binary argv env devnull devnull devnull
          | None -> Unix.create_process binary argv devnull devnull devnull
        in
        Unix.close devnull;
        pid
      with exn -> raise (failure "spawn" exn)
    in
    let sibling name =
      let candidate =
        Filename.concat (Filename.dirname Sys.executable_name) name
      in
      try
        Unix.access candidate [ Unix.X_OK ];
        Some candidate
      with _ -> None
    in
    (* Dev/test layout: _build/default/test/<exe> with the daemon
       binaries in ../bin. Exec, never fork a multithreaded host. *)
    let dev_bin name =
      sibling (Filename.concat (Filename.concat ".." "bin") name)
    in
    let child_pid =
      match Sys.getenv_opt "OPENCODE_PTY_BIN" with
      | Some binary when binary <> "" -> spawn_binary binary
      | _ -> (
          match
            match find_on_path "opencode-pty" with
            | Some binary -> Some binary
            | None -> (
                match sibling "opencode-pty" with
                | Some binary -> Some binary
                | None -> (
                    match sibling "pty_daemon_main.exe" with
                    | Some binary -> Some binary
                    | None -> dev_bin "pty_daemon_main.exe"))
          with
          | Some binary -> spawn_binary binary
          | None -> (
              match dev_bin "main.exe" with
              | Some binary ->
                  spawn_binary
                    ~env:
                      (Array.append (Unix.environment ())
                         [| "OPENCODE_PTY_DAEMON_CHILD=1" |])
                    binary
              | None ->
              if
                List.mem
                  (Filename.basename Sys.executable_name)
                  [ "opencode"; "opencode2"; "opencode.exe"; "main.exe" ]
              then
                (* No embedded binary in this build: exec this same
                   binary as the daemon (bin/main.ml dispatches on the
                   marker), detached, so it survives a server restart
                   exactly as the external binary does. Exec, not
                   fork: a forked child of a multithreaded server
                   inherits locks other threads held. *)
                spawn_binary
                  ~env:
                    (Array.append (Unix.environment ())
                       [| "OPENCODE_PTY_DAEMON_CHILD=1" |])
                  Sys.executable_name
              else
                (* Embedded in a host process with no daemon binary:
                   fork this same code into the daemon process. *)
                try
                  match Unix.fork () with
                  | 0 ->
                      (try ignore (Unix.setsid ()) with _ -> ());
                      (try
                         let devnull =
                           Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDWR ] 0o666
                         in
                         Unix.dup2 devnull Unix.stdin;
                         Unix.dup2 devnull Unix.stdout;
                         Unix.dup2 devnull Unix.stderr
                       with _ -> ());
                      (try
                         !daemon_server_hook ~root:transport.root
                           ~name:transport.dir_id
                       with _ -> ());
                      Unix._exit 0
                  | pid -> pid
                with exn -> raise (failure "spawn" exn)))
    in
    (* Reap the daemon when it eventually stops. *)
    ignore
      (Thread.create
         (fun () -> try ignore (Unix.waitpid [] child_pid) with _ -> ())
         ());
    let deadline = Unix.gettimeofday () +. 5.0 in
    let last = ref None in
    let rec poll () =
      let alive =
        try
          Unix.kill child_pid 0;
          true
        with _ -> false
      in
      if Unix.gettimeofday () < deadline && alive then
        match discover transport with
        | registration ->
            claim transport registration None;
            registration
        | exception Daemon_error error
          when error.kind = "protocol" && error.pid = Some child_pid ->
            (* The binary we just started speaks another protocol:
               waiting longer cannot help. *)
            transport.incompatible <- Some error;
            raise (Daemon_error error)
        | exception Daemon_error error ->
            last := Some error;
            Thread.delay 0.05;
            poll ()
      else
        raise
          (match !last with
           | Some error -> Daemon_error error
           | None ->
               daemon_error "connect" "opencode-pty did not become ready")
    in
    try poll ()
    with exn ->
      (try Unix.kill child_pid Sys.sigterm with _ -> ());
      raise exn

  let abandon transport =
    (match transport.owner with
     | Some fd -> (try Unix.close fd with _ -> ())
     | None -> ());
    transport.owner <- None;
    transport.registration <- None;
    transport.dir_id <- random_uuid ()

  (* An unreachable daemon, or one left by another release, can still
     hold this directory's lock, so retry once in a fresh directory. A
     binary that cannot be spawned, or that speaks another protocol,
     fails the same way again. *)
  let start_daemon transport =
    try spawn_daemon transport
    with Daemon_error error as exn ->
      if error.kind = "spawn" || transport.incompatible = Some error then
        raise exn
      else begin
        Printf.eprintf
          "Starting opencode-pty in a fresh runtime directory: %s\n%!"
          error.message;
        abandon transport;
        spawn_daemon transport
      end

  let connect_transport transport should_start =
    if transport.closed then
      raise (daemon_error "connect" "PTY owner scope is closed");
    match transport.registration with
    | Some registration -> registration
    | None ->
        Mutex.lock transport.startup_mutex;
        let result =
          try
            Ok
              (match transport.registration with
               | Some registration -> registration
               | None ->
                   let found =
                     try discover transport
                     with Daemon_error error as exn ->
                       if should_start && error.kind = "connect" then
                         match transport.incompatible with
                         | Some incompatible ->
                             raise (Daemon_error incompatible)
                         | None -> start_daemon transport
                       else raise exn
                   in
                   if transport.owner = None then
                     claim transport found None;
                   transport.registration <- Some found;
                   found)
          with exn -> Error exn
        in
        Mutex.unlock transport.startup_mutex;
        (match result with Ok registration -> registration | Error exn -> raise exn)

  let with_registration transport should_start run =
    let current = connect_transport transport should_start in
    try run current
    with Daemon_error error as exn ->
      if error.kind = "registration" && transport.registration = Some current
      then transport.registration <- None;
      raise exn

  let request_daemon transport ?(start = false) request =
    let attempt should_start =
      with_registration transport should_start (fun registration ->
          one_shot registration request)
    in
    try attempt start
    with Daemon_error error as exn ->
      if error.kind = "registration" then attempt start
      else if error.kind <> "connect" then raise exn
      else begin
        transport.registration <- None;
        if not start then raise exn else attempt true
      end

  let request_if_running transport request =
    try Some (request_daemon transport request)
    with Daemon_error error when error.kind = "connect" -> None

  let transport_shutdown transport =
    let response =
      request_if_running transport
        (Json.Object [ ("op", Json.String "shutdown") ])
    in
    transport.registration <- None;
    (match transport.owner with
     | Some fd -> (try Unix.close fd with _ -> ())
     | None -> ());
    transport.owner <- None;
    match response with
    | None -> None
    | Some response ->
        let deadline = Unix.gettimeofday () +. 5.0 in
        let rec poll () =
          match discover transport with
          | _ ->
              if Unix.gettimeofday () < deadline then begin
                Thread.delay 0.05;
                poll ()
              end
              else
                raise (daemon_error "connect" "opencode-pty did not stop")
          | exception Daemon_error _ -> response
        in
        Some (poll ())

  let transport_handoff transport =
    Mutex.lock transport.startup_mutex;
    let result =
      try
        Ok
          (match (transport.owner, transport.registration) with
           | Some fd, Some registration ->
               let response =
                 try
                   owner_exchange transport fd
                     (Json.Object [ ("op", Json.String "prepare_handoff") ])
                 with exn -> raise (failure "response" exn)
               in
               if jstr response "type" <> Some "handoff" then
                 raise
                   (daemon_error "protocol" "Expected PTY handoff ticket");
               Some
                 (Json.Object
                    [
                      ( "directory",
                        Json.String
                          (Filename.concat transport.root transport.dir_id) );
                      ("instanceID", Json.String registration.instance_id);
                      ( "ticket",
                        Json.String
                          (Option.value (jstr response "ticket") ~default:"")
                      );
                      ( "expiresAt",
                        jnum
                          (Option.value (jint response "expires_at")
                             ~default:0) );
                    ])
           | _ -> None)
      with exn -> Error exn
    in
    Mutex.unlock transport.startup_mutex;
    match result with Ok value -> value | Error exn -> raise exn

  (* --- ProcessInfo <-> Info (index.ts toInfo/toPipeInfo) --- *)

  let parse_numeric_id id =
    let prefix = "pty_persistent_" in
    if
      String.length id > String.length prefix
      && String.sub id 0 (String.length prefix) = prefix
    then
      match
        int_of_string_opt
          (String.sub id (String.length prefix)
             (String.length id - String.length prefix))
      with
      | Some n when n >= 1 -> Some n
      | _ -> None
    else None

  let info_of_process process =
    let pty = Option.value (Json.find "pty" process) ~default:Json.Null in
    let command =
      match Json.find "command" process with
      | Some (Json.Array items) ->
          List.filter_map
            (function Json.String s -> Some s | _ -> None)
            items
      | _ -> []
    in
    let lifecycle =
      Option.value (Json.find "lifecycle" process) ~default:Json.Null
    in
    let status = Option.value (jstr lifecycle "status") ~default:"running" in
    Json.Object
      ([
         ( "id",
           Json.String
             (Printf.sprintf "pty_persistent_%d"
                (Option.value (jint process "id") ~default:0)) );
         ("title", Json.String (Option.value (jstr pty "title") ~default:""));
         ( "command",
           Json.String (match command with [] -> "" | head :: _ -> head) );
         ( "args",
           Json.Array
             (List.map
                (fun arg -> Json.String arg)
                (match command with [] -> [] | _ :: rest -> rest)) );
         ("cwd", Json.String (Option.value (jstr process "cwd") ~default:""));
         ( "status",
           Json.String (if status = "running" then "running" else "exited") );
         ("pid", jnum (Option.value (jint process "pid") ~default:0));
       ]
      @ (match (status, jint lifecycle "exit_code") with
         | "exited", Some code -> [ ("exitCode", jnum code) ]
         | _ -> [])
      @ [
          ( "sessionID",
            Json.String (Option.value (jstr process "group_id") ~default:"")
          );
          ( "userTitle",
            match Json.find "user_title" pty with
            | Some value -> value
            | None -> Json.Null );
          ( "foregroundProcess",
            match Json.find "foreground_process" pty with
            | Some value -> value
            | None -> Json.Null );
          ( "size",
            Json.Object
              [
                ("cols", jnum (Option.value (jint pty "cols") ~default:80));
                ("rows", jnum (Option.value (jint pty "rows") ~default:24));
              ] );
          ( "output",
            Json.Object
              [
                ( "head",
                  jnum (Option.value (jint process "output_head") ~default:0)
                );
                ( "tail",
                  jnum (Option.value (jint process "output_tail") ~default:0)
                );
              ] );
        ])

  let pipe_info_of_process process =
    let pipe = Option.value (Json.find "pipe" process) ~default:Json.Null in
    let lifecycle =
      Option.value (Json.find "lifecycle" process) ~default:Json.Null
    in
    Json.Object
      ([
         ("id", jnum (Option.value (jint process "id") ~default:0));
       ]
      @ (match jint process "pid" with
         | Some pid -> [ ("pid", jnum pid) ]
         | None -> [])
      @ [
          ( "command",
            match Json.find "command" process with
            | Some value -> value
            | None -> Json.Array [] );
          ("cwd", Json.String (Option.value (jstr process "cwd") ~default:""));
          ( "groupID",
            Json.String (Option.value (jstr process "group_id") ~default:"") );
          ( "lifecycle",
            Json.Object
              ([
                 ( "status",
                   Json.String
                     (Option.value (jstr lifecycle "status")
                        ~default:"running") );
               ]
              @ (match jint lifecycle "exit_code" with
                 | Some code -> [ ("exitCode", jnum code) ]
                 | None -> [])
              @ (match jstr lifecycle "signal" with
                 | Some signal -> [ ("signal", Json.String signal) ]
                 | None -> [])
              @ (match jstr lifecycle "message" with
                 | Some message -> [ ("message", Json.String message) ]
                 | None -> [])) );
          ( "outputTail",
            jnum (Option.value (jint process "output_tail") ~default:0) );
          ( "outputLines",
            jnum (Option.value (jint pipe "output_lines") ~default:0) );
          ( "outputPath",
            Json.String (Option.value (jstr pipe "output_path") ~default:"") );
        ]
      @ (match jstr pipe "output_error" with
         | Some error -> [ ("outputError", Json.String error) ]
         | None -> [])
      @ [
          ( "metadata",
            match Json.find "metadata" pipe with
            | Some value -> value
            | None -> Json.Object [] );
          ( "startedAt",
            jnum (Option.value (jint process "started_at") ~default:0) );
        ]
      @ (match jint process "exited_at" with
         | Some at -> [ ("exitedAt", jnum at) ]
         | None -> []))

  (* --- pipe processes (index.ts createPipe et al.) --- *)

  type pipe_create_input = {
    program : string;
    args : string list;
    cwd : string;
    env : (string * string) list;
    group_id : string;
    output_path : string;
    metadata : Json.t;
  }

  let signal_name = function
    | n when n = Sys.sigterm -> "SIGTERM"
    | n when n = Sys.sigint -> "SIGINT"
    | n when n = Sys.sigkill -> "SIGKILL"
    | n when n = Sys.sighup -> "SIGHUP"
    | n -> Printf.sprintf "SIG%d" n

  let signal_of_name = function
    | "SIGTERM" -> Some Sys.sigterm
    | "SIGINT" -> Some Sys.sigint
    | "SIGKILL" -> Some Sys.sigkill
    | _ -> None

  let resolve_program env program =
    if String.contains program '/' then
      try
        Unix.access program [ Unix.X_OK ];
        Some program
      with _ -> None
    else
      let path =
        match List.assoc_opt "PATH" env with
        | Some path -> path
        | None -> "/usr/local/bin:/usr/bin:/bin"
      in
      String.split_on_char ':' path
      |> List.find_map (fun dir ->
             let candidate = Filename.concat dir program in
             try
               Unix.access candidate [ Unix.X_OK ];
               Some candidate
             with _ -> None)

  let create_pipe_local ?id registry (input : pipe_create_input) =
    if not (Filename.is_relative input.cwd = false) then
      Error "cwd must be absolute"
    else if
      try (Unix.lstat input.output_path).Unix.st_kind = Unix.S_LNK
      with _ -> false
    then Error "output_path is a symlink"
    else
      match resolve_program input.env input.program with
      | None -> Error (input.program ^ ": No such file or directory")
      | Some program -> (
          try
            mkdir_p (Filename.dirname input.output_path);
            let output =
              Unix.openfile input.output_path
                [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
                0o644
            in
            let pid =
              match Unix.fork () with
              | 0 ->
                  (try ignore (Unix.setsid ()) with _ -> ());
                  (try Unix.chdir input.cwd with _ -> ());
                  let devnull =
                    Unix.openfile "/dev/null" [ Unix.O_CLOEXEC; Unix.O_RDONLY ] 0o666
                  in
                  Unix.dup2 devnull Unix.stdin;
                  Unix.dup2 output Unix.stdout;
                  Unix.dup2 output Unix.stderr;
                  (try
                     Unix.execve program
                       (Array.of_list (input.program :: input.args))
                       (Array.of_list
                          (List.map
                             (fun (key, value) -> key ^ "=" ^ value)
                             input.env))
                   with _ -> ());
                  Unix._exit 127
              | pid -> pid
            in
            Unix.close output;
            let pipe_id =
              match id with
              | Some id ->
                  registry.next_id <- max registry.next_id (id + 1);
                  id
              | None ->
                  let id = registry.next_id in
                  registry.next_id <- id + 1;
                  id
            in
            let pipe =
              {
                pipe_id;
                pipe_pid = Some pid;
                pipe_command = input.program :: input.args;
                pipe_cwd = input.cwd;
                group_id = input.group_id;
                lifecycle = "running";
                pipe_exit_code = None;
                pipe_signal = None;
                fail_message = None;
                output_tail = 0;
                output_path = input.output_path;
                output_lines = 0;
                output_error = None;
                metadata = input.metadata;
                pipe_started_at = now_ms ();
                pipe_exited_at = None;
                counted_offset = 0;
              }
            in
            registry.pipes <- registry.pipes @ [ pipe ];
            Ok pipe
          with Unix.Unix_error (error, _, _) ->
            Error (Unix.error_message error))

  let count_pipe_output (pipe : pipe_process) =
    try
      let ic = open_in_bin pipe.output_path in
      seek_in ic pipe.counted_offset;
      let rec go () =
        let chunk = Bytes.create 65536 in
        match input ic chunk 0 (Bytes.length chunk) with
        | 0 -> ()
        | n ->
            for i = 0 to n - 1 do
              if Bytes.get chunk i = '\n' then
                pipe.output_lines <- pipe.output_lines + 1
            done;
            pipe.counted_offset <- pipe.counted_offset + n;
            pipe.output_tail <- pipe.counted_offset;
            go ()
      in
      go ();
      close_in ic
    with exn ->
      if pipe.output_error = None then
        pipe.output_error <-
          Some
            (match exn with
             | Unix.Unix_error (error, _, _) -> Unix.error_message error
             | Sys_error message -> message
             | exn -> Printexc.to_string exn)

  let poll_pipes registry =
    List.iter
      (fun pipe ->
        count_pipe_output pipe;
        if pipe.lifecycle = "running" then
          match pipe.pipe_pid with
          | None -> ()
          | Some pid -> (
              match Unix.waitpid [ Unix.WNOHANG ] pid with
              | 0, _ -> ()
              | _, Unix.WEXITED code ->
                  pipe.lifecycle <- "exited";
                  pipe.pipe_exit_code <- Some code;
                  pipe.pipe_exited_at <- Some (now_ms ());
                  count_pipe_output pipe
              | _, Unix.WSIGNALED signal ->
                  pipe.lifecycle <- "exited";
                  pipe.pipe_signal <- Some (signal_name signal);
                  pipe.pipe_exited_at <- Some (now_ms ());
                  count_pipe_output pipe
              | _, Unix.WSTOPPED _ -> ()
              | exception Unix.Unix_error (Unix.ECHILD, _, _) ->
                  pipe.lifecycle <- "exited";
                  pipe.pipe_exited_at <- Some (now_ms ())
              | exception _ -> ()))
      registry.pipes

  let process_json_of_pipe (pipe : pipe_process) =
    Json.Object
      ([
         ("id", jnum pipe.pipe_id);
         ("mode", Json.String "pipe");
         ( "pid",
           match pipe.pipe_pid with
           | Some pid -> jnum pid
           | None -> Json.Null );
         ( "command",
           Json.Array (List.map (fun arg -> Json.String arg) pipe.pipe_command)
         );
         ("cwd", Json.String pipe.pipe_cwd);
         ("group_id", Json.String pipe.group_id);
         ( "lifecycle",
           Json.Object
             (match pipe.lifecycle with
              | "exited" ->
                  [
                    ("status", Json.String "exited");
                    ( "exit_code",
                      match pipe.pipe_exit_code with
                      | Some code -> jnum code
                      | None -> Json.Null );
                  ]
                  @ (match pipe.pipe_signal with
                     | Some signal -> [ ("signal", Json.String signal) ]
                     | None -> [])
              | "failed" ->
                  [
                    ("status", Json.String "failed");
                    ( "message",
                      Json.String
                        (Option.value pipe.fail_message ~default:"") );
                  ]
              | _ -> [ ("status", Json.String "running") ]) );
         ("output_head", jnum 0);
         ("output_tail", jnum pipe.output_tail);
         ("started_at", jnum pipe.pipe_started_at);
         ( "exited_at",
           match pipe.pipe_exited_at with
           | Some at -> jnum at
           | None -> Json.Null );
         ( "pipe",
           Json.Object
             ([
                ("output_path", Json.String pipe.output_path);
                ("output_lines", jnum pipe.output_lines);
              ]
             @ (match pipe.output_error with
                | Some error -> [ ("output_error", Json.String error) ]
                | None -> [])
             @ [ ("metadata", pipe.metadata) ]) );
       ])

  let process_json_of_terminal registry terminal =
    ignore registry;
    Json.Object
      [
        ("id", jnum terminal.numeric_id);
        ("mode", Json.String "pty");
        ("pid", jnum terminal.proc.pid);
        ( "command",
          Json.Array
            (List.map
               (fun arg -> Json.String arg)
               (terminal.command :: terminal.args)) );
        ("cwd", Json.String terminal.cwd);
        ("group_id", Json.String terminal.session_id);
        ( "lifecycle",
          Json.Object
            (match terminal.proc.exit_code with
             | Some code ->
                 [
                   ("status", Json.String "exited");
                   ("exit_code", jnum code);
                 ]
             | None -> [ ("status", Json.String "running") ]) );
        ( "output_head",
          jnum (terminal.proc.cursor - String.length terminal.proc.buffer) );
        ("output_tail", jnum terminal.proc.cursor);
        ("started_at", jnum terminal.started_at);
        ( "exited_at",
          match terminal.exited_at with
          | Some at -> jnum at
          | None -> Json.Null );
        ( "pty",
          Json.Object
            [
              ("title", Json.String (title_of terminal));
              ( "user_title",
                match terminal.user_title with
                | Some title -> Json.String title
                | None -> Json.Null );
              ( "foreground_process",
                match foreground_process terminal with
                | Some name -> Json.String name
                | None -> Json.Null );
              ("cols", jnum terminal.cols);
              ("rows", jnum terminal.rows);
            ] );
      ]

  let exited_json_of_pipe (pipe : pipe_process) =
    Json.Object
      ([
         ("type", Json.String "exited");
         ( "exit_code",
           match pipe.pipe_exit_code with
           | Some code -> jnum code
           | None -> Json.Null );
       ]
      @ (match pipe.pipe_signal with
         | Some signal -> [ ("signal", Json.String signal) ]
         | None -> [])
      @ [
          ("final_offset", jnum pipe.output_tail);
          ("output_lines", jnum pipe.output_lines);
        ]
      @ (match pipe.output_error with
         | Some error -> [ ("output_error", Json.String error) ]
         | None -> [])
      @ [
          ( "exited_at",
            jnum (Option.value pipe.pipe_exited_at ~default:(now_ms ())) );
        ])

  (* --- public registry: daemon-backed or in-process --- *)

  let make ?(on_event = fun _ _ -> ()) ?root ?handoff ?(daemon = true) () =
    if not daemon then make_local ~on_event ()
    else begin
      let root =
        match root with
        | Some root -> root
        | None ->
            Filename.concat (Global_paths.current ()).Global_paths.state "pty"
      in
      let transport =
        {
          root;
          dir_id = random_uuid ();
          registration = None;
          owner = None;
          owner_mutex = Mutex.create ();
          startup_mutex = Mutex.create ();
          closed = false;
          incompatible = None;
        }
      in
      let registry =
        {
          terminals = [];
          pipes = [];
          next_id = 1;
          current = Hashtbl.create 16;
          on_event;
          daemon = Some transport;
          handoff_expires_at = 0;
        }
      in
      (* A replacement must own its inherited daemon before the server
         becomes ready. Terminals are best-effort: any failure abandons
         the old daemon so the restart itself always succeeds. *)
      (match handoff with
       | None -> ()
       | Some handoff ->
           let found = ref None in
           (try
              let expires_at =
                Option.value (jint handoff "expiresAt") ~default:0
              in
              if expires_at <= now_ms () then
                raise
                  (daemon_error "registration" "PTY restart handoff expired");
              let directory =
                Option.value (jstr handoff "directory") ~default:""
              in
              transport.dir_id <- Filename.basename directory;
              let registration = discover_in directory in
              found := Some registration;
              if
                Some registration.instance_id <> jstr handoff "instanceID"
              then
                raise
                  (daemon_error "registration" "PTY restart daemon changed");
              claim transport registration (jstr handoff "ticket")
            with exn ->
              Printf.eprintf
                "Discarding PTY restart handoff; persistent terminals \
                 will start fresh: %s\n%!"
                (match exn with
                 | Daemon_error error -> error.message
                 | exn -> Printexc.to_string exn);
              (match !found with
               | Some registration ->
                   (try
                      ignore
                        (one_shot registration
                           (Json.Object [ ("op", Json.String "shutdown") ]))
                    with _ -> ())
               | None -> ());
              abandon transport));
      registry
    end

  let poll registry =
    match registry.daemon with
    | Some _ -> ()
    | None ->
        poll_local registry;
        poll_pipes registry

  let daemon_lookup transport numeric_id =
    try
      match
        request_if_running transport
          (Json.Object [ ("op", Json.String "get"); ("id", jnum numeric_id) ])
      with
      | None -> None
      | Some response ->
          if jstr response "type" = Some "process" then
            Json.find "process" response
          else None
    with Daemon_error error when error.kind = "request" -> None

  let list registry session_id =
    match registry.daemon with
    | None -> list_local registry session_id
    | Some transport -> (
        try
          match
            request_if_running transport
              (Json.Object
                 [ ("op", Json.String "list"); ("mode", Json.String "pty") ])
          with
          | None -> []
          | Some response -> (
              match Json.find "processes" response with
              | Some (Json.Array processes) ->
                  processes
                  |> List.filter (fun process ->
                         jstr process "mode" = Some "pty"
                         &&
                         match session_id with
                         | None -> true
                         | Some session_id ->
                             jstr process "group_id" = Some session_id)
                  |> List.map info_of_process
              | _ -> [])
        with Daemon_error _ -> [])

  let get registry id =
    match registry.daemon with
    | None -> get_local registry id
    | Some transport -> (
        match parse_numeric_id id with
        | None -> None
        | Some numeric_id -> (
            match
              try daemon_lookup transport numeric_id
              with Daemon_error _ -> None
            with
            | Some process when jstr process "mode" = Some "pty" ->
                Some (info_of_process process)
            | _ -> None))

  let env_json env =
    Json.Object (List.map (fun (key, value) -> (key, Json.String value)) env)

  let create registry ~session_id (input : create_input) =
    match registry.daemon with
    | None -> create_local registry ~session_id input
    | Some transport ->
        let cwd =
          match input.cwd with
          | Some cwd when cwd <> "" ->
              if Filename.is_relative cwd then
                Filename.concat (Sys.getcwd ()) cwd
              else cwd
          | _ -> "/"
        in
        (* opencode-pty's PTY library silently falls back to $HOME when
           the cwd is not a directory. *)
        let is_directory = try Sys.is_directory cwd with _ -> false in
        if not is_directory then
          Error (`Invalid_cwd (cwd, "cwd is not a directory: " ^ cwd))
        else
          try
            let response =
              request_daemon transport ~start:true
                (Json.Object
                   [
                     ("op", Json.String "create_pty");
                     ( "program",
                       Json.String
                         (match input.command with
                          | Some command when command <> "" -> command
                          | _ -> default_command ()) );
                     ( "args",
                       Json.Array
                         (List.map (fun arg -> Json.String arg) input.args) );
                     ("cwd", Json.String cwd);
                     ("title", Json.String input.title);
                     ("group_id", Json.String session_id);
                     ("env", env_json input.env);
                     ("cols", jnum (Option.value input.cols ~default:80));
                     ("rows", jnum (Option.value input.rows ~default:24));
                   ])
            in
            if jstr response "type" <> Some "created" then
              Error
                (`Unavailable
                   (Printf.sprintf "unexpected opencode-pty response: %s"
                      (Option.value (jstr response "type") ~default:"")))
            else
              match Json.find "process" response with
              | Some process ->
                  let info = info_of_process process in
                  registry.on_event "persistent-pty.added"
                    (Json.Object
                       [
                         ("sessionID", Json.String session_id);
                         ("terminal", info);
                       ]);
                  Ok info
              | None -> Error (`Unavailable "unexpected opencode-pty response")
          with Daemon_error error -> Error (`Unavailable error.message)

  (* Sends a terminal command that answers "ok" and marks the terminal
     as its session's current one. *)
  let daemon_command registry transport id op body =
    match get registry id with
    | None -> false
    | Some info -> (
        match parse_numeric_id id with
        | None -> false
        | Some numeric_id -> (
            try
              let response =
                request_daemon transport
                  (Json.Object
                     (("op", Json.String op) :: ("id", jnum numeric_id) :: body))
              in
              if jstr response "type" <> Some "ok" then false
              else begin
                (match jstr info "sessionID" with
                 | Some session_id ->
                     Hashtbl.replace registry.current session_id id
                 | None -> ());
                true
              end
            with Daemon_error _ -> false))

  let resize registry id ~cols ~rows ~attachment_id =
    match registry.daemon with
    | None -> resize_local registry id ~cols ~rows ~attachment_id
    | Some transport ->
        daemon_command registry transport id "resize"
          [
            ( "attachment_id",
              match attachment_id with
              | Some attachment_id -> Json.String attachment_id
              | None -> Json.Null );
            ("cols", jnum cols);
            ("rows", jnum rows);
          ]

  let control registry id ~attachment_id ~cols ~rows =
    match registry.daemon with
    | None -> control_local registry id ~attachment_id ~cols ~rows
    | Some transport ->
        daemon_command registry transport id "control"
          [
            ("attachment_id", Json.String attachment_id);
            ("cols", jnum cols);
            ("rows", jnum rows);
          ]

  let input registry id ~attachment_id ~cols ~rows data =
    match registry.daemon with
    | None -> input_local registry id ~attachment_id ~cols ~rows data
    | Some transport ->
        daemon_command registry transport id "input"
          [
            ("attachment_id", Json.String attachment_id);
            ("cols", jnum cols);
            ("rows", jnum rows);
            ("data_base64", Json.String (Websocket.base64_encode data));
          ]

  let rename registry id title =
    match registry.daemon with
    | None -> rename_local registry id title
    | Some transport -> (
        match (get registry id, parse_numeric_id id) with
        | Some before, Some numeric_id -> (
            try
              let response =
                request_daemon transport
                  (Json.Object
                     [
                       ("op", Json.String "rename");
                       ("id", jnum numeric_id);
                       ( "title",
                         match title with
                         | Some title -> Json.String title
                         | None -> Json.Null );
                     ])
              in
              if jstr response "type" <> Some "ok" then None
              else
                match get registry id with
                | Some info ->
                    registry.on_event "persistent-pty.updated"
                      (Json.Object
                         [
                           ( "sessionID",
                             Json.String
                               (Option.value (jstr before "sessionID")
                                  ~default:"") );
                           ("terminal", info);
                         ]);
                    Some info
                | None -> None
            with Daemon_error _ -> None)
        | _ -> None)

  let snapshot registry id =
    match registry.daemon with
    | None -> snapshot_local registry id
    | Some transport -> (
        match (get registry id, parse_numeric_id id) with
        | Some _, Some numeric_id -> (
            try
              let response =
                request_daemon transport
                  (Json.Object
                     [
                       ("op", Json.String "snapshot");
                       ("id", jnum numeric_id);
                     ])
              in
              if jstr response "type" <> Some "snapshot" then None
              else
                match Json.find "process" response with
                | Some process ->
                    Some
                      (Json.Object
                         [
                           ("info", info_of_process process);
                           ( "text",
                             Json.String
                               (Option.value (jstr response "text")
                                  ~default:"") );
                           ( "checkpoint",
                             Json.String
                               (Option.value
                                  (jstr response "checkpoint_base64")
                                  ~default:"") );
                           ( "cursor",
                             Json.Object
                               [
                                 ( "x",
                                   jnum
                                     (Option.value
                                        (jint response "cursor_x")
                                        ~default:0) );
                                 ( "y",
                                   jnum
                                     (Option.value
                                        (jint response "cursor_y")
                                        ~default:0) );
                               ] );
                         ])
                | None -> None
            with Daemon_error _ -> None)
        | _ -> None)

  let read registry ~session_id ~lines =
    match registry.daemon with
    | None -> read_local registry ~session_id ~lines
    | Some transport -> (
        match Hashtbl.find_opt registry.current session_id with
        | None -> None
        | Some id -> (
            match (get registry id, parse_numeric_id id) with
            | Some info, Some numeric_id
              when jstr info "sessionID" = Some session_id -> (
                try
                  let response =
                    request_daemon transport
                      (Json.Object
                         ([
                            ("op", Json.String "read_rows");
                            ("id", jnum numeric_id);
                          ]
                         @
                         match lines with
                         | Some lines -> [ ("rows", jnum lines) ]
                         | None -> []))
                  in
                  if jstr response "type" <> Some "rows" then None
                  else
                    match Json.find "process" response with
                    | Some process ->
                        let info = info_of_process process in
                        let size =
                          Option.value (Json.find "size" info)
                            ~default:Json.Null
                        in
                        let rows =
                          match Json.find "lines" response with
                          | Some (Json.Array items) ->
                              List.filter_map
                                (function Json.String s -> Some s | _ -> None)
                                items
                          | _ -> []
                        in
                        Some
                          (Json.Object
                             [
                               ("ptyID", Json.String id);
                               ( "title",
                                 Json.String
                                   (Option.value (jstr info "title")
                                      ~default:"") );
                               ( "cwd",
                                 Json.String
                                   (Option.value (jstr info "cwd") ~default:"")
                               );
                               ( "foregroundProcess",
                                 match Json.find "foregroundProcess" info with
                                 | Some value -> value
                                 | None -> Json.Null );
                               ( "screen",
                                 Json.Object
                                   [
                                     ( "text",
                                       Json.String
                                         (String.concat "\n" rows) );
                                     ( "cols",
                                       jnum
                                         (Option.value (jint size "cols")
                                            ~default:80) );
                                     ( "rows",
                                       jnum
                                         (Option.value (jint size "rows")
                                            ~default:24) );
                                     ( "cursor",
                                       Json.Object
                                         [
                                           ( "x",
                                             jnum
                                               (Option.value
                                                  (jint response "cursor_x")
                                                  ~default:0) );
                                           ( "y",
                                             jnum
                                               (Option.value
                                                  (jint response "cursor_y")
                                                  ~default:0) );
                                         ] );
                                   ] );
                             ])
                    | None -> None
                with Daemon_error _ -> None)
            | _ ->
                if Hashtbl.find_opt registry.current session_id = Some id then
                  Hashtbl.remove registry.current session_id;
                None))

  let remove registry id =
    match registry.daemon with
    | None -> remove_local registry id
    | Some transport -> (
        match (get registry id, parse_numeric_id id) with
        | Some info, Some numeric_id -> (
            try
              let response =
                request_daemon transport
                  (Json.Object
                     [
                       ("op", Json.String "terminate");
                       ("id", jnum numeric_id);
                     ])
              in
              if jstr response "type" <> Some "ok" then false
              else begin
                let session_id =
                  Option.value (jstr info "sessionID") ~default:""
                in
                if Hashtbl.find_opt registry.current session_id = Some id then
                  Hashtbl.remove registry.current session_id;
                registry.on_event "persistent-pty.removed"
                  (Json.Object
                     [
                       ("sessionID", Json.String session_id);
                       ("ptyID", Json.String id);
                     ]);
                true
              end
            with Daemon_error _ -> false)
        | _ -> false)

  let shutdown registry =
    registry.handoff_expires_at <- 0;
    match registry.daemon with
    | None -> shutdown_local registry
    | Some transport ->
        (try ignore (transport_shutdown transport) with Daemon_error _ -> ());
        Hashtbl.clear registry.current

  (* Whether a handoff to the next server is prepared and its ticket
     still valid: this server is being replaced, so the daemon's
     processes should be left running for the next one. A shutdown
     clears it. *)
  let handoff_prepared registry = now_ms () < registry.handoff_expires_at

  let handoff registry =
    match registry.daemon with
    | None -> None
    | Some transport ->
        let prepared = transport_handoff transport in
        (match prepared with
         | Some handoff ->
             registry.handoff_expires_at <-
               Option.value (jint handoff "expiresAt") ~default:0
         | None -> ());
        prepared

  (* Owner scope close without shutting the daemon down: the daemon
     exits on owner loss unless a handoff ticket is outstanding. *)
  let detach_daemon registry =
    match registry.daemon with
    | None -> ()
    | Some transport ->
        transport.closed <- true;
        (match transport.owner with
         | Some fd -> (try Unix.close fd with _ -> ())
         | None -> ());
        transport.owner <- None;
        transport.registration <- None

  let remove_session registry session_id =
    match registry.daemon with
    | None -> remove_session_local registry session_id
    | Some _ ->
        list registry (Some session_id)
        |> List.iter (fun info ->
               match jstr info "id" with
               | Some id -> ignore (remove registry id)
               | None -> ());
        Hashtbl.remove registry.current session_id

  let attach registry id ~cursor ~attachment_id ~role ~takeover ~on_event
      ~on_end =
    match registry.daemon with
    | None ->
        attach_local registry id ~cursor ~attachment_id ~role ~takeover
          ~on_event ~on_end
    | Some transport -> (
        match (get registry id, parse_numeric_id id) with
        | None, _ | _, None -> Error `Not_found
        | Some _, Some numeric_id -> (
            try
              let registration = connect_transport transport false in
              let fd =
                try connect_socket registration.socket
                with exn -> raise (failure "connect" exn)
              in
              let result =
                try
                  write_all fd
                    (encode_envelope registration.token
                       (Json.Object
                          [
                            ("op", Json.String "subscribe");
                            ("id", jnum numeric_id);
                            ("offset", jnum cursor);
                            ("attachment_id", Json.String attachment_id);
                            ("role", Json.String (role_string role));
                            ("takeover", Json.Bool takeover);
                          ]));
                  let initial =
                    match read_frame fd with
                    | None ->
                        raise
                          (daemon_error "connect"
                             "opencode-pty closed before attachment")
                    | Some payload -> check_response (decode_response payload)
                  in
                  if jstr initial "type" <> Some "attached" then
                    raise
                      (daemon_error "response"
                         (Printf.sprintf "unexpected opencode-pty response: %s"
                            (Option.value (jstr initial "type") ~default:"")));
                  Ok initial
                with exn -> Error exn
              in
              match result with
              | Error exn ->
                  (try Unix.close fd with _ -> ());
                  raise exn
              | Ok initial ->
                  (try Unix.setsockopt_float fd Unix.SO_RCVTIMEO 0.0
                   with _ -> ());
                  let process =
                    Option.value (Json.find "process" initial)
                      ~default:Json.Null
                  in
                  let info = info_of_process process in
                  let granted =
                    if jstr initial "role" = Some "controller" then Controller
                    else Observer
                  in
                  if granted = Controller then
                    (match jstr info "sessionID" with
                     | Some session_id ->
                         Hashtbl.replace registry.current session_id id
                     | None -> ());
                  let detached = ref false in
                  let activated = ref false in
                  let pump () =
                    (try
                       let rec go () =
                         match read_frame fd with
                         | None -> ()
                         | Some frame ->
                             if String.length frame > 0 && frame.[0] = '\000'
                             then begin
                               if String.length frame < 17 then
                                 raise
                                   (daemon_error "response"
                                      "invalid opencode-pty output frame");
                               let u64 offset =
                                 let value = ref 0 in
                                 for i = 0 to 7 do
                                   value :=
                                     (!value lsl 8)
                                     lor Char.code frame.[offset + i]
                                 done;
                                 !value
                               in
                               on_event
                                 (Output
                                    {
                                      start = u64 1;
                                      end_ = u64 9;
                                      data =
                                        String.sub frame 17
                                          (String.length frame - 17);
                                    })
                             end
                             else begin
                               let event = decode_response frame in
                               (match jstr event "type" with
                                | Some "resized" ->
                                    on_event
                                      (Resized
                                         {
                                           cols =
                                             Option.value
                                               (jint event "cols") ~default:0;
                                           rows =
                                             Option.value
                                               (jint event "rows") ~default:0;
                                           generation =
                                             Option.value
                                               (jint event "generation")
                                               ~default:0;
                                           checkpoint =
                                             Option.value
                                               (Machine_link.base64_decode
                                                  (Option.value
                                                     (jstr event
                                                        "checkpoint_base64")
                                                     ~default:""))
                                               ~default:"";
                                         })
                                | Some "controller_changed" ->
                                    on_event
                                      (Controller_changed
                                         {
                                           attachment_id =
                                             jstr event "attachment_id";
                                           generation =
                                             Option.value
                                               (jint event "generation")
                                               ~default:0;
                                         })
                                | Some "title_changed" ->
                                    on_event
                                      (Title_changed
                                         (Option.value (jstr event "title")
                                            ~default:""))
                                | Some "foreground_process_changed" ->
                                    on_event
                                      (Foreground_changed
                                         (jstr event "process"))
                                | Some "exited" ->
                                    (* A visible exit removes the
                                       terminal. *)
                                    ignore
                                      (Thread.create
                                         (fun () -> ignore (remove registry id))
                                         ());
                                    on_event
                                      (Exited
                                         {
                                           exit_code =
                                             jint event "exit_code";
                                           final_offset =
                                             Option.value
                                               (jint event "final_offset")
                                               ~default:0;
                                         })
                                | _ -> ())
                             end;
                             go ()
                       in
                       go ()
                     with _ -> ());
                    if not !detached then try on_end () with _ -> ()
                  in
                  Ok
                    {
                      info;
                      role = granted;
                      generation =
                        Option.value (jint initial "generation") ~default:0;
                      replay_requested =
                        Option.value (jint initial "requested_offset")
                          ~default:cursor;
                      replay_available =
                        Option.value (jint initial "available_offset")
                          ~default:0;
                      replay_end =
                        Option.value (jint initial "end_offset") ~default:0;
                      replay_truncated =
                        (match Json.find "truncated" initial with
                         | Some (Json.Bool value) -> value
                         | _ -> false);
                      replay_data =
                        Option.value
                          (Machine_link.base64_decode
                             (Option.value (jstr initial "replay_base64")
                                ~default:""))
                          ~default:"";
                      activate =
                        (fun () ->
                          if not !activated && not !detached then begin
                            activated := true;
                            ignore (Thread.create pump ())
                          end);
                      detach =
                        (fun () ->
                          if not !detached then begin
                            detached := true;
                            try Unix.close fd with _ -> ()
                          end);
                    }
            with Daemon_error _ -> Error `Not_found))

  (* Pipe processes over the daemon (index.ts createPipe et al.). Only
     a failure before the request was sent is safe to retry somewhere
     else: [request]/[response] map to [`Request], the rest to
     [`Unavailable]. *)
  let pipe_error error =
    if error.kind = "request" || error.kind = "response" then
      `Request error.message
    else `Unavailable error.message

  let create_pipe registry (input : pipe_create_input) =
    match registry.daemon with
    | None -> (
        match create_pipe_local registry input with
        | Ok pipe -> Ok (pipe_info_of_process (process_json_of_pipe pipe))
        | Error message -> Error (`Request message))
    | Some transport -> (
        try
          let response =
            request_daemon transport ~start:true
              (Json.Object
                 [
                   ("op", Json.String "create_pipe");
                   ("program", Json.String input.program);
                   ( "args",
                     Json.Array
                       (List.map (fun arg -> Json.String arg) input.args) );
                   ("cwd", Json.String input.cwd);
                   ("env", env_json input.env);
                   ("group_id", Json.String input.group_id);
                   ("output_path", Json.String input.output_path);
                   ("metadata", input.metadata);
                 ])
          in
          if jstr response "type" <> Some "created" then
            Error
              (`Request
                 (Printf.sprintf "unexpected opencode-pty response: %s"
                    (Option.value (jstr response "type") ~default:"")))
          else
            match Json.find "process" response with
            | Some process -> Ok (pipe_info_of_process process)
            | None -> Error (`Request "unexpected opencode-pty response")
        with Daemon_error error -> Error (pipe_error error))

  let wait_pipe registry pipe_id =
    match registry.daemon with
    | None -> (
        match
          List.find_opt (fun pipe -> pipe.pipe_id = pipe_id) registry.pipes
        with
        | None ->
            Error (`Request (Printf.sprintf "terminal %d not found" pipe_id))
        | Some pipe ->
            while pipe.lifecycle = "running" do
              poll_pipes registry;
              if pipe.lifecycle = "running" then Thread.delay 0.02
            done;
            Ok (exited_json_of_pipe pipe))
    | Some transport -> (
        try
          let attempt () =
            with_registration transport false (fun registration ->
                let fd =
                  try connect_socket registration.socket
                  with exn -> raise (failure "connect" exn)
                in
                (* Waits on its own connection, with no timeout, until
                   the pipe process exits. Never starts the daemon. *)
                (try Unix.setsockopt_float fd Unix.SO_RCVTIMEO 0.0 with _ -> ());
                let result =
                  try
                    write_all fd
                      (encode_envelope registration.token
                         (Json.Object
                            [
                              ("op", Json.String "wait");
                              ("id", jnum pipe_id);
                            ]));
                    match read_frame fd with
                    | None ->
                        (* The connection was open, so a missing reply
                           means the daemon went away while the process
                           ran. *)
                        raise
                          (daemon_error "connect"
                             "opencode-pty closed before the process exited")
                    | Some payload ->
                        let response =
                          check_response (decode_response payload)
                        in
                        if jstr response "type" <> Some "exited" then
                          raise
                            (daemon_error "response"
                               (Printf.sprintf
                                  "unexpected opencode-pty response: %s"
                                  (Option.value (jstr response "type")
                                     ~default:"")));
                        Ok response
                  with exn -> Error exn
                in
                (try Unix.close fd with _ -> ());
                match result with Ok json -> json | Error exn -> raise exn)
          in
          Ok
            (try attempt ()
             with Daemon_error error when error.kind = "registration" ->
               attempt ())
        with Daemon_error error -> Error (pipe_error error))

  let pipe_command registry request =
    match registry.daemon with
    | None -> Error (`Unavailable "Persistent PTYs are unavailable in this runtime")
    | Some transport -> (
        try
          let response = request_daemon transport request in
          if jstr response "type" = Some "ok" then Ok ()
          else
            Error
              (`Request
                 (Printf.sprintf "unexpected opencode-pty response: %s"
                    (Option.value (jstr response "type") ~default:"")))
        with Daemon_error error -> Error (pipe_error error))

  let signal_pipe registry pipe_id signal =
    match registry.daemon with
    | None -> (
        match
          List.find_opt (fun pipe -> pipe.pipe_id = pipe_id) registry.pipes
        with
        | None ->
            Error (`Request (Printf.sprintf "terminal %d not found" pipe_id))
        | Some pipe -> (
            match (signal_of_name signal, pipe.pipe_pid) with
            | Some number, Some pid ->
                (try Unix.kill (-pid) number
                 with _ -> (try Unix.kill pid number with _ -> ()));
                Ok ()
            | _ -> Error (`Request (Printf.sprintf "terminal %d not found" pipe_id))))
    | Some _ ->
        pipe_command registry
          (Json.Object
             [
               ("op", Json.String "signal");
               ("id", jnum pipe_id);
               ("signal", Json.String signal);
             ])

  let set_pipe_metadata registry pipe_id metadata =
    match registry.daemon with
    | None -> (
        match
          List.find_opt (fun pipe -> pipe.pipe_id = pipe_id) registry.pipes
        with
        | None ->
            Error (`Request (Printf.sprintf "terminal %d not found" pipe_id))
        | Some pipe ->
            pipe.metadata <- metadata;
            Ok ())
    | Some _ ->
        pipe_command registry
          (Json.Object
             [
               ("op", Json.String "set_metadata");
               ("id", jnum pipe_id);
               ("metadata", metadata);
             ])

  let terminate_pipe registry pipe_id =
    match registry.daemon with
    | None -> (
        match
          List.find_opt (fun pipe -> pipe.pipe_id = pipe_id) registry.pipes
        with
        | None ->
            Error (`Request (Printf.sprintf "terminal %d not found" pipe_id))
        | Some pipe ->
            (match pipe.pipe_pid with
             | Some pid when pipe.lifecycle = "running" ->
                 (try Unix.kill (-pid) Sys.sigterm
                  with _ -> (try Unix.kill pid Sys.sigterm with _ -> ()))
             | _ -> ());
            registry.pipes <-
              List.filter (fun other -> other.pipe_id <> pipe_id) registry.pipes;
            Ok ())
    | Some _ ->
        pipe_command registry
          (Json.Object
             [ ("op", Json.String "terminate"); ("id", jnum pipe_id) ])

  let list_pipes registry =
    match registry.daemon with
    | None ->
        poll_pipes registry;
        Ok
          (List.map
             (fun pipe -> pipe_info_of_process (process_json_of_pipe pipe))
             registry.pipes)
    | Some transport -> (
        try
          match
            request_if_running transport
              (Json.Object
                 [ ("op", Json.String "list"); ("mode", Json.String "pipe") ])
          with
          | None -> Ok []
          | Some response -> (
              match Json.find "processes" response with
              | Some (Json.Array processes) ->
                  Ok (List.map pipe_info_of_process processes)
              | _ ->
                  Error
                    (`Request
                       (Printf.sprintf "unexpected opencode-pty response: %s"
                          (Option.value (jstr response "type") ~default:""))))
        with Daemon_error error -> Error (pipe_error error))

  (* --- the daemon itself (opencode-pty daemon --runtime-dir --name) --- *)

  type daemon_state = {
    registry : registry;
    directory : string;
    socket_path : string;
    instance_id : string;
    token : string;
    mutable next_id : int;
    mutable owner : Unix.file_descr option;
    mutable ticket : (string * int) option;
    mutable stopping : bool;
    waiters : (int * Unix.file_descr * Mutex.t) list ref;
    state_mutex : Mutex.t;
  }

  let daemon_stop state =
    Mutex.lock state.state_mutex;
    let already = state.stopping in
    state.stopping <- true;
    Mutex.unlock state.state_mutex;
    if not already then begin
      (try Sys.remove (Filename.concat state.directory "service.json")
       with _ -> ());
      shutdown_local state.registry;
      List.iter
        (fun pipe ->
          match pipe.pipe_pid with
          | Some pid when pipe.lifecycle = "running" ->
              (try Unix.kill (-pid) Sys.sigterm
               with _ -> (try Unix.kill pid Sys.sigterm with _ -> ()))
          | _ -> ())
        state.registry.pipes;
      (try Sys.remove state.socket_path with _ -> ());
      Unix._exit 0
    end

  let daemon_reply fd write_mutex json =
    Mutex.lock write_mutex;
    (try write_all fd (encode_frame (Json.to_string json)) with _ -> ());
    Mutex.unlock write_mutex

  let daemon_error_reply message =
    Json.Object
      [ ("type", Json.String "error"); ("message", Json.String message) ]

  let daemon_ok = Json.Object [ ("type", Json.String "ok") ]

  let env_of_json json =
    match json with
    | Some (Json.Object fields) ->
        List.filter_map
          (function
            | key, Json.String value -> Some (key, value) | _ -> None)
          fields
    | _ -> []

  let strings_of_json json =
    match json with
    | Some (Json.Array items) ->
        List.filter_map (function Json.String s -> Some s | _ -> None) items
    | _ -> []

  let daemon_handle_inner state fd write_mutex request =
    let registry = state.registry in
    let op = Option.value (jstr request "op") ~default:"" in
    let id = Option.value (jint request "id") ~default:0 in
    let terminal () =
      List.find_opt
        (fun terminal -> terminal.numeric_id = id)
        registry.terminals
    in
    let pipe () =
      List.find_opt (fun pipe -> pipe.pipe_id = id) registry.pipes
    in
    let not_found =
      daemon_error_reply (Printf.sprintf "terminal %d not found" id)
    in
    match op with
    | "ping" ->
        Some
          (Json.Object
             [
               ("type", Json.String "pong");
               ("instance_id", Json.String state.instance_id);
               ("pid", jnum (Unix.getpid ()));
               ("protocol", jnum protocol_version);
               ("features", Json.Array []);
             ])
    | "list" ->
        poll_local registry;
        poll_pipes registry;
        let mode = Option.value (jstr request "mode") ~default:"" in
        let processes =
          (if mode = "pty" then
             List.map (process_json_of_terminal registry) registry.terminals
           else [])
          @
          if mode = "pipe" then List.map process_json_of_pipe registry.pipes
          else []
        in
        Some
          (Json.Object
             [
               ("type", Json.String "processes");
               ("processes", Json.Array processes);
             ])
    | "get" -> (
        poll_local registry;
        poll_pipes registry;
        match terminal () with
        | Some terminal ->
            Some
              (Json.Object
                 [
                   ("type", Json.String "process");
                   ("process", process_json_of_terminal registry terminal);
                 ])
        | None -> (
            match pipe () with
            | Some pipe ->
                Some
                  (Json.Object
                     [
                       ("type", Json.String "process");
                       ("process", process_json_of_pipe pipe);
                     ])
            | None -> Some not_found))
    | "create_pty" -> (
        let numeric_id = state.next_id in
        state.next_id <- numeric_id + 1;
        match
          create_local ~numeric_id registry
            ~session_id:
              (Option.value (jstr request "group_id") ~default:"")
            {
              command = jstr request "program";
              args = strings_of_json (Json.find "args" request);
              cwd = jstr request "cwd";
              title = Option.value (jstr request "title") ~default:"";
              env = env_of_json (Json.find "env" request);
              cols = jint request "cols";
              rows = jint request "rows";
            }
        with
        | Ok _ -> (
            match
              List.find_opt
                (fun terminal -> terminal.numeric_id = numeric_id)
                registry.terminals
            with
            | Some terminal ->
                Some
                  (Json.Object
                     [
                       ("type", Json.String "created");
                       ( "process",
                         process_json_of_terminal registry terminal );
                     ])
            | None -> Some not_found)
        | Error (`Invalid_cwd (_, message)) -> Some (daemon_error_reply message)
        | Error (`Unavailable message) -> Some (daemon_error_reply message))
    | "create_pipe" -> (
        let cwd = Option.value (jstr request "cwd") ~default:"" in
        if Filename.is_relative cwd then
          Some (daemon_error_reply "cwd must be absolute")
        else
          let numeric_id = state.next_id in
          state.next_id <- numeric_id + 1;
          match
            create_pipe_local ~id:numeric_id registry
              {
                program = Option.value (jstr request "program") ~default:"";
                args = strings_of_json (Json.find "args" request);
                cwd;
                env = env_of_json (Json.find "env" request);
                group_id = Option.value (jstr request "group_id") ~default:"";
                output_path =
                  Option.value (jstr request "output_path") ~default:"";
                metadata =
                  Option.value (Json.find "metadata" request)
                    ~default:(Json.Object []);
              }
          with
          | Ok pipe ->
              Some
                (Json.Object
                   [
                     ("type", Json.String "created");
                     ("process", process_json_of_pipe pipe);
                   ])
          | Error message -> Some (daemon_error_reply message))
    | "resize" | "control" | "input" -> (
        match terminal () with
        | None -> Some not_found
        | Some terminal ->
            let cols = Option.value (jint request "cols") ~default:terminal.cols in
            let rows = Option.value (jint request "rows") ~default:terminal.rows in
            let attachment_id = jstr request "attachment_id" in
            (match op with
             | "resize" ->
                 ignore
                   (resize_local registry terminal.id ~cols ~rows
                      ~attachment_id)
             | "control" ->
                 ignore
                   (control_local registry terminal.id
                      ~attachment_id:
                        (Option.value attachment_id ~default:"")
                      ~cols ~rows)
             | _ ->
                 ignore
                   (input_local registry terminal.id
                      ~attachment_id:
                        (Option.value attachment_id ~default:"")
                      ~cols ~rows
                      (Option.value
                         (Machine_link.base64_decode
                            (Option.value (jstr request "data_base64")
                               ~default:""))
                         ~default:"")));
            Some daemon_ok)
    | "rename" -> (
        match terminal () with
        | None -> Some (daemon_error_reply "terminal not found")
        | Some terminal ->
            let title =
              match Json.find "title" request with
              | Some (Json.String title) when title <> "" -> Some title
              | _ -> None
            in
            ignore (rename_local registry terminal.id title);
            Some daemon_ok)
    | "snapshot" -> (
        match terminal () with
        | None -> Some not_found
        | Some terminal -> (
            match snapshot_local registry terminal.id with
            | None -> Some not_found
            | Some snapshot ->
                let cursor =
                  Option.value (Json.find "cursor" snapshot) ~default:Json.Null
                in
                Some
                  (Json.Object
                     [
                       ("type", Json.String "snapshot");
                       ( "process",
                         process_json_of_terminal registry terminal );
                       ( "text",
                         Json.String
                           (Option.value (jstr snapshot "text") ~default:"")
                       );
                       ( "checkpoint_base64",
                         Json.String
                           (Option.value (jstr snapshot "checkpoint")
                              ~default:"") );
                       ("cursor_x", jnum (Option.value (jint cursor "x") ~default:0));
                       ("cursor_y", jnum (Option.value (jint cursor "y") ~default:0));
                     ])))
    | "read_rows" -> (
        match terminal () with
        | None -> Some not_found
        | Some terminal ->
            poll_local registry;
            let count =
              Option.value (jint request "rows") ~default:terminal.rows
            in
            Some
              (Json.Object
                 [
                   ("type", Json.String "rows");
                   ("process", process_json_of_terminal registry terminal);
                   ( "lines",
                     Json.Array
                       (List.map
                          (fun line -> Json.String line)
                          (screen_lines terminal count)) );
                   ("cursor_x", jnum (String.length terminal.current_line));
                   ( "cursor_y",
                     jnum
                       (min (terminal.rows - 1)
                          (List.length terminal.lines)) );
                 ]))
    | "terminate" -> (
        match terminal () with
        | Some terminal ->
            ignore (remove_local registry terminal.id);
            Some daemon_ok
        | None -> (
            match pipe () with
            | None -> Some not_found
            | Some pipe ->
                (match pipe.pipe_pid with
                 | Some pid when pipe.lifecycle = "running" ->
                     (try Unix.kill (-pid) Sys.sigterm
                      with _ -> (try Unix.kill pid Sys.sigterm with _ -> ()))
                 | _ -> ());
                registry.pipes <-
                  List.filter
                    (fun other -> other.pipe_id <> pipe.pipe_id)
                    registry.pipes;
                let waiters, rest =
                  List.partition
                    (fun (waiter_id, _, _) -> waiter_id = pipe.pipe_id)
                    !(state.waiters)
                in
                state.waiters := rest;
                List.iter
                  (fun (_, waiter_fd, waiter_mutex) ->
                    daemon_reply waiter_fd waiter_mutex
                      (daemon_error_reply "terminated"))
                  waiters;
                Some daemon_ok))
    | "signal" -> (
        match pipe () with
        | None -> Some not_found
        | Some pipe -> (
            match
              ( signal_of_name
                  (Option.value (jstr request "signal") ~default:""),
                pipe.pipe_pid )
            with
            | Some number, Some pid ->
                (try Unix.kill (-pid) number
                 with _ -> (try Unix.kill pid number with _ -> ()));
                Some daemon_ok
            | _ -> Some not_found))
    | "set_metadata" -> (
        match (pipe (), Json.find "metadata" request) with
        | Some pipe, Some (Json.Object _ as metadata) ->
            pipe.metadata <- metadata;
            Some daemon_ok
        | _ -> Some not_found)
    | "wait" -> (
        match pipe () with
        | None -> Some not_found
        | Some pipe ->
            poll_pipes registry;
            if pipe.lifecycle <> "running" then
              Some (exited_json_of_pipe pipe)
            else begin
              state.waiters := (pipe.pipe_id, fd, write_mutex) :: !(state.waiters);
              None
            end)
    | "subscribe" -> (
        match terminal () with
        | None -> Some not_found
        | Some terminal ->
            let send_event event =
              match event with
              | Output { start; end_; data } ->
                  let frame = Bytes.create (17 + String.length data) in
                  Bytes.set frame 0 '\000';
                  let put_u64 offset value =
                    for i = 0 to 7 do
                      Bytes.set frame (offset + i)
                        (Char.chr ((value lsr (56 - (8 * i))) land 0xff))
                    done
                  in
                  put_u64 1 start;
                  put_u64 9 end_;
                  Bytes.blit_string data 0 frame 17 (String.length data);
                  Mutex.lock write_mutex;
                  (try
                     write_all fd (encode_frame (Bytes.to_string frame))
                   with _ -> ());
                  Mutex.unlock write_mutex
              | Resized { cols; rows; generation; checkpoint } ->
                  daemon_reply fd write_mutex
                    (Json.Object
                       [
                         ("type", Json.String "resized");
                         ("cols", jnum cols);
                         ("rows", jnum rows);
                         ("generation", jnum generation);
                         ( "checkpoint_base64",
                           Json.String (Websocket.base64_encode checkpoint) );
                       ])
              | Exited { exit_code; final_offset } ->
                  daemon_reply fd write_mutex
                    (Json.Object
                       [
                         ("type", Json.String "exited");
                         ( "exit_code",
                           match exit_code with
                           | Some code -> jnum code
                           | None -> Json.Null );
                         ("final_offset", jnum final_offset);
                         ("exited_at", jnum (now_ms ()));
                       ])
              | Controller_changed { attachment_id; generation } ->
                  daemon_reply fd write_mutex
                    (Json.Object
                       [
                         ("type", Json.String "controller_changed");
                         ( "attachment_id",
                           match attachment_id with
                           | Some attachment_id -> Json.String attachment_id
                           | None -> Json.Null );
                         ("generation", jnum generation);
                       ])
              | Title_changed title ->
                  daemon_reply fd write_mutex
                    (Json.Object
                       [
                         ("type", Json.String "title_changed");
                         ("title", Json.String title);
                       ])
              | Foreground_changed process ->
                  daemon_reply fd write_mutex
                    (Json.Object
                       [
                         ("type", Json.String "foreground_process_changed");
                         ( "process",
                           match process with
                           | Some process -> Json.String process
                           | None -> Json.Null );
                       ])
            in
            (match
               attach_local registry terminal.id
                 ~cursor:(Option.value (jint request "offset") ~default:0)
                 ~attachment_id:
                   (Option.value (jstr request "attachment_id") ~default:"")
                 ~role:
                   (if jstr request "role" = Some "observer" then Observer
                    else Controller)
                 ~takeover:
                   (match Json.find "takeover" request with
                    | Some (Json.Bool value) -> value
                    | _ -> false)
                 ~on_event:send_event ~on_end:(fun () -> ())
             with
             | Error `Not_found -> Some not_found
             | Ok attachment ->
                 daemon_reply fd write_mutex
                   (Json.Object
                      [
                        ("type", Json.String "attached");
                        ( "process",
                          process_json_of_terminal registry terminal );
                        ("role", Json.String (role_string attachment.role));
                        ("generation", jnum attachment.generation);
                        ("requested_offset", jnum attachment.replay_requested);
                        ("available_offset", jnum attachment.replay_available);
                        ("end_offset", jnum attachment.replay_end);
                        ("truncated", Json.Bool attachment.replay_truncated);
                        ( "replay_base64",
                          Json.String
                            (Websocket.base64_encode attachment.replay_data) );
                      ]);
                 attachment.activate ();
                 (* The subscription lives until the client goes away. *)
                 ignore
                   (Thread.create
                      (fun () ->
                        (try
                           let rec drain () =
                             match read_frame fd with
                             | None -> ()
                             | Some _ -> drain ()
                           in
                           drain ()
                         with _ -> ());
                        attachment.detach ())
                      ());
                 None))
    | "prepare_handoff" ->
        if state.owner <> Some fd then
          Some (daemon_error_reply "not the daemon owner")
        else begin
          let ticket = random_token () in
          let expires_at = now_ms () + handoff_ttl_ms in
          state.ticket <- Some (ticket, expires_at);
          Some
            (Json.Object
               [
                 ("type", Json.String "handoff");
                 ("ticket", Json.String ticket);
                 ("expires_at", jnum expires_at);
               ])
        end
    | "shutdown" ->
        daemon_reply fd write_mutex daemon_ok;
        ignore (Thread.create (fun () -> daemon_stop state) ());
        None
    | _ ->
        Some
          (daemon_error_reply
             (Printf.sprintf "unsupported request: %s" op))

  (* Subscribe and wait connections stay open after their first
     reply (or instead of one); every other request is one-shot
     unless it is the ownership connection. *)
  let daemon_handle state fd write_mutex request =
    let reply = daemon_handle_inner state fd write_mutex request in
    let keep_open =
      match jstr request "op" with
      | Some ("subscribe" | "wait") -> reply = None
      | _ -> false
    in
    (reply, keep_open)

  let daemon_serve_connection state fd =
    let write_mutex = Mutex.create () in
    let is_owner = ref false in
    (try
       let rec loop () =
         match read_frame fd with
         | None -> ()
         | Some payload -> (
             match Json.parse payload with
             | Ok envelope
               when jstr envelope "token" = Some state.token -> (
                 match Json.find "request" envelope with
                 | Some request ->
                     if jstr request "op" = Some "own" then begin
                       let ticket = jstr request "ticket" in
                       let valid_ticket =
                         match (state.ticket, ticket) with
                         | Some (expected, expires_at), Some ticket ->
                             ticket = expected && now_ms () < expires_at
                         | _ -> false
                       in
                       if
                         jstr request "instance_id"
                         <> Some state.instance_id
                       then
                         daemon_reply fd write_mutex
                           (daemon_error_reply "authentication failed")
                       else if state.owner <> None && not valid_ticket then
                         daemon_reply fd write_mutex
                           (daemon_error_reply "invalid handoff ticket")
                       else begin
                         (match state.owner with
                          | Some old when old <> fd ->
                              (try Unix.close old with _ -> ())
                          | _ -> ());
                         state.owner <- Some fd;
                         state.ticket <- None;
                         is_owner := true;
                         daemon_reply fd write_mutex
                           (Json.Object [ ("type", Json.String "owned") ]);
                         loop ()
                       end
                     end
                     else begin
                       let reply, keep_open =
                         daemon_handle state fd write_mutex request
                       in
                       (match reply with
                        | Some reply -> daemon_reply fd write_mutex reply
                        | None -> ());
                       (* The ownership connection stays open for later
                          requests, such as handoff preparation. *)
                       if !is_owner || keep_open then loop ()
                     end
                 | None ->
                     daemon_reply fd write_mutex
                       (daemon_error_reply "authentication failed"))
             | _ ->
                 daemon_reply fd write_mutex
                   (daemon_error_reply "authentication failed"))
       in
       loop ()
     with _ -> ());
    if !is_owner && state.owner = Some fd then begin
      state.owner <- None;
      (* Owner loss ends the daemon unless a handoff ticket is
         outstanding; then it waits for the replacement to claim it
         before the ticket expires. *)
      match state.ticket with
      | Some (_, expires_at) when now_ms () < expires_at ->
          ignore
            (Thread.create
               (fun () ->
                 let rec wait () =
                   if state.owner <> None || state.stopping then ()
                   else if now_ms () >= expires_at then daemon_stop state
                   else begin
                     Thread.delay 0.05;
                     wait ()
                   end
                 in
                 wait ())
               ())
      | _ -> daemon_stop state
    end;
    (try Unix.close fd with _ -> ())

  let serve_daemon ~root ~name =
    let directory = Filename.concat root name in
    mkdir_p directory;
    let socket_path = Filename.concat directory "socket" in
    (try Sys.remove socket_path with _ -> ());
    let registry = make_local () in
    let state =
      {
        registry;
        directory;
        socket_path;
        instance_id = random_uuid ();
        token = random_token ();
        next_id = 1;
        owner = None;
        ticket = None;
        stopping = false;
        waiters = ref [];
        state_mutex = Mutex.create ();
      }
    in
    let listener = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
    Unix.set_close_on_exec listener;
    Unix.bind listener (Unix.ADDR_UNIX socket_path);
    Unix.listen listener 64;
    (* Each daemon owns the runtime directory <root>/<id>; the
       registration is how the next server finds it. *)
    let oc =
      Unix.openfile
        (Filename.concat directory "service.json")
        [ Unix.O_CLOEXEC; Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC ]
        0o600
    in
    write_all oc
      (Json.to_string
         (Json.Object
            [
              ("instance_id", Json.String state.instance_id);
              ("pid", jnum (Unix.getpid ()));
              ("protocol", jnum protocol_version);
              ("socket", Json.String socket_path);
              ("token", Json.String state.token);
              ("features", Json.Array []);
            ]));
    Unix.close oc;
    (try Unix.chmod (Filename.concat directory "service.json") 0o600
     with _ -> ());
    (* Poll terminals and pipes; wake waiters on exit. *)
    ignore
      (Thread.create
         (fun () ->
           while not state.stopping do
             (try
                poll_local registry;
                poll_pipes registry;
                let ready, rest =
                  List.partition
                    (fun (pipe_id, _, _) ->
                      match
                        List.find_opt
                          (fun pipe -> pipe.pipe_id = pipe_id)
                          registry.pipes
                      with
                      | Some pipe -> pipe.lifecycle <> "running"
                      | None -> true)
                    !(state.waiters)
                in
                state.waiters := rest;
                List.iter
                  (fun (pipe_id, waiter_fd, waiter_mutex) ->
                    match
                      List.find_opt
                        (fun pipe -> pipe.pipe_id = pipe_id)
                        registry.pipes
                    with
                    | Some pipe ->
                        daemon_reply waiter_fd waiter_mutex
                          (exited_json_of_pipe pipe)
                    | None -> ())
                  ready
              with _ -> ());
             Thread.delay 0.02
           done)
         ());
    while not state.stopping do
      let fd, _ = Unix.accept ~cloexec:true listener in
      ignore (Thread.create (daemon_serve_connection state) fd)
    done

  let () = daemon_server_hook := serve_daemon

  (* opencode-pty daemon --runtime-dir <root> --name <id> *)
  let daemon_main argv =
    let root = ref "" in
    let name = ref "" in
    let rec go = function
      | [] -> ()
      | "daemon" :: rest -> go rest
      | "--runtime-dir" :: value :: rest ->
          root := value;
          go rest
      | "--name" :: value :: rest ->
          name := value;
          go rest
      | _ :: rest -> go rest
    in
    go argv;
    if !root = "" || !name = "" then 1
    else begin
      serve_daemon ~root:!root ~name:!name;
      0
    end

end
