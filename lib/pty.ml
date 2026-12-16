(* PTY sessions, 1:1 semantic replica of opencode.
   Mirrors packages/core/src/pty.ts (location-scoped terminals),
   packages/core/src/pty/protocol.ts (websocket wire protocol),
   packages/core/src/pty/ticket.ts (connect tickets),
   packages/core/src/persistent-pty/index.ts (session terminals) and
   schema/src/{pty,persistent-pty,pty-ticket}.ts.

   The original spawns through bun-pty / @lydell/node-pty and runs
   persistent terminals in the external opencode-pty daemon so they
   survive a server restart. Here a small C stub (pty_stubs.c,
   forkpty) is the native binding and persistent terminals live in
   this process: every route, frame and error shape matches, but a
   restart loses persistent terminals and handoff answers null.
   The server is single-threaded, so registries poll their masters
   on each operation and on every socket-loop tick instead of
   receiving native data callbacks. *)

external spawn_native :
  string array -> string array -> string -> int -> int -> int * Unix.file_descr
  = "ocaml_pty_spawn"

external resize_native : Unix.file_descr -> int -> int -> unit
  = "ocaml_pty_resize"

let buffer_limit = 1024 * 1024 * 2
let exited_limit = 25
let replay_chunk = 64 * 1024

let now_ms () = int_of_float (Unix.gettimeofday () *. 1000.)

let random_uuid () =
  let hex = "0123456789abcdef" in
  String.init 36 (fun i ->
      match i with
      | 8 | 13 | 18 | 23 -> '-'
      | 14 -> '4'
      | 19 -> hex.[8 + Random.int 4]
      | _ -> hex.[Random.int 16])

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
  }

  type registry = {
    mutable terminals : terminal list;
    mutable next_id : int;
    current : (string, string) Hashtbl.t;
    on_event : string -> Json.t -> unit;
  }

  let make ?(on_event = fun _ _ -> ()) () =
    { terminals = []; next_id = 1; current = Hashtbl.create 16; on_event }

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
          let text = really_input_string ic (in_channel_length ic) in
          close_in ic;
          Some text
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

  let poll registry =
    List.iter (poll_terminal registry) (List.rev registry.terminals)

  let list registry session_id =
    poll registry;
    registry.terminals
    |> List.filter (fun terminal ->
           match session_id with
           | None -> true
           | Some session_id -> terminal.session_id = session_id)
    |> List.map info_json

  let get registry id =
    poll registry;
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

  let create registry ~session_id input =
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
        let numeric_id = registry.next_id in
        registry.next_id <- numeric_id + 1;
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

  let resize registry id ~cols ~rows ~attachment_id:_ =
    poll registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        do_resize registry terminal ~cols ~rows;
        true

  let control registry id ~attachment_id ~cols ~rows =
    poll registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        if terminal.controller = Some attachment_id then
          do_resize registry terminal ~cols ~rows;
        true

  let input registry id ~attachment_id ~cols ~rows data =
    poll registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        if terminal.controller = Some attachment_id then begin
          do_resize registry terminal ~cols ~rows;
          if terminal.proc.exit_code = None then
            write_proc terminal.proc data
        end;
        true

  let rename registry id title =
    poll registry;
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

  let snapshot registry id =
    poll registry;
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

  let read registry ~session_id ~lines =
    poll registry;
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

  let remove registry id =
    poll registry;
    match find registry id with
    | None -> false
    | Some terminal ->
        remove_terminal registry terminal ~publish:true;
        true

  let shutdown registry =
    List.iter
      (fun terminal -> remove_terminal registry terminal ~publish:false)
      (List.rev registry.terminals);
    Hashtbl.clear registry.current

  let remove_session registry session_id =
    poll registry;
    registry.terminals
    |> List.filter (fun terminal -> terminal.session_id = session_id)
    |> List.iter (fun terminal ->
           remove_terminal registry terminal ~publish:true);
    Hashtbl.remove registry.current session_id

  let attach registry id ~cursor ~attachment_id ~role ~takeover ~on_event
      ~on_end =
    poll registry;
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
end
