(* Scripted host world for the service differential oracle.
   The real lib/service.ml (oracle_src/service.ml) runs against
   this module in place of Unix/Sys host seams: a scripted
   filesystem, process table, clock, rng, socket/HTTP servers,
   listen/accept scripts and environment. Every host operation
   appends one deterministic line to the log; the SLA port
   mirrors the identical world and log (SvcWorld in
   service.sla). No real time, processes, sockets or randomness
   enter the differential. *)

type error =
  | EEXIST
  | ENOENT
  | EACCES
  | EISDIR
  | ENOTDIR
  | ENOTEMPTY
  | ECONNREFUSED
  | EADDRINUSE
  | EPERM
  | ESRCH
  | EINPROGRESS
  | EINVAL
  | EPIPE
  | ELOOP
  | ENAMETOOLONG
  | EAGAIN
  | ECONNRESET
  | ETIMEDOUT
  | EBADF
  | ECHILD
  | ENOSPC

exception Unix_error of error * string * string

let error_name = function
  | EEXIST -> "EEXIST"
  | ENOENT -> "ENOENT"
  | EACCES -> "EACCES"
  | EISDIR -> "EISDIR"
  | ENOTDIR -> "ENOTDIR"
  | ENOTEMPTY -> "ENOTEMPTY"
  | ECONNREFUSED -> "ECONNREFUSED"
  | EADDRINUSE -> "EADDRINUSE"
  | EPERM -> "EPERM"
  | ESRCH -> "ESRCH"
  | EINPROGRESS -> "EINPROGRESS"
  | EINVAL -> "EINVAL"
  | EPIPE -> "EPIPE"
  | ELOOP -> "ELOOP"
  | ENAMETOOLONG -> "ENAMETOOLONG"
  | EAGAIN -> "EAGAIN"
  | ECONNRESET -> "ECONNRESET"
  | ETIMEDOUT -> "ETIMEDOUT"
  | EBADF -> "EBADF"
  | ECHILD -> "ECHILD"
  | ENOSPC -> "ENOSPC"

let error_of_name = function
  | "EEXIST" -> EEXIST
  | "ENOENT" -> ENOENT
  | "EACCES" -> EACCES
  | "EISDIR" -> EISDIR
  | "ENOTDIR" -> ENOTDIR
  | "ENOTEMPTY" -> ENOTEMPTY
  | "ECONNREFUSED" -> ECONNREFUSED
  | "EADDRINUSE" -> EADDRINUSE
  | "EPERM" -> EPERM
  | "ESRCH" -> ESRCH
  | "EINPROGRESS" -> EINPROGRESS
  | "EINVAL" -> EINVAL
  | "EPIPE" -> EPIPE
  | "ELOOP" -> ELOOP
  | "ENAMETOOLONG" -> ENAMETOOLONG
  | "EAGAIN" -> EAGAIN
  | "ECONNRESET" -> ECONNRESET
  | "ETIMEDOUT" -> ETIMEDOUT
  | "EBADF" -> EBADF
  | "ECHILD" -> ECHILD
  | _ -> ENOSPC

let error_message e =
  let real =
    match e with
    | EEXIST -> Unix.EEXIST
    | ENOENT -> Unix.ENOENT
    | EACCES -> Unix.EACCES
    | EISDIR -> Unix.EISDIR
    | ENOTDIR -> Unix.ENOTDIR
    | ENOTEMPTY -> Unix.ENOTEMPTY
    | ECONNREFUSED -> Unix.ECONNREFUSED
    | EADDRINUSE -> Unix.EADDRINUSE
    | EPERM -> Unix.EPERM
    | ESRCH -> Unix.ESRCH
    | EINPROGRESS -> Unix.EINPROGRESS
    | EINVAL -> Unix.EINVAL
    | EPIPE -> Unix.EPIPE
    | ELOOP -> Unix.ELOOP
    | ENAMETOOLONG -> Unix.ENAMETOOLONG
    | EAGAIN -> Unix.EAGAIN
    | ECONNRESET -> Unix.ECONNRESET
    | ETIMEDOUT -> Unix.ETIMEDOUT
    | EBADF -> Unix.EBADF
    | ECHILD -> Unix.ECHILD
    | ENOSPC -> Unix.ENOSPC
  in
  Unix.error_message real

let exn_text = function
  | Unix_error (e, fn, arg) ->
      Printf.sprintf "Unix.Unix_error(Unix.%s, %S, %S)" (error_name e) fn arg
  | Failure m -> Printf.sprintf "Failure(%S)" m
  | Sys_error m -> Printf.sprintf "Sys_error(%S)" m
  | Not_found -> "Not_found"
  | Exit -> "Exit"
  | e -> Printexc.to_string e

let sigkill = Sys.sigkill
let sigterm = Sys.sigterm
let sigill = Sys.sigill
let sigsegv = Sys.sigsegv
let sigabrt = Sys.sigabrt

type file_descr = int
type open_flag = O_RDONLY | O_WRONLY | O_RDWR | O_CREAT | O_TRUNC | O_CLOEXEC | O_APPEND
type wait_flag = WNOHANG
type process_status = WEXITED of int | WSIGNALED of int | WSTOPPED of int
type inet_addr = string
type sockaddr = ADDR_INET of inet_addr * int
type host_entry = { h_addr_list : inet_addr array }

type socket_domain = PF_INET | PF_UNIX
type socket_type = SOCK_STREAM | SOCK_DGRAM
let stderr = 2

(* --- escaping / log --- *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c when Char.code c < 0x20 || Char.code c >= 0x7f ->
          Buffer.add_string buf (Printf.sprintf "\\x%02x" (Char.code c))
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let log_rev : string list ref = ref []
let add_log line = log_rev := line :: !log_rev
let log_entries () = List.rev !log_rev

(* --- state --- *)

type fs_entry = { mutable kind : int; mutable data : string; mutable mode : int }
(* kind 0 file, 1 dir *)

let fs : (string * fs_entry) list ref = ref []
let fs_errors : (string * string * error) list ref = ref []
let now_ms = ref 0
let my_pid = ref 4242
let rng_seed = ref 1
let rng_pos = ref 0
let cur_state = ref "/state"
let cur_config = ref "/config"
let env_pairs : (string * string) list ref = ref []
let env_list : string list ref = ref []
let temp_counter = ref 0
let next_pid = ref 5000
let stop_after = ref (-1)
let stop_calls = ref 0

type event = { at : int; kind : int; path : string; text : string; pid : int; code : int }
(* kind 0 write file, 1 remove file, 2 server up (path=host, code=port, text=raw),
   3 server down, 4 proc exit (pid, code: >=0 exited code, <0 signaled -code) *)

let events : event list ref = ref []

type server = {
  host : string;
  port : int;
  mutable up : bool;
  mutable raw : string;
  mutable chunk : int;
  mutable stall : bool;
}

let servers : server list ref = ref []
let resolvable : string list ref = ref []

type sock_script = {
  connect_kind : int; (* 0 progress ok, 1 timeout, 2 progress err, 3 raise, 4 immediate *)
  connect_err : error;
  raw : string;
  chunk : int;
  stall : bool;
}

let sock_scripts : sock_script list ref = ref []
let https_queue : (string, string) result list ref = ref []

type proc = {
  pid : int;
  child : bool;
  mutable alive : bool;
  mutable exit_done : bool;
  mutable exit_kind : int; (* 1 exited, 2 signaled *)
  mutable exit_code : int;
  mutable polls_left : int;
  mutable term_polls : int;
  mutable kill_polls : int;
  eperm : bool;
  mutable reaped : bool;
  mutable stderr_path : string;
  mutable stderr_text : string;
  mutable srv_host : string;
  mutable srv_port : int;
}

let procs : proc list ref = ref []

type spawn_script = {
  fail_err : error option;
  exit_kind : int; (* 0 run, 1 exit after polls, 2 signal after polls *)
  exit_code : int;
  exit_polls : int;
  term_polls : int;
  kill_polls : int;
  stderr_text : string;
  reg_delay : int;
  reg_file : string;
  reg_text : string;
  srv_host : string;
  srv_port : int;
  srv_raw : string;
  srv_chunk : int;
  stdout_text : string;
}

let spawn_scripts : spawn_script list ref = ref []

type listen_script = { kind : int; err : error; bound : int }
(* kind 0 ok, 1 unix err, 2 resolve fail *)

let listen_scripts : listen_script list ref = ref []
let listen_counter = ref 0

type accept_entry = {
  a_method : string;
  a_path : string;
  a_query : (string * string) list;
  a_headers : (string * string) list;
  a_body : string;
  a_route : string;
  a_params : (string * string) list;
}

let accept_queue : accept_entry option list ref = ref []
let handler_queue : (int * (string * string) list * string) option list ref = ref []
let ifaces : (string * (string * string * bool) list) list ref = ref []
let ifaces_error = ref false

type fd_state = {
  kind : int; (* 0 file 1 socket 2 pipe_read 3 pipe_write 4 listen 5 devnull 6 stderr *)
  path : string;
  mutable off : int;
  mutable buf : string;
  mutable pos : int;
  mutable chunk : int;
  mutable stall : bool;
  mutable conn_state : int; (* 0 new 1 progress_ok 2 progress_timeout 3 progress_err 4 immediate *)
  mutable conn_err : error;
  mutable bound : int;
  pair : int;
  mutable writer_pid : int;
  mutable closed : bool;
}

let fds : (int * fd_state) list ref = ref []
let next_fd = ref 3

let reset ~seed ~pid ~state ~config =
  log_rev := [];
  fs := [];
  fs_errors := [];
  now_ms := 1700000000000;
  my_pid := pid;
  rng_seed := seed;
  rng_pos := 0;
  cur_state := state;
  cur_config := config;
  env_pairs := [];
  env_list := [];
  temp_counter := 0;
  next_pid := 5000;
  stop_after := -1;
  stop_calls := 0;
  events := [];
  servers := [];
  resolvable := [ "localhost"; "127.0.0.1"; "::1" ];
  sock_scripts := [];
  https_queue := [];
  procs := [];
  spawn_scripts := [];
  listen_scripts := [];
  listen_counter := 0;
  accept_queue := [];
  handler_queue := [];
  ifaces := [];
  ifaces_error := false;
  fds := [];
  next_fd := 3

(* --- setup helpers for the harness --- *)

let add_file path data mode = fs := (path, { kind = 0; data; mode }) :: !fs
let add_dir path = fs := (path, { kind = 1; data = ""; mode = 0o755 }) :: !fs
let add_fs_error op path err = fs_errors := !fs_errors @ [ (op, path, err) ]
let set_env pairs = env_pairs := pairs
let set_env_list entries = env_list := entries
let add_host h = resolvable := h :: !resolvable

let set_server host port raw chunk stall =
  servers := { host; port; up = true; raw; chunk; stall } :: !servers

let push_sock connect_kind connect_err raw chunk stall =
  sock_scripts := !sock_scripts @ [ { connect_kind; connect_err; raw; chunk; stall } ]

let push_https_ok raw = https_queue := !https_queue @ [ Ok raw ]
let push_https_err msg = https_queue := !https_queue @ [ Error msg ]

let add_external pid term_polls kill_polls eperm =
  procs :=
    {
      pid;
      child = false;
      alive = true;
      exit_done = false;
      exit_kind = 1;
      exit_code = 0;
      polls_left = -1;
      term_polls;
      kill_polls;
      eperm;
      reaped = false;
      stderr_path = "";
      stderr_text = "";
      srv_host = "";
      srv_port = 0;
    }
    :: !procs

let default_spawn =
  {
    fail_err = None;
    exit_kind = 0;
    exit_code = 0;
    exit_polls = 0;
    term_polls = 0;
    kill_polls = 0;
    stderr_text = "";
    reg_delay = -1;
    reg_file = "";
    reg_text = "";
    srv_host = "";
    srv_port = 0;
    srv_raw = "";
    srv_chunk = 4096;
    stdout_text = "";
  }

let push_spawn s = spawn_scripts := !spawn_scripts @ [ s ]
let push_listen kind err bound = listen_scripts := !listen_scripts @ [ { kind; err; bound } ]
let push_accept e = accept_queue := !accept_queue @ [ Some e ]
let push_accept_none () = accept_queue := !accept_queue @ [ None ]
let push_handler h = handler_queue := !handler_queue @ [ h ]
let set_stop_after n = stop_after := n
let set_interfaces entries = ifaces := entries
let set_interfaces_error () = ifaces_error := true

let schedule at kind path text pid code =
  events := !events @ [ { at; kind; path; text; pid; code } ]

let schedule_write at path text = schedule (!now_ms + at) 0 path text 0 0
let schedule_remove at path = schedule (!now_ms + at) 1 path "" 0 0
let schedule_server at host port raw = schedule (!now_ms + at) 2 host raw 0 port
let schedule_proc_exit at pid code = schedule (!now_ms + at) 4 "" "" pid code

let find_proc pid = List.find_opt (fun p -> p.pid = pid) !procs
let find_server host port = List.find_opt (fun s -> s.host = host && s.port = port) !servers
let find_fd fd = List.find_opt (fun (n, _) -> n = fd) !fds |> Option.map snd

let fs_find path = List.find_opt (fun (p, _) -> p = path) !fs |> Option.map snd

let fs_set path kind data mode =
  match fs_find path with
  | Some e ->
      e.kind <- kind;
      e.data <- data;
      e.mode <- mode
  | None -> fs := (path, { kind; data; mode }) :: !fs

let take_fs_error op path =
  let rec go acc = function
    | [] -> None
    | (o, p, e) :: rest ->
        if o = op && p = path then begin
          fs_errors := List.rev acc @ rest;
          Some e
        end
        else go ((o, p, e) :: acc) rest
  in
  go [] !fs_errors

let do_exit p =
  if p.alive then begin
    p.alive <- false;
    p.exit_done <- true;
    if p.exit_kind = 1 then
      add_log (Printf.sprintf "proc_exit %d exited %d" p.pid p.exit_code)
    else add_log (Printf.sprintf "proc_exit %d signaled %d" p.pid p.exit_code);
    if p.stderr_path <> "" then begin
      fs_set p.stderr_path 0 p.stderr_text 0o600;
      add_log
        (Printf.sprintf "proc_stderr %s %d:%s" p.stderr_path
           (String.length p.stderr_text) (esc p.stderr_text))
    end;
    if p.srv_host <> "" then begin
      (match find_server p.srv_host p.srv_port with
       | Some s -> s.up <- false
       | None -> ());
      add_log (Printf.sprintf "server_down %s:%d" p.srv_host p.srv_port)
    end
  end

let fire_event (e : event) =
  match e.kind with
  | 0 ->
      fs_set e.path 0 e.text 0o600;
      add_log (Printf.sprintf "event_write %s %d:%s" e.path (String.length e.text) (esc e.text))
  | 1 ->
      fs := List.filter (fun (p, _) -> p <> e.path) !fs;
      add_log (Printf.sprintf "event_remove %s" e.path)
  | 2 ->
      (match find_server e.path e.code with
       | Some s ->
           s.up <- true;
           s.raw <- e.text
       | None ->
           servers :=
             { host = e.path; port = e.code; up = true; raw = e.text; chunk = 4096; stall = false }
             :: !servers);
      add_log (Printf.sprintf "event_server %s:%d %d:%s" e.path e.code (String.length e.text) (esc e.text))
  | 3 ->
      (match find_server e.path e.code with Some s -> s.up <- false | None -> ());
      add_log (Printf.sprintf "event_server_down %s:%d" e.path e.code)
  | _ -> (
      match find_proc e.pid with
      | Some p ->
          if e.code >= 0 then begin
            p.exit_kind <- 1;
            p.exit_code <- e.code
          end
          else begin
            p.exit_kind <- 2;
            p.exit_code <- -e.code
          end;
          do_exit p
      | None -> ())

let advance ms =
  if ms > 0 then begin
    now_ms := !now_ms + ms;
    let due, rest = List.partition (fun e -> e.at <= !now_ms) !events in
    events := rest;
    List.iter fire_event due
  end

let now () = !now_ms
let gettimeofday () = float_of_int !now_ms /. 1000.0
let getpid () = !my_pid

let rng_byte pos =
  (!rng_seed + (pos * 37) + ((pos / 8) * 11) + ((pos mod 8) * 3)) mod 256

let random_bytes n =
  let bytes = Bytes.create n in
  for i = 0 to n - 1 do
    Bytes.set bytes i (Char.chr (rng_byte (!rng_pos + i)))
  done;
  rng_pos := !rng_pos + n;
  let hex =
    let buf = Buffer.create (2 * n) in
    Bytes.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) bytes;
    Buffer.contents buf
  in
  add_log (Printf.sprintf "random %d -> %s" n hex);
  Bytes.to_string bytes

(* --- filesystem ops --- *)

let file_exists path =
  let found = fs_find path <> None in
  add_log (Printf.sprintf "exists %s -> %s" path (string_of_bool found));
  found

let parent_ok path =
  let parent = Filename.dirname path in
  if parent = "." || parent = "/" then Ok ()
  else
    match fs_find parent with
    | Some e when e.kind = 1 -> Ok ()
    | Some _ -> Error ENOTDIR
    | None -> Error ENOENT

let raise_unix e fn arg =
  let exn = Unix_error (e, fn, arg) in
  add_log (Printf.sprintf "raise %s" (exn_text exn));
  raise exn

let mkdir path perm =
  match take_fs_error "mkdir" path with
  | Some e ->
      add_log (Printf.sprintf "mkdir %s mode=%03o -> raise" path perm);
      raise_unix e "mkdir" path
  | None -> (
      match fs_find path with
      | Some _ ->
          add_log (Printf.sprintf "mkdir %s mode=%03o -> raise" path perm);
          raise_unix EEXIST "mkdir" path
      | None -> (
          match parent_ok path with
          | Error e ->
              add_log (Printf.sprintf "mkdir %s mode=%03o -> raise" path perm);
              raise_unix e "mkdir" path
          | Ok () ->
              fs_set path 1 "" perm;
              add_log (Printf.sprintf "mkdir %s mode=%03o -> ok" path perm)))

let read_file_opt path =
  match take_fs_error "read" path with
  | Some _ ->
      add_log (Printf.sprintf "read_file %s -> none" path);
      None
  | None -> (
      match fs_find path with
      | Some e when e.kind = 0 ->
          add_log (Printf.sprintf "read_file %s -> %d:%s" path (String.length e.data) (esc e.data));
          Some e.data
      | _ ->
          add_log (Printf.sprintf "read_file %s -> none" path);
          None)

let flag_name = function
  | O_RDONLY -> "O_RDONLY"
  | O_WRONLY -> "O_WRONLY"
  | O_RDWR -> "O_RDWR"
  | O_CREAT -> "O_CREAT"
  | O_TRUNC -> "O_TRUNC"
  | O_CLOEXEC -> "O_CLOEXEC"
  | O_APPEND -> "O_APPEND"

let new_fd state =
  let fd = !next_fd in
  incr next_fd;
  fds := (fd, state) :: !fds;
  fd

let blank_fd kind path =
  {
    kind;
    path;
    off = 0;
    buf = "";
    pos = 0;
    chunk = 4096;
    stall = false;
    conn_state = 0;
    conn_err = ECONNREFUSED;
    bound = 0;
    pair = -1;
    writer_pid = -1;
    closed = false;
  }

let openfile path flags perm =
  let flags_text = String.concat "," (List.map flag_name flags) in
  let fail e =
    add_log (Printf.sprintf "openfile %s flags=%s mode=%03o -> raise" path flags_text perm);
    raise_unix e "openfile" path
  in
  match take_fs_error "openfile" path with
  | Some e -> fail e
  | None ->
      if path = "/dev/null" then begin
        let kind = if List.mem O_RDONLY flags then 5 else 5 in
        let fd = new_fd (blank_fd kind path) in
        add_log (Printf.sprintf "openfile %s flags=%s mode=%03o -> fd%d" path flags_text perm fd);
        fd
      end
      else
        let creat = List.mem O_CREAT flags in
        let trunc = List.mem O_TRUNC flags in
        let write_mode = List.mem O_WRONLY flags || List.mem O_RDWR flags in
        (match fs_find path with
         | Some e when e.kind = 1 ->
             if write_mode then fail EISDIR
             else begin
               let fd = new_fd (blank_fd 0 path) in
               add_log (Printf.sprintf "openfile %s flags=%s mode=%03o -> fd%d" path flags_text perm fd);
               fd
             end
         | Some e ->
             if trunc then e.data <- "";
             let fd = new_fd (blank_fd 0 path) in
             add_log (Printf.sprintf "openfile %s flags=%s mode=%03o -> fd%d" path flags_text perm fd);
             fd
         | None ->
             if not creat then fail ENOENT
             else
               match parent_ok path with
               | Error e -> fail e
               | Ok () ->
                   fs_set path 0 "" perm;
                   let fd = new_fd (blank_fd 0 path) in
                   add_log (Printf.sprintf "openfile %s flags=%s mode=%03o -> fd%d" path flags_text perm fd);
                   fd)

let fchmod fd perm =
  match find_fd fd with
  | Some st when not st.closed -> (
      match take_fs_error "fchmod" st.path with
      | Some e ->
          add_log (Printf.sprintf "fchmod fd%d mode=%03o -> raise" fd perm);
          raise_unix e "fchmod" ""
      | None ->
          (match fs_find st.path with Some e -> e.mode <- perm | None -> ());
          add_log (Printf.sprintf "fchmod fd%d mode=%03o -> ok" fd perm))
  | _ ->
      add_log (Printf.sprintf "fchmod fd%d mode=%03o -> raise" fd perm);
      raise_unix EBADF "fchmod" ""

let close fd =
  if fd = stderr then add_log "close fd2 -> ok"
  else
    match find_fd fd with
    | Some st when not st.closed -> (
        match take_fs_error "close" st.path with
        | Some e ->
            add_log (Printf.sprintf "close fd%d -> raise" fd);
            raise_unix e "close" ""
        | None ->
            st.closed <- true;
            add_log (Printf.sprintf "close fd%d -> ok" fd))
    | _ ->
        add_log (Printf.sprintf "close fd%d -> raise" fd);
        raise_unix EBADF "close" ""

let rename src dst =
  match take_fs_error "rename" src with
  | Some e ->
      add_log (Printf.sprintf "rename %s -> %s -> raise" src dst);
      raise_unix e "rename" src
  | None -> (
      match fs_find src with
      | None ->
          add_log (Printf.sprintf "rename %s -> %s -> raise" src dst);
          raise_unix ENOENT "rename" src
      | Some entry -> (
          match fs_find dst with
          | Some d when d.kind = 1 && entry.kind = 0 ->
              add_log (Printf.sprintf "rename %s -> %s -> raise" src dst);
              raise_unix EISDIR "rename" src
          | _ -> (
              match parent_ok dst with
              | Error e ->
                  add_log (Printf.sprintf "rename %s -> %s -> raise" src dst);
                  raise_unix e "rename" src
              | Ok () ->
                  fs := List.filter (fun (p, _) -> p <> src && p <> dst) !fs;
                  fs := (dst, entry) :: !fs;
                  add_log (Printf.sprintf "rename %s -> %s -> ok" src dst))))

let remove path =
  match take_fs_error "remove" path with
  | Some e ->
      add_log (Printf.sprintf "remove %s -> err" path);
      raise (Sys_error (path ^ ": " ^ error_message e))
  | None -> (
      match fs_find path with
      | Some e when e.kind = 0 ->
          fs := List.filter (fun (p, _) -> p <> path) !fs;
          add_log (Printf.sprintf "remove %s -> ok" path)
      | Some _ ->
          add_log (Printf.sprintf "remove %s -> err" path);
          raise (Sys_error (path ^ ": Is a directory"))
      | None ->
          add_log (Printf.sprintf "remove %s -> err" path);
          raise (Sys_error (path ^ ": No such file or directory")))

let write fd bytes off len =
  let text = Bytes.sub_string bytes off len in
  if fd = stderr then begin
    add_log (Printf.sprintf "write fd2 %d:%s -> ok" len (esc text));
    len
  end
  else
    match find_fd fd with
    | Some st when not st.closed -> (
        match take_fs_error "write" st.path with
        | Some e ->
            add_log (Printf.sprintf "write fd%d %d:%s -> raise" fd len (esc text));
            raise_unix e "write" ""
        | None ->
            if st.kind = 0 then begin
              (match fs_find st.path with
               | Some e ->
                   let before = String.sub e.data 0 (min st.off (String.length e.data)) in
                   let after_start = st.off + len in
                   let after =
                     if after_start < String.length e.data then
                       String.sub e.data after_start (String.length e.data - after_start)
                     else ""
                   in
                   e.data <- before ^ text ^ after
               | None -> ());
              st.off <- st.off + len
            end
            else if st.kind = 3 then begin
              match find_fd st.pair with
              | Some rd -> rd.buf <- rd.buf ^ text
              | None -> ()
            end;
            add_log (Printf.sprintf "write fd%d %d:%s -> ok" fd len (esc text));
            len)
    | _ ->
        add_log (Printf.sprintf "write fd%d %d:%s -> raise" fd len (esc text));
        raise_unix EBADF "write" ""

let read fd bytes off len =
  match find_fd fd with
  | Some st when not st.closed ->
      let available =
        if st.kind = 1 || st.kind = 2 then String.sub st.buf st.pos (String.length st.buf - st.pos)
        else if st.kind = 0 then
          match fs_find st.path with
          | Some e ->
              if st.off >= String.length e.data then ""
              else String.sub e.data st.off (String.length e.data - st.off)
          | None -> ""
        else ""
      in
      let n = min len (min st.chunk (String.length available)) in
      if n > 0 then Bytes.blit_string available 0 bytes off n;
      if st.kind = 1 || st.kind = 2 then st.pos <- st.pos + n else st.off <- st.off + n;
      add_log (Printf.sprintf "read fd%d -> %d:%s" fd n (esc (String.sub available 0 n)));
      n
  | _ ->
      add_log (Printf.sprintf "read fd%d -> raise" fd);
      raise_unix EBADF "read" ""

(* --- sockets / select --- *)

let gethostbyname host =
  if List.mem host !resolvable || find_server host 0 <> None
     || List.exists (fun s -> s.host = host) !servers
  then begin
    add_log (Printf.sprintf "gethostbyname %s -> ok" host);
    { h_addr_list = [| host |] }
  end
  else begin
    add_log (Printf.sprintf "gethostbyname %s -> notfound" host);
    raise Not_found
  end

let socket _domain _type _proto =
  let fd = new_fd (blank_fd 1 "") in
  add_log (Printf.sprintf "socket -> fd%d" fd);
  fd

let set_close_on_exec fd = add_log (Printf.sprintf "cloexec fd%d" fd)
let set_nonblock fd = add_log (Printf.sprintf "set_nonblock fd%d" fd)
let clear_nonblock fd = add_log (Printf.sprintf "clear_nonblock fd%d" fd)

let connect fd addr =
  match (find_fd fd, addr) with
  | Some st, ADDR_INET (host, port) -> (
      let script =
        match !sock_scripts with
        | s :: rest ->
            sock_scripts := rest;
            Some s
        | [] -> None
      in
      match script with
      | Some s -> (
          st.buf <- s.raw;
          st.chunk <- s.chunk;
          st.stall <- s.stall;
          match s.connect_kind with
          | 1 ->
              st.conn_state <- 2;
              add_log (Printf.sprintf "connect fd%d %s:%d -> progress" fd host port);
              raise_unix EINPROGRESS "connect" ""
          | 2 ->
              st.conn_state <- 3;
              st.conn_err <- s.connect_err;
              add_log (Printf.sprintf "connect fd%d %s:%d -> progress" fd host port);
              raise_unix EINPROGRESS "connect" ""
          | 3 ->
              add_log (Printf.sprintf "connect fd%d %s:%d -> raise" fd host port);
              raise_unix s.connect_err "connect" ""
          | 4 ->
              st.conn_state <- 4;
              add_log (Printf.sprintf "connect fd%d %s:%d -> ok" fd host port)
          | _ ->
              st.conn_state <- 1;
              add_log (Printf.sprintf "connect fd%d %s:%d -> progress" fd host port);
              raise_unix EINPROGRESS "connect" "")
      | None -> (
          match find_server host port with
          | Some srv when srv.up ->
              st.buf <- srv.raw;
              st.chunk <- srv.chunk;
              st.stall <- srv.stall;
              st.conn_state <- 1;
              add_log (Printf.sprintf "connect fd%d %s:%d -> progress" fd host port);
              raise_unix EINPROGRESS "connect" ""
          | _ ->
              st.conn_state <- 3;
              st.conn_err <- ECONNREFUSED;
              add_log (Printf.sprintf "connect fd%d %s:%d -> progress" fd host port);
              raise_unix EINPROGRESS "connect" ""))
  | _ -> raise_unix EBADF "connect" ""

let getsockopt_error fd =
  match find_fd fd with
  | Some st when st.conn_state = 3 ->
      add_log (Printf.sprintf "getsockopt_error fd%d -> %s" fd (error_name st.conn_err));
      Some st.conn_err
  | _ ->
      add_log (Printf.sprintf "getsockopt_error fd%d -> none" fd);
      None

let ms_of_float f = int_of_float ((f *. 1000.0) +. 0.5)

let select reads writes _excepts timeout =
  let timeout_ms = ms_of_float timeout in
  match (reads, writes) with
  | [], [] ->
      advance timeout_ms;
      add_log (Printf.sprintf "sleep %d now=%d" timeout_ms !now_ms);
      ([], [], [])
  | [], [ fd ] -> (
      match find_fd fd with
      | Some st when st.conn_state = 2 ->
          advance timeout_ms;
          add_log (Printf.sprintf "select_w fd%d timeout=%d -> timeout now=%d" fd timeout_ms !now_ms);
          ([], [], [])
      | _ ->
          advance 1;
          add_log (Printf.sprintf "select_w fd%d timeout=%d -> writable now=%d" fd timeout_ms !now_ms);
          ([], [ fd ], []))
  | [ fd ], [] -> (
      match find_fd fd with
      | Some st when st.kind = 4 ->
          let readable =
            match !accept_queue with
            | Some _ :: _ -> true
            | None :: rest ->
                accept_queue := rest;
                false
            | [] -> false
          in
          advance 250;
          add_log
            (Printf.sprintf "select_accept fd%d -> %s now=%d" fd
               (if readable then "readable" else "none") !now_ms);
          if readable then ([ fd ], [], []) else ([], [], [])
      | Some st when st.kind = 2 ->
          let writer_done =
            match find_proc st.writer_pid with
            | Some p -> p.exit_done
            | None -> st.writer_pid < 0
          in
          if st.pos < String.length st.buf || writer_done then begin
            advance 1;
            add_log (Printf.sprintf "select_pipe fd%d -> readable now=%d" fd !now_ms);
            ([ fd ], [], [])
          end
          else begin
            advance timeout_ms;
            add_log (Printf.sprintf "select_pipe fd%d -> timeout now=%d" fd !now_ms);
            ([], [], [])
          end
      | Some st ->
          if st.pos < String.length st.buf || not st.stall then begin
            advance 1;
            add_log (Printf.sprintf "select_r fd%d timeout=%d -> readable now=%d" fd timeout_ms !now_ms);
            ([ fd ], [], [])
          end
          else begin
            advance timeout_ms;
            add_log (Printf.sprintf "select_r fd%d timeout=%d -> timeout now=%d" fd timeout_ms !now_ms);
            ([], [], [])
          end
      | None -> ([], [], []))
  | _ -> ([], [], [])

(* --- processes --- *)

let kill pid signum =
  match find_proc pid with
  | None ->
      add_log (Printf.sprintf "kill %d %d -> ESRCH" pid signum);
      raise_unix ESRCH "kill" ""
  | Some p ->
      if p.eperm then begin
        add_log (Printf.sprintf "kill %d %d -> EPERM" pid signum);
        raise_unix EPERM "kill" ""
      end
      else if not p.alive then begin
        add_log (Printf.sprintf "kill %d %d -> ESRCH" pid signum);
        raise_unix ESRCH "kill" ""
      end
      else if signum = 0 then begin
        if p.polls_left >= 0 then begin
          if p.polls_left = 0 then begin
            do_exit p;
            add_log (Printf.sprintf "kill %d 0 -> ESRCH" pid);
            raise_unix ESRCH "kill" ""
          end
          else p.polls_left <- p.polls_left - 1
        end;
        add_log (Printf.sprintf "kill %d 0 -> ok" pid)
      end
      else begin
        if signum = sigkill then begin
          p.exit_kind <- 2;
          p.exit_code <- sigkill;
          p.polls_left <- p.kill_polls
        end
        else if signum = sigterm && p.term_polls >= 0 then begin
          p.exit_kind <- 2;
          p.exit_code <- sigterm;
          p.polls_left <- p.term_polls
        end;
        add_log (Printf.sprintf "kill %d %d -> ok" pid signum)
      end

let waitpid _flags pid =
  match find_proc pid with
  | Some p when p.child && not p.reaped ->
      if p.exit_done then begin
        p.reaped <- true;
        if p.exit_kind = 1 then begin
          add_log (Printf.sprintf "waitpid %d -> exited %d" pid p.exit_code);
          (pid, WEXITED p.exit_code)
        end
        else begin
          add_log (Printf.sprintf "waitpid %d -> signaled %d" pid p.exit_code);
          (pid, WSIGNALED p.exit_code)
        end
      end
      else if p.polls_left >= 0 then begin
        if p.polls_left = 0 then begin
          do_exit p;
          p.reaped <- true;
          if p.exit_kind = 1 then begin
            add_log (Printf.sprintf "waitpid %d -> exited %d" pid p.exit_code);
            (pid, WEXITED p.exit_code)
          end
          else begin
            add_log (Printf.sprintf "waitpid %d -> signaled %d" pid p.exit_code);
            (pid, WSIGNALED p.exit_code)
          end
        end
        else begin
          p.polls_left <- p.polls_left - 1;
          add_log (Printf.sprintf "waitpid %d -> running" pid);
          (0, WEXITED 0)
        end
      end
      else begin
        add_log (Printf.sprintf "waitpid %d -> running" pid);
        (0, WEXITED 0)
      end
  | _ ->
      add_log (Printf.sprintf "waitpid %d -> echild" pid);
      raise_unix ECHILD "waitpid" ""

let environment () = Array.of_list !env_list

let pipe ~cloexec:_ () =
  let read_fd = new_fd (blank_fd 2 "") in
  let write_fd = new_fd { (blank_fd 3 "") with pair = read_fd } in
  (match find_fd read_fd with Some st -> ignore st | None -> ());
  add_log (Printf.sprintf "pipe -> fd%d,fd%d" read_fd write_fd);
  (read_fd, write_fd)

let create_process_env exe argv env stdin_fd stdout_fd stderr_fd =
  let argv_text = String.concat "|" (Array.to_list argv) in
  let env_text = String.concat "|" (Array.to_list env) in
  let script =
    match !spawn_scripts with
    | s :: rest ->
        spawn_scripts := rest;
        s
    | [] -> default_spawn
  in
  match script.fail_err with
  | Some e ->
      add_log
        (Printf.sprintf "spawn %s argv=[%s] env=[%s] stdin=fd%d stdout=fd%d stderr=fd%d -> raise" exe
           argv_text env_text stdin_fd stdout_fd stderr_fd);
      raise_unix e "create_process_env" exe
  | None ->
      let pid = !next_pid in
      incr next_pid;
      let p =
        {
          pid;
          child = true;
          alive = true;
          exit_done = false;
          exit_kind = (if script.exit_kind = 2 then 2 else 1);
          exit_code = script.exit_code;
          polls_left = (if script.exit_kind = 0 then -1 else script.exit_polls);
          term_polls = script.term_polls;
          kill_polls = script.kill_polls;
          eperm = false;
          reaped = false;
          stderr_path =
            (match find_fd stderr_fd with
             | Some st when st.kind = 0 -> st.path
             | _ -> "");
          stderr_text = script.stderr_text;
          srv_host = script.srv_host;
          srv_port = script.srv_port;
        }
      in
      procs := p :: !procs;
      (match find_fd stdout_fd with
       | Some st when st.kind = 3 -> (
           match find_fd st.pair with
           | Some rd ->
               rd.buf <- rd.buf ^ script.stdout_text;
               rd.writer_pid <- pid
           | None -> ())
       | _ -> ());
      if script.reg_delay >= 0 then begin
        schedule (!now_ms + script.reg_delay) 0 script.reg_file script.reg_text 0 0;
        if script.srv_host <> "" then begin
          (match find_server script.srv_host script.srv_port with
           | Some s ->
               s.chunk <- script.srv_chunk
           | None ->
               servers :=
                 {
                   host = script.srv_host;
                   port = script.srv_port;
                   up = false;
                   raw = script.srv_raw;
                   chunk = script.srv_chunk;
                   stall = false;
                 }
                 :: !servers);
          schedule (!now_ms + script.reg_delay) 2 script.srv_host script.srv_raw 0 script.srv_port
        end
      end;
      add_log
        (Printf.sprintf "spawn %s argv=[%s] env=[%s] stdin=fd%d stdout=fd%d stderr=fd%d -> pid%d" exe
           argv_text env_text stdin_fd stdout_fd stderr_fd pid);
      pid

let temp_file prefix suffix =
  match take_fs_error "temp_file" "" with
  | Some e ->
      add_log (Printf.sprintf "temp_file %s%s -> raise" prefix suffix);
      raise (Sys_error ("temp_file: " ^ error_message e))
  | None ->
      let path = Printf.sprintf "/tmp/%s%d%s" prefix !temp_counter suffix in
      incr temp_counter;
      fs_set path 0 "" 0o600;
      add_log (Printf.sprintf "temp_file %s%s -> %s" prefix suffix path);
      path

(* --- listen / accept / https / misc --- *)

let listen host port =
  let script =
    match !listen_scripts with
    | s :: rest ->
        listen_scripts := rest;
        s
    | [] -> { kind = 0; err = EADDRINUSE; bound = -1 }
  in
  match script.kind with
  | 2 ->
      add_log (Printf.sprintf "listen %s:%d -> raise" host port);
      let exn = Failure ("cannot resolve host: " ^ host) in
      add_log (Printf.sprintf "raise %s" (exn_text exn));
      raise exn
  | 1 ->
      add_log (Printf.sprintf "listen %s:%d -> raise" host port);
      raise_unix script.err "bind" ""
  | _ ->
      let bound =
        if script.bound >= 0 then script.bound
        else if port = 0 then begin
          incr listen_counter;
          49151 + !listen_counter
        end
        else port
      in
      let st = blank_fd 4 "" in
      st.bound <- bound;
      let fd = new_fd st in
      add_log (Printf.sprintf "listen %s:%d -> fd%d bound=%d" host port fd bound);
      fd

let port_of_socket fd =
  match find_fd fd with
  | Some st ->
      add_log (Printf.sprintf "port_of_socket fd%d -> %d" fd st.bound);
      st.bound
  | None -> 0

let peek_accept () = match !accept_queue with Some e :: _ -> Some e | _ -> None

let pop_accept () =
  match !accept_queue with
  | Some e :: rest ->
      accept_queue := rest;
      Some e
  | _ -> None

let next_handler () =
  match !handler_queue with
  | h :: rest ->
      handler_queue := rest;
      h
  | [] -> None

let https_request method_ url headers argv deadline_in_ms =
  let headers_text =
    String.concat ";" (List.map (fun (k, v) -> k ^ ": " ^ v) headers)
  in
  let argv_text = String.concat "|" argv in
  match !https_queue with
  | Ok raw :: rest ->
      https_queue := rest;
      add_log
        (Printf.sprintf "https %s %s headers=[%s] argv=[%s] deadline_in=%d -> ok %d" method_ url
           headers_text argv_text deadline_in_ms (String.length raw));
      Ok raw
  | Error msg :: rest ->
      https_queue := rest;
      add_log
        (Printf.sprintf "https %s %s headers=[%s] argv=[%s] deadline_in=%d -> err %s" method_ url
           headers_text argv_text deadline_in_ms msg);
      Error msg
  | [] ->
      add_log
        (Printf.sprintf "https %s %s headers=[%s] argv=[%s] deadline_in=%d -> err script exhausted"
           method_ url headers_text argv_text deadline_in_ms);
      Error "script exhausted"

let getenv_opt name =
  let value = List.assoc_opt name !env_pairs in
  add_log
    (Printf.sprintf "getenv %s -> %s" name
       (match value with Some v -> esc v | None -> "none"));
  value

let should_stop () =
  incr stop_calls;
  let result = !stop_after >= 0 && !stop_calls > !stop_after in
  add_log (Printf.sprintf "should_stop -> %s" (string_of_bool result));
  result

let interfaces () =
  if !ifaces_error then begin
    add_log "interfaces -> raise";
    raise (Failure "interfaces boom")
  end
  else begin
    let count = List.fold_left (fun acc (_, es) -> acc + List.length es) 0 !ifaces in
    add_log (Printf.sprintf "interfaces -> %d" count);
    !ifaces
  end

let print_line s = add_log (Printf.sprintf "print %s" (esc s))
let flush_stdout () = add_log "flush"

let fs_dump () =
  let entries = List.stable_sort (fun (a, _) (b, _) -> String.compare a b) !fs in
  List.map
    (fun (path, (e : fs_entry)) ->
      Printf.sprintf "%s kind=%d mode=%03o %d:%s" path e.kind e.mode (String.length e.data)
        (esc e.data))
    entries
