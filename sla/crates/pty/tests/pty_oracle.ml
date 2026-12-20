(* Differential oracle for the SLA port of lib/pty.ml.
   Modes:
   - harness (default): runs scenarios A-J against the real
     pty.ml closure with the scripted C pty host (pty_stub.c)
     and prints canonical lines.
   - daemon: Pty.Persistent.daemon_main (spawn_daemon self-exec
     and fork fallback reach this code).
   - fake-daemon: scripted daemon profile server driven by a
     JSON profile file (FAKE_DAEMON_PROFILE env).
   - pipe-child: staged pipe subprocess driven by flag files.
   Canonicalization (mirrored in the SLA harness): uuid and
   64-hex token values are numbered by first sight, pids are
   numbered by first sight, $WORK replaces the work prefix,
   started_at/exited_at/expires fields collapse to relation
   markers, byte strings print escaped. *)

let work = Option.value (Sys.getenv_opt "WORK") ~default:""
let stub_dir = Filename.concat work "stub"

(* ---------- canonical printing ---------- *)

let uuid_table : (string, string) Hashtbl.t = Hashtbl.create 64
let token_table : (string, string) Hashtbl.t = Hashtbl.create 64
let pid_table : (int, string) Hashtbl.t = Hashtbl.create 64
let uuid_count = ref 0
let token_count = ref 0
let pid_count = ref 0

let is_hex c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

let is_uuid_at s i =
  i + 36 <= String.length s
  && s.[i + 8] = '-' && s.[i + 13] = '-' && s.[i + 18] = '-'
  && s.[i + 23] = '-'
  &&
  let ok = ref true in
  for j = 0 to 35 do
    if j <> 8 && j <> 13 && j <> 18 && j <> 23 && not (is_hex s.[i + j])
    then ok := false
  done;
  !ok

let is_token_at s i =
  i + 64 <= String.length s
  &&
  let ok = ref true in
  for j = 0 to 63 do
    if not (is_hex s.[i + j]) then ok := false
  done;
  !ok

let label_of table counter prefix key =
  match Hashtbl.find_opt table key with
  | Some label -> label
  | None ->
      incr counter;
      let label = Printf.sprintf "%s%d" prefix !counter in
      Hashtbl.replace table key label;
      label

let replace_all s needle replacement =
  let buf = Buffer.create (String.length s) in
  let n = String.length needle in
  let rec go i =
    if i >= String.length s then Buffer.contents buf
    else if i + n <= String.length s && String.sub s i n = needle then begin
      Buffer.add_string buf replacement;
      go (i + n)
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0

let pid_label pid = label_of pid_table pid_count "PID" pid

(* Replace "pid":N / pid=N occurrences with numbered labels. *)
let canon_pids s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i =
    if i >= len then Buffer.contents buf
    else if i + 6 <= len && String.sub s i 6 = "\"pid\":" then begin
      Buffer.add_string buf "\"pid\":\"";
      let j = ref (i + 6) in
      while !j < len && s.[!j] >= '0' && s.[!j] <= '9' do
        incr j
      done;
      let digits = String.sub s (i + 6) (!j - i - 6) in
      if digits = "" then Buffer.add_string buf "?"
      else Buffer.add_string buf (pid_label (int_of_string digits));
      Buffer.add_char buf '"';
      go !j
    end
    else if i + 4 <= len && String.sub s i 4 = "pid=" then begin
      Buffer.add_string buf "pid=";
      let j = ref (i + 4) in
      while !j < len && s.[!j] >= '0' && s.[!j] <= '9' do
        incr j
      done;
      let digits = String.sub s (i + 4) (!j - i - 4) in
      if digits = "" then Buffer.add_string buf "?"
      else Buffer.add_string buf (pid_label (int_of_string digits));
      go !j
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0

let canon_uuids_tokens s =
  let buf = Buffer.create (String.length s) in
  let len = String.length s in
  let rec go i =
    if i >= len then Buffer.contents buf
    else if is_uuid_at s i then begin
      Buffer.add_string buf
        (label_of uuid_table uuid_count "UUID" (String.sub s i 36));
      go (i + 36)
    end
    else if is_token_at s i then begin
      Buffer.add_string buf
        (label_of token_table token_count "TOKEN" (String.sub s i 64));
      go (i + 64)
    end
    else begin
      Buffer.add_char buf s.[i];
      go (i + 1)
    end
  in
  go 0

let canon_roots s =
  List.fold_left
    (fun acc root -> replace_all acc (root ^ "/") ("$WORK/" ^ root ^ "/"))
    s
    [
      "rtE"; "rtF"; "rtH"; "rtH2"; "rtI"; "rtJ"; "rtJ2"; "rtBase";
      "rtG-badjson"; "rtG-missing"; "rtG-proto8"; "rtG-pingmismatch";
      "rtG-pingclose"; "rtG-pingtrunc"; "rtG-pingbig"; "rtG-pingbadjson";
      "rtG-ownnope"; "rtG-ownauth"; "rtG-ownok"; "rtGS-proto8";
      "rtGS-badjson"; "rtGS-missing"; "rtGS-exitfast"; "rtGS-pingmismatch";
      "rtGS-fakecreate"; "rtGS-shutdownignore"; "rtGS-spawnfail"; "rtGS-path";
    ]

let canon_tail_zero s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    if !i + 7 <= n && String.sub s !i 7 = "\"tail\":" then (
      Buffer.add_string buf "\"tail\":0";
      i := !i + 7;
      while !i < n && s.[!i] >= '0' && s.[!i] <= '9' do
        incr i
      done)
    else (
      Buffer.add_char buf s.[!i];
      incr i)
  done;
  Buffer.contents buf

let canon_added_fg s =
  let added = "persistent-pty.added" in
  let key = "\"foregroundProcess\":\"" in
  let find_sub sub from =
    let n = String.length s and m = String.length sub in
    let rec go i =
      if i + m > n then -1
      else if String.sub s i m = sub then i
      else go (i + 1)
    in
    go from
  in
  if find_sub added 0 < 0 then s
  else
    let at = find_sub key 0 in
    if at < 0 then s
    else
      let start = at + String.length key in
      let e = find_sub "\"" start in
      if e < 0 then s
      else
        String.sub s 0 start ^ "ocamlrun\\n"
        ^ String.sub s e (String.length s - e)

let canon s =
  s |> canon_pids |> canon_uuids_tokens
  |> fun s -> replace_all s work "$WORK" |> canon_roots |> canon_tail_zero
  |> canon_added_fg

let escape s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 0x20 && code <= 0x7e then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

(* JSON canonicalization: time fields collapse to markers. *)
let rec canon_json = function
  | Json.Object fields ->
      Json.Object
        (List.map
           (fun (key, value) ->
             match key with
             | "started_at" | "startedAt" -> (key, Json.Number "0")
             | "exited_at" | "exitedAt" -> (
                 match value with
                 | Json.Null -> (key, value)
                 | _ -> (key, Json.Number "1"))
             | "expires_at" | "expiresAt" -> (key, Json.Number "2")
             | "output" -> (
                 match value with
                 | Json.Object ofields ->
                     ( key,
                       Json.Object
                         (List.map
                            (fun (k, v) ->
                              if k = "tail" then (k, Json.Number "0")
                              else (k, canon_json v))
                            ofields) )
                 | _ -> (key, canon_json value))
             | _ -> (key, canon_json value))
           fields)
  | Json.Array items -> Json.Array (List.map canon_json items)
  | other -> other

let json_line json = canon (Json.to_string (canon_json json))

let print_line s = Printf.printf "%s\n%!" (canon s)

let print_json json = Printf.printf "J %s\n%!" (json_line json)

let section name = Printf.printf "== %s\n%!" name

(* ---------- callback event log ---------- *)

let event_log : string list ref = ref []

let log_event line = event_log := !event_log @ [ line ]

let flush_events () =
  List.iter
    (fun line ->
      let n = String.length line in
      let fg_none =
        n >= 15 && String.sub line (n - 15) 15 = "foreground:none"
      in
      if not fg_none then Printf.printf "CB %s\n%!" (canon line))
    !event_log;
  event_log := []

let event_canon = function
  | Pty.Persistent.Output { start; end_; data } ->
      Printf.sprintf "output:%d:%d:%s" start end_ data
  | Pty.Persistent.Resized { cols; rows; generation; checkpoint } ->
      Printf.sprintf "resized:%dx%d:g%d:%s" cols rows generation checkpoint
  | Pty.Persistent.Exited { exit_code; final_offset } ->
      Printf.sprintf "exited:%s:%d"
        (match exit_code with Some c -> string_of_int c | None -> "none")
        final_offset
  | Pty.Persistent.Controller_changed { attachment_id; generation } ->
      Printf.sprintf "controller:%s:g%d"
        (Option.value attachment_id ~default:"none")
        generation
  | Pty.Persistent.Title_changed title -> "title:" ^ title
  | Pty.Persistent.Foreground_changed foreground ->
      "foreground:" ^ Option.value foreground ~default:"none"

(* Callback record mirroring the SLA PtCb face: log + raise_at. *)
type cb = { tag : string; raise_at : int; mutable calls : int }

let make_cb tag raise_at = { tag; raise_at; calls = 0 }

let cb_check cb =
  let c = cb.calls in
  cb.calls <- c + 1;
  if cb.raise_at >= 0 && c = cb.raise_at then failwith "cb-raise"

let cb_reg_event cb name json =
  log_event (Printf.sprintf "%s %s %s" cb.tag name (Json.to_string (canon_json json)));
  cb_check cb

let cb_data cb chunk =
  log_event (Printf.sprintf "%s data %s" cb.tag (escape chunk));
  cb_check cb

let cb_end cb event =
  log_event
    (Printf.sprintf "%s end:%s" cb.tag
       (match event with Some code -> string_of_int code | None -> "none"));
  cb_check cb

let cb_pevent cb event =
  log_event (Printf.sprintf "%s %s" cb.tag (escape (event_canon event)));
  cb_check cb

let cb_pend cb () =
  log_event (Printf.sprintf "%s end:unit" cb.tag);
  cb_check cb

(* ---------- stub scripts and logs ---------- *)

let escape_key key =
  let buf = Buffer.create (String.length key) in
  String.iter
    (fun c ->
      let code = Char.code c in
      let safe =
        (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')
        || (c >= '0' && c <= '9') || c = '.' || c = '_' || c = '-'
      in
      if safe then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "%%%02X" code))
    key;
  Buffer.contents buf

let mkdir_p path =
  let rec go path =
    if path <> "" && path <> "." && not (Sys.file_exists path) then begin
      go (Filename.dirname path);
      try Unix.mkdir path 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end
  in
  go path

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let read_file_opt path =
  try
    let ic = open_in_bin path in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    Some text
  with _ -> None

let script_key argv = String.concat "\x1f" argv

let write_script argv lines =
  mkdir_p (Filename.concat stub_dir "scripts");
  let path =
    Filename.concat (Filename.concat stub_dir "scripts")
      (escape_key (script_key argv))
  in
  write_file path (String.concat "\n" lines ^ "\n")

let emit_line data = "EMIT " ^ Websocket.base64_encode data

let spawn_log_seen = ref 0
let resize_log_seen = ref 0

let read_lines_from path seen =
  match read_file_opt path with
  | None -> []
  | Some text ->
      let lines =
        String.split_on_char '\n' text |> List.filter (fun l -> l <> "")
      in
      let fresh = List.filteri (fun i _ -> i >= !seen) lines in
      seen := List.length lines;
      fresh

let flush_spawn_log () =
  List.iter
    (fun line -> Printf.printf "%s\n%!" (canon line))
    (read_lines_from (Filename.concat stub_dir "spawn.log") spawn_log_seen)

let flush_resize_log () =
  List.iter
    (fun line -> Printf.printf "%s\n%!" (canon line))
    (read_lines_from (Filename.concat stub_dir "resize.log") resize_log_seen)

let flush_input_log pid =
  match read_file_opt (Filename.concat stub_dir (Printf.sprintf "input.%d" pid)) with
  | None -> print_line (Printf.sprintf "INPUT pid=%d <none>" pid)
  | Some text ->
      print_line (Printf.sprintf "INPUT pid=%d %s" pid (escape text))

(* ---------- settle ---------- *)

let settle snapshot =
  let last = ref "" in
  let stable = ref 0 in
  let deadline = Unix.gettimeofday () +. 8.0 in
  while !stable < 8 && Unix.gettimeofday () < deadline do
    let snap = snapshot () in
    if snap = !last then incr stable
    else begin
      last := snap;
      stable := 0
    end;
    if !stable < 8 then Thread.delay 0.01
  done

let settle_top registry =
  settle (fun () ->
      let infos = Pty.list registry in
      String.concat ";"
        (List.map (fun info -> Json.to_string (Pty.info_json info)) infos)
      ^ "|"
      ^ string_of_int (List.length !event_log))

let settle_pers registry session_id =
  settle (fun () ->
      let infos = Pty.Persistent.list registry session_id in
      String.concat ";"
        (List.map (fun info -> Json.to_string (canon_json info)) infos)
      ^ "|"
      ^ string_of_int (List.length !event_log)
      ^ "|"
      ^ (match
           Pty.Persistent.list_pipes registry
         with
        | Ok pipes ->
            String.concat ";"
              (List.map (fun p -> Json.to_string (canon_json p)) pipes)
        | Error _ -> "err"))

(* ---------- raw socket endpoint server ---------- *)

type raw_script = {
  on_connect : string;
  close_on_connect : bool;
  replies : string list;
  close_after_replies : bool;
}

let raw_server path script =
  (try Sys.remove path with _ -> ());
  let listener = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec listener;
  Unix.bind listener (Unix.ADDR_UNIX path);
  Unix.listen listener 8;
  let writes = ref 0 in
  let rec serve () =
    (try
       let fd, _ = Unix.accept listener in
       (try
          Unix.setsockopt_float fd Unix.SO_RCVTIMEO 3.0;
          if script.on_connect <> "" then begin
            let bytes = Bytes.of_string script.on_connect in
            ignore (Unix.write fd bytes 0 (Bytes.length bytes))
          end;
          if script.close_on_connect then Unix.close fd
          else begin
            let buf = Bytes.create 65536 in
            let rec loop () =
              match Unix.read fd buf 0 (Bytes.length buf) with
              | 0 -> ()
              | _ ->
                  let idx = !writes in
                  incr writes;
                  (match List.nth_opt script.replies idx with
                  | Some reply ->
                      let bytes = Bytes.of_string reply in
                      ignore (Unix.write fd bytes 0 (Bytes.length bytes));
                      if script.close_after_replies then ()
                      else loop ()
                  | None -> loop ())
            in
            loop ();
            Unix.close fd
          end
        with _ -> (try Unix.close fd with _ -> ()))
     with _ -> ());
    serve ()
  in
  ignore (Thread.create serve ());
  listener

let write_service_json directory ~instance_id ~pid ~protocol ~socket ~token
    ~features =
  mkdir_p directory;
  write_file (Filename.concat directory "service.json")
    (Json.to_string
       (Json.Object
          [
            ("instance_id", Json.String instance_id);
            ("pid", Json.Number (string_of_int pid));
            ("protocol", Json.Number (string_of_int protocol));
            ("socket", Json.String socket);
            ("token", Json.String token);
            ( "features",
              Json.Array (List.map (fun f -> Json.String f) features) );
          ]))

(* ---------- frame helpers (mirror pty.ml wire) ---------- *)

let encode_frame payload =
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

let read_exact fd count =
  let buffer = Bytes.create count in
  let rec go offset =
    if offset = count then Some (Bytes.to_string buffer)
    else
      match Unix.read fd buffer offset (count - offset) with
      | 0 -> None
      | n -> go (offset + n)
  in
  go 0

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
      read_exact fd length

let jstr json name =
  match Json.find name json with Some (Json.String s) -> Some s | _ -> None

let jint json name =
  match Json.find name json with
  | Some value -> Json.as_int value
  | None -> None

let jnum n = Json.Number (string_of_int n)

let daemon_error_line = function
  | Pty.Persistent.Daemon_error error ->
      Printf.sprintf "Daemon_error(%s, %s%s)" error.kind error.message
        (match error.pid with
        | Some pid -> Printf.sprintf ", pid=%d" pid
        | None -> "")
  | exn -> Printexc.to_string exn

let try_line f =
  try
    f ();
    print_line "R ok"
  with exn -> print_line ("R exn " ^ daemon_error_line exn)

(* ---------- pipe-child mode ---------- *)

let pipe_child script_path flag_dir =
  let script = Option.value (read_file_opt script_path) ~default:"" in
  List.iter
    (fun line ->
      if String.length line > 7 && String.sub line 0 7 = "APPEND " then begin
        let data =
          match Machine_link.base64_decode (String.sub line 7 (String.length line - 7)) with
          | Some data -> data
          | None -> ""
        in
        output_string stdout data;
        flush stdout
      end
      else if String.length line > 9 && String.sub line 0 9 = "WAITFLAG " then begin
        let flag =
          Filename.concat flag_dir
            ("flag." ^ String.sub line 9 (String.length line - 9))
        in
        let deadline = Unix.gettimeofday () +. 60.0 in
        while not (Sys.file_exists flag) && Unix.gettimeofday () < deadline do
          Thread.delay 0.005
        done
      end
      else if String.length line > 5 && String.sub line 0 5 = "EXIT " then
        exit (int_of_string (String.sub line 5 (String.length line - 5)))
      else if String.length line > 7 && String.sub line 0 7 = "SIGNAL " then begin
        let placeholder =
          int_of_string (String.sub line 7 (String.length line - 7))
        in
        let signo =
          match placeholder with
          | -1 -> Sys.sigabrt | -2 -> Sys.sigalrm | -3 -> Sys.sigfpe
          | -4 -> Sys.sighup | -5 -> Sys.sigill | -6 -> Sys.sigint
          | -7 -> Sys.sigkill | -8 -> Sys.sigpipe | -9 -> Sys.sigquit
          | -10 -> Sys.sigsegv | -11 -> Sys.sigterm | -12 -> Sys.sigusr1
          | -13 -> Sys.sigusr2 | -14 -> Sys.sigchld | -15 -> Sys.sigcont
          | -16 -> Sys.sigstop | -17 -> Sys.sigtstp | -18 -> Sys.sigttin
          | -19 -> Sys.sigttou | -20 -> Sys.sigvtalrm | -21 -> Sys.sigprof
          | -22 -> Sys.sigbus | -23 -> Sys.sigpoll | -24 -> Sys.sigsys
          | -25 -> Sys.sigtrap | -26 -> Sys.sigurg | -27 -> Sys.sigxcpu
          | -28 -> Sys.sigxfsz | _ -> Sys.sigterm
        in
        Unix.kill (Unix.getpid ()) signo;
        Thread.delay 5.0
      end
      else if line = "HANG" then
        while true do
          Thread.delay 60.0
        done)
    (String.split_on_char '\n' script);
  while true do
    Thread.delay 60.0
  done

(* ---------- fake daemon mode ---------- *)

type fake_op = { op : string; mode : int; reply : Json.t; frames : string list }

type fake_profile = {
  service_json : string;
  fake_processes : Json.t list;
  fake_ops : fake_op list;
  fake_own_mode : int;
  fake_ignore_shutdown : bool;
  exit_fast : bool;
}

let load_fake_profile path =
  let text = Option.value (read_file_opt path) ~default:"{}" in
  let json = match Json.parse text with Ok j -> j | Error _ -> Json.Object [] in
  let str_field name =
    match Json.find name json with Some (Json.String s) -> s | _ -> ""
  in
  let int_field name =
    match Json.find name json with
    | Some value -> Option.value (Json.as_int value) ~default:0
    | None -> 0
  in
  let bool_field name =
    match Json.find name json with Some (Json.Bool b) -> b | _ -> false
  in
  let fake_ops =
    match Json.find "fake_ops" json with
    | Some (Json.Array items) ->
        List.map
          (fun item ->
            {
              op = Option.value (jstr item "op") ~default:"";
              mode = Option.value (jint item "mode") ~default:0;
              reply =
                Option.value (Json.find "reply" item) ~default:Json.Null;
              frames =
                (match Json.find "frames" item with
                | Some (Json.Array frames) ->
                    List.filter_map
                      (function Json.String s -> Some s | _ -> None)
                      frames
                | _ -> []);
            })
          items
    | _ -> []
  in
  {
    service_json = str_field "service_json";
    fake_processes =
      (match Json.find "fake_processes" json with
      | Some (Json.Array items) -> items
      | _ -> []);
    fake_ops;
    fake_own_mode = int_field "fake_own_mode";
    fake_ignore_shutdown = bool_field "fake_ignore_shutdown";
    exit_fast = bool_field "exit_fast";
  }

let substitute_service template ~instance_id ~pid ~socket ~token =
  template
  |> fun s -> replace_all s "%INSTANCE%" instance_id
  |> fun s -> replace_all s "%PID%" (string_of_int pid)
  |> fun s -> replace_all s "%SOCKET%" socket
  |> fun s -> replace_all s "%TOKEN%" token

let fake_daemon profile_path argv =
  let profile = load_fake_profile profile_path in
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
  if profile.exit_fast then exit 0;
  let directory = Filename.concat !root !name in
  mkdir_p directory;
  let socket_path = Filename.concat directory "socket" in
  (try Sys.remove socket_path with _ -> ());
  let instance_id =
    let hex = "0123456789abcdef" in
    String.init 36 (fun i ->
        match i with
        | 8 | 13 | 18 | 23 -> '-'
        | 14 -> '4'
        | 19 -> hex.[8 + Random.int 4]
        | _ -> hex.[Random.int 16])
  in
  let token =
    let buf = Bytes.create 32 in
    let fd = Unix.openfile "/dev/urandom" [ Unix.O_RDONLY ] 0 in
    ignore (Unix.read fd buf 0 32);
    Unix.close fd;
    let hex = "0123456789abcdef" in
    String.init 64 (fun i ->
        let byte = Char.code (Bytes.get buf (i / 2)) in
        hex.[if i mod 2 = 0 then byte lsr 4 else byte land 15])
  in
  let listener = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec listener;
  Unix.bind listener (Unix.ADDR_UNIX socket_path);
  Unix.listen listener 64;
  let service_text =
    if profile.service_json <> "" then
      substitute_service profile.service_json ~instance_id ~pid:(Unix.getpid ())
        ~socket:socket_path ~token
    else
      Json.to_string
        (Json.Object
           [
             ("instance_id", Json.String instance_id);
             ("pid", jnum (Unix.getpid ()));
             ("protocol", jnum 9);
             ("socket", Json.String socket_path);
             ("token", Json.String token);
             ("features", Json.Array []);
           ])
  in
  write_file (Filename.concat directory "service.json") service_text;
  let processes = ref profile.fake_processes in
  let next_id = ref 1 in
  let owner = ref None in
  let stopping = ref false in
  let mutex = Mutex.create () in
  let send fd json =
    try
      let bytes = Bytes.of_string (encode_frame (Json.to_string json)) in
      let rec go off =
        if off < Bytes.length bytes then
          go (off + Unix.write fd bytes off (Bytes.length bytes - off))
      in
      go 0
    with _ -> ()
  in
  let error_reply message =
    Json.Object
      [ ("type", Json.String "error"); ("message", Json.String message) ]
  in
  let fake_active () =
    !processes <> [] || profile.fake_ops <> []
  in
  let find_fake id =
    List.find_opt (fun p -> jint p "id" = Some id) !processes
  in
  let handle_op fd request =
    let op = Option.value (jstr request "op") ~default:"" in
    let id = Option.value (jint request "id") ~default:0 in
    match List.find_opt (fun fo -> fo.op = op) profile.fake_ops with
    | Some fo -> (
        match fo.mode with
        | 0 ->
            send fd fo.reply;
            `Reply
        | 1 ->
            send fd fo.reply;
            List.iter
              (fun frame ->
                try
                  let bytes = Bytes.of_string (encode_frame frame) in
                  ignore (Unix.write fd bytes 0 (Bytes.length bytes))
                with _ -> ())
              fo.frames;
            `Keep
        | 2 -> `Close
        | _ -> `Keep)
    | None -> (
        match op with
        | "ping" ->
            send fd
              (Json.Object
                 [
                   ("type", Json.String "pong");
                   ("instance_id", Json.String instance_id);
                   ("pid", jnum (Unix.getpid ()));
                   ("protocol", jnum 9);
                   ("features", Json.Array []);
                 ]);
            `Reply
        | "shutdown" ->
            send fd (Json.Object [ ("type", Json.String "ok") ]);
            if profile.fake_ignore_shutdown then `Reply
            else begin
              stopping := true;
              (try Unix.close listener with _ -> ());
              `Close
            end
        | "list" when fake_active () ->
            let mode = Option.value (jstr request "mode") ~default:"" in
            let items =
              List.filter
                (fun p -> jstr p "mode" = Some mode)
                !processes
            in
            send fd
              (Json.Object
                 [
                   ("type", Json.String "processes");
                   ("processes", Json.Array items);
                 ]);
            `Reply
        | "get" when fake_active () -> (
            match find_fake id with
            | Some process ->
                send fd
                  (Json.Object
                     [
                       ("type", Json.String "process");
                       ("process", process);
                     ]);
                `Reply
            | None ->
                send fd (error_reply (Printf.sprintf "terminal %d not found" id));
                `Reply)
        | ("create_pty" | "create_pipe") when fake_active () ->
            let cwd = Option.value (jstr request "cwd") ~default:"" in
            if op = "create_pipe" && Filename.is_relative cwd then begin
              send fd (error_reply "cwd must be absolute");
              `Reply
            end
            else begin
              let numeric_id = !next_id in
              incr next_id;
              let program = Option.value (jstr request "program") ~default:"" in
              let group_id =
                Option.value (jstr request "group_id") ~default:""
              in
              let mode = if op = "create_pty" then "pty" else "pipe" in
              let title =
                if op = "create_pty" then
                  Option.value (jstr request "title") ~default:""
                else ""
              in
              let cols =
                if op = "create_pty" then
                  Option.value (jint request "cols") ~default:80
                else 80
              in
              let rows =
                if op = "create_pty" then
                  Option.value (jint request "rows") ~default:24
                else 24
              in
              let process =
                Json.Object
                  [
                    ("id", jnum numeric_id);
                    ("mode", Json.String mode);
                    ("group_id", Json.String group_id);
                    ("cwd", Json.String cwd);
                    ("program", Json.String program);
                    ("pid", jnum 424242);
                    ("lifecycle", Json.String "running");
                    ( "size",
                      Json.Object
                        [ ("cols", jnum cols); ("rows", jnum rows) ] );
                    ("title", Json.String title);
                    ("foreground_process", Json.Null);
                    ("metadata", Json.Null);
                  ]
              in
              processes := !processes @ [ process ];
              send fd
                (Json.Object
                   [
                     ("type", Json.String "created");
                     ("process", process);
                   ]);
              `Reply
            end
        | "terminate" when fake_active () ->
            send fd (error_reply (Printf.sprintf "terminal %d not found" id));
            `Reply
        | _ ->
            send fd
              (error_reply (Printf.sprintf "unsupported request: %s" op));
            `Reply)
  in
  let serve_conn fd =
    let rec loop () =
      match read_frame fd with
      | None -> ()
      | Some payload -> (
          match Json.parse payload with
          | Error _ ->
              send fd (error_reply "authentication failed")
          | Ok envelope -> (
              match (jstr envelope "token", Json.find "request" envelope) with
              | Some t, Some request when t = token -> (
                  let op = Option.value (jstr request "op") ~default:"" in
                  if op = "own" then
                    match profile.fake_own_mode with
                    | 1 ->
                        send fd (Json.Object [ ("type", Json.String "nope") ])
                    | 2 -> send fd (error_reply "authentication failed")
                    | 3 -> loop ()
                    | 4 -> ()
                    | _ ->
                        if jstr request "instance_id" <> Some instance_id then
                          send fd (error_reply "authentication failed")
                        else begin
                          (match !owner with
                          | Some old when old <> fd ->
                              (try Unix.close old with _ -> ())
                          | _ -> ());
                          owner := Some fd;
                          send fd (Json.Object [ ("type", Json.String "owned") ]);
                          loop ()
                        end
                  else
                    match handle_op fd request with
                    | `Reply ->
                        if !owner = Some fd then loop ()
                    | `Keep -> loop ()
                    | `Close -> ())
              | _ -> send fd (error_reply "authentication failed")))
    in
    (try loop () with _ -> ());
    Mutex.lock mutex;
    if !owner = Some fd then owner := None;
    Mutex.unlock mutex;
    (try Unix.close fd with _ -> ())
  in
  while not !stopping do
    (try
       let fd, _ = Unix.accept listener in
       ignore (Thread.create serve_conn fd)
     with _ -> if not !stopping then Thread.delay 0.05)
  done;
  0

(* ---------- scenarios A: pure functions ---------- *)

let scenario_a () =
  section "A-pure";
  List.iter
    (fun name ->
      print_line
        (Printf.sprintf "shell_name %s -> %s login=%b" (escape name)
           (Pty.shell_name name) (Pty.login_shell name)))
    [
      "bash"; "/usr/bin/BASH.EXE"; "C:\\x\\Zsh.exe"; "sh"; ""; "fish";
      "/opt/ksh"; "nu"; "powershell.exe"; "dash";
    ];
  List.iter
    (fun s ->
      print_line
        (Printf.sprintf "utf8 %s -> %b decode=%s" (escape s)
           (Pty.valid_utf8 s)
           (match Pty.decode_input s with
           | Some _ -> "some"
           | None -> "none")))
    [
      "abc"; "h\xc3\xa9llo"; "\xc3\x28"; "\xe0\x80\x80"; "\xed\xa0\x80";
      "\xf4\x90\x80\x80"; "\xf0\x9f\x98\x80"; "\xc2"; "\x80"; "";
    ];
  List.iter
    (fun n ->
      let data = String.make n 'x' in
      let chunks = Pty.chunks data in
      print_line
        (Printf.sprintf "chunks %d -> %d [%s]" n (List.length chunks)
           (String.concat ","
              (List.map (fun c -> string_of_int (String.length c)) chunks))))
    [ 0; 5; 65536; 65537; 131072 ];
  List.iter
    (fun cursor ->
      print_line
        (Printf.sprintf "meta %d -> %s" cursor (escape (Pty.meta_frame cursor))))
    [ 0; 12345 ];
  (* Ticket *)
  let store = Pty.Ticket.make ~ttl_seconds:60. () in
  let scope = Pty.Ticket.scope "pty_1" in
  let ticket, expires_in = Pty.Ticket.issue store scope in
  print_line (Printf.sprintf "ticket issue expires_in=%d" expires_in);
  print_json (Pty.Ticket.json (ticket, expires_in));
  print_line
    (let c1 = Pty.Ticket.consume store scope ticket in
     let c2 = Pty.Ticket.consume store scope ticket in
     Printf.sprintf "ticket consume=%b again=%b" c1 c2);
  let ticket2, _ = Pty.Ticket.issue store scope in
  print_line
    (Printf.sprintf "ticket wrong-scope=%b"
       (Pty.Ticket.consume store (Pty.Ticket.scope "pty_2") ticket2));
  print_line
    (Printf.sprintf "ticket dir-scope=%b"
       (Pty.Ticket.consume store
          (Pty.Ticket.scope ~directory:"/d" "pty_1")
          ticket2));
  let ttl_case ttl =
    let s = Pty.Ticket.make ~ttl_seconds:ttl () in
    let _, e = Pty.Ticket.issue s scope in
    print_line (Printf.sprintf "ticket ttl %g expires_in=%d" ttl e)
  in
  List.iter ttl_case [ 0.4; 0.5; 2.5; 59.5; 0.0 ];
  let exp_store = Pty.Ticket.make ~ttl_seconds:0.05 () in
  let exp_ticket, _ = Pty.Ticket.issue exp_store scope in
  Thread.delay 0.12;
  print_line
    (Printf.sprintf "ticket expired=%b"
       (Pty.Ticket.consume exp_store scope exp_ticket));
  (* capacity eviction *)
  let cap_store = Pty.Ticket.make ~ttl_seconds:0.01 () in
  let first, _ = Pty.Ticket.issue cap_store scope in
  Thread.delay 0.05;
  let cap_store2 = Pty.Ticket.make ~ttl_seconds:60. () in
  ignore cap_store2;
  for _ = 1 to 9999 do
    ignore (Pty.Ticket.issue cap_store scope)
  done;
  let fresh, _ = Pty.Ticket.issue cap_store scope in
  print_line
    (Printf.sprintf "ticket capacity first=%b fresh=%b"
       (Pty.Ticket.consume cap_store scope first)
       (Pty.Ticket.consume cap_store scope fresh))

(* ---------- scenarios B: top-level registry ---------- *)

let top_input ?command ?(args = []) ?cwd ?title ?(env = []) () :
    Pty.create_input =
  { command; args; cwd; title; env }

let scenario_b () =
  section "B-top";
  let workdir = Filename.concat work "work" in
  mkdir_p (Filename.concat workdir "a");
  write_script [ "/usr/bin/bash"; "-l" ] [ emit_line "hello\n"; "EXIT 0" ];
  write_script [ "/bin/sh"; "-l" ]
    [ emit_line "sh-out"; "ACK"; "ACK"; "EXIT 3" ];
  write_script [ "/nope/x" ] [ "SPAWNERR ENOENT" ];
  write_script [ "/nope/y" ] [ "SPAWNERR EACCES" ];
  write_script [ "/bin/sig" ] [ "SIGNAL -4" ];
  write_script [ "/bin/sigterm" ] [ "SIGNAL -11" ];
  write_script [ "/bin/ech" ] [ emit_line "x"; "ACK"; "EXIT 5" ];
  write_script [ "/bin/noread" ] [ "NOREAD"; "EXIT 0" ];
  (* B1 default create *)
  let reg_cb = make_cb "reg" (-1) in
  let reg =
    Pty.make_registry ~on_event:(cb_reg_event reg_cb) ~directory:workdir ()
  in
  (match Pty.create reg (top_input ()) with
  | Ok info ->
      print_line "B1 create ok";
      print_json (Pty.info_json info)
  | Error message -> print_line ("B1 create error " ^ message));
  settle_top reg;
  flush_events ();
  flush_spawn_log ();
  List.iter (fun info -> print_json (Pty.info_json info)) (Pty.list reg);
  (* B2 explicit create + attach + write *)
  let reg2_cb = make_cb "reg2" (-1) in
  let reg2 =
    Pty.make_registry ~on_event:(cb_reg_event reg2_cb) ~directory:workdir ()
  in
  let info2 =
    match
      Pty.create reg2
        (top_input ~command:"/bin/sh" ~cwd:(Filename.concat workdir "a")
           ~title:"My Term" ~env:[ ("FOO", "bar"); ("TERM", "vt100") ] ())
    with
    | Ok info ->
        print_json (Pty.info_json info);
        info
    | Error message ->
        print_line ("B2 create error " ^ message);
        exit 1
  in
  let data_cb = make_cb "att2" (-1) in
  (match
     Pty.attach reg2 info2.id ~cursor:None ~on_data:(cb_data data_cb)
       ~on_end:(cb_end data_cb)
   with
  | Ok att ->
      print_line
        (Printf.sprintf "B2 attach replay=%s cursor=%d" (escape att.replay)
           att.cursor);
      att.activate ();
      print_line (Printf.sprintf "B2 write=%b" (Pty.write reg2 info2.id "i"));
      settle_top reg2;
      print_line (Printf.sprintf "B2 write2=%b" (Pty.write reg2 info2.id "j"));
      settle_top reg2;
      flush_events ();
      flush_input_log info2.pid;
      (match Pty.update reg2 info2.id ~title:(Some "Renamed")
               ~size:(Some (100, 40)) with
      | Some info -> print_json (Pty.info_json info)
      | None -> print_line "B2 update none");
      flush_resize_log ();
      print_line (Printf.sprintf "B2 remove=%b" (Pty.remove reg2 info2.id));
      print_line (Printf.sprintf "B2 remove2=%b" (Pty.remove reg2 info2.id));
      flush_events ()
  | Error _ -> print_line "B2 attach error");
  flush_spawn_log ();
  (* B3 attach cursor variants *)
  write_script [ "/bin/cur" ]
    [ emit_line "0123456789"; "ACK"; emit_line "ABCDEF"; "EXIT 0" ];
  let reg3 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg3" (-1)))
      ~directory:workdir ()
  in
  let info3 =
    match Pty.create reg3 (top_input ~command:"/bin/cur" ()) with
    | Ok info -> info
    | Error message ->
        print_line ("B3 create error " ^ message);
        exit 1
  in
  settle_top reg3;
  flush_events ();
  let attach_case tag cursor =
    let cb = make_cb tag (-1) in
    try
      match
        Pty.attach reg3 info3.id ~cursor ~on_data:(cb_data cb)
          ~on_end:(cb_end cb)
      with
      | Ok att ->
          print_line
            (Printf.sprintf "B3 %s replay=%s cursor=%d" tag
               (escape att.replay) att.cursor);
          Some att
      | Error `Not_found ->
          print_line (Printf.sprintf "B3 %s not_found" tag);
          None
      | Error `Exited ->
          print_line (Printf.sprintf "B3 %s exited" tag);
          None
    with exn ->
      print_line (Printf.sprintf "B3 %s exn %s" tag (Printexc.to_string exn));
      None
  in
  let att_a = attach_case "a" (Some 4) in
  let att_b = attach_case "b" (Some (-1)) in
  let _ = attach_case "c" (Some 999) in
  let att_d = attach_case "d" (Some (-5)) in
  ignore (Pty.write reg3 info3.id "x");
  settle_top reg3;
  (match att_a with Some att -> att.activate () | None -> ());
  (match att_b with Some att -> att.detach () | None -> ());
  (match att_d with Some att -> att.activate () | None -> ());
  flush_events ();
  flush_input_log info3.pid;
  (* B4 activate raise *)
  write_script [ "/bin/raise" ]
    [ emit_line "one"; "ACK"; emit_line "two"; "EXIT 0" ];
  let reg4 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg4" (-1)))
      ~directory:workdir ()
  in
  let info4 =
    match Pty.create reg4 (top_input ~command:"/bin/raise" ()) with
    | Ok info -> info
    | Error _ -> exit 1
  in
  Thread.delay 0.1;
  let raise_cb = make_cb "raise" 0 in
  (match
     Pty.attach reg4 info4.id ~cursor:None ~on_data:(cb_data raise_cb)
       ~on_end:(cb_end raise_cb)
   with
  | Ok att ->
      att.activate ();
      ignore (Pty.write reg4 info4.id "x");
      settle_top reg4;
      flush_events ()
  | Error _ -> print_line "B4 attach error");
  (* B5 spawn failure + on_event raise *)
  let reg5 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg5" (-1)))
      ~directory:workdir ()
  in
  (match Pty.create reg5 (top_input ~command:"/nope/x" ()) with
  | Ok _ -> print_line "B5 ok"
  | Error message -> print_line ("B5 error " ^ message));
  (match Pty.create reg5 (top_input ~command:"/nope/y" ()) with
  | Ok _ -> print_line "B5 ok"
  | Error message -> print_line ("B5 error " ^ message));
  flush_spawn_log ();
  let reg5b =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg5b" 0))
      ~directory:workdir ()
  in
  try_line (fun () ->
      match Pty.create reg5b (top_input ~command:"/bin/cur" ()) with
      | Ok _ -> ()
      | Error message -> print_line ("B5b error " ^ message));
  print_line
    (Printf.sprintf "B5b sessions=%d" (List.length (Pty.list reg5b)));
  flush_events ();
  (* B6 signal exits *)
  let reg6 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg6" (-1)))
      ~directory:workdir ()
  in
  List.iter
    (fun command ->
      match Pty.create reg6 (top_input ~command ()) with
      | Ok info ->
          settle_top reg6;
          (match Pty.get reg6 info.id with
          | Some info -> print_json (Pty.info_json info)
          | None -> print_line "B6 get none")
      | Error message -> print_line ("B6 error " ^ message))
    [ "/bin/sig"; "/bin/sigterm" ];
  flush_events ();
  (* B7 ECHILD *)
  let reg7 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg7" (-1)))
      ~directory:workdir ()
  in
  (match Pty.create reg7 (top_input ~command:"/bin/ech" ()) with
  | Ok info ->
      settle_top reg7;
      ignore (Pty.write reg7 info.id "x");
      (try ignore (Unix.waitpid [] info.pid) with _ -> ());
      settle_top reg7;
      (match Pty.get reg7 info.id with
      | Some info -> print_json (Pty.info_json info)
      | None -> print_line "B7 get none");
      flush_events ()
  | Error message -> print_line ("B7 error " ^ message));
  (* B8 buffer truncation *)
  let big_script =
    [ emit_line (String.make 2100000 'y'); "ACK"; "EXIT 0" ]
  in
  write_script [ "/bin/big" ] big_script;
  let reg8 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg8" (-1)))
      ~directory:workdir ()
  in
  (match Pty.create reg8 (top_input ~command:"/bin/big" ()) with
  | Ok info ->
      settle_top reg8;
      for _ = 1 to 100 do
        ignore (Pty.list reg8);
        Unix.sleepf 0.005
      done;
      let cb = make_cb "big" (-1) in
      (match
         Pty.attach reg8 info.id ~cursor:None ~on_data:(cb_data cb)
           ~on_end:(cb_end cb)
       with
      | Ok att ->
          print_line
            (Printf.sprintf "B8 replay-len=%d cursor=%d" (String.length att.replay)
               att.cursor)
      | Error `Exited -> print_line "B8 exited"
      | Error `Not_found -> print_line "B8 not_found")
  | Error message -> print_line ("B8 error " ^ message));
  (* B9 exited_limit eviction *)
  write_script [ "/bin/quick" ] [ "EXIT 0" ];
  let reg9 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg9" (-1)))
      ~directory:workdir ()
  in
  for _ = 1 to 27 do
    ignore (Pty.create reg9 (top_input ~command:"/bin/quick" ()));
    settle_top reg9
  done;
  print_line (Printf.sprintf "B9 sessions=%d" (List.length (Pty.list reg9)));
  flush_events ();
  (* B10 EAGAIN write bucket *)
  let reg10 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg10" (-1)))
      ~directory:workdir ()
  in
  (match Pty.create reg10 (top_input ~command:"/bin/noread" ()) with
  | Ok info ->
      let big = String.make 300000 'z' in
      print_line (Printf.sprintf "B10 write=%b" (Pty.write reg10 info.id big));
      settle_top reg10;
      flush_input_log info.pid;
      (match Pty.get reg10 info.id with
      | Some info -> print_json (Pty.info_json info)
      | None -> print_line "B10 get none")
  | Error message -> print_line ("B10 error " ^ message));
  (* B11 unknown ids *)
  let reg11 =
    Pty.make_registry ~on_event:(cb_reg_event (make_cb "reg11" (-1)))
      ~directory:workdir ()
  in
  print_line
    (Printf.sprintf "B11 update=%b remove=%b write=%b get=%b"
       (Pty.update reg11 "pty_nope" ~title:(Some "x") ~size:None <> None)
       (Pty.remove reg11 "pty_nope")
       (Pty.write reg11 "pty_nope" "x")
       (Pty.get reg11 "pty_nope" <> None));
  (match Pty.create reg11 (top_input ~command:"/bin/quick" ()) with
  | Ok info ->
      settle_top reg11;
      print_line
        (Printf.sprintf "B11 write-exited=%b" (Pty.write reg11 info.id "x"));
      let cb = make_cb "b11" (-1) in
      (match
         Pty.attach reg11 info.id ~cursor:None ~on_data:(cb_data cb)
           ~on_end:(cb_end cb)
       with
      | Error `Exited -> print_line "B11 attach exited"
      | _ -> print_line "B11 attach other");
      flush_resize_log ()
  | Error message -> print_line ("B11 error " ^ message));
  Pty.shutdown reg;
  Pty.shutdown reg2;
  Pty.shutdown reg3;
  Pty.shutdown reg4;
  Pty.shutdown reg6;
  Pty.shutdown reg10;
  Pty.shutdown reg11

(* ---------- scenarios C: Persistent local ---------- *)

let pers_input ?command ?(args = []) ?cwd ?(title = "") ?(env = []) ?cols ?rows
    () : Pty.Persistent.create_input =
  { command; args; cwd; title; env; cols; rows }

let print_pers_result tag = function
  | Ok info ->
      print_line (tag ^ " ok");
      print_json info
  | Error (`Invalid_cwd (cwd, message)) ->
      print_line (Printf.sprintf "%s invalid_cwd %s %s" tag cwd message)
  | Error (`Unavailable message) ->
      print_line (Printf.sprintf "%s unavailable %s" tag message)

let scenario_c () =
  section "C-persistent-local";
  let workdir = Filename.concat work "work" in
  write_script [ "/usr/bin/bash"; "-l" ]
    [
      emit_line "line1\nline2\rOVER\n";
      emit_line "\x1b[31mred\x1b[0m\n";
      emit_line "\x1b]0;My Title\x07";
      emit_line "tab\there\x08X\n";
      emit_line "h\xc3\xa9llo\n";
      "ACK";
      "EXIT 0";
    ];
  write_script [ "/bin/pers" ]
    [ emit_line "hello"; "ACK"; emit_line "world"; "ACK"; "EXIT 7" ];
  write_script [ "/bin/fg" ] [ "FG /usr/bin/sleep"; "HANG" ];
  write_script [ "/bin/fgtrue" ] [ "FG /usr/bin/cat"; "HANG" ];
  let reg =
    Pty.Persistent.make_local ~on_event:(cb_reg_event (make_cb "preg" (-1))) ()
  in
  (* C1 create arms *)
  print_pers_result "C1 rel"
    (Pty.Persistent.create reg ~session_id:"s1"
       (pers_input ~cwd:"a" ()));
  settle_pers reg (Some "s1");
  flush_events ();
  flush_spawn_log ();
  print_pers_result "C1 badcwd"
    (Pty.Persistent.create reg ~session_id:"s1"
       (pers_input ~cwd:(Filename.concat workdir "nope") ()));
  print_pers_result "C1 root"
    (Pty.Persistent.create reg ~session_id:"s2"
       (pers_input ~command:"/bin/pers" ()));
  settle_pers reg None;
  flush_events ();
  (* C2 feed screen *)
  (match Pty.Persistent.snapshot reg "pty_persistent_1" with
  | Some snap -> print_json snap
  | None -> print_line "C2 snapshot none");
  (match Pty.Persistent.read reg ~session_id:"s1" ~lines:None with
  | Some read -> print_json read
  | None -> print_line "C2 read none");
  (match Pty.Persistent.read reg ~session_id:"s1" ~lines:(Some 2) with
  | Some read -> print_json read
  | None -> print_line "C2 read2 none");
  (match Pty.Persistent.read reg ~session_id:"nope" ~lines:None with
  | Some _ -> print_line "C2 read3 some"
  | None -> print_line "C2 read3 none");
  List.iter print_json (Pty.Persistent.list reg (Some "s1"));
  (* C4 resize/control/input/rename *)
  let att_cb = make_cb "c1" (-1) in
  let att1 =
    match
      Pty.Persistent.attach reg "pty_persistent_2" ~cursor:0
        ~attachment_id:"c1" ~role:Pty.Persistent.Controller ~takeover:false
        ~on_event:(cb_pevent att_cb) ~on_end:(cb_pend att_cb)
    with
    | Ok att ->
        print_line
          (Printf.sprintf "C4 attach role=%s gen=%d req=%d avail=%d end=%d trunc=%b replay=%s"
             (Pty.Persistent.role_string att.role) att.generation
             att.replay_requested att.replay_available att.replay_end
             att.replay_truncated (escape att.replay_data));
        att
    | Error _ ->
        print_line "C4 attach error";
        exit 1
  in
  att1.activate ();
  print_line
    (Printf.sprintf "C4 resize=%b"
       (Pty.Persistent.resize reg "pty_persistent_2" ~attachment_id:(Some "c1")
          ~cols:100 ~rows:40));
  settle_pers reg None;
  print_line
    (Printf.sprintf "C4 resize-same=%b"
       (Pty.Persistent.resize reg "pty_persistent_2" ~attachment_id:(Some "c1")
          ~cols:100 ~rows:40));
  print_line
    (Printf.sprintf "C4 control-obs=%b"
       (Pty.Persistent.control reg "pty_persistent_2" ~attachment_id:"o1"
          ~cols:50 ~rows:20));
  print_line
    (Printf.sprintf "C4 input-obs=%b"
       (Pty.Persistent.input reg "pty_persistent_2" ~attachment_id:"o1"
          ~cols:50 ~rows:20 "z"));
  print_line
    (Printf.sprintf "C4 input=%b"
       (Pty.Persistent.input reg "pty_persistent_2" ~attachment_id:"c1"
          ~cols:100 ~rows:40 "x"));
  settle_pers reg None;
  flush_events ();
  (match Pty.Persistent.rename reg "pty_persistent_2" (Some "User Title") with
  | Some info -> print_json info
  | None -> print_line "C4 rename none");
  (match Pty.Persistent.rename reg "pty_persistent_2" None with
  | Some info -> print_json info
  | None -> print_line "C4 rename2 none");
  print_line
    (Printf.sprintf "C4 rename-missing=%b"
       (Pty.Persistent.rename reg "pty_persistent_99" (Some "x") <> None));
  flush_events ();
  (* C5 attach roles *)
  let obs_cb = make_cb "o1" (-1) in
  (match
     Pty.Persistent.attach reg "pty_persistent_2" ~cursor:0
       ~attachment_id:"o1" ~role:Pty.Persistent.Controller ~takeover:false
       ~on_event:(cb_pevent obs_cb) ~on_end:(cb_pend obs_cb)
   with
  | Ok att ->
      print_line
        (Printf.sprintf "C5 second role=%s gen=%d"
           (Pty.Persistent.role_string att.role) att.generation);
      att.activate ()
  | Error _ -> print_line "C5 attach error");
  let take_cb = make_cb "t1" (-1) in
  (match
     Pty.Persistent.attach reg "pty_persistent_2" ~cursor:0
       ~attachment_id:"t1" ~role:Pty.Persistent.Controller ~takeover:true
       ~on_event:(cb_pevent take_cb) ~on_end:(cb_pend take_cb)
   with
  | Ok att ->
      print_line
        (Printf.sprintf "C5 takeover role=%s gen=%d"
           (Pty.Persistent.role_string att.role) att.generation);
      att.activate ()
  | Error _ -> print_line "C5 takeover error");
  settle_pers reg None;
  flush_events ();
  ignore
    (Pty.Persistent.input reg "pty_persistent_2" ~attachment_id:"t1" ~cols:100
       ~rows:40 "y");
  settle_pers reg None;
  flush_events ();
  (match Pty.Persistent.get reg "pty_persistent_2" with
  | Some info -> print_json info
  | None -> print_line "C5 get none");
  (* C6 visible exit removal + poll order *)
  (match
     Pty.Persistent.create reg ~session_id:"s3"
       (pers_input ~command:"/bin/fg" ())
   with
   | Ok _ -> print_line "C6 fg ok"
   | Error _ -> print_line "C6 fg error");
  settle_pers reg None;
  (match Pty.Persistent.get reg "pty_persistent_3" with
  | Some info -> print_json info
  | None -> print_line "C6 get none");
  flush_events ();
  (match
     Pty.Persistent.create reg ~session_id:"s3"
       (pers_input ~command:"/bin/fgtrue" ())
   with
   | Ok _ -> print_line "C6 fgtrue ok"
   | Error _ -> print_line "C6 fgtrue error");
  settle_pers reg None;
  (match Pty.Persistent.get reg "pty_persistent_4" with
  | Some info -> print_json info
  | None -> print_line "C6 get4 none");
  flush_events ();
  (* C3 line cap *)
  let many_lines =
    List.init 40 (fun block ->
        emit_line
          (String.concat ""
             (List.init 260 (fun i ->
                  Printf.sprintf "l%d\n" (block * 260 + i)))))
    @ [ "EXIT 0" ]
  in
  write_script [ "/bin/many" ] many_lines;
  (match
     Pty.Persistent.create reg ~session_id:"s4"
       (pers_input ~command:"/bin/many" ~rows:20000 ())
   with
   | Ok _ -> print_line "C3 many ok"
   | Error _ -> print_line "C3 many error");
  settle_pers reg None;
  (match Pty.Persistent.snapshot reg "pty_persistent_5" with
  | Some snap ->
      let text =
        Option.value (jstr snap "text") ~default:""
      in
      let lines = String.split_on_char '\n' text in
      print_line
        (Printf.sprintf "C3 lines=%d first=%s last=%s" (List.length lines)
           (List.hd lines) (List.nth lines (List.length lines - 1)))
  | None -> print_line "C3 snapshot none");
  (* C7 remove_session + shutdown *)
  Pty.Persistent.remove_session reg "s3";
  settle_pers reg None;
  List.iter print_json (Pty.Persistent.list reg None);
  flush_events ();
  print_line
    (Printf.sprintf "C7 remove=%b" (Pty.Persistent.remove reg "pty_persistent_5"));
  print_line
    (Printf.sprintf "C7 remove2=%b" (Pty.Persistent.remove reg "pty_persistent_5"));
  flush_events ();
  Pty.Persistent.shutdown reg;
  print_line
    (Printf.sprintf "C7 after-shutdown=%d"
       (List.length (Pty.Persistent.list reg None)));
  flush_events ();
  flush_spawn_log ();
  flush_resize_log ()

(* ---------- scenarios D: pipe local ---------- *)

let pipe_input ?(args = []) ~cwd ?(env = []) ~group_id ~output_path
    ?(metadata = Json.Object []) program : Pty.Persistent.pipe_create_input =
  let env =
    ( "CAML_LD_LIBRARY_PATH",
      work ^ ":/home/hatch/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml/stublibs:/home/hatch/workspace/toolchain-ocaml-4.14.1/root/usr/lib/ocaml" )
    :: ( "PATH",
         "/home/hatch/workspace/toolchain-ocaml-4.14.1/root/usr/bin:/usr/bin:/bin" )
    :: env
  in
  { program; args; cwd; env; group_id; output_path; metadata }

let print_pipe_result tag = function
  | Ok info ->
      print_line (tag ^ " ok");
      print_json info
  | Error (`Request message) -> print_line (tag ^ " request " ^ message)
  | Error (`Unavailable message) ->
      print_line (tag ^ " unavailable " ^ message)

let print_pipe_unit_result tag = function
  | Ok () -> print_line (tag ^ " ok")
  | Error (`Request message) -> print_line (tag ^ " request " ^ message)
  | Error (`Unavailable message) ->
      print_line (tag ^ " unavailable " ^ message)

let pipe_child_prog = Filename.concat work "build/oracle"

let write_pipe_script name lines =
  let dir = Filename.concat work ("pipe-" ^ name) in
  mkdir_p dir;
  let script = Filename.concat dir "script.txt" in
  write_file script (String.concat "\n" lines ^ "\n");
  (script, dir)

let set_flag dir n =
  write_file (Filename.concat dir (Printf.sprintf "flag.%d" n)) ""

let scenario_d () =
  section "D-pipe-local";
  let workdir = Filename.concat work "work" in
  let reg =
    Pty.Persistent.make_local ~on_event:(cb_reg_event (make_cb "dreg" (-1))) ()
  in
  let script, flagdir =
    write_pipe_script "d1"
      [
        "APPEND " ^ Websocket.base64_encode "one\n";
        "WAITFLAG 1";
        "APPEND " ^ Websocket.base64_encode "two\nthree\n";
        "EXIT 7";
      ]
  in
  print_pipe_result "D1 create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script; flagdir ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d1/out.txt") pipe_child_prog));
  settle_pers reg None;
  (match Pty.Persistent.list_pipes reg with
  | Ok pipes -> List.iter print_json pipes
  | Error _ -> print_line "D1 list error");
  set_flag flagdir 1;
  print_pipe_result "D1 wait" (Pty.Persistent.wait_pipe reg 1);
  (* D2 error arms *)
  print_pipe_result "D2 relcwd"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~cwd:"relative" ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d2/out.txt") pipe_child_prog));
  let link_path = Filename.concat workdir "d2link.txt" in
  (try Unix.symlink (Filename.concat workdir "d1/out.txt") link_path with _ -> ());
  print_pipe_result "D2 symlink"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~cwd:workdir ~group_id:"g1" ~output_path:link_path
          pipe_child_prog));
  print_pipe_result "D2 missing"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~cwd:workdir ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d2/out.txt") "/nope/prog"));
  mkdir_p (Filename.concat work "bin");
  (try
     Unix.symlink pipe_child_prog (Filename.concat work "bin/pipeprog")
   with _ -> ());
  let script2, flagdir2 = write_pipe_script "d2" [ "EXIT 0" ] in
  print_pipe_result "D2 path"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script2; flagdir2 ] ~cwd:workdir
          ~env:[ ("PATH", Filename.concat work "bin" ^ ":/usr/bin:/bin") ]
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "deep/nested/out.txt")
          "pipeprog"));
  print_pipe_result "D2 wait2" (Pty.Persistent.wait_pipe reg 2);
  (* D3 signals *)
  let script3, flagdir3 = write_pipe_script "d3" [ "HANG" ] in
  print_pipe_result "D3 create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script3; flagdir3 ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d3/out.txt") pipe_child_prog));
  print_pipe_unit_result "D3 sigterm" (Pty.Persistent.signal_pipe reg 3 "SIGTERM");
  print_pipe_result "D3 wait" (Pty.Persistent.wait_pipe reg 3);
  let script4, flagdir4 = write_pipe_script "d4" [ "HANG" ] in
  print_pipe_result "D3 create2"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script4; flagdir4 ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d4/out.txt") pipe_child_prog));
  print_pipe_unit_result "D3 sigusr1" (Pty.Persistent.signal_pipe reg 4 "SIGUSR1");
  print_pipe_result "D3 wait2" (Pty.Persistent.wait_pipe reg 4);
  print_pipe_unit_result "D3 sigfoo" (Pty.Persistent.signal_pipe reg 4 "SIGFOO");
  print_pipe_unit_result "D3 signone" (Pty.Persistent.signal_pipe reg 99 "SIGTERM");
  (* D4 metadata + terminate *)
  let script5, flagdir5 = write_pipe_script "d5" [ "HANG" ] in
  print_pipe_result "D4 create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script5; flagdir5 ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d5/out.txt") pipe_child_prog));
  print_pipe_unit_result "D4 meta"
    (Pty.Persistent.set_pipe_metadata reg 5
       (Json.Object [ ("k", Json.String "v") ]));
  (match Pty.Persistent.list_pipes reg with
  | Ok pipes -> List.iter print_json pipes
  | Error _ -> print_line "D4 list error");
  print_pipe_unit_result "D4 meta-none"
    (Pty.Persistent.set_pipe_metadata reg 99 Json.Null);
  print_pipe_unit_result "D4 terminate" (Pty.Persistent.terminate_pipe reg 5);
  print_pipe_result "D4 wait" (Pty.Persistent.wait_pipe reg 5);
  print_pipe_unit_result "D4 terminate-none" (Pty.Persistent.terminate_pipe reg 99);
  (* D5 ECHILD *)
  let script6, flagdir6 =
    write_pipe_script "d6" [ "WAITFLAG 1"; "EXIT 3" ]
  in
  print_pipe_result "D5 create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script6; flagdir6 ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d6/out.txt") pipe_child_prog));
  let pipe_pid =
    match Pty.Persistent.list_pipes reg with
    | Ok pipes ->
        List.find_map
          (fun pipe -> if jint pipe "id" = Some 6 then jint pipe "pid" else None)
          pipes
    | _ -> None
  in
  set_flag flagdir6 1;
  (match pipe_pid with
  | Some pid -> (try ignore (Unix.waitpid [] pid) with _ -> ())
  | None -> ());
  settle_pers reg None;
  (match Pty.Persistent.list_pipes reg with
  | Ok pipes -> List.iter print_json pipes
  | Error _ -> print_line "D5 list error");
  (* D6 output_error *)
  let script7, flagdir7 =
    write_pipe_script "d7" [ "WAITFLAG 1"; "EXIT 0" ]
  in
  print_pipe_result "D6 create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; script7; flagdir7 ] ~cwd:workdir
          ~group_id:"g1"
          ~output_path:(Filename.concat workdir "d7/out.txt") pipe_child_prog));
  (try Sys.remove (Filename.concat workdir "d7/out.txt") with _ -> ());
  (try Unix.rmdir (Filename.concat workdir "d7") with _ -> ());
  settle_pers reg None;
  (match Pty.Persistent.list_pipes reg with
  | Ok pipes -> List.iter print_json pipes
  | Error _ -> print_line "D6 list error");
  set_flag flagdir7 1;
  settle_pers reg None;
  Pty.Persistent.shutdown reg

(* ---------- scenarios E: daemon_handle unit ---------- *)

let find_service root =
  let entries = Sys.readdir root in
  Array.fold_left
    (fun acc entry ->
      match acc with
      | Some _ -> acc
      | None ->
          let path = Filename.concat (Filename.concat root entry) "service.json" in
          (match read_file_opt path with
          | Some text -> (
              match Json.parse text with
              | Ok json -> Some (Filename.concat root entry, json)
              | Error _ -> None)
          | None -> None))
    None entries

let connect_raw socket_path =
  let fd = Unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  Unix.set_close_on_exec fd;
  Unix.setsockopt_float fd Unix.SO_RCVTIMEO 3.0;
  Unix.setsockopt_float fd Unix.SO_SNDTIMEO 3.0;
  Unix.connect fd (Unix.ADDR_UNIX socket_path);
  fd

let send_request fd token request =
  let bytes = Bytes.of_string (encode_envelope token request) in
  let rec go off =
    if off < Bytes.length bytes then
      go (off + Unix.write fd bytes off (Bytes.length bytes - off))
  in
  go 0

let recv_json fd =
  match read_frame fd with
  | None -> None
  | Some payload -> (
      match Json.parse payload with
      | Ok json -> Some json
      | Error _ -> Some (Json.String ("badjson:" ^ payload)))

let raw_op fd token request =
  send_request fd token request;
  match recv_json fd with
  | Some json -> print_json json
  | None -> print_line "R closed"

let scenario_e () =
  section "E-daemon-handle";
  let workdir = Filename.concat work "work" in
  let root = "rtE" in
  mkdir_p root;
  write_script [ "/bin/e1" ]
    [ emit_line "e-out"; "ACK"; emit_line "e-two"; "EXIT 9" ];
  let reg =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ereg" (-1)))
      ~root ~daemon:true ()
  in
  print_pers_result "E create"
    (Pty.Persistent.create reg ~session_id:"es"
       (pers_input ~command:"/bin/e1" ~cwd:workdir ()));
  settle_pers reg None;
  flush_events ();
  let directory, service =
    match find_service root with
    | Some found -> found
    | None ->
        print_line "E no service";
        exit 1
  in
  let socket_path = Option.value (jstr service "socket") ~default:"" in
  let token = Option.value (jstr service "token") ~default:"" in
  let fd = connect_raw socket_path in
  let op name fields =
    Json.Object (("op", Json.String name) :: fields)
  in
  raw_op fd token (op "ping" []);
  let fd2 = connect_raw socket_path in
  raw_op fd2 token (op "list" []);
  let fd3 = connect_raw socket_path in
  raw_op fd3 token (op "list" [ ("mode", Json.String "pty") ]);
  let fd4 = connect_raw socket_path in
  raw_op fd4 token (op "list" [ ("mode", Json.String "pipe") ]);
  let fd5 = connect_raw socket_path in
  raw_op fd5 token (op "list" [ ("mode", Json.String "bogus") ]);
  let fd6 = connect_raw socket_path in
  raw_op fd6 token (op "get" [ ("id", jnum 1) ]);
  let fd7 = connect_raw socket_path in
  raw_op fd7 token (op "get" [ ("id", jnum 99) ]);
  let fd8 = connect_raw socket_path in
  raw_op fd8 token
    (op "create_pty"
       [
         ("program", Json.String "/bin/e1");
         ("args", Json.Array []);
         ("cwd", Json.String (Filename.concat workdir "nope"));
         ("title", Json.String "");
         ("group_id", Json.String "es");
         ("env", Json.Object []);
         ("cols", jnum 80);
         ("rows", jnum 24);
       ]);
  let fd9 = connect_raw socket_path in
  raw_op fd9 token
    (op "create_pty"
       [
         ("program", Json.String "/nope/x");
         ("args", Json.Array []);
         ("cwd", Json.String workdir);
         ("title", Json.String "");
         ("group_id", Json.String "es");
         ("env", Json.Object []);
         ("cols", jnum 80);
         ("rows", jnum 24);
       ]);
  let fd10 = connect_raw socket_path in
  raw_op fd10 token
    (op "create_pipe"
       [
         ("program", Json.String pipe_child_prog);
         ("args", Json.Array []);
         ("cwd", Json.String "relative");
         ("env", Json.Object []);
         ("group_id", Json.String "es");
         ("output_path", Json.String (Filename.concat workdir "e/out.txt"));
       ]);
  let escript, eflagdir =
    write_pipe_script "e1" [ "WAITFLAG 1"; "APPEND " ^ Websocket.base64_encode "pipe-out\n"; "EXIT 4" ]
  in
  let fd11 = connect_raw socket_path in
  raw_op fd11 token
    (op "create_pipe"
       [
         ("program", Json.String pipe_child_prog);
         ( "args",
           Json.Array
             [
               Json.String "pipe-child"; Json.String escript;
               Json.String eflagdir;
             ] );
         ("cwd", Json.String workdir);
         ("env", Json.Object []);
         ("group_id", Json.String "es");
         ("output_path", Json.String (Filename.concat workdir "e/out.txt"));
         ("metadata", Json.Object [ ("m", Json.String "1") ]);
       ]);
  let fd12 = connect_raw socket_path in
  raw_op fd12 token (op "resize" [ ("id", jnum 1); ("cols", jnum 90); ("rows", jnum 30) ]);
  let fd13 = connect_raw socket_path in
  raw_op fd13 token (op "resize" [ ("id", jnum 99) ]);
  let fd14 = connect_raw socket_path in
  raw_op fd14 token (op "rename" [ ("id", jnum 99); ("title", Json.String "x") ]);
  let fd15 = connect_raw socket_path in
  raw_op fd15 token (op "rename" [ ("id", jnum 1); ("title", Json.String "E Title") ]);
  let fd16 = connect_raw socket_path in
  raw_op fd16 token (op "snapshot" [ ("id", jnum 1) ]);
  let fd17 = connect_raw socket_path in
  raw_op fd17 token (op "snapshot" [ ("id", jnum 99) ]);
  let fd18 = connect_raw socket_path in
  raw_op fd18 token (op "read_rows" [ ("id", jnum 1) ]);
  let fd19 = connect_raw socket_path in
  raw_op fd19 token (op "read_rows" [ ("id", jnum 1); ("rows", jnum 1) ]);
  (* wait on running pipe (id 2), then release it *)
  let fd20 = connect_raw socket_path in
  send_request fd20 token (op "wait" [ ("id", jnum 2) ]);
  set_flag eflagdir 1;
  (match recv_json fd20 with
  | Some json -> print_json json
  | None -> print_line "E wait closed");
  let fd21 = connect_raw socket_path in
  raw_op fd21 token (op "wait" [ ("id", jnum 99) ]);
  let fd22 = connect_raw socket_path in
  raw_op fd22 token (op "wait" [ ("id", jnum 2) ]);
  (* subscribe: attached reply + frames *)
  let fd23 = connect_raw socket_path in
  send_request fd23 token
    (op "subscribe"
       [
         ("id", jnum 1);
         ("offset", jnum 0);
         ("attachment_id", Json.String "sub1");
         ("role", Json.String "controller");
         ("takeover", Json.Bool false);
       ]);
  (match recv_json fd23 with
  | Some json -> print_json json
  | None -> print_line "E subscribe closed");
  let fd24 = connect_raw socket_path in
  raw_op fd24 token
    (op "input"
       [
         ("id", jnum 1);
         ("attachment_id", Json.String "sub1");
         ("cols", jnum 90);
         ("rows", jnum 30);
         ("data_base64", Json.String (Websocket.base64_encode "x"));
       ]);
  Unix.setsockopt_float fd23 Unix.SO_RCVTIMEO 3.0;
  let print_sub_frame tag =
    match read_frame fd23 with
    | Some frame ->
        if String.length frame >= 17 && frame.[0] = '\x00' then begin
          let u64_at off =
            let v = ref 0L in
            for i = 0 to 7 do
              v :=
                Int64.logor (Int64.shift_left !v 8)
                  (Int64.of_int (Char.code frame.[off + i]))
            done;
            !v
          in
          print_line
            (Printf.sprintf "E %s output %Ld %Ld %s" tag (u64_at 1)
               (u64_at 9)
               (escape
                  (String.sub frame 17 (String.length frame - 17))))
        end
        else print_line ("E " ^ tag ^ " " ^ escape frame)
    | None -> print_line ("E " ^ tag ^ " closed")
  in
  print_sub_frame "frame1";
  print_sub_frame "frame2";
  let fd25 = connect_raw socket_path in
  raw_op fd25 token (op "bogus_op" []);
  let fd26 = connect_raw socket_path in
  raw_op fd26 token (op "prepare_handoff" []);
  let fd27 = connect_raw socket_path in
  raw_op fd27 token
    (op "signal" [ ("id", jnum 2); ("signal", Json.String "SIGTERM") ]);
  let fd28 = connect_raw socket_path in
  raw_op fd28 token
    (op "set_metadata" [ ("id", jnum 2); ("metadata", Json.Object [ ("a", jnum 1) ]) ]);
  let fd29 = connect_raw socket_path in
  raw_op fd29 token (op "terminate" [ ("id", jnum 2) ]);
  Thread.delay 0.3;
  let fd30 = connect_raw socket_path in
  raw_op fd30 token (op "terminate" [ ("id", jnum 1) ]);
  let fd31 = connect_raw socket_path in
  raw_op fd31 token (op "terminate" [ ("id", jnum 99) ]);
  List.iter (fun f -> try Unix.close f with _ -> ()) [ fd; fd2; fd3; fd4; fd5; fd6; fd7; fd8; fd9; fd10; fd11; fd12; fd13; fd14; fd15; fd16; fd17; fd18; fd19; fd20; fd21; fd22; fd23; fd24; fd25; fd26; fd27; fd28; fd29; fd30; fd31 ];
  settle_pers reg None;
  flush_events ();
  print_line (Printf.sprintf "E service-dir %s" (canon directory));
  Pty.Persistent.shutdown reg;
  settle_pers reg None;
  print_line
    (Printf.sprintf "E after-shutdown service=%b"
       (Sys.file_exists (Filename.concat directory "service.json")))

(* ---------- scenarios F: serve_connection ---------- *)

let scenario_f () =
  section "F-serve";
  let workdir = Filename.concat work "work" in
  let root = "rtF" in
  mkdir_p root;
  let reg =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "freg" (-1)))
      ~root ~daemon:true ()
  in
  (match
     Pty.Persistent.create reg ~session_id:"fs"
       (pers_input ~command:"/bin/e1" ~cwd:workdir ())
   with
   | Ok _ -> print_line "F create ok"
   | Error _ -> print_line "F create error");
  settle_pers reg None;
  (match Pty.Persistent.get reg "pty_persistent_1" with
   | Some info -> print_json info
   | None -> print_line "F get none");
  let directory, service =
    match find_service root with
    | Some found -> found
    | None -> exit 1
  in
  let socket_path = Option.value (jstr service "socket") ~default:"" in
  let token = Option.value (jstr service "token") ~default:"" in
  let instance_id = Option.value (jstr service "instance_id") ~default:"" in
  let op name fields = Json.Object (("op", Json.String name) :: fields) in
  (* bad token *)
  let fd = connect_raw socket_path in
  raw_op fd "wrong-token" (op "ping" []);
  (match read_frame fd with
  | None -> print_line "F badtoken closed"
  | Some _ -> print_line "F badtoken open");
  Unix.close fd;
  (* bad json payload *)
  let fd = connect_raw socket_path in
  let bytes = Bytes.of_string (encode_frame "not json") in
  ignore (Unix.write fd bytes 0 (Bytes.length bytes));
  (match recv_json fd with
  | Some json -> print_json json
  | None -> print_line "F badjson closed");
  Unix.close fd;
  (* missing request *)
  let fd = connect_raw socket_path in
  let bytes =
    Bytes.of_string
      (encode_frame
         (Json.to_string (Json.Object [ ("token", Json.String token) ])))
  in
  ignore (Unix.write fd bytes 0 (Bytes.length bytes));
  (match recv_json fd with
  | Some json -> print_json json
  | None -> print_line "F noreq closed");
  Unix.close fd;
  (* own with wrong instance *)
  let fd = connect_raw socket_path in
  raw_op fd token
    (op "own" [ ("instance_id", Json.String "wrong-instance") ]);
  Unix.close fd;
  (* own ok on a second conn: invalid handoff ticket *)
  let fd = connect_raw socket_path in
  raw_op fd token (op "own" [ ("instance_id", Json.String instance_id) ]);
  Unix.close fd;
  (* prepare_handoff via client, then own with ticket *)
  (match Pty.Persistent.handoff reg with
  | Some handoff ->
      print_line
        (Printf.sprintf "F handoff ticket=%s expires=%s"
           (Option.value (jstr handoff "ticket") ~default:"")
           (match jint handoff "expiresAt" with
           | Some _ -> "set"
           | None -> "unset"));
      let ticket = Option.value (jstr handoff "ticket") ~default:"" in
      let fd = connect_raw socket_path in
      raw_op fd token
        (op "own"
           [
             ("instance_id", Json.String instance_id);
             ("ticket", Json.String ticket);
           ]);
      (* the new owner conn stays open; a plain op keeps it open *)
      raw_op fd token (op "ping" []);
      Unix.close fd
  | None -> print_line "F handoff none");
  settle_pers reg None;
  (* owner lost without ticket: daemon stops *)
  print_line
    (Printf.sprintf "F service-after-owner-loss=%b"
       (Sys.file_exists (Filename.concat directory "service.json")));
  settle_pers reg None;
  print_line
    (Printf.sprintf "F service-settled=%b"
       (Sys.file_exists (Filename.concat directory "service.json")));
  (* oversized frame header closes the connection *)
  let reg2 =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "freg2" (-1)))
      ~root ~daemon:true ()
  in
  (match
     Pty.Persistent.create reg2 ~session_id:"fs"
       (pers_input ~command:"/bin/e1" ~cwd:workdir ())
   with
   | Ok _ -> print_line "F create2 ok"
   | Error _ -> print_line "F create2 error");
  settle_pers reg2 None;
  (match Pty.Persistent.get reg2 "pty_persistent_1" with
   | Some info -> print_json info
   | None -> print_line "F get2 none");
  let _, service2 =
    match find_service root with
    | Some found -> found
    | None -> exit 1
  in
  let socket2 = Option.value (jstr service2 "socket") ~default:"" in
  let fd = connect_raw socket2 in
  let header = Bytes.create 4 in
  Bytes.set header 0 '\x01';
  Bytes.set header 1 '\x00';
  Bytes.set header 2 '\x00';
  Bytes.set header 3 '\x01';
  ignore (Unix.write fd header 0 4);
  (match read_frame fd with
  | None -> print_line "F bigframe closed"
  | Some _ -> print_line "F bigframe open");
  Unix.close fd;
  Pty.Persistent.shutdown reg2;
  settle_pers reg2 None;
  flush_events ()

(* ---------- scenarios G: transport ---------- *)

let fake_wrapper name profile_json =
  let dir = Filename.concat work "bin" in
  mkdir_p dir;
  let profile = Filename.concat work ("profile-" ^ name ^ ".json") in
  write_file profile profile_json;
  let wrapper = Filename.concat dir name in
  write_file wrapper
    (Printf.sprintf
       "#!/bin/sh\nexport FAKE_DAEMON_PROFILE=%s\nexec %s \"$@\"\n" profile
       (Filename.concat work "build/oracle"));
  Unix.chmod wrapper 0o755;
  wrapper

let with_env name value f =
  let old = Sys.getenv_opt name in
  Unix.putenv name value;
  let result = try f () with exn -> Unix.putenv name (Option.value old ~default:""); raise exn in
  (match old with
  | Some v -> Unix.putenv name v
  | None -> Unix.putenv name "");
  result

let scenario_g () =
  section "G-transport";
  let workdir = Filename.concat work "work" in
  (* raw endpoint discover arms via handoff make *)
  let raw_case tag service_text script =
    let root = "rtG-" ^ tag in
    let dir_id = "11111111-2222-4333-8444-555555555555" in
    let directory = Filename.concat root dir_id in
    mkdir_p directory;
    let socket_path = Filename.concat directory "socket" in
    let listener = raw_server socket_path script in
    write_file (Filename.concat directory "service.json") service_text;
    let handoff =
      Json.Object
        [
          ("directory", Json.String directory);
          ("instanceID", Json.String "inst-1");
          ("ticket", Json.String "tkt");
          ("expiresAt", jnum (int_of_float (Unix.gettimeofday () *. 1000.) + 60000));
        ]
    in
    let reg =
      Pty.Persistent.make ~on_event:(cb_reg_event (make_cb ("g" ^ tag) (-1)))
        ~root ~handoff ~daemon:true ()
    in
    print_line
      (Printf.sprintf "G %s list=%d" tag
         (List.length (Pty.Persistent.list reg None)));
    Pty.Persistent.shutdown reg;
    (try Unix.close listener with _ -> ())
  in
  let service_json ~protocol ~pid =
    Json.to_string
      (Json.Object
         [
           ("instance_id", Json.String "inst-1");
           ("pid", jnum pid);
           ("protocol", jnum protocol);
           ("socket", Json.String "rtG-SOCKET/socket");
           ("token", Json.String "tok-1");
           ("features", Json.Array [ Json.String "f1"; jnum 3 ]);
         ])
  in
  let service_for tag ~protocol ~pid =
    replace_all (service_json ~protocol ~pid) "rtG-SOCKET" ("rtG-" ^ tag)
  in
  let pong =
    encode_frame
      (Json.to_string
         (Json.Object
            [
              ("type", Json.String "pong");
              ("instance_id", Json.String "inst-1");
              ("pid", jnum 4242);
              ("protocol", jnum 9);
              ("features", Json.Array []);
            ]))
  in
  let owned =
    encode_frame (Json.to_string (Json.Object [ ("type", Json.String "owned") ]))
  in
  raw_case "badjson" "not json"
    { on_connect = ""; close_on_connect = false; replies = []; close_after_replies = false };
  raw_case "missing" "{\"instance_id\":\"inst-1\"}"
    { on_connect = ""; close_on_connect = false; replies = []; close_after_replies = false };
  raw_case "proto8" (service_for "proto8" ~protocol:8 ~pid:4242)
    { on_connect = ""; close_on_connect = false; replies = []; close_after_replies = false };
  raw_case "pingmismatch" (service_for "pingmismatch" ~protocol:9 ~pid:4242)
    {
      on_connect = "";
      close_on_connect = false;
      replies =
        [
          encode_frame
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "pong");
                    ("instance_id", Json.String "other");
                    ("pid", jnum 4242);
                    ("protocol", jnum 9);
                  ]));
        ];
      close_after_replies = true;
    };
  raw_case "pingclose" (service_for "pingclose" ~protocol:9 ~pid:4242)
    { on_connect = ""; close_on_connect = true; replies = []; close_after_replies = false };
  raw_case "pingtrunc" (service_for "pingtrunc" ~protocol:9 ~pid:4242)
    {
      on_connect = "\x00\x00\x00\x10abc";
      close_on_connect = true;
      replies = [];
      close_after_replies = false;
    };
  raw_case "pingbig" (service_for "pingbig" ~protocol:9 ~pid:4242)
    {
      on_connect = "\x01\x00\x00\x01";
      close_on_connect = true;
      replies = [];
      close_after_replies = false;
    };
  raw_case "pingbadjson" (service_for "pingbadjson" ~protocol:9 ~pid:4242)
    {
      on_connect = "";
      close_on_connect = false;
      replies = [ encode_frame "garbage" ];
      close_after_replies = true;
    };
  raw_case "ownnope" (service_for "ownnope" ~protocol:9 ~pid:4242)
    {
      on_connect = "";
      close_on_connect = false;
      replies =
        [
          pong;
          encode_frame
            (Json.to_string (Json.Object [ ("type", Json.String "nope") ]));
        ];
      close_after_replies = true;
    };
  raw_case "ownauth" (service_for "ownauth" ~protocol:9 ~pid:4242)
    {
      on_connect = "";
      close_on_connect = false;
      replies =
        [
          pong;
          encode_frame
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "error");
                    ("message", Json.String "authentication failed");
                  ]));
        ];
      close_after_replies = true;
    };
  raw_case "ownok" (service_for "ownok" ~protocol:9 ~pid:4242)
    {
      on_connect = "";
      close_on_connect = false;
      replies = [ pong; owned ];
      close_after_replies = false;
    };
  (* spawn_daemon resolution via OPENCODE_PTY_BIN *)
  let spawn_case tag profile_json =
    let wrapper = fake_wrapper ("fake-" ^ tag) profile_json in
    let root = "rtGS-" ^ tag in
    mkdir_p root;
    with_env "OPENCODE_PTY_BIN" wrapper (fun () ->
        let reg =
          Pty.Persistent.make
            ~on_event:(cb_reg_event (make_cb ("gs" ^ tag) (-1)))
            ~root ~daemon:true ()
        in
        print_pers_result ("G spawn " ^ tag)
          (Pty.Persistent.create reg ~session_id:"gs"
             (pers_input ~command:"/bin/e1" ~cwd:workdir ()));
        settle_pers reg None;
        List.iter print_json (Pty.Persistent.list reg None);
        Pty.Persistent.shutdown reg;
        settle_pers reg None)
  in
  spawn_case "proto8"
    "{\"service_json\":\"{\\\"instance_id\\\":\\\"%INSTANCE%\\\",\\\"pid\\\":%PID%,\\\"protocol\\\":8,\\\"socket\\\":\\\"%SOCKET%\\\",\\\"token\\\":\\\"%TOKEN%\\\",\\\"features\\\":[]}\"}";
  spawn_case "badjson" "{\"service_json\":\"not json\"}";
  spawn_case "missing" "{\"service_json\":\"{\\\"instance_id\\\":\\\"x\\\"}\"}";
  spawn_case "exitfast" "{\"exit_fast\":true}";
  spawn_case "pingmismatch"
    "{\"fake_ops\":[{\"op\":\"ping\",\"mode\":0,\"reply\":{\"type\":\"pong\",\"instance_id\":\"other\",\"pid\":4242,\"protocol\":9}}]}";
  spawn_case "fakecreate"
    "{\"fake_processes\":[{\"id\":5,\"mode\":\"pty\",\"group_id\":\"gs\",\"cwd\":\"/x\",\"program\":\"/bin/fake\",\"pid\":424242,\"lifecycle\":\"running\",\"size\":{\"cols\":80,\"rows\":24},\"title\":\"Fake\",\"foreground_process\":null,\"metadata\":null},{\"id\":6,\"mode\":\"pipe\",\"group_id\":\"gs\",\"cwd\":\"/x\",\"program\":\"/bin/fakepipe\",\"pid\":424242,\"lifecycle\":\"running\",\"size\":{\"cols\":80,\"rows\":24},\"title\":\"\",\"foreground_process\":null,\"metadata\":null}]}";
  spawn_case "shutdownignore"
    "{\"fake_ignore_shutdown\":true,\"fake_ops\":[{\"op\":\"create_pty\",\"mode\":0,\"reply\":{\"type\":\"created\",\"process\":{\"id\":1,\"mode\":\"pty\",\"group_id\":\"gs1\",\"cwd\":\"$WORK/work\",\"program\":\"/bin/epers\",\"pid\":424242,\"lifecycle\":\"running\",\"size\":{\"cols\":80,\"rows\":24},\"title\":\"Fake\",\"foreground_process\":null,\"metadata\":null}}}]}";
  (* spawn failure *)
  let root = "rtGS-spawnfail" in
  mkdir_p root;
  with_env "OPENCODE_PTY_BIN" "/nonexistent/opencode-pty" (fun () ->
      let reg =
        Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "gfail" (-1)))
          ~root ~daemon:true ()
      in
      print_pers_result "G spawnfail"
        (Pty.Persistent.create reg ~session_id:"gs"
           (pers_input ~command:"/bin/e1" ~cwd:workdir ()));
      print_pipe_result "G spawnfail-pipe"
        (Pty.Persistent.create_pipe reg
           (pipe_input ~cwd:workdir ~group_id:"gs"
              ~output_path:(Filename.concat workdir "g/out.txt") "/bin/e1"));
      Pty.Persistent.shutdown reg);
  (* find_on_path: opencode-pty on PATH *)
  let path_wrapper =
    let dir = Filename.concat work "bin" in
    mkdir_p dir;
    let wrapper = Filename.concat dir "opencode-pty" in
    write_file wrapper
      (Printf.sprintf "#!/bin/sh\nexec %s \"$@\"\n"
         (Filename.concat work "build/oracle"));
    Unix.chmod wrapper 0o755;
    wrapper
  in
  ignore path_wrapper;
  let root = "rtGS-path" in
  mkdir_p root;
  with_env "PATH"
    (Filename.concat work "bin" ^ ":/usr/bin:/bin")
    (fun () ->
        let reg =
          Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "gpath" (-1)))
            ~root ~daemon:true ()
        in
        print_pers_result "G path"
          (Pty.Persistent.create reg ~session_id:"gs"
             (pers_input ~command:"/bin/e1" ~cwd:workdir ()));
        settle_pers reg None;
        Pty.Persistent.shutdown reg;
        settle_pers reg None);
  flush_events ()

(* ---------- scenarios H: daemon-backed end to end ---------- *)

let scenario_h () =
  section "H-daemon-backed";
  let workdir = Filename.concat work "work" in
  let root = "rtH" in
  mkdir_p root;
  write_script [ "/bin/h1" ]
    [
      emit_line "h-out";
      "ACK";
      "FG /usr/bin/sleep";
      emit_line "\x1b]2;H Title\x07";
      "ACK";
      "EXIT 11";
    ];
  let reg =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "hreg" (-1)))
      ~root ~daemon:true ()
  in
  print_pers_result "H create"
    (Pty.Persistent.create reg ~session_id:"hs"
       (pers_input ~command:"/bin/h1" ~cwd:workdir ()));
  settle_pers reg None;
  flush_events ();
  let att_cb = make_cb "h1" (-1) in
  (match
     Pty.Persistent.attach reg "pty_persistent_1" ~cursor:0
       ~attachment_id:"h1" ~role:Pty.Persistent.Controller ~takeover:false
       ~on_event:(cb_pevent att_cb) ~on_end:(cb_pend att_cb)
   with
  | Ok att ->
      print_line
        (Printf.sprintf "H attach role=%s gen=%d req=%d avail=%d end=%d trunc=%b replay=%s"
           (Pty.Persistent.role_string att.role) att.generation
           att.replay_requested att.replay_available att.replay_end
           att.replay_truncated (escape att.replay_data));
      print_json att.info;
      att.activate ();
      settle_pers reg None;
      flush_events ();
      print_line
        (Printf.sprintf "H resize=%b"
           (Pty.Persistent.resize reg "pty_persistent_1"
              ~attachment_id:(Some "h1") ~cols:120 ~rows:50));
      settle_pers reg None;
      flush_events ();
      print_line
        (Printf.sprintf "H input=%b"
           (Pty.Persistent.input reg "pty_persistent_1" ~attachment_id:"h1"
              ~cols:120 ~rows:50 "x"));
      settle_pers reg None;
      flush_events ();
      (match Pty.Persistent.snapshot reg "pty_persistent_1" with
      | Some snap -> print_json snap
      | None -> print_line "H snapshot none");
      (match Pty.Persistent.read reg ~session_id:"hs" ~lines:None with
      | Some read -> print_json read
      | None -> print_line "H read none");
      print_line
        (Printf.sprintf "H input2=%b"
           (Pty.Persistent.input reg "pty_persistent_1" ~attachment_id:"h1"
              ~cols:120 ~rows:50 "y"));
      settle_pers reg None;
      flush_events ();
      print_line
        (Printf.sprintf "H list=%d"
           (List.length (Pty.Persistent.list reg None)))
  | Error _ -> print_line "H attach error");
  (* daemon pipe path *)
  let hscript, hflagdir =
    write_pipe_script "h1"
      [
        "APPEND " ^ Websocket.base64_encode "hp-out\n";
        "WAITFLAG 1";
        "EXIT 6";
      ]
  in
  print_pipe_result "H pipe-create"
    (Pty.Persistent.create_pipe reg
       (pipe_input ~args:[ "pipe-child"; hscript; hflagdir ] ~cwd:workdir
          ~group_id:"hs"
          ~output_path:(Filename.concat workdir "h/out.txt") pipe_child_prog));
  print_pipe_unit_result "H pipe-meta"
    (Pty.Persistent.set_pipe_metadata reg 2
       (Json.Object [ ("k", Json.String "v") ]));
  print_pipe_unit_result "H pipe-sigfoo"
    (Pty.Persistent.signal_pipe reg 2 "SIGFOO");
  set_flag hflagdir 1;
  print_pipe_result "H pipe-wait" (Pty.Persistent.wait_pipe reg 2);
  (match Pty.Persistent.list_pipes reg with
  | Ok pipes -> List.iter print_json pipes
  | Error _ -> print_line "H pipes error");
  (* false arms *)
  print_line
    (Printf.sprintf "H resize-missing=%b"
       (Pty.Persistent.resize reg "pty_persistent_99" ~attachment_id:None
          ~cols:80 ~rows:24));
  print_line
    (Printf.sprintf "H get-missing=%b"
       (Pty.Persistent.get reg "pty_persistent_99" <> None));
  print_line
    (Printf.sprintf "H get-badid=%b"
       (Pty.Persistent.get reg "bogus" <> None));
  print_line
    (Printf.sprintf "H snapshot-missing=%b"
       (Pty.Persistent.snapshot reg "pty_persistent_99" <> None));
  print_line
    (Printf.sprintf "H rename-missing=%b"
       (Pty.Persistent.rename reg "pty_persistent_99" (Some "x") <> None));
  print_line
    (Printf.sprintf "H remove-missing=%b"
       (Pty.Persistent.remove reg "pty_persistent_99"));
  (match
     Pty.Persistent.attach reg "pty_persistent_99" ~cursor:0
       ~attachment_id:"hx" ~role:Pty.Persistent.Observer ~takeover:false
       ~on_event:(cb_pevent (make_cb "hx" (-1))) ~on_end:(cb_pend (make_cb "hx" (-1)))
   with
  | Error `Not_found -> print_line "H attach-missing not_found"
  | _ -> print_line "H attach-missing other");
  Pty.Persistent.shutdown reg;
  settle_pers reg None;
  flush_events ();
  (* fake subscribe frames: pump mapping *)
  let big_frame =
    let frame = Bytes.create 20 in
    Bytes.set frame 0 '\x00';
    for i = 1 to 7 do
      Bytes.set frame i '\x00'
    done;
    Bytes.set frame 8 '\x40';
    for i = 9 to 15 do
      Bytes.set frame i '\x00'
    done;
    Bytes.set frame 16 '\x05';
    Bytes.blit_string "abc" 0 frame 17 3;
    Bytes.to_string frame
  in
  let profile =
    Printf.sprintf
      "{\"fake_ops\":[{\"op\":\"subscribe\",\"mode\":1,\"reply\":{\"type\":\"attached\",\"process\":{\"id\":1,\"mode\":\"pty\",\"group_id\":\"hs\",\"cwd\":\"%s\",\"program\":\"/bin/h1\",\"pid\":424242,\"lifecycle\":\"running\",\"size\":{\"cols\":80,\"rows\":24},\"title\":\"F\",\"foreground_process\":null,\"metadata\":null},\"role\":\"controller\",\"generation\":3,\"requested_offset\":0,\"available_offset\":0,\"end_offset\":5,\"truncated\":false,\"replay_base64\":\"%s\"},\"frames\":[%s,%s,%s,%s,%s,%s]}]}"
      workdir
      (Websocket.base64_encode "replay!")
      (Json.to_string (Json.String big_frame))
      (Json.to_string
         (Json.String
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "resized");
                    ("cols", jnum 90);
                    ("rows", jnum 30);
                    ("generation", jnum 4);
                    ( "checkpoint_base64",
                      Json.String (Websocket.base64_encode "chk") );
                  ]))))
      (Json.to_string
         (Json.String
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "controller_changed");
                    ("attachment_id", Json.String "other");
                    ("generation", jnum 5);
                  ]))))
      (Json.to_string
         (Json.String
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "title_changed");
                    ("title", Json.String "New Title");
                  ]))))
      (Json.to_string
         (Json.String
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "foreground_process_changed");
                    ("process", Json.String "sleep\n");
                  ]))))
      (Json.to_string
         (Json.String
            (Json.to_string
               (Json.Object
                  [
                    ("type", Json.String "exited");
                    ("exit_code", jnum 42);
                    ("final_offset", jnum 5);
                  ]))))
  in
  let wrapper = fake_wrapper "fake-subscribe" profile in
  let root2 = "rtH2" in
  mkdir_p root2;
  with_env "OPENCODE_PTY_BIN" wrapper (fun () ->
      let reg2 =
        Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "hreg2" (-1)))
          ~root:root2 ~daemon:true ()
      in
      print_pers_result "H fake-create"
        (Pty.Persistent.create reg2 ~session_id:"hs"
           (pers_input ~command:"/bin/h1" ~cwd:workdir ()));
      settle_pers reg2 None;
      let cb = make_cb "hf" (-1) in
      (match
         Pty.Persistent.attach reg2 "pty_persistent_1" ~cursor:0
           ~attachment_id:"hf" ~role:Pty.Persistent.Controller
           ~takeover:false ~on_event:(cb_pevent cb) ~on_end:(cb_pend cb)
       with
      | Ok att ->
          print_line
            (Printf.sprintf "H fake-attach role=%s gen=%d req=%d avail=%d end=%d trunc=%b replay=%s"
               (Pty.Persistent.role_string att.role) att.generation
               att.replay_requested att.replay_available att.replay_end
               att.replay_truncated (escape att.replay_data));
          att.activate ();
          settle_pers reg2 None;
          flush_events ()
      | Error _ -> print_line "H fake-attach error");
      Pty.Persistent.shutdown reg2;
      settle_pers reg2 None);
  flush_events ()

(* ---------- scenarios I: handoff ---------- *)

let scenario_i () =
  section "I-handoff";
  let workdir = Filename.concat work "work" in
  let root = "rtI" in
  mkdir_p root;
  write_script [ "/bin/i1" ] [ emit_line "i-out"; "ACK"; "EXIT 0" ];
  let reg =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ireg" (-1)))
      ~root ~daemon:true ()
  in
  print_pers_result "I create"
    (Pty.Persistent.create reg ~session_id:"is"
       (pers_input ~command:"/bin/i1" ~cwd:workdir ()));
  settle_pers reg None;
  let handoff =
    match Pty.Persistent.handoff reg with
    | Some handoff ->
        print_line
          (Printf.sprintf "I handoff prepared=%b"
             (Pty.Persistent.handoff_prepared reg));
        print_json handoff;
        handoff
    | None ->
        print_line "I handoff none";
        exit 1
  in
  Pty.Persistent.detach_daemon reg;
  let reg2 =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ireg2" (-1)))
      ~root ~handoff ~daemon:true ()
  in
  settle_pers reg2 None;
  List.iter print_json (Pty.Persistent.list reg2 None);
  let cb = make_cb "i1" (-1) in
  (match
     Pty.Persistent.attach reg2 "pty_persistent_1" ~cursor:0
       ~attachment_id:"i1" ~role:Pty.Persistent.Controller ~takeover:false
       ~on_event:(cb_pevent cb) ~on_end:(cb_pend cb)
   with
  | Ok att ->
      print_line
        (Printf.sprintf "I attach replay=%s end=%d" (escape att.replay_data)
           att.replay_end);
      att.activate ();
      ignore
        (Pty.Persistent.input reg2 "pty_persistent_1" ~attachment_id:"i1"
           ~cols:80 ~rows:24 "x");
      settle_pers reg2 None;
      flush_events ()
  | Error _ -> print_line "I attach error");
  (* expired handoff *)
  let expired =
    Json.Object
      [
        ("directory", Json.String (Filename.concat root "x"));
        ("instanceID", Json.String "inst");
        ("ticket", Json.String "tkt");
        ("expiresAt", jnum 1);
      ]
  in
  let reg3 =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ireg3" (-1)))
      ~root ~handoff:expired ~daemon:true ()
  in
  print_line
    (Printf.sprintf "I expired list=%d"
       (List.length (Pty.Persistent.list reg3 None)));
  print_pers_result "I expired-create"
    (Pty.Persistent.create reg3 ~session_id:"is"
       (pers_input ~command:"/bin/i1" ~cwd:workdir ()));
  settle_pers reg3 None;
  (* instance changed *)
  let handoff2 =
    match Pty.Persistent.handoff reg3 with
    | Some h -> h
    | None -> exit 1
  in
  Pty.Persistent.detach_daemon reg3;
  let changed =
    Json.Object
      [
        ("directory", Option.value (Json.find "directory" handoff2) ~default:Json.Null);
        ("instanceID", Json.String "changed-instance");
        ("ticket", Option.value (Json.find "ticket" handoff2) ~default:Json.Null);
        ("expiresAt", Option.value (Json.find "expiresAt" handoff2) ~default:Json.Null);
      ]
  in
  let reg4 =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ireg4" (-1)))
      ~root ~handoff:changed ~daemon:true ()
  in
  print_line
    (Printf.sprintf "I changed list=%d"
       (List.length (Pty.Persistent.list reg4 None)));
  (* wrong ticket *)
  let handoff3 =
    match Pty.Persistent.handoff reg2 with
    | Some h -> h
    | None -> exit 1
  in
  Pty.Persistent.detach_daemon reg2;
  Thread.delay 0.3;
  let wrong_ticket =
    Json.Object
      [
        ("directory", Option.value (Json.find "directory" handoff3) ~default:Json.Null);
        ("instanceID", Option.value (Json.find "instanceID" handoff3) ~default:Json.Null);
        ("ticket", Json.String "wrong-ticket");
        ("expiresAt", Option.value (Json.find "expiresAt" handoff3) ~default:Json.Null);
      ]
  in
  let reg5 =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "ireg5" (-1)))
      ~root ~handoff:wrong_ticket ~daemon:true ()
  in
  print_line
    (Printf.sprintf "I wrongticket list=%d"
       (List.length (Pty.Persistent.list reg5 None)));
  print_line
    (Printf.sprintf "I handoff-detached=%b"
       (Pty.Persistent.handoff reg5 <> None));
  Pty.Persistent.shutdown reg4;
  Pty.Persistent.shutdown reg5;
  settle_pers reg4 None;
  flush_events ()

(* ---------- scenarios J: daemon_main ---------- *)

let scenario_j () =
  section "J-daemon-main";
  print_line
    (Printf.sprintf "J empty=%d" (Pty.Persistent.daemon_main []));
  print_line
    (Printf.sprintf "J daemon-only=%d" (Pty.Persistent.daemon_main [ "daemon" ]));
  print_line
    (Printf.sprintf "J root-only=%d"
       (Pty.Persistent.daemon_main [ "daemon"; "--runtime-dir"; work ]));
  print_line
    (Printf.sprintf "J dangling=%d"
       (Pty.Persistent.daemon_main [ "daemon"; "--runtime-dir" ]));
  (* bind failure: socket parent is a file *)
  let root = "rtJ" in
  mkdir_p root;
  write_file (Filename.concat root "blocker") "x";
  (try
     ignore
       (Pty.Persistent.daemon_main
          [ "daemon"; "--runtime-dir"; Filename.concat root "blocker"; "--name"; "n1" ]);
     print_line "J bind ok"
   with exn -> print_line ("J bind exn " ^ Printexc.to_string exn));
  (* normal start in a child *)
  let root2 = "rtJ2" in
  mkdir_p root2;
  (match Unix.fork () with
  | 0 ->
      let code =
        try
          Pty.Persistent.daemon_main
            [ "daemon"; "--runtime-dir"; root2; "--name"; "jn" ]
        with _ -> 3
      in
      Unix._exit code
  | pid ->
      let directory = Filename.concat root2 "jn" in
      let deadline = Unix.gettimeofday () +. 5.0 in
      while
        not (Sys.file_exists (Filename.concat directory "service.json"))
        && Unix.gettimeofday () < deadline
      do
        Thread.delay 0.02
      done;
      (match read_file_opt (Filename.concat directory "service.json") with
      | Some text -> (
          match Json.parse text with
          | Ok json ->
              let keys =
                match Json.as_object json with
                | Some fields -> List.map fst fields
                | None -> []
              in
              print_line
                (Printf.sprintf "J service keys=%s protocol=%d features=%s"
                   (String.concat "," keys)
                   (Option.value (jint json "protocol") ~default:(-1))
                   (match Json.find "features" json with
                   | Some (Json.Array []) -> "empty"
                   | _ -> "other"));
              print_line
                (Printf.sprintf "J socket=%b"
                   (Sys.file_exists (Filename.concat directory "socket")))
          | Error _ -> print_line "J service badjson")
      | None -> print_line "J service missing");
      (* shutdown via raw op *)
      (match read_file_opt (Filename.concat directory "service.json") with
      | Some text -> (
          match Json.parse text with
          | Ok json ->
              let fd =
                connect_raw (Option.value (jstr json "socket") ~default:"")
              in
              raw_op fd
                (Option.value (jstr json "token") ~default:"")
                (Json.Object [ ("op", Json.String "shutdown") ]);
              Unix.close fd
          | Error _ -> ())
      | None -> ());
      let _, status = Unix.waitpid [] pid in
      print_line
        (Printf.sprintf "J daemon-exit %s"
           (match status with
           | Unix.WEXITED code -> string_of_int code
           | Unix.WSIGNALED signal -> "sig" ^ string_of_int signal
           | Unix.WSTOPPED _ -> "stopped")))

(* ---------- basename self-exec scenario (run as main.exe) ---------- *)

let scenario_basename () =
  section "G-basename";
  let workdir = Filename.concat work "work" in
  let root = "rtBase" in
  mkdir_p root;
  let reg =
    Pty.Persistent.make ~on_event:(cb_reg_event (make_cb "breg" (-1)))
      ~root ~daemon:true ()
  in
  print_pers_result "G basename create"
    (Pty.Persistent.create reg ~session_id:"bs"
       (pers_input ~command:"/bin/e1" ~cwd:workdir ()));
  settle_pers reg None;
  List.iter print_json (Pty.Persistent.list reg None);
  Pty.Persistent.shutdown reg;
  settle_pers reg None;
  flush_events ()

(* ---------- main ---------- *)

let () =
  Random.init 12345;
  let argv = Array.to_list Sys.argv in
  let args = match argv with _ :: rest -> rest | [] -> [] in
  if Sys.getenv_opt "OPENCODE_PTY_DAEMON_CHILD" = Some "1" then
    exit (Pty.Persistent.daemon_main args)
  else
    match Sys.getenv_opt "FAKE_DAEMON_PROFILE" with
    | Some profile -> exit (fake_daemon profile args)
    | None -> (
        match args with
        | "daemon" :: _ -> exit (Pty.Persistent.daemon_main args)
        | "pipe-child" :: script :: flagdir :: _ -> pipe_child script flagdir
        | _ ->
            Unix.chdir (Filename.concat work "work");
            (match Sys.getenv_opt "SCENARIO_ONLY" with
            | Some "basename" -> scenario_basename ()
            | _ ->
                scenario_a ();
                scenario_b ();
                scenario_c ();
                scenario_d ();
                scenario_e ();
                scenario_f ();
                scenario_g ();
                scenario_h ();
                scenario_i ();
                scenario_j ());
            ())
