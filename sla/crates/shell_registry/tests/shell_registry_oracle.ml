(* Differential oracle for shell_registry: real lib/json.ml +
   lib/message.ml + lib/which_util.ml + lib/shell_select.ml +
   Pty face (lib/pty.ml:35,59-92) + Tool_bash face
   (lib/tool_bash.ml:300-301,699-739) + lib/shell_registry.ml,
   driving real /bin/sh processes. *)

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b = 34 then Buffer.add_string buf "\\\""
      else if b = 92 then Buffer.add_string buf "\\\\"
      else if b >= 32 && b <= 126 then Buffer.add_char buf c
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let ids : string list ref = ref []
let pids : int list ref = ref []
let events : (string * Json.t) list ref = ref []
let ev_seen = ref 0

let id_index id =
  let rec go i = function
    | [] -> 0
    | x :: rest -> if x = id then i + 1 else go (i + 1) rest
  in
  go 0 !ids

let fmt_id id =
  let n = id_index id in
  if n = 0 then esc id else Printf.sprintf "ID%d" n

let contains hay needle =
  let lh = String.length hay and ln = String.length needle in
  let rec go i = i + ln <= lh && (String.sub hay i ln = needle || go (i + 1)) in
  ln = 0 || go 0

let fmt_file file =
  let rec go i = function
    | [] -> esc file
    | id :: rest ->
        if contains file id then Printf.sprintf "F%d" (i + 1) else go (i + 1) rest
  in
  go 0 !ids

let fmt_opt_str = function None -> "none" | Some v -> esc v
let fmt_opt_int = function None -> "none" | Some n -> string_of_int n

let workdir =
  (try Unix.mkdir "/work" 0o755 with Unix.Unix_error _ -> ());
  (try Unix.mkdir "/work/sub" 0o755 with Unix.Unix_error _ -> ());
  "/work"

let outdir = Filename.concat workdir "out"

let normalize_work s =
  if contains s workdir then
    let buf = Buffer.create (String.length s) in
    let rec go i =
      if i + String.length workdir <= String.length s
         && String.sub s i (String.length workdir) = workdir
      then begin
        Buffer.add_string buf "/work";
        go (i + String.length workdir)
      end
      else if i < String.length s then begin
        Buffer.add_char buf s.[i];
        go (i + 1)
      end
    in
    go 0;
    Buffer.contents buf
  else s

let fmt_info (info : Shell_registry.info) =
  Printf.sprintf
    "info(id=%s,status=%s,command=%s,cwd=%s,shell=%s,file=%s,pid=%s,exit=%s,signal=%s,killed=%s,started=S,completed=%s,meta=%s)"
    (fmt_id info.id) (esc info.status) (esc info.command) (esc (normalize_work info.cwd))
    (esc info.shell) (fmt_file info.file)
    (match info.pid with Some _ -> "P" | None -> "none")
    (fmt_opt_int info.exit) (fmt_opt_str info.signal)
    (fmt_opt_str info.killed)
    (match info.completed with Some _ -> "C" | None -> "none")
    (esc (Json.to_string info.metadata))

let fmt_opt_info = function None -> "none" | Some info -> fmt_info info

let json_str = function Json.String s -> esc s | _ -> "none"
let json_id = function Json.String s -> fmt_id s | _ -> "none"

let fmt_info_json v =
  let get k = match Json.find k v with Some x -> x | None -> Json.Null in
  let pid = match Json.find "pid" v with Some _ -> "P" | None -> "none" in
  let exit =
    match Json.find "exit" v with
    | Some e -> esc (Json.to_string e)
    | None -> "none"
  in
  let signal =
    match Json.find "signal" v with Some s -> json_str s | None -> "none"
  in
  let completed =
    match Json.find "time" v with
    | Some t -> (
        match Json.find "completed" t with Some _ -> ",completed=C" | None -> "")
    | None -> ""
  in
  Printf.sprintf
    "{id=%s,status=%s,command=%s,cwd=%s,shell=%s,file=%s,pid=%s,exit=%s,signal=%s,meta=%s,time={started=S%s}}"
    (json_id (get "id")) (json_str (get "status")) (json_str (get "command"))
    (match get "cwd" with Json.String c -> esc (normalize_work c) | _ -> "none") (json_str (get "shell"))
    (match get "file" with Json.String f -> fmt_file f | _ -> "none")
    pid exit signal
    (esc (Json.to_string (get "metadata")))
    completed

let fmt_payload name payload =
  if name = "shell.created" then
    match Json.find "info" payload with
    | Some v -> "info=" ^ fmt_info_json v
    | None -> "info=none"
  else if name = "shell.exited" then
    let id =
      match Json.find "id" payload with Some v -> json_id v | None -> "none"
    in
    let exit =
      match Json.find "exit" payload with
      | Some e -> ",exit=" ^ esc (Json.to_string e)
      | None -> ""
    in
    let status =
      match Json.find "status" payload with
      | Some s -> ",status=" ^ json_str s
      | None -> ""
    in
    "id=" ^ id ^ exit ^ status
  else
    match Json.find "id" payload with
    | Some v -> "id=" ^ json_id v
    | None -> "id=none"

let flush_events () =
  let all = List.rev !events in
  let rec go i = function
    | [] -> ()
    | (name, payload) :: rest ->
        if i >= !ev_seen then
          Printf.printf "EV %s %s\n" (esc name) (fmt_payload name payload);
        go (i + 1) rest
  in
  go 0 all;
  ev_seen := List.length all

let fmt_pid pid =
  let rec go i = function
    | [] -> string_of_int pid
    | p :: rest -> if p = pid then Printf.sprintf "ID%d" (i + 1) else go (i + 1) rest
  in
  go 0 !pids

let print_kill id sig_ =
  let pid =
    let rec go i = function
      | [] -> 0
      | x :: rest -> if x = id then List.nth !pids i else go (i + 1) rest
    in
    go 0 !ids
  in
  Printf.printf "A killg %s %d\n" (fmt_pid pid) sig_;
  Printf.printf "A killp %s %d\n" (fmt_pid pid) sig_

let print_rm file = Printf.printf "A rm %s\n" (fmt_file file)

let sleep_s s = ignore (Unix.select [] [] [] s)

let reg =
  Shell_registry.make
    ~on_event:(fun name payload -> events := (name, payload) :: !events)
    ~output_dir:outdir ~directory:workdir ()

let meta = Json.parse_exn "{\"k\":1}"

let create ?cwd ?timeout_ms command =
  let input =
    { Shell_registry.command; cwd; timeout_ms; metadata = meta }
  in
  match Shell_registry.create ~shell:"/bin/sh" reg input with
  | Ok info ->
      ids := !ids @ [ info.id ];
      pids := !pids @ [ Option.value info.pid ~default:0 ];
      Printf.printf "create => %s\n" (fmt_info info);
      flush_events ();
      info.id
  | Error msg ->
      Printf.printf "create => error %s\n" (esc msg);
      ""

let get id =
  let info = Shell_registry.get reg id in
  Printf.printf "get %s => %s\n" (fmt_id id) (fmt_opt_info info);
  flush_events ();
  info

let wait_done id =
  let rec go n =
    match Shell_registry.get reg id with
    | Some info when info.status = "running" && n > 0 ->
        sleep_s 0.02;
        go (n - 1)
    | info -> info
  in
  go 250

let output id cursor limit =
  match Shell_registry.output reg id ~cursor ~limit with
  | Some j -> Printf.printf "output => %s\n" (esc (Json.to_string j))
  | None -> Printf.printf "output => none\n"

let () =
  (* S1 *)
  let id1 = create "printf hello" in
  let infos = Shell_registry.list reg in
  Printf.printf "list => [%s]\n"
    (String.concat "," (List.map (fun i -> fmt_id i.Shell_registry.id) infos));
  flush_events ();
  ignore (wait_done id1);
  ignore (get id1);
  output id1 None None;
  output id1 (Some 2) (Some 2);
  output id1 (Some 5) None;
  output id1 (Some 99) None;
  output id1 None (Some 0);
  output id1 (Some (-3)) None;
  output id1 (Some 0) (Some (-1));
  output "sh_missing" None None;
  (* S2 *)
  let id2 = create ~timeout_ms:50 "trap 'sleep 0.4; exit 0' TERM; sleep 30" in
  sleep_s 0.35;
  ignore (get id2);
  print_kill id2 15;
  sleep_s 0.6;
  ignore (get id2);
  (* S3 *)
  let id3 = create ~timeout_ms:50 "trap '' TERM; sleep 30" in
  sleep_s 0.35;
  ignore (get id3);
  print_kill id3 15;
  sleep_s 3.3;
  ignore (Shell_registry.get reg id3);
  sleep_s 0.3;
  let info3 = get id3 in
  (match info3 with
  | Some info when info.signal = Some "SIGKILL" -> print_kill id3 9
  | _ -> ());
  (* S4 *)
  let id4 = create "sleep 30" in
  let stopped = Shell_registry.stop reg id4 "stopped" in
  Printf.printf "stop => %s\n" (fmt_opt_info stopped);
  flush_events ();
  print_kill id4 15;
  sleep_s 0.3;
  ignore (get id4);
  let stopped2 = Shell_registry.stop reg "sh_missing" "stopped" in
  Printf.printf "stop-missing => %s\n" (fmt_opt_info stopped2);
  flush_events ();
  (* S5 *)
  let id5 = create "sleep 30" in
  let file5 =
    match Shell_registry.get reg id5 with
    | Some info -> info.file
    | None -> ""
  in
  flush_events ();
  let removed = Shell_registry.remove reg id5 in
  Printf.printf "remove => %d\n" (if removed then 1 else 0);
  flush_events ();
  print_kill id5 15;
  print_rm file5;
  ignore (get id5);
  let removed2 = Shell_registry.remove reg id5 in
  Printf.printf "remove2 => %d\n" (if removed2 then 1 else 0);
  flush_events ();
  (* S6 *)
  let id6 = create "trap 'sleep 0.4; exit 0' TERM; sleep 30" in
  let st = Shell_registry.set_timeout reg id6 50 in
  Printf.printf "set_timeout => %s\n" (fmt_opt_info st);
  flush_events ();
  sleep_s 0.35;
  ignore (get id6);
  print_kill id6 15;
  sleep_s 0.6;
  ignore (get id6);
  let st2 = Shell_registry.set_timeout reg id6 50 in
  Printf.printf "set_timeout-exited => %s\n" (fmt_opt_info st2);
  flush_events ();
  let id7 = create ~timeout_ms:5000 "sleep 30" in
  let st3 = Shell_registry.set_timeout reg id7 0 in
  Printf.printf "set_timeout0 => %s\n" (fmt_opt_info st3);
  flush_events ();
  sleep_s 0.3;
  ignore (get id7);
  ignore (Shell_registry.stop reg id7 "stopped");
  flush_events ();
  print_kill id7 15;
  sleep_s 0.3;
  ignore (get id7);
  (* S7 *)
  let id8 = create "sleep 30" in
  let pid8 = List.nth !pids (id_index id8 - 1) in
  Unix.kill pid8 Sys.sigkill;
  ignore (Unix.waitpid [] pid8);
  ignore (get id8);
  let id9 = create ~timeout_ms:50 "sleep 30" in
  sleep_s 0.08;
  let pid9 = List.nth !pids (id_index id9 - 1) in
  Unix.kill pid9 Sys.sigkill;
  ignore (Unix.waitpid [] pid9);
  let info9 = get id9 in
  (match info9 with
  | Some info when info.status = "timeout" -> print_kill id9 15
  | _ -> ());
  (* S8: fresh registry, 27 quick exits, one at a time *)
  let reg8 =
    Shell_registry.make
      ~on_event:(fun name payload -> events := (name, payload) :: !events)
      ~output_dir:outdir ~directory:workdir ()
  in
  let eids = ref [] in
  for _ = 1 to 27 do
    match
      Shell_registry.create ~shell:"/bin/sh" reg8
        { Shell_registry.command = "exit 0"; cwd = None; timeout_ms = None; metadata = meta }
    with
    | Ok info ->
        ids := !ids @ [ info.id ];
        pids := !pids @ [ Option.value info.pid ~default:0 ];
        eids := !eids @ [ info.id ];
        Printf.printf "create => %s\n" (fmt_info info);
        flush_events ();
        let rec wait1 n =
          match Shell_registry.get reg8 info.id with
          | Some i when i.status = "running" && n > 0 ->
              sleep_s 0.02;
              wait1 (n - 1)
          | i -> i
        in
        let done_info = wait1 250 in
        Printf.printf "get %s => %s\n" (fmt_id info.id) (fmt_opt_info done_info);
        flush_events ()
    | Error msg -> Printf.printf "create => error %s\n" (esc msg)
  done;
  let infos8 = Shell_registry.list reg8 in
  Printf.printf "list => [%s]\n"
    (String.concat "," (List.map (fun i -> fmt_id i.Shell_registry.id) infos8));
  flush_events ();
  let get8 id =
    let info = Shell_registry.get reg8 id in
    Printf.printf "get %s => %s\n" (fmt_id id) (fmt_opt_info info);
    flush_events ()
  in
  get8 (List.nth !eids 0);
  get8 (List.nth !eids 1);
  get8 (List.nth !eids 2);
  get8 (List.nth !eids 26);
  (* S9 *)
  let id10 = create "printf 'a\\303\\251bc'" in
  ignore (wait_done id10);
  ignore (get id10);
  output id10 None (Some 1);
  output id10 None (Some 2);
  output id10 (Some 1) (Some 10);
  output id10 (Some 2) (Some 10);
  output id10 (Some 3) (Some 10);
  output id10 (Some 0) (Some 3);
  output id10 (Some 4) (Some 10);
  output id10 (Some 5) (Some 10);
  output id10 (Some 6) (Some 10);
  (* S10 *)
  let id11 = create "sleep 30" in
  let now = Unix.gettimeofday () in
  let mkfile name mtime =
    let path = Filename.concat outdir name in
    let oc = open_out path in
    close_out oc;
    Unix.utimes path mtime mtime;
    path
  in
  let f99 = mkfile "sh_000000000099.out" (now -. (8. *. 86400.)) in
  let f98 = mkfile "sh_000000000098.out" (now -. 86400.) in
  let fother = mkfile "other.out" (now -. (8. *. 86400.)) in
  let fab = mkfile "sh_ab.out" (now -. (8. *. 86400.)) in
  let f97 = mkfile "sh_000000000097.txt" (now -. (8. *. 86400.)) in
  Shell_registry.cleanup reg;
  flush_events ();
  let removed_names =
    List.filter
      (fun p -> not (Sys.file_exists p))
      [ f99; f98; fother; fab; f97 ]
  in
  Printf.printf "cleanup removed=[%s]\n"
    (String.concat ","
       (List.map
          (fun p -> "/tmp/sr_out/" ^ Filename.basename p)
          removed_names));
  List.iter
    (fun p -> Printf.printf "A rm /tmp/sr_out/%s\n" (Filename.basename p))
    removed_names;
  ignore (Shell_registry.stop reg id11 "stopped");
  flush_events ();
  print_kill id11 15;
  sleep_s 0.3;
  ignore (get id11);
  (* S11 *)
  (try Unix.mkdir (Filename.concat workdir "sub") 0o755 with Unix.Unix_error _ -> ());
  let id12 = create ~cwd:"sub" "pwd" in
  ignore (wait_done id12);
  ignore (get id12);
  (match Shell_registry.output reg id12 ~cursor:None ~limit:None with
  | Some j ->
      let s = Json.to_string j in
      let s =
        if contains s workdir then
          let buf = Buffer.create (String.length s) in
          let rec go i =
            if i + String.length workdir <= String.length s
               && String.sub s i (String.length workdir) = workdir
            then begin
              Buffer.add_string buf "/work";
              go (i + String.length workdir)
            end
            else if i < String.length s then begin
              Buffer.add_char buf s.[i];
              go (i + 1)
            end
          in
          go 0;
          Buffer.contents buf
        else s
      in
      Printf.printf "output => %s\n" (esc s)
  | None -> Printf.printf "output => none\n");
  let id13 = create ~cwd:"" "pwd" in
  ignore (wait_done id13);
  ignore (get id13);
  (match Shell_registry.output reg id13 ~cursor:None ~limit:None with
  | Some j ->
      let s = Json.to_string j in
      let s =
        if contains s workdir then
          let buf = Buffer.create (String.length s) in
          let rec go i =
            if i + String.length workdir <= String.length s
               && String.sub s i (String.length workdir) = workdir
            then begin
              Buffer.add_string buf "/work";
              go (i + String.length workdir)
            end
            else if i < String.length s then begin
              Buffer.add_char buf s.[i];
              go (i + 1)
            end
          in
          go 0;
          Buffer.contents buf
        else s
      in
      Printf.printf "output => %s\n" (esc s)
  | None -> Printf.printf "output => none\n");
  let id14 = create ~cwd:"/abs" "pwd" in
  ignore (wait_done id14);
  ignore (get id14);
  output id14 None None;
  let blocker = Filename.concat workdir "blocker" in
  let oc = open_out blocker in
  close_out oc;
  let regerr =
    Shell_registry.make ~output_dir:(Filename.concat blocker "out")
      ~directory:workdir ()
  in
  (match
     Shell_registry.create ~shell:"/bin/sh" regerr
       { Shell_registry.command = "pwd"; cwd = None; timeout_ms = None; metadata = meta }
   with
  | Ok _ -> Printf.printf "create-err => ok=1 err=\n"
  | Error msg -> Printf.printf "create-err => ok=0 err=%s\n" (esc msg));
  (* S12 *)
  List.iter
    (fun code ->
      Printf.printf "SIG %d => %s\n" code (Tool_bash.signal_name code))
    [ -11; -7; -6; -1; -23; -24; -99; 0; 15; 9; 29; 16; 28; 31; 32; 100; -100 ];
  (* S13 *)
  let rel = Shell_registry.release reg id1 in
  Printf.printf "release-exited => %d\n" (if rel then 1 else 0);
  flush_events ();
  let rel2 = Shell_registry.release reg "sh_missing" in
  Printf.printf "release-missing => %d\n" (if rel2 then 1 else 0);
  flush_events ()
