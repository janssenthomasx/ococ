let pj s = match Json.parse s with Ok v -> v | Error _ -> Json.Null
let trace_lines = ref []
let trace s = trace_lines := s :: !trace_lines
let drain () =
  List.iter (fun l -> Printf.printf "trace|%s\n%!" l) (List.rev !trace_lines);
  trace_lines := []
let line tag v = drain (); Printf.printf "wire|%s|%s\n%!" tag v
let esc s =
  let b = Buffer.create (String.length s) in
  String.iter (fun c -> match c with
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | '|' -> Buffer.add_string b "\\|"
    | c -> Buffer.add_char b c) s;
  Buffer.contents b
let storage = ref []
let storage_get k = List.assoc_opt k !storage
let storage_set k v =
  if List.mem_assoc k !storage then
    storage := List.map (fun (k', v') -> if k' = k then (k, v) else (k', v')) !storage
  else storage := !storage @ [(k, v)]
let storage_remove k = storage := List.filter (fun (k', _) -> k' <> k) !storage
let storage_scan prefix =
  List.filter (fun (k, _) -> String.length k >= String.length prefix && String.sub k 0 (String.length prefix) = prefix) !storage
let gen_queue = ref []
let timers = ref []
let sessions = ref []
let histories = ref []
let id_counter = ref 0
let boot = ref "boot1"
let now_v = 1700000000000.0
let rec mj = function
  | Message.String s -> Json.String s
  | Message.Int i -> Json.Number (string_of_int i)
  | Message.Float f -> Json.Number (Printf.sprintf "%g" f)
  | Message.Bool b -> Json.Bool b
  | Message.Null -> Json.Null
  | Message.Array xs -> Json.Array (List.map mj xs)
  | Message.Object fs -> Json.Object (List.map (fun (k, v) -> (k, mj v)) fs)
let meta_json md = Json.to_string (Json.Object (List.map (fun (k, v) -> (k, mj v)) md))
let make_wire () =
  let ops : Goal_wire.ops = {
    storage = { get = storage_get; set = storage_set; remove = storage_remove; scan = storage_scan };
    emit_changed = (fun ~session_id goal ->
      trace ("changed|" ^ session_id ^ "|" ^ (match goal with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g))));
    synthetic = (fun ~session_id ~text ~description ~metadata ~delivery ->
      trace ("synthetic|" ^ session_id ^ "|" ^ Session_runner.delivery_to_string delivery ^ "|"
        ^ (match description with Some d -> d | None -> "-") ^ "|" ^ meta_json metadata ^ "|" ^ esc text));
    prompt = (fun ~session_id ~input ~text ~metadata ->
      trace ("prompt|" ^ session_id ^ "|" ^ Session_runner.delivery_to_string input.delivery ^ "|"
        ^ string_of_int (List.length input.files) ^ "," ^ string_of_int (List.length input.agents) ^ ","
        ^ string_of_int (List.length input.skills) ^ "|" ^ meta_json metadata ^ "|" ^ esc text));
    generate = (fun ~session_id ~prompt ->
      trace ("generate|" ^ session_id ^ "|" ^ esc prompt);
      match !gen_queue with
      | [] -> Error "unscripted generate"
      | r :: rest -> gen_queue := rest; r);
    compact = (fun ~session_id -> trace ("compact|" ^ session_id));
    get_session = (fun sid -> List.assoc_opt sid !sessions);
    update_title = (fun ~session_id ~title -> trace ("title|" ^ session_id ^ "|" ^ title));
    history = (fun ~session_id -> match List.assoc_opt session_id !histories with Some ms -> ms | None -> []);
    now_ms = (fun () -> now_v);
    new_id = (fun () -> incr id_counter; "gid" ^ string_of_int !id_counter);
    boot = !boot;
    arm_timer = (fun ~session_id ~delay_ms cb ->
      trace ("arm|" ^ session_id ^ "|" ^ string_of_int delay_ms);
      timers := (session_id, delay_ms, cb) :: List.filter (fun (s, _, _) -> s <> session_id) !timers);
    disarm_timer = (fun ~session_id ->
      trace ("disarm|" ^ session_id);
      timers := List.filter (fun (s, _, _) -> s <> session_id) !timers);
    has_timer = (fun ~session_id -> List.exists (fun (s, _, _) -> s = session_id) !timers);
    log_warning = (fun msg -> trace ("log|" ^ msg));
  } in
  Goal_wire.create ops
let wire = ref (make_wire ())
let wires = ref [!wire]
let wire_at n =
  let rec nth i = function [] -> !wire | w :: _ when i <= 1 -> w | _ :: rest -> nth (i - 1) rest in
  nth n (List.rev !wires)
let reset () =
  storage := []; gen_queue := []; timers := []; sessions := []; histories := [];
  id_counter := 0; boot := "boot1"; trace_lines := [];
  wire := make_wire (); wires := [!wire]
let fire_timer sid =
  match List.find_opt (fun (s, _, _) -> s = sid) !timers with
  | None -> ()
  | Some (_, _, cb) ->
      timers := List.filter (fun (s, _, _) -> s <> sid) !timers;
      trace ("disarm|" ^ sid);
      cb ()
let input text : Goal_wire.prompt_input =
  { text; files = []; agents = []; skills = []; delivery = Session_runner.Steer }
let print_exec = function
  | Ok true -> line "exec" "ok-true"
  | Ok false -> line "exec" "ok-false"
  | Error m -> line "exec" ("err:" ^ m)
let print_server = function
  | None -> line "server" "none"
  | Some (Ok true) -> line "server" "ok-true"
  | Some (Ok false) -> line "server" "ok-false"
  | Some (Error m) -> line "server" ("err:" ^ m)
let fallback_title created =
  let tm = Unix.gmtime (Int64.to_float created /. 1000.) in
  Printf.sprintf "New session - %04d-%02d-%02dT%02d:%02d:%02d.%03dZ"
    (tm.tm_year + 1900) (tm.tm_mon + 1) tm.tm_mday tm.tm_hour tm.tm_min tm.tm_sec
    (Int64.to_int (Int64.rem created 1000L))
let ctx_s msgs =
  String.concat ";" (List.map (fun m ->
    Message.type_name m ^ ":ID:"
    ^ (match m with Message.User u -> esc u.text | Message.Synthetic u -> esc u.text | _ -> "")) msgs)
let dump_store () =
  List.iter (fun (k, v) -> line "store" (k ^ "|" ^ Json.to_string v)) !storage;
  if !storage = [] then line "store" "-"
let dump_timers () =
  let ts = List.map (fun (sid, d, _) -> sid ^ ":" ^ string_of_int d) (List.rev !timers) in
  line "timers" (if ts = [] then "-" else String.concat "," ts)

let scen_g01 () =
  reset ();
  line "create" "g01";
  sessions := ("s1", Session.create ~time_created:1700000000000L "s1") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Ship the release"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  dump_store ();
  drain ()
let scen_g02 () =
  reset ();
  line "create" "g02";
  sessions := ("s1", Session.create ~title:"My Title" ~time_created:1700000000000L "s1") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "  \"Fix the <bug> & ship ${objective}\"  "));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_g03 () =
  reset ();
  line "create" "g03";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input ""));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "pause"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "resume"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "clear"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Do it"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input ""));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "PAUSE"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "pause"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "resume"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "clear"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "clear"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_g04 () =
  reset ();
  line "create" "g04";
  sessions := ("s1", Session.create ~title:(fallback_title 1700000000123L) ~time_created:1700000000123L "s1") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Goal A"));
  sessions := ("s2", Session.create ~time_created:1700000000123L "s2") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s2" (input "Goal B"));
  sessions := ("s3", Session.create ~title:"Real title" ~time_created:1700000000123L "s3") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s3" (input "Goal C"));
  drain ()
let scen_g05 () =
  reset ();
  line "create" "g05";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" { Goal_wire.text = "With files"; files = [Json.Null; Json.Null]; agents = [Json.Null]; skills = []; delivery = Session_runner.Queue });
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s2" { Goal_wire.text = "Plain queued"; files = []; agents = []; skills = []; delivery = Session_runner.Queue });
  drain ()
let scen_g06 () =
  reset ();
  line "create" "g06";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "ééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééé"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "éééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééééé"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_g07 () =
  reset ();
  line "create" "g07";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "'single quoted'"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s2" (input "“curly”"));
  line "rpc" (match Goal_wire.rpc_get !wire "s2" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s3" (input "\"mismatched'"));
  line "rpc" (match Goal_wire.rpc_get !wire "s3" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i01 () =
  reset ();
  line "create" "i01";
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task one"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"done\",\"reason\":\"tests pass\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  dump_store ();
  drain ()
let scen_i02 () =
  reset ();
  line "create" "i02";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task two"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"missing tests\",\"next_step\":\"add tests\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"still missing\",\"next_step\":\"more\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i03 () =
  reset ();
  line "create" "i03";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task three"));
  gen_queue := !gen_queue @ [Ok "Here is my verdict: {\"verdict\":\"blocked\",\"reason\":\"need creds\"} hope that helps"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i04 () =
  reset ();
  line "create" "i04";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task four"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"paused\",\"reason\":\"user said stop\"}"];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"done\",\"reason\":\"ok\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i05 () =
  reset ();
  line "create" "i05";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task five"));
  histories := ("s1", [Message.user "please stop"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"paused\",\"reason\":\"user said stop\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i06 () =
  reset ();
  line "create" "i06";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task six"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"wait\",\"reason\":\"shell running\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[{ Goal.kind = Goal.Shell; session_id = "s1"; command = "make test" }];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i07 () =
  reset ();
  line "create" "i07";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task seven"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"wait\",\"reason\":\"shell running\"}"];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"done\",\"reason\":\"ok\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i08 () =
  reset ();
  line "create" "i08";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task eight"));
  gen_queue := !gen_queue @ [Error "ContextOverflow"];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"done\",\"reason\":\"after compact\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i09 () =
  reset ();
  line "create" "i09";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task nine"));
  gen_queue := !gen_queue @ [Error "ContextOverflow"];
  gen_queue := !gen_queue @ [Error "ContextOverflow"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i10 () =
  reset ();
  line "create" "i10";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task ten"));
  gen_queue := !gen_queue @ [Error "provider exploded"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i11 () =
  reset ();
  line "create" "i11";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task eleven"));
  gen_queue := !gen_queue @ [Ok "not json at all"];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"bogus\",\"reason\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i12 () =
  reset ();
  line "create" "i12";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task twelve"));
  Goal_wire.idle !wire ~session_id:"s1" ~background:[{ Goal.kind = Goal.Subagent; session_id = "s1"; command = "" }];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  Goal_wire.idle !wire ~session_id:"s1" ~background:[{ Goal.kind = Goal.Subagent; session_id = "other"; command = "" }];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i13 () =
  reset ();
  line "create" "i13";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Task thirteen"));
  boot := "boot2"; wire := make_wire ();
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i14 () =
  reset ();
  line "create" "i14";
  storage_set ("session:" ^ "s1") (pj "{\"id\":\"gid9\",\"objective\":\"Old\",\"status\":\"active\",\"rounds\":50,\"maxRounds\":50,\"boot\":\"boot1\",\"updatedAt\":1700000000000}");
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i15 () =
  reset ();
  line "create" "i15";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Stall task"));
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"same reason\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"Same  Reason\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"same reason\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_i16 () =
  reset ();
  line "create" "i16";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Progress task"));
  histories := ("s1", [Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Tool { id = "t1"; name = "bash"; executed = None; native = None; state = Message.Completed { input = []; content = []; metadata = None }; time_created = 0L; time_ran = None; time_completed = None }]]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"r1\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"r2\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"r3\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_r01 () =
  reset ();
  line "create" "r01";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Round task"));
  histories := ("s1", [Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "working"; native = None }]; Message.user "  keep going  "; Message.synthetic ~metadata:[("goalID", Message.String "gid1")] "kickoff"; Message.user "old stuff"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"go\",\"next_step\":\"n\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_r02 () =
  reset ();
  line "create" "r02";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Round two"));
  histories := ("s1", [Message.user ~metadata:[("goalID", Message.String "gidOTHER")] "other kickoff"; Message.user ~metadata:[("goalID", Message.String "gid1")] "mine"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"done\",\"reason\":\"ok\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_r03 () =
  reset ();
  line "create" "r03";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Paged task"));
  histories := ("s1", [Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m0"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m1"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m2"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m3"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m4"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m5"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m6"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m7"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m8"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m9"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m10"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m11"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m12"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m13"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m14"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m15"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m16"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m17"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m18"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m19"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m20"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m21"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m22"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m23"; native = None }]; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "m24"; native = None }]; Message.user "deep user"; Message.synthetic ~metadata:[("goalID", Message.String "gid1")] "k"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"go\",\"next_step\":\"n\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_r04 () =
  reset ();
  line "create" "r04";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Excerpt task"));
  histories := ("s1", [Message.user "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"; Message.user "short"; Message.synthetic ~metadata:[("goalID", Message.String "gid1")] "k"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"go\",\"next_step\":\"n\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_r05 () =
  reset ();
  line "create" "r05";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Compact progress"));
  histories := ("s1", [Message.Compaction { base = Message.base (); reason = "auto"; status = Message.Compaction_completed { model = None; credentialID = None; native_messages = None; native_extra = []; summary = "s"; cost = None; tokens = None } }; Message.synthetic ~metadata:[("goalID", Message.String "gid1")] "k"]) :: List.remove_assoc "s1" !histories;
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"r1\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  gen_queue := !gen_queue @ [Ok "{\"verdict\":\"continue\",\"reason\":\"r2\",\"next_step\":\"x\"}"];
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_c01 () =
  reset ();
  line "create" "c01";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Ctx task"));
  line "context" (ctx_s (Goal_wire.context !wire ~session_id:"s1" [Message.user "hello"; Message.assistant ~agent:"build" ~model:{ Message.id = ""; providerID = ""; variant = None } [Message.Text { text = "hi"; native = None }]]));
  line "context" (ctx_s (Goal_wire.context !wire ~session_id:"s1" []));
  line "context" (ctx_s (Goal_wire.context !wire ~session_id:"s1" [Message.synthetic "kickoff with <untrusted_objective>\nCtx task\n</untrusted_objective>"]));
  drain ()
let scen_c02 () =
  reset ();
  line "create" "c02";
  line "context" (ctx_s (Goal_wire.context !wire ~session_id:"s1" [Message.user "x"]));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Ctx two"));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "pause"));
  line "context" (ctx_s (Goal_wire.context !wire ~session_id:"s1" [Message.user "x"]));
  drain ()
let scen_e01 () =
  reset ();
  line "create" "e01";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Watch task"));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_succeeded);
  dump_timers ();
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_started);
  dump_timers ();
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_succeeded);
  fire_timer "s1";
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  dump_timers ();
  drain ()
let scen_e02 () =
  reset ();
  line "create" "e02";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Interrupt task"));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_interrupted "shutdown");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_interrupted "user");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_e03 () =
  reset ();
  line "create" "e03";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Fail task"));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_failed "boom 42");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_e04 () =
  reset ();
  line "create" "e04";
  sessions := ("parent", Session.create ~time_created:1700000000000L "parent") :: !sessions;
  sessions := ("child", Session.create ~parentID:"parent" ~time_created:1700000000000L "child") :: !sessions;
  sessions := ("grandchild", Session.create ~parentID:"child" ~time_created:1700000000000L "grandchild") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"parent" (input "Parent task"));
  Goal_wire.on_event !wire ~session_id:"parent" (`Execution_succeeded);
  dump_timers ();
  Goal_wire.on_event !wire ~session_id:"grandchild" (`Step_started);
  dump_timers ();
  Goal_wire.on_event !wire ~session_id:"child" (`Step_ended);
  dump_timers ();
  drain ()
let scen_e05 () =
  reset ();
  line "create" "e05";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Delete task"));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_succeeded);
  Goal_wire.on_event !wire ~session_id:"s1" (`Deleted);
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  dump_timers ();
  dump_store ();
  drain ()
let scen_e06 () =
  reset ();
  line "create" "e06";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Stale timer"));
  Goal_wire.on_event !wire ~session_id:"s1" (`Execution_succeeded);
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "pause"));
  fire_timer "s1";
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_w01 () =
  reset ();
  line "create" "w01";
  sessions := ("s1", Session.create ~time_created:1700000000000L "s1") :: !sessions;
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Sweep task"));
  storage_set ("session:" ^ "gone") (pj "{\"id\":\"gid7\",\"objective\":\"Gone\",\"status\":\"active\",\"rounds\":1,\"maxRounds\":50,\"boot\":\"boot1\",\"updatedAt\":1700000000000}");
  storage_set ("session:" ^ "s2") (pj "{\"id\":\"gid8\",\"objective\":\"Old boot\",\"status\":\"active\",\"rounds\":1,\"maxRounds\":50,\"boot\":\"boot0\",\"updatedAt\":1700000000000}");
  sessions := ("s2", Session.create ~time_created:1700000000000L "s2") :: !sessions;
  Goal_wire.sweep !wire;
  dump_store ();
  drain ()
let scen_v01 () =
  reset ();
  line "create" "v01";
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"Server goal" ~payload:(pj "{\"delivery\":\"queue\",\"files\":[1,2]}"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"other" ~text:"x" ~payload:(pj "{}"));
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"pause" ~payload:(pj "{}"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_v02 () =
  reset ();
  line "create" "v02";
  wire := make_wire ();
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"First wire goal" ~payload:(pj "{}"));
  Goal_wire.clear_current (wire_at 1);
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"x" ~payload:(pj "{}"));
  Goal_wire.clear_current (wire_at 2);
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"x" ~payload:(pj "{}"));
  Goal_wire.set_current (wire_at 1);
  print_server (Goal_wire.execute_server_command ~session_id:"s1" ~name:"goal" ~text:"Back again" ~payload:(pj "{}"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_v03 () =
  reset ();
  line "create" "v03";
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Notify task"));
  Goal_wire.notify_deleted "s1";
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "Again"));
  Goal_wire.clear_current (wire_at 1);
  Goal_wire.notify_deleted "s1";
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_d01 () =
  reset ();
  line "create" "d01";
  storage_set ("session:" ^ "s1") (pj "{\"id\":\"gid1\",\"objective\":\"X\",\"status\":\"bogus\",\"rounds\":0,\"maxRounds\":50,\"boot\":\"boot1\",\"updatedAt\":1700000000000}");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  Goal_wire.idle !wire ~session_id:"s1" ~background:[];
  storage_set ("session:" ^ "s1") (pj "{\"id\":\"gid1\",\"objective\":\"X\",\"status\":\"active\",\"rounds\":1.5,\"maxRounds\":50,\"boot\":\"boot1\",\"updatedAt\":1700000000000}");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  storage_set ("session:" ^ "s1") (pj "{\"id\":\"gid1\",\"objective\":\"X\",\"status\":\"active\",\"rounds\":1e20,\"maxRounds\":50,\"boot\":\"boot1\",\"updatedAt\":1700000000000}");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  storage_set ("session:" ^ "s1") (pj "{\"id\":\"gid1\",\"objective\":\"X\",\"status\":\"paused\",\"reason\":\"r\",\"rounds\":3,\"maxRounds\":50,\"stalls\":2,\"boot\":\"boot1\",\"updatedAt\":1700000000000.5}");
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  print_exec (Goal_wire.execute_outcome !wire ~session_id:"s1" (input "resume"));
  line "rpc" (match Goal_wire.rpc_get !wire "s1" with None -> "-" | Some g -> Json.to_string (Goal.state_to_json g));
  drain ()
let scen_d02 () =
  reset ();
  line "create" "d02";
  storage_set "other:key" (pj "{\"x\":1}");
  Goal_wire.sweep !wire;
  dump_store ();
  drain ()
let () =
  scen_g01 ();
  scen_g02 ();
  scen_g03 ();
  scen_g04 ();
  scen_g05 ();
  scen_g06 ();
  scen_g07 ();
  scen_i01 ();
  scen_i02 ();
  scen_i03 ();
  scen_i04 ();
  scen_i05 ();
  scen_i06 ();
  scen_i07 ();
  scen_i08 ();
  scen_i09 ();
  scen_i10 ();
  scen_i11 ();
  scen_i12 ();
  scen_i13 ();
  scen_i14 ();
  scen_i15 ();
  scen_i16 ();
  scen_r01 ();
  scen_r02 ();
  scen_r03 ();
  scen_r04 ();
  scen_r05 ();
  scen_c01 ();
  scen_c02 ();
  scen_e01 ();
  scen_e02 ();
  scen_e03 ();
  scen_e04 ();
  scen_e05 ();
  scen_e06 ();
  scen_w01 ();
  scen_v01 ();
  scen_v02 ();
  scen_v03 ();
  scen_d01 ();
  scen_d02 ();
  ()
