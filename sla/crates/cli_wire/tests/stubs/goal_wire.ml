type storage = {
  get : string -> Json.t option;
  set : string -> Json.t -> unit;
  remove : string -> unit;
  scan : string -> (string * Json.t) list;
}

type prompt_input = {
  text : string;
  files : Json.t list;
  agents : Json.t list;
  skills : Json.t list;
  delivery : Session_runner.delivery;
}

type ops = {
  storage : storage;
  emit_changed : session_id:string -> Goal.state option -> unit;
  synthetic :
    session_id:string ->
    text:string ->
    description:string option ->
    metadata:(string * Message.json) list ->
    delivery:Session_runner.delivery ->
    unit;
  prompt :
    session_id:string ->
    input:prompt_input ->
    text:string ->
    metadata:(string * Message.json) list ->
    unit;
  generate : session_id:string -> prompt:string -> (string, string) result;
  compact : session_id:string -> unit;
  get_session : string -> Session.t option;
  update_title : session_id:string -> title:string -> unit;
  history : session_id:string -> Message.t list;
  now_ms : unit -> float;
  new_id : unit -> string;
  boot : string;
  arm_timer : session_id:string -> delay_ms:int -> (unit -> unit) -> unit;
  disarm_timer : session_id:string -> unit;
  has_timer : session_id:string -> bool;
  log_warning : string -> unit;
}

type t = { ops : ops }

let current : t option ref = ref None
let wire_count = ref 0
let expect_memory = ref false
let memory_seed : (string * Json.t) list ref = ref []

let create ops =
  wire_count := 1;
  if !expect_memory then Trace.add "storage.init|memory";
  List.iter (fun (key, value) -> ops.storage.set key value) !memory_seed;
  memory_seed := [];
  Trace.add
    ("goal.create|" ^ string_of_int !wire_count ^ "|boot=" ^ ops.boot);
  let t = { ops } in
  current := Some t;
  t

let read t session_id =
  Option.bind (t.ops.storage.get (Goal.storage_key session_id)) Goal.state_of_json

let settle t session_id goal status reason =
  let settled = Goal.settle goal status reason (t.ops.now_ms ()) in
  let current = read t session_id in
  if Goal.replace_applies ~expected:goal ~current then begin
    t.ops.storage.set (Goal.storage_key session_id)
      (Goal.state_to_json settled);
    t.ops.emit_changed ~session_id (Some settled)
  end

let sweep t =
  let rows = t.ops.storage.scan Goal.storage_prefix in
  Trace.add "goal.sweep";
  List.iter
    (fun (key, value) ->
      let session_id =
        String.sub key
          (String.length Goal.storage_prefix)
          (String.length key - String.length Goal.storage_prefix)
      in
      let goal = Goal.state_of_json value in
      match
        Goal.sweep
          ~session_exists:(t.ops.get_session session_id <> None)
          ~goal ~boot:t.ops.boot
      with
      | Goal.Sweep_drop ->
          t.ops.storage.remove key;
          Trace.add ("sweep.drop|" ^ session_id)
      | Goal.Sweep_pause ->
          settle t session_id (Option.get goal) Goal.Paused
            Goal.restart_pause_reason;
          Trace.add ("sweep.pause|" ^ session_id)
      | Goal.Sweep_keep -> Trace.add ("sweep.keep|" ^ session_id))
    rows
