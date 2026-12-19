type delivery = Steer | Queue

type inbox_item = { iid : string }

type event =
  | Prompt_admitted of inbox_item
  | Prompt_promoted of inbox_item
  | Step_started of { session_id : string; step : int; attempt : int }
  | Retry_scheduled of {
      session_id : string;
      attempt : int;
      delay_ms : int;
      error : Message.error;
    }
  | Assistant_message of { session_id : string; message : Message.t }
  | Title_generated of { session_id : string; title : string }
  | Idle of {
      session_id : string;
      outcome : string;
      error : Message.error option;
    }

type outcome =
  | Succeeded
  | Failed of Message.error
  | Interrupted
  | Declined
  | Busy
  | No_work

type t = {
  on_event : event -> unit;
  ask : Permission.request -> Permission.reply * string option;
  admit_script : (unit, string) result list ref;
  drain_script : (event list * outcome) list ref;
  admit_log : (string * string option * delivery * string) list ref;
  active : string list ref;
  pending_counts : (string * int) list ref;
  interrupt_log : string list ref;
}

let create ~store:_ ~agents:_ ~cwd:_ ~provider:_ ?title_provider:_ ?sleep_ms:_
    ~on_event ~ask ?formatter:_ ?tool_output:_ ?tool_hooks:_ () =
  {
    on_event;
    ask;
    admit_script = ref [];
    drain_script = ref [];
    admit_log = ref [];
    active = ref [];
    pending_counts = ref [];
    interrupt_log = ref [];
  }

let admit runner ~session_id ?id ?(delivery = Steer) text =
  runner.admit_log := (session_id, id, delivery, text) :: !(runner.admit_log);
  match !(runner.admit_script) with
  | r :: rest ->
      runner.admit_script := rest;
      r
  | [] -> Ok ()

let drain runner ~session_id:_ ?reach_queue:_ () =
  match !(runner.drain_script) with
  | (events, outcome) :: rest ->
      runner.drain_script := rest;
      List.iter runner.on_event events;
      Ok outcome
  | [] -> Ok No_work

let interrupt runner session_id =
  runner.interrupt_log := session_id :: !(runner.interrupt_log)

let is_active runner session_id = List.mem session_id !(runner.active)

let pending runner session_id =
  match List.assoc_opt session_id !(runner.pending_counts) with
  | Some n -> n
  | None -> 0
