(* Face: Codemode_exec scripted host (JS/ failure routes to Js_subset
   in server_gap, mirroring stored-JS automation handling). *)
type diagnostic = { kind : string; message : string; line : int option; column : int option; suggestions : string list }
let diagnostic ?line ?column ?(suggestions = []) kind message = { kind; message; line; column; suggestions }
type tool_call_record = { name : string; status : string; input : Message.json option }
type outcome =
  | Success of { value : Message.json; warnings : diagnostic list; logs : string list; truncated : bool; tool_calls : tool_call_record list }
  | Failure of { error : diagnostic; logs : string list; truncated : bool; tool_calls : tool_call_record list }
type limits = { timeout_ms : int option; max_tool_calls : int option; max_output_bytes : int option }
let no_limits = { timeout_ms = None; max_tool_calls = None; max_output_bytes = None }
type agents_handler = { list_agents : unit -> (Message.json, diagnostic) result }
type handler = { call_tool : string -> Message.json -> (Message.json, diagnostic) result; agents : agents_handler option }
type tool_entry = { name : string }
type host = { entries : tool_entry list; handler : handler; mutable limits : limits }
let spawn ?runtime:_ ~entries ~handler ?(limits = no_limits) ?api:_ () = { entries; handler; limits }
let timeout_ms = 30_000
let execute _host ~session_id:_ ?mode:_ ?bindings:_ ?diffs:_ _code =
  Failure { error = diagnostic "JS/Unsupported" "JS/codemode face: use Js_subset"; logs = []; truncated = false; tool_calls = [] }
type job_snapshot = { id : string; session_id : string; status : string; started_at : float; completed_at : float option; claimed : bool; body : string option }
let jobs : (string, job_snapshot) Hashtbl.t = Hashtbl.create 16
let register_job job = Hashtbl.replace jobs job.id job
let all_job_snapshots () = Hashtbl.fold (fun _ j acc -> j :: acc) jobs [] |> List.sort (fun a b -> String.compare a.id b.id)
let cancel_job id =
  match Hashtbl.find_opt jobs id with
  | Some j when j.status = "running" -> Hashtbl.replace jobs id { j with status = "cancelled" }; true
  | _ -> false
let handoff_active = ref false
let begin_handoff () = handoff_active := true; true
let clear_handoff () = handoff_active := false
