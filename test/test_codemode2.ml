(* codemode psychoscript sandbox + suspend/resume: confined globals,
   plain/idempotent/durable call rules, limits and active time across
   resumes, snapshot refusals. Aligned with packages/codemode
   suspend.test.ts / extensions.test.ts and core codemode fetch/agents
   extension kinds. *)
open Ocaml_opencode_lib

let entry path =
  {
    Codemode_exec.path;
    description = path;
    signature = "";
    freeform = false;
    parameters = [];
    namespace_description = [];
    input_schema = None;
    output_schema = None;
    pinned = false;
  }

let entries = List.map entry [ "step"; "slow"; "read"; "job"; "a-b.work" ]

type latch = { mutex : Mutex.t; cond : Condition.t; mutable open_ : bool }

let latch () =
  { mutex = Mutex.create (); cond = Condition.create (); open_ = false }

let open_latch latch =
  Mutex.lock latch.mutex;
  latch.open_ <- true;
  Condition.broadcast latch.cond;
  Mutex.unlock latch.mutex

let wait_latch latch =
  Mutex.lock latch.mutex;
  while not latch.open_ do
    Condition.wait latch.cond latch.mutex
  done;
  Mutex.unlock latch.mutex

let wait_until ?(timeout_s = 10.) label predicate =
  let deadline = Unix.gettimeofday () +. timeout_s in
  while not (predicate ()) do
    if Unix.gettimeofday () > deadline then failwith ("timeout: " ^ label);
    Thread.delay 0.005
  done

let value_of = function
  | Codemode_exec.Success { value; _ } -> value
  | Codemode_exec.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let completed_value = function
  | Ok (Codemode_exec.Completed outcome) -> value_of outcome
  | Ok (Codemode_exec.Suspended _) -> failwith "expected completed, suspended"
  | Ok Codemode_exec.Interrupted -> failwith "expected completed, interrupted"
  | Error (e : Codemode_exec.snapshot_error) ->
      failwith ("snapshot error: " ^ e.message)

let suspended_state = function
  | Ok (Codemode_exec.Suspended state) -> state
  | Ok (Codemode_exec.Completed outcome) ->
      failwith
        ("expected suspended, completed: "
        ^ Codemode.json_compact (value_of outcome))
  | Ok Codemode_exec.Interrupted -> failwith "expected suspended, interrupted"
  | Error (e : Codemode_exec.suspend_error) ->
      failwith ("suspend error: " ^ e.message)

let suspended_run_state = function
  | Ok (Codemode_exec.Suspended state) -> state
  | Ok _ -> failwith "expected suspended run"
  | Error (e : Codemode_exec.snapshot_error) -> failwith e.message

let run_async program =
  let result = ref None in
  let thread =
    Thread.create
      (fun () -> result := Some (Codemode_exec.run_program program))
      ()
  in
  (thread, result)

let join_result label (thread, result) =
  wait_until label (fun () -> !result <> None);
  Thread.join thread;
  Option.get !result

let int_field input name =
  match input with
  | Message.Object fields -> (
      match List.assoc_opt name fields with
      | Some (Message.Int n) -> n
      | _ -> 0)
  | _ -> 0

let () =
  print_endline "section: sandbox confinement";
  let handler =
    {
      Codemode_exec.call_tool =
        (fun path input ->
          match path with
          | "read" -> Ok (Message.Object [ ("value", Message.Int 1) ])
          | _ -> Ok (Message.Object [ ("value", Message.Int (int_field input "value" * 2)) ]));
      agents = None;
    }
  in
  let host = Codemode_exec.spawn ~entries ~handler () in
  let exec code = value_of (Codemode_exec.execute host ~session_id:"ses_1" code) in
  assert (exec "return typeof process" = Message.String "undefined");
  assert (exec "return typeof setTimeout" = Message.String "undefined");
  assert (exec "return typeof Buffer" = Message.String "undefined");
  assert (exec "return typeof Bun" = Message.String "undefined");
  (* host-realm escapes: every reachable function is context-realm *)
  assert (
    exec "return tools.read.constructor('return typeof process')()"
    = Message.String "undefined");
  assert (
    exec
      "const p = tools.read({}); return p.constructor.constructor('return \
       typeof process')()"
    = Message.String "undefined");
  assert (
    exec "return console.log.constructor('return typeof require')()"
    = Message.String "function");
  assert (
    exec
      "try { return require('fs') } catch (e) { return e.message }"
    = Message.String "Cannot import \"fs\": this runtime doesn't provide it.");
  assert (
    exec
      "try { return require('yaml') } catch (e) { return e.message }"
    = Message.String
        "Cannot import \"yaml\": packages can't be installed here.");
  assert (
    exec
      "try { return require('./local.js') } catch (e) { return e.message }"
    = Message.String
        "Cannot import \"./local.js\": local files can't be imported.");
  (* stdlib globals *)
  assert (
    exec "return new URL('https://a.test/x?q=1').pathname"
    = Message.String "/x");
  assert (
    exec "return new URLSearchParams('a=1&b=2').get('b')"
    = Message.String "2");
  assert (
    exec "return new TextDecoder().decode(new TextEncoder().encode('hi'))"
    = Message.String "hi");
  assert (exec "return crypto.randomUUID().length" = Message.Int 36);
  assert (
    exec "import { URL } from 'url'; return new URL('https://a.test/y').pathname"
    = Message.String "/y");
  (match
     Codemode_exec.execute host ~session_id:"ses_1" "import { file } from 'bun'"
   with
  | Codemode_exec.Failure { error; _ } ->
      assert (String.length error.message > 0);
      assert (
        let needle = "Cannot import \"bun\"" in
        let rec find i =
          i + String.length needle <= String.length error.message
          && (String.sub error.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0)
  | _ -> assert false);
  (* search burns maxToolCalls *)
  let limited =
    Codemode_exec.spawn ~entries ~handler
      ~limits:{ Codemode_exec.no_limits with max_tool_calls = Some 1 }
      ()
  in
  (match
     Codemode_exec.execute limited ~session_id:"ses_1"
       "await search({}); return await search({})"
   with
  | Codemode_exec.Failure { error; tool_calls; _ } ->
      assert (error.kind = "ToolCallLimitExceeded");
      assert (List.map (fun (c : Codemode_exec.tool_call_record) -> c.name) tool_calls = [ "search" ])
  | _ -> assert false);
  Codemode_exec.shutdown limited;
  (* full mode path/Bun, still context-realm *)
  let full_mode = { Codemode.plain_mode with full = true } in
  let exec_full code =
    value_of
      (Codemode_exec.execute host ~session_id:"ses_1" ~mode:full_mode code)
  in
  assert (exec_full "return path.join('a', 'b')" = Message.String "a/b");
  assert (
    exec_full "import path2 from 'node:path'; return path2.basename('/a/b.txt')"
    = Message.String "b.txt");
  assert (
    exec_full "return path.join.constructor('return typeof process')()"
    = Message.String "undefined");
  let tmp = Filename.temp_file "codemode2" ".txt" in
  assert (
    exec_full
      (Printf.sprintf
         "await Bun.write(%S, 'hello'); return await Bun.file(%S).text()" tmp
         tmp)
    = Message.String "hello");
  assert (
    exec_full "return new Bun.Glob('*.txt').match('a.txt')"
    = Message.Bool true);
  Sys.remove tmp;
  (* session bindings info + save maxBytes *)
  let repl_mode = { Codemode.plain_mode with repl = true } in
  ignore
    (Codemode_exec.execute host ~session_id:"ses_repl" ~mode:repl_mode
       "let count = 41; let label = 'x'");
  let info = Codemode_exec.session_bindings_info host ~session_id:"ses_repl" in
  assert (
    List.exists
      (fun (b : Codemode_exec.binding_info) ->
        b.binding_name = "count" && b.binding_kind = "number")
      info);
  (match Codemode_exec.session_save host ~session_id:"ses_repl" ~max_bytes:10 () with
  | Error e -> assert (e.running = [])
  | Ok _ -> assert false);
  (match Codemode_exec.session_save host ~session_id:"ses_repl" () with
  | Ok _ -> ()
  | Error _ -> assert false);
  Codemode_exec.shutdown host;

  print_endline "section: suspend refused while a plain tool runs";
  let slow_gate = latch () in
  let slow_called = ref 0 in
  let handler =
    {
      Codemode_exec.call_tool =
        (fun path input ->
          match path with
          | "slow" ->
              incr slow_called;
              wait_latch slow_gate;
              Ok (Message.Object [ ("value", Message.Int 5) ])
          | _ ->
              Ok
                (Message.Object
                   [ ("value", Message.Int (int_field input "value" * 2)) ]));
      agents = None;
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"b"
      "return (await tools.slow({ value: 1 })).value"
  in
  let running = run_async program in
  wait_until "slow called" (fun () -> !slow_called = 1);
  (match Codemode_exec.suspend_program program with
  | Error e ->
      assert (e.running = [ ("b:0", "tools.slow") ]);
      assert (
        e.message = "The run can't be suspended while tools.slow is running.")
  | Ok _ -> assert false);
  open_latch slow_gate;
  assert (completed_value (join_result "slow run" running) = Message.Int 5);
  (* suspend after the run ended gives its result *)
  (match Codemode_exec.suspend_program program with
  | Ok (Codemode_exec.Completed outcome) ->
      assert (value_of outcome = Message.Int 5)
  | _ -> assert false);
  (* a program runs once *)
  (try
     ignore (Codemode_exec.run_program program);
     assert false
   with Invalid_argument _ -> ());

  print_endline "section: idempotent rerun, same admission";
  let attempts = ref 0 in
  let first_gate = latch () in
  let handler =
    {
      Codemode_exec.call_tool =
        (fun path input ->
          match path with
          | "read" ->
              incr attempts;
              if !attempts = 1 then wait_latch first_gate;
              Ok
                (Message.Object
                   [ ("value", Message.Int (int_field input "value")) ])
          | _ -> Ok Message.Null);
      agents = None;
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"rr"
      ~limits:{ Codemode_exec.no_limits with max_tool_calls = Some 2 }
      "const a = await tools.read({ value: 20 }); const b = await \
       tools.read({ value: 22 }); return a.value + b.value"
  in
  Codemode_exec.set_program_tool_kind program "read" Codemode_exec.Idempotent;
  let running = run_async program in
  wait_until "read attempt 1" (fun () -> !attempts = 1);
  let state = suspended_state (Codemode_exec.suspend_program program) in
  assert (state.run_id = "rr");
  assert (state.admitted = 1);
  let bytes = Codemode_exec.state_to_bytes state in
  let restored =
    match Codemode_exec.state_of_bytes bytes with
    | Ok state -> state
    | Error e -> failwith e.message
  in
  let resumed =
    Codemode_exec.resume_program ~entries ~handler restored
  in
  Codemode_exec.set_program_tool_kind resumed "read" Codemode_exec.Idempotent;
  let resumed_running = run_async resumed in
  wait_until "read rerun" (fun () -> !attempts >= 3);
  open_latch first_gate;
  assert (
    completed_value (join_result "resumed read" resumed_running)
    = Message.Int 42);
  (* run() of the suspended program returns the same Suspended *)
  ignore (suspended_run_state (join_result "suspended run" running));

  (* maxToolCalls is not double-counted on rerun; the next call trips it *)
  let attempts2 = ref 0 in
  let gate2 = latch () in
  let handler2 =
    {
      Codemode_exec.call_tool =
        (fun _path input ->
          incr attempts2;
          if !attempts2 = 1 then wait_latch gate2;
          Ok (Message.Object [ ("value", Message.Int (int_field input "value")) ]));
      agents = None;
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler:handler2 ~run_id:"lim"
      ~limits:{ Codemode_exec.no_limits with max_tool_calls = Some 1 }
      "const first = await tools.read({ value: 1 }); const second = await \
       tools.read({ value: 2 }); return first.value + second.value"
  in
  Codemode_exec.set_program_tool_kind program "read" Codemode_exec.Idempotent;
  let running = run_async program in
  wait_until "lim attempt" (fun () -> !attempts2 = 1);
  let state = suspended_state (Codemode_exec.suspend_program program) in
  let resumed = Codemode_exec.resume_program ~entries ~handler:handler2 state in
  Codemode_exec.set_program_tool_kind resumed "read" Codemode_exec.Idempotent;
  let outcome = Codemode_exec.run_program resumed in
  open_latch gate2;
  ignore (join_result "lim suspended" running);
  (match outcome with
  | Ok (Codemode_exec.Completed (Codemode_exec.Failure { error; tool_calls; _ })) ->
      assert (error.kind = "ToolCallLimitExceeded");
      assert (List.map (fun (c : Codemode_exec.tool_call_record) -> c.name) tool_calls = [ "read" ])
  | _ -> assert false);

  print_endline "section: durable start/wait/cancel";
  let log = ref [] in
  let cancelled = ref 0 in
  let start_gate = latch () in
  let job_done = latch () in
  let phases : Codemode_exec.durable_phases =
    {
      start =
        (fun ~key input ->
          log := !log @ [ "start " ^ key ];
          wait_latch start_gate;
          Ok
            (Message.Object
               [
                 ("job", Message.String key);
                 ("input", Message.Int (int_field input "value"));
               ]));
      wait =
        (fun ~key data ->
          let job =
            match data with
            | Message.Object fields -> (
                match List.assoc_opt "job" fields with
                | Some (Message.String job) -> job
                | _ -> "?")
            | _ -> "?"
          in
          log := !log @ [ "wait " ^ key ^ " " ^ job ];
          wait_latch job_done;
          Ok (Message.Object [ ("value", Message.Int 41) ]));
      cancel =
        (fun _data ->
          incr cancelled;
          log := !log @ [ "cancel" ]);
    }
  in
  let handler =
    { Codemode_exec.call_tool = (fun _ _ -> Ok Message.Null); agents = None }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"rec"
      "const a = await tools.job({ value: 41 }); return a.value + 1"
  in
  Codemode_exec.set_program_tool_kind program "job"
    (Codemode_exec.Durable phases);
  let running = run_async program in
  wait_until "job start" (fun () -> !log = [ "start rec:0" ]);
  (match Codemode_exec.suspend_program program with
  | Error e -> assert (e.running = [ ("rec:0", "tools.job") ])
  | Ok _ -> assert false);
  open_latch start_gate;
  wait_until "job wait" (fun () -> List.length !log = 2);
  let state = suspended_state (Codemode_exec.suspend_program program) in
  assert (!cancelled = 0);
  let bytes = Codemode_exec.state_to_bytes state in
  let restored =
    match Codemode_exec.state_of_bytes bytes with
    | Ok state -> state
    | Error e -> failwith e.message
  in
  (* resuming without the durable tool is refused *)
  let refused = Codemode_exec.resume_program ~entries ~handler restored in
  (match Codemode_exec.run_program refused with
  | Error e ->
      assert (
        let needle = "no longer a durable function" in
        let rec find i =
          i + String.length needle <= String.length e.message
          && (String.sub e.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0)
  | Ok _ -> assert false);
  let resumed = Codemode_exec.resume_program ~entries ~handler restored in
  Codemode_exec.set_program_tool_kind resumed "job"
    (Codemode_exec.Durable phases);
  let resumed_running = run_async resumed in
  wait_until "job wait again" (fun () -> List.length !log = 3);
  assert (!log = [ "start rec:0"; "wait rec:0 rec:0"; "wait rec:0 rec:0" ]);
  open_latch job_done;
  assert (
    completed_value (join_result "durable resumed" resumed_running)
    = Message.Int 42);
  ignore (suspended_run_state (join_result "durable suspended" running));
  assert (!cancelled = 0);

  (* interrupt cancels started durable work; left-running too *)
  let cancelled2 = ref 0 in
  let job_done2 = latch () in
  let waiting2 = ref false in
  let phases2 : Codemode_exec.durable_phases =
    {
      start = (fun ~key _ -> Ok (Message.Object [ ("job", Message.String key) ]));
      wait =
        (fun ~key:_ _ ->
          waiting2 := true;
          wait_latch job_done2;
          Ok (Message.Object [ ("value", Message.Int 1) ]));
      cancel = (fun _ -> incr cancelled2);
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"c2"
      "return (await tools.job({ value: 2 })).value"
  in
  Codemode_exec.set_program_tool_kind program "job"
    (Codemode_exec.Durable phases2);
  let running = run_async program in
  wait_until "job2 waiting" (fun () -> !waiting2);
  Codemode_exec.interrupt_program program;
  (match join_result "interrupted" running with
  | Ok Codemode_exec.Interrupted -> ()
  | _ -> assert false);
  assert (!cancelled2 = 1);
  open_latch job_done2;
  let job_done3 = latch () in
  let phases3 : Codemode_exec.durable_phases =
    {
      phases2 with
      wait =
        (fun ~key:_ _ ->
          wait_latch job_done3;
          Ok (Message.Object [ ("value", Message.Int 1) ]));
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"c1"
      "tools.job({ value: 1 }); return 'left'"
  in
  Codemode_exec.set_program_tool_kind program "job"
    (Codemode_exec.Durable phases3);
  assert (
    completed_value (Codemode_exec.run_program program)
    = Message.String "left");
  assert (!cancelled2 = 2);

  (* ---------- limits/active time across resume, busy-loop suspend ---------- *)
  let busy_calls = ref 0 in
  let handler =
    {
      Codemode_exec.call_tool =
        (fun _ input ->
          incr busy_calls;
          Ok (Message.Object [ ("value", Message.Int (int_field input "value" * 2)) ]));
      agents = None;
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"busy"
      ~limits:{ Codemode_exec.no_limits with timeout_ms = Some 400 }
      "await tools.step({ value: 1 }); const started = Date.now(); while \
       (Date.now() - started < 100000) {} return 'done'"
  in
  let running = run_async program in
  wait_until "busy step" (fun () -> !busy_calls = 1);
  Thread.delay 0.15;
  let state = suspended_state (Codemode_exec.suspend_program program) in
  assert (state.active_ms >= 100);
  ignore (suspended_run_state (join_result "busy suspended" running));
  let resumed = Codemode_exec.resume_program ~entries ~handler state in
  (match Codemode_exec.run_program resumed with
  | Ok (Codemode_exec.Completed (Codemode_exec.Failure { error; tool_calls; _ })) ->
      assert (error.kind = "TimeoutExceeded");
      assert (
        let needle = "timed out after 400ms" in
        let rec find i =
          i + String.length needle <= String.length error.message
          && (String.sub error.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0);
      assert (List.map (fun (c : Codemode_exec.tool_call_record) -> c.name) tool_calls = [ "step" ])
  | _ -> assert false);

  print_endline "section: snapshot refusals";
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"refuse"
      "await tools.step({ value: 1 }); const started = Date.now(); while \
       (Date.now() - started < 100000) {} return 1"
  in
  let running = run_async program in
  Thread.delay 0.05;
  let state = suspended_state (Codemode_exec.suspend_program program) in
  ignore (suspended_run_state (join_result "refuse suspended" running));
  let refusal state ?mode () =
    let resumed = Codemode_exec.resume_program ~entries ~handler ?mode state in
    match Codemode_exec.run_program resumed with
    | Error e -> e.message
    | Ok _ -> failwith "expected snapshot refusal"
  in
  assert (
    refusal { state with build = "0.0.0+0" } ()
    = "The state was saved by another psychoscript build (0.0.0+0).");
  assert (
    refusal state ~mode:{ Codemode.plain_mode with full = true } ()
    = "The state was saved by a runtime with other host globals.");
  assert (
    refusal { state with code = state.code ^ " " } ()
    = "Source main does not match its hash.");
  (match Codemode_exec.state_of_bytes "{" with
  | Error e ->
      assert (
        String.length e.message >= 17
        && String.sub e.message 0 17 = "Invalid snapshot:")
  | Ok _ -> assert false);

  print_endline "section: maxBytes: suspend fails, run goes on";
  let attempts3 = ref 0 in
  let gate3 = latch () in
  let handler3 =
    {
      Codemode_exec.call_tool =
        (fun _ _ ->
          incr attempts3;
          wait_latch gate3;
          Ok (Message.Object [ ("value", Message.Int 7) ]));
      agents = None;
    }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler:handler3 ~run_id:"big"
      "return (await tools.read({ value: 7 })).value"
  in
  Codemode_exec.set_program_tool_kind program "read" Codemode_exec.Idempotent;
  let running = run_async program in
  wait_until "big attempt" (fun () -> !attempts3 = 1);
  (match Codemode_exec.suspend_program ~max_bytes:10 program with
  | Error e -> assert (e.running = [])
  | Ok _ -> assert false);
  open_latch gate3;
  assert (completed_value (join_result "big run" running) = Message.Int 7);

  print_endline "section: suspend before run waits for it to start";
  let program =
    Codemode_exec.make_program ~entries ~handler ~run_id:"early" "return 3"
  in
  let suspend_result = ref None in
  let suspend_thread =
    Thread.create
      (fun () ->
        suspend_result := Some (Codemode_exec.suspend_program program))
      ()
  in
  Thread.delay 0.05;
  (* The suspend waited for the start, then suspended the run at once:
     run() returns the same Suspended, and resuming finishes it. *)
  let state =
    suspended_run_state (Codemode_exec.run_program program)
  in
  Thread.join suspend_thread;
  ignore (suspended_state (Option.get !suspend_result));
  let resumed = Codemode_exec.resume_program ~entries ~handler state in
  assert (completed_value (Codemode_exec.run_program resumed) = Message.Int 3);

  print_endline "section: fetch kind: GET idempotent, POST blocks";
  let api_calls = ref 0 in
  let api_gate = latch () in
  let api (_request : Codemode_exec.api_request) =
    incr api_calls;
    if !api_calls = 1 then wait_latch api_gate;
    Ok
      {
        Codemode_exec.api_status = 200;
        api_status_text = "OK";
        api_response_headers = [];
        api_response_body = "{\"ok\":true}";
      }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~api ~run_id:"fetch-get"
      "const r = await fetch('opencode:///api/session'); return (await r.json()).ok"
  in
  let running = run_async program in
  wait_until "api call" (fun () -> !api_calls = 1);
  let state = suspended_state (Codemode_exec.suspend_program program) in
  let resumed = Codemode_exec.resume_program ~entries ~handler ~api state in
  assert (
    completed_value (Codemode_exec.run_program resumed) = Message.Bool true);
  assert (!api_calls = 2);
  open_latch api_gate;
  ignore (suspended_run_state (join_result "fetch suspended" running));
  let api_calls2 = ref 0 in
  let api_gate2 = latch () in
  let api2 (_request : Codemode_exec.api_request) =
    incr api_calls2;
    wait_latch api_gate2;
    Ok
      {
        Codemode_exec.api_status = 200;
        api_status_text = "OK";
        api_response_headers = [];
        api_response_body = "{\"ok\":true}";
      }
  in
  let program =
    Codemode_exec.make_program ~entries ~handler ~api:api2 ~run_id:"fetch-post"
      "const r = await fetch('opencode:///api/session', { method: 'POST', body: \
       '{}' }); return r.status"
  in
  let running = run_async program in
  wait_until "api post" (fun () -> !api_calls2 = 1);
  (match Codemode_exec.suspend_program program with
  | Error e -> assert (e.running = [ ("fetch-post:0", "fetch") ])
  | Ok _ -> assert false);
  open_latch api_gate2;
  assert (completed_value (join_result "fetch post" running) = Message.Int 200);

  print_endline "test_codemode2 ok"
