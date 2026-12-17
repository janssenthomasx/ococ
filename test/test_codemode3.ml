(* codemode snapshot hooks / durable shell phases / hooks once,
   OCaml programs through the journal. JS-only surfaces (fetch/agent
   globals, repl LostNative bindings, trim blob store) get the
   migration error / empty snapshot now that the JS host is deleted.
   Aligned with packages/codemode suspend.test.ts (per-function
   snapshot hooks, idempotent hooks) and tool/plugin/shell.ts. *)
open Ocaml_opencode_lib

module CE = Codemode_exec

let entry path =
  {
    CE.path;
    description = path;
    signature = "";
    freeform = false;
    parameters = [];
    namespace_description = [];
    input_schema = None;
    output_schema = None;
    pinned = false;
  }

let entries = List.map entry [ "read"; "job"; "shell" ]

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

let wait_until ?(timeout_s = 15.) label predicate =
  let deadline = Unix.gettimeofday () +. timeout_s in
  while not (predicate ()) do
    if Unix.gettimeofday () > deadline then failwith ("timeout: " ^ label);
    Thread.delay 0.005
  done

let value_of = function
  | CE.Success { value; _ } -> value
  | CE.Failure { error; _ } ->
      failwith ("expected success: " ^ error.kind ^ " " ^ error.message)

let completed_value = function
  | Ok (CE.Completed outcome) -> value_of outcome
  | Ok (CE.Suspended _) -> failwith "expected completed, suspended"
  | Ok CE.Interrupted -> failwith "expected completed, interrupted"
  | Error (e : CE.snapshot_error) -> failwith ("snapshot error: " ^ e.message)

let run_async program =
  let result = ref None in
  let thread =
    Thread.create (fun () -> result := Some (CE.run_program program)) ()
  in
  (thread, result)

let join_result label (thread, result) =
  wait_until label (fun () -> !result <> None);
  Thread.join thread;
  Option.get !result

let suspended_of = function
  | Ok (CE.Suspended state) -> state
  | Ok (CE.Completed outcome) ->
      failwith
        ("expected suspended, completed: "
        ^ Codemode.json_compact (value_of outcome))
  | Ok CE.Interrupted -> failwith "expected suspended, interrupted"
  | Error (e : CE.suspend_error) -> failwith ("suspend error: " ^ e.message)

let int_field input name =
  match input with
  | Message.Object fields -> (
      match List.assoc_opt name fields with
      | Some (Message.Int n) -> n
      | _ -> 0)
  | _ -> 0

let () =
  (* ---------- hooks fire once across suspend/resume ---------- *)
  print_endline "section: hooks once";
  let events = ref [] in
  let events_mutex = Mutex.create () in
  let record event =
    Mutex.lock events_mutex;
    events := !events @ [ event ];
    Mutex.unlock events_mutex
  in
  let hooks : CE.hooks =
    {
      tool_before =
        Some
          (fun call ->
            record ("before " ^ call.name ^ " " ^ call.key);
            Ok ());
      tool_after =
        Some
          (fun call result ->
            record
              ("after " ^ call.name ^ " " ^ call.key ^ " "
              ^ (match result with
                | CE.Success_result _ -> "success"
                | CE.Failure_result _ -> "failure"
                | CE.Interrupted_result -> "interrupted")));
      extension_before =
        Some
          (fun call ->
            record ("ext-before " ^ call.extension ^ ":" ^ call.name);
            Ok ());
      extension_after =
        Some
          (fun call result ->
            record
              ("ext-after " ^ call.name ^ " "
              ^ (match result with
                | CE.Success_result _ -> "success"
                | CE.Failure_result _ -> "failure"
                | CE.Interrupted_result -> "interrupted")));
    }
  in
  let read_gate = latch () in
  let read_attempts = ref 0 in
  let handler : CE.handler =
    {
      call_tool =
        (fun path input ->
          match path with
          | "read" ->
              incr read_attempts;
              if !read_attempts = 1 then wait_latch read_gate;
              Ok (Message.Object [ ("value", Message.Int (int_field input "value")) ])
          | _ -> Ok (Message.Object [ ("value", Message.Int 0) ]));
      agents = None;
    }
  in
  let code =
    "let a = tools.read { value = 20 } in let b = tools.read \
     { value = 22 } in return (a.value + b.value)"
  in
  let program =
    CE.make_program ~entries ~handler ~run_id:"rr" ~hooks code
  in
  let running = run_async program in
  wait_until "read called" (fun () -> !read_attempts = 1);
  let state = suspended_of (CE.suspend_program program) in
  ignore (join_result "suspended run" running);
  (* Detaching to suspend does not fire tool.after. *)
  assert (!events = [ "before read rr:0" ]);
  open_latch read_gate;
  let resumed =
    CE.resume_program ~entries ~handler ~hooks
      (match CE.state_of_bytes (CE.state_to_bytes state) with
      | Ok state -> state
      | Error e -> failwith e.message)
  in
  assert (completed_value (CE.run_program resumed) = Message.Int 42);
  (* before does not refire for the rerun idempotent call. *)
  assert (
    !events
    = [
        "before read rr:0";
        "after read rr:0 success";
        "before read rr:1";
        "after read rr:1 success";
      ]);

  (* A failing before denies the call: host never called, no after. *)
  let denied_events = ref [] in
  let deny_hooks : CE.hooks =
    {
      CE.no_hooks with
      tool_before =
        Some
          (fun call ->
            denied_events := call.name :: !denied_events;
            Error "lookup is not allowed");
      tool_after =
        Some (fun call _ -> denied_events := ("after " ^ call.name) :: !denied_events);
    }
  in
  let denied_calls = ref 0 in
  let deny_handler : CE.handler =
    {
      call_tool =
        (fun _ _ ->
          incr denied_calls;
          Ok Message.Null);
      agents = None;
    }
  in
  let program =
    CE.make_program ~entries ~handler:deny_handler ~run_id:"deny"
      ~hooks:deny_hooks "let a = tools.read { value = 1 } in return a"
  in
  (match CE.run_program program with
  | Ok (CE.Completed (CE.Failure { error; _ })) ->
      assert (error.message = "lookup is not allowed")
  | _ -> assert false);
  assert (!denied_events = [ "read" ]);
  assert (!denied_calls = 0);

  (* ---------- snapshot hooks ---------- *)
  print_endline "section: snapshot hooks";
  let encode_count = ref 0 in
  let decode_count = ref 0 in
  let fetch_hook : CE.snapshot_hook =
    {
      encode =
        (fun value ->
          incr encode_count;
          Ok value);
      decode =
        (fun data ->
          incr decode_count;
          Ok data);
    }
  in
  let job_gate = latch () in
  let job_started = ref false in
  let job_handler : CE.handler =
    {
      call_tool =
        (fun path _input ->
          match path with
          | "job" ->
              job_started := true;
              wait_latch job_gate;
              Ok (Message.Object [ ("value", Message.Int 1) ])
          | _ -> Ok (Message.Object [ ("value", Message.Int 0) ]));
      agents = None;
    }
  in
  let job_phases : CE.durable_phases =
    {
      start =
        (fun ~key:_ _input ->
          job_started := true;
          Ok (Message.Object [ ("id", Message.String "job-1") ]));
      wait =
        (fun ~key:_ _data ->
          wait_latch job_gate;
          Ok (Message.Object [ ("value", Message.Int 1) ]));
      cancel = (fun _ -> ());
    }
  in
  (* fetch() was a JS guest global: the program migrates and the api
     is never called. Snapshot-hook plumbing is retained for
     extension host values, but OCaml journal entries produce none,
     so encode/decode do not fire for an OCaml program. *)
  let api_calls = ref 0 in
  let api (_request : CE.api_request) =
    incr api_calls;
    Ok
      {
        CE.api_status = 200;
        api_status_text = "OK";
        api_response_headers = [];
        api_response_body = "{\"ok\":true}";
      }
  in
  let fetch_program =
    CE.make_program ~entries ~handler:job_handler ~api ~run_id:"fetch-js"
      ~snapshot_hooks:[ ("fetch", fetch_hook) ]
      "const res = await fetch('opencode:///api/health'); return res.status"
  in
  (match CE.run_program fetch_program with
  | Ok (CE.Completed (CE.Failure { error; _ })) ->
      assert (
        let needle = "JS/TS codemode program is not supported" in
        let rec find i =
          i + String.length needle <= String.length error.message
          && (String.sub error.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0)
  | _ -> assert false);
  assert (!api_calls = 0);
  let program =
    CE.make_program ~entries ~handler:job_handler ~api ~run_id:"h"
      ~snapshot_hooks:[ ("fetch", fetch_hook) ]
      "let a = tools.job { value = 1 } in return a.value"
  in
  CE.set_program_tool_kind program "job" (CE.Durable job_phases);
  let running = run_async program in
  wait_until "job started" (fun () -> !job_started);
  Thread.delay 0.1;
  let state = suspended_of (CE.suspend_program program) in
  ignore (join_result "job suspended" running);
  assert (!encode_count = 0);
  (* A state holding a hooked value refuses a runtime without hooks. *)
  let unhooked =
    CE.resume_program ~entries ~handler:job_handler ~api
      { state with hooked_names = [ "fetch" ] }
  in
  CE.set_program_tool_kind unhooked "job" (CE.Durable job_phases);
  (match CE.run_program unhooked with
  | Error e ->
      assert (
        e.message
        = "This state was saved by a runtime with other host globals; \
           resume it with the same ones.")
  | Ok _ -> failwith "expected hooked refusal");
  open_latch job_gate;
  let resumed =
    CE.resume_program ~entries ~handler:job_handler ~api
      ~snapshot_hooks:[ ("fetch", fetch_hook) ]
      (match CE.state_of_bytes (CE.state_to_bytes state) with
      | Ok state -> state
      | Error e -> failwith e.message)
  in
  CE.set_program_tool_kind resumed "job" (CE.Durable job_phases);
  assert (completed_value (CE.run_program resumed) = Message.Int 1);
  assert (!decode_count = 0);

  (* ---------- repl bindings / trim: JS-host state, now empty ---------- *)
  print_endline "section: repl bindings empty";
  let host = CE.spawn ~entries ~handler () in
  let mode = { Codemode.plain_mode with repl = true } in
  (match
     CE.execute host ~session_id:"ses_lost" ~mode
       "globalThis.inc = function inc(x) { return x + 1 }; return inc(1)"
   with
  | CE.Failure { error; _ } ->
      assert (
        let needle = "JS/TS codemode program is not supported" in
        let rec find i =
          i + String.length needle <= String.length error.message
          && (String.sub error.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0)
  | CE.Success _ -> assert false);
  let snap = CE.snapshot host ~session_id:"ses_lost" in
  assert (snap.bindings = Message.Object [] && snap.blobs = Message.Object []);
  let host2 = CE.spawn ~entries ~handler () in
  CE.restore host2 ~mode snap;
  assert (CE.bindings host2 ~session_id:"ses_lost" = []);
  let trimmed = CE.session_trim host ~session_id:"ses_lost" ~all:true () in
  assert (trimmed.unloaded = [] && trimmed.skipped = [] && trimmed.reloads = 0);
  CE.shutdown host;
  CE.shutdown host2;

  (* ---------- durable shell phases ---------- *)
  print_endline "section: durable shell";
  let tmp = Filename.temp_file "codemode3" "" in
  Sys.remove tmp;
  Unix.mkdir tmp 0o700;
  let registry =
    Shell_registry.make ~output_dir:(Filename.concat tmp "shell")
      ~directory:tmp ()
  in
  let phases =
    CE.shell_durable_phases ~registry ~authorize:(fun _ -> Ok ()) ~cwd:tmp ()
  in
  let shell_handler : CE.handler =
    { call_tool = (fun _ _ -> Ok Message.Null); agents = None }
  in
  let program =
    CE.make_program ~entries ~handler:shell_handler ~run_id:"sh1"
      "let a = tools.shell { command = \"sleep 0.3; echo hello\" } in \
       return a.output"
  in
  CE.set_program_tool_kind program "shell" (CE.Durable phases);
  let running = run_async program in
  Thread.delay 0.15;
  let state = suspended_of (CE.suspend_program program) in
  ignore (join_result "shell suspended" running);
  (* Resume reconnects by shell ID; start does not rerun. *)
  let resumed =
    CE.resume_program ~entries ~handler:shell_handler
      (match CE.state_of_bytes (CE.state_to_bytes state) with
      | Ok state -> state
      | Error e -> failwith e.message)
  in
  CE.set_program_tool_kind resumed "shell" (CE.Durable phases);
  (match completed_value (CE.run_program resumed) with
  | Message.String text ->
      assert (String.length text >= 5 && String.sub text 0 5 = "hello")
  | other -> failwith ("shell output: " ^ Codemode.json_compact other));
  (* Reconnect errors keep the original wording. *)
  (match phases.wait ~key:"k" (Message.Object []) with
  | Error d -> assert (d.message = "The durable shell call has no shell ID.")
  | Ok _ -> failwith "expected no shell ID");
  (match
     phases.wait ~key:"k"
       (Message.Object [ ("shellID", Message.String "nope") ])
   with
  | Error d ->
      assert (
        d.message = "The durable shell call has an invalid shell ID: nope")
  | Ok _ -> failwith "expected invalid shell ID");
  (match
     phases.wait ~key:"k"
       (Message.Object [ ("shellID", Message.String "sh_missing") ])
   with
  | Error d ->
      assert (
        d.message
        = "Shell command sh_missing is no longer available. It may have \
           been lost with the process daemon that ran it.")
  | Ok _ -> failwith "expected missing shell");

  (* ---------- durable agent: JS agent() global migrates ---------- *)
  print_endline "section: durable agent migration";
  let agent_started = ref 0 in
  let durable : CE.agent_durable =
    {
      agent_start =
        (fun _args ->
          incr agent_started;
          Ok (Message.Object [ ("childSessionID", Message.String "ses_child") ]));
      agent_wait = (fun _data _args -> Ok (Message.String "child result"));
      agent_cancel = (fun _ -> ());
    }
  in
  let agent_handler : CE.handler =
    {
      call_tool = (fun _ _ -> Ok Message.Null);
      agents =
        Some
          {
            CE.agent = (fun _ -> Error "plain agent must not run");
            llm = (fun _ -> Ok (Message.String "llm"));
            agent_start = (fun _ -> Error "unused");
            worker = (fun _ _ -> Error "unused");
          };
    }
  in
  let agent_mode = { Codemode.plain_mode with agents = true } in
  let program =
    CE.make_program ~entries ~handler:agent_handler ~mode:agent_mode
      ~run_id:"ag1" ~agent_durable:durable
      "return await agent('do the task')"
  in
  (match CE.run_program program with
  | Ok (CE.Completed (CE.Failure { error; _ })) ->
      assert (
        let needle = "JS/TS codemode program is not supported" in
        let rec find i =
          i + String.length needle <= String.length error.message
          && (String.sub error.message i (String.length needle) = needle
             || find (i + 1))
        in
        find 0)
  | _ -> assert false);
  assert (!agent_started = 0);

  print_endline "test_codemode3 ok"
