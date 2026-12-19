(* Differential oracle for the runner_multistep crate:
   prints canonical lines from the OCaml original
   (lib/runner_multistep.ml) with scripted Session_runner /
   Compaction stub modules and the real Permission reply
   logic + Acp.stop_reason. *)

let esc s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter
    (fun c ->
      let b = Char.code c in
      if b >= 32 && b <= 126 && b <> 92 then Buffer.add_char buf c
      else if b = 92 then Buffer.add_string buf "\\\\"
      else Printf.bprintf buf "\\x%02x" b)
    s;
  Buffer.contents buf

let opt_esc = function Some s -> esc s | None -> "-"
let line s = print_string (s ^ "\n")

let reply_canon = function
  | Permission.Once -> "once"
  | Permission.Always -> "always"
  | Permission.Reject -> "reject"

let outcome_canon = function
  | Session_runner.Succeeded -> "succeeded"
  | Session_runner.Failed e -> "failed:" ^ esc e.Message.message
  | Session_runner.Interrupted -> "interrupted"
  | Session_runner.Declined -> "declined"
  | Session_runner.Busy -> "busy"
  | Session_runner.No_work -> "no-work"

let runner_event_canon = function
  | Session_runner.Step_started s ->
      Printf.sprintf "step:%s:%d:%d" (esc s.session_id) s.step s.attempt
  | Session_runner.Retry_scheduled r ->
      Printf.sprintf "retry:%s:%d:%d" (esc r.session_id) r.attempt r.delay_ms
  | Session_runner.Title_generated t ->
      Printf.sprintf "title:%s:%s" (esc t.session_id) (esc t.title)
  | Session_runner.Prompt_admitted _ -> "other:admitted"
  | Session_runner.Prompt_promoted _ -> "other:promoted"
  | Session_runner.Assistant_message _ -> "other:assistant"
  | Session_runner.Idle _ -> "other:idle"

let event_canon = function
  | Runner_multistep.Runner e -> "runner:" ^ runner_event_canon e
  | Runner_multistep.Permission_asked r -> "asked:" ^ esc r.Permission.id
  | Runner_multistep.Compaction_started c ->
      Printf.sprintf "cstart:%s:%s" (esc c.session_id) (esc c.reason)
  | Runner_multistep.Compaction_completed c ->
      Printf.sprintf "cdone:%s:%s" (esc c.session_id) (esc c.summary)
  | Runner_multistep.Compaction_skipped c ->
      "cskip:" ^ esc c.session_id

let request id required : Permission.request =
  { id; session_id = "s1"; action = "act"; required }

let err message : Message.error =
  { type_ = "unknown"; message; status = None; retryAfterMs = None }

let () =
  line ("surface " ^ Runner_multistep.surface_to_string Runner_multistep.Run);
  line ("surface " ^ Runner_multistep.surface_to_string Runner_multistep.Tui);
  line ("surface " ^ Runner_multistep.surface_to_string Runner_multistep.Acp);
  (* ask modes *)
  let ask_log = ref [] in
  let scripted_ask =
    let replies =
      ref
        [
          (Permission.Always, Some "fb1");
          (Permission.Once, None);
          (Permission.Reject, Some "fb2");
          (Permission.Always, None);
        ]
    in
    fun _ ->
      match !replies with
      | r :: rest ->
          replies := rest;
          r
      | [] -> (Permission.Reject, None)
  in
  let mk mode =
    let events = ref [] in
    let store =
      ref
        [
          ( "s1",
            {
              Session.model = None;
              history_list = [ { Message.mid = "m1" } ];
            } );
        ]
    in
    let t =
      Runner_multistep.create ~surface:Runner_multistep.Run ~store
        ~agents:() ~cwd:"/tmp" ~provider:()
        ~on_event:(fun e -> events := e :: !events)
        ~permission_mode:mode ()
    in
    (t, events)
  in
  let ask_case label mode req =
    let t, events = mk mode in
    let reply, feedback = t.Runner_multistep.runner.Session_runner.ask req in
    let stats = Runner_multistep.stats t in
    line
      (Printf.sprintf "%s %s|%s asks=%d events=[%s]" label
         (reply_canon reply) (opt_esc feedback) stats.permission_asks
         (String.concat ";" (List.rev_map event_canon !events)))
  in
  ask_case "ask-ni-auto" (Runner_multistep.Noninteractive { auto = true })
    (request "r1" false);
  ask_case "ask-ni-auto-req" (Runner_multistep.Noninteractive { auto = true })
    (request "r2" true);
  ask_case "ask-ni-noauto" (Runner_multistep.Noninteractive { auto = false })
    (request "r3" false);
  ask_case "ask-ni-noauto-req"
    (Runner_multistep.Noninteractive { auto = false }) (request "r4" true);
  ask_case "ask-aa" (Runner_multistep.Autoaccept { ask = scripted_ask })
    (request "r5" false);
  ask_case "ask-aa-req" (Runner_multistep.Autoaccept { ask = scripted_ask })
    (request "r6" true);
  ask_case "ask-int" (Runner_multistep.Interactive scripted_ask)
    (request "r7" false);
  ask_case "ask-int-req" (Runner_multistep.Interactive scripted_ask)
    (request "r8" true);
  (* compaction + prompt scenario *)
  let events = ref [] in
  let store =
    ref
      [
        ( "s1",
          { Session.model = None; history_list = [ { Message.mid = "m1" } ] }
        );
      ]
  in
  let summarize_script = ref [ Some "sum1"; None; Some "sum2" ] in
  let compaction : Runner_multistep.compaction_config =
    {
      settings = { Compaction.auto = true; keep = 100 };
      limit = { Compaction.context = 1000; input = 800; output = 200 };
      summarize =
        (fun ~prompt:_ ->
          match !summarize_script with
          | s :: rest ->
              summarize_script := rest;
              s
          | [] -> None);
    }
  in
  let t =
    Runner_multistep.create ~surface:Runner_multistep.Run ~store ~agents:()
      ~cwd:"/tmp" ~provider:()
      ~on_event:(fun e -> events := e :: !events)
      ~compaction
      ~permission_mode:(Runner_multistep.Noninteractive { auto = true })
      ()
  in
  let runner = t.Runner_multistep.runner in
  let snap label =
    let stats = Runner_multistep.stats t in
    line
      (Printf.sprintf
         "%s steps=%d retries=%d titles=%d compactions=%d asks=%d last=%s events=[%s]"
         label stats.steps stats.retries stats.titles stats.compactions
         stats.permission_asks
         (match Runner_multistep.last_compaction t with
          | Some (sid, summary) -> esc sid ^ ":" ^ esc summary
          | None -> "-")
         (String.concat ";" (List.rev_map event_canon !events)))
  in
  let drain_events =
    [
      Session_runner.Step_started { session_id = "s1"; step = 1; attempt = 1 };
      Session_runner.Retry_scheduled
        { session_id = "s1"; attempt = 2; delay_ms = 500; error = err "boom" };
      Session_runner.Title_generated { session_id = "s1"; title = "Hello" };
      Session_runner.Idle { session_id = "s1"; outcome = "succeeded"; error = None };
    ]
  in
  (* prompt with compaction proceed *)
  Compaction.plan_script :=
    [
      Compaction.Proceed { budget = 10; split = Some 1; prompt = "p1"; update = false };
    ];
  runner.Session_runner.admit_script := [ Ok () ];
  runner.Session_runner.drain_script :=
    [ (drain_events, Session_runner.Succeeded) ];
  let out1 = Runner_multistep.prompt t ~session_id:"s1" "hello" in
  line
    ("prompt1 "
    ^ match out1 with
      | Ok o -> "OK " ^ outcome_canon o
      | Error e -> "ERR " ^ esc e);
  snap "after1";
  (* prompt with plan skipped *)
  Compaction.plan_script := [ Compaction.Skipped ];
  runner.Session_runner.admit_script := [ Ok () ];
  runner.Session_runner.drain_script := [ ([], Session_runner.No_work) ];
  let out2 = Runner_multistep.prompt t ~session_id:"s1" "again" in
  line
    ("prompt2 "
    ^ match out2 with
      | Ok o -> "OK " ^ outcome_canon o
      | Error e -> "ERR " ^ esc e);
  snap "after2";
  (* proceed no split *)
  Compaction.plan_script :=
    [
      Compaction.Proceed { budget = 10; split = None; prompt = "p"; update = false };
    ];
  let c1 = Runner_multistep.compact_now t ~session_id:"s1" in
  line
    ("compact1 "
    ^ match c1 with
      | `Skipped -> "skipped"
      | `Compacted s -> "compacted:" ^ esc s
      | `Failed -> "failed");
  snap "after3";
  (* proceed, summarize fails *)
  Compaction.plan_script :=
    [
      Compaction.Proceed { budget = 10; split = Some 1; prompt = "p2"; update = true };
    ];
  let c2 = Runner_multistep.compact_now t ~session_id:"s1" in
  line
    ("compact2 "
    ^ match c2 with
      | `Skipped -> "skipped"
      | `Compacted s -> "compacted:" ^ esc s
      | `Failed -> "failed");
  snap "after4";
  (* missing session *)
  Compaction.plan_script :=
    [
      Compaction.Proceed { budget = 10; split = Some 1; prompt = "p3"; update = false };
    ];
  let c3 = Runner_multistep.compact_now t ~session_id:"ghost" in
  line
    ("compact3 "
    ^ match c3 with
      | `Skipped -> "skipped"
      | `Compacted s -> "compacted:" ^ esc s
      | `Failed -> "failed");
  snap "after5";
  (* admit error *)
  runner.Session_runner.admit_script := [ Error "admit failed" ];
  let out3 = Runner_multistep.prompt t ~session_id:"s1" "x" in
  line
    ("prompt3 "
    ^ match out3 with
      | Ok o -> "OK " ^ outcome_canon o
      | Error e -> "ERR " ^ esc e);
  snap "after6";
  (* drain direct with overflow-free auto plan proceed *)
  Compaction.plan_script :=
    [
      Compaction.Proceed { budget = 10; split = Some 1; prompt = "p4"; update = false };
    ];
  runner.Session_runner.drain_script :=
    [ (drain_events, Session_runner.Failed (err "kaput")) ];
  let out4 = Runner_multistep.drain t ~session_id:"s1" () in
  line
    ("drain1 "
    ^ match out4 with
      | Ok o -> outcome_canon o
      | Error e -> "ERR " ^ esc e);
  snap "after7";
  (* no compaction config *)
  let t2 =
    Runner_multistep.create ~surface:Runner_multistep.Tui ~store ~agents:()
      ~cwd:"/tmp" ~provider:()
      ~permission_mode:(Runner_multistep.Interactive scripted_ask) ()
  in
  let c4 = Runner_multistep.compact_now t2 ~session_id:"s1" in
  line
    ("compact4 "
    ^ match c4 with
      | `Skipped -> "skipped"
      | `Compacted s -> "compacted:" ^ esc s
      | `Failed -> "failed");
  (* run_prompt outcomes *)
  let outcomes =
    [
      Session_runner.Succeeded;
      Session_runner.Failed (err "bad");
      Session_runner.Interrupted;
      Session_runner.Declined;
      Session_runner.Busy;
      Session_runner.No_work;
    ]
  in
  List.iteri
    (fun i outcome ->
      Compaction.plan_script := [ Compaction.Skipped ];
      runner.Session_runner.admit_script := [ Ok () ];
      runner.Session_runner.drain_script := [ ([], outcome) ];
      let code, result = Runner_multistep.run_prompt t ~session_id:"s1" "go" in
      line
        (Printf.sprintf "run %d code=%d %s" i code
           (match result with
            | Ok o -> "OK " ^ outcome_canon o
            | Error e -> "ERR " ^ esc e)))
    outcomes;
  runner.Session_runner.admit_script := [ Error "nope" ];
  let code, result = Runner_multistep.run_prompt t ~session_id:"s1" "go" in
  line
    (Printf.sprintf "runerr code=%d %s" code
       (match result with
        | Ok o -> "OK " ^ outcome_canon o
        | Error e -> "ERR " ^ esc e));
  (* tui submit/queue admit log *)
  Compaction.plan_script := [ Compaction.Skipped ];
  runner.Session_runner.admit_script := [ Ok (); Ok () ];
  runner.Session_runner.drain_script := [ ([], Session_runner.Succeeded) ];
  let _ = Runner_multistep.tui_submit t ~session_id:"s1" "steer me" in
  let _ = Runner_multistep.tui_queue t ~session_id:"s1" "queue me" in
  line
    ("admitlog "
    ^ String.concat ";"
        (List.rev_map
           (fun (sid, id, delivery, text) ->
             Printf.sprintf "%s|%s|%s|%s" (esc sid) (opt_esc id)
               (match delivery with
                | Session_runner.Steer -> "steer"
                | Session_runner.Queue -> "queue")
               (esc text))
           !(runner.Session_runner.admit_log)));
  (* acp stop reasons *)
  let acp_cases =
    [
      (Session_runner.Succeeded, None, None);
      (Session_runner.Succeeded, Some "length", None);
      (Session_runner.Succeeded, Some "content-filter", None);
      (Session_runner.Succeeded, None, Some "provider.content-filter");
      (Session_runner.Succeeded, None, Some "aborted");
      (Session_runner.Succeeded, Some "length", Some "aborted");
      (Session_runner.No_work, Some "stop", None);
      (Session_runner.Interrupted, None, None);
      (Session_runner.Declined, Some "length", None);
      (Session_runner.Failed (err "x"), None, None);
      (Session_runner.Busy, None, Some "aborted");
      (Session_runner.Failed (err "x"), Some "content-filter", None);
    ]
  in
  List.iteri
    (fun i (outcome, finish, error) ->
      line
        (Printf.sprintf "acp %d %s" i
           (Runner_multistep.acp_stop_reason outcome ?finish ?error ())))
    acp_cases;
  Compaction.plan_script := [ Compaction.Skipped ];
  runner.Session_runner.admit_script := [ Ok () ];
  runner.Session_runner.drain_script := [ ([], Session_runner.Interrupted) ];
  line
    ("acpprompt "
    ^ match Runner_multistep.acp_prompt t ~session_id:"s1" "hi" with
      | Ok (o, reason) -> outcome_canon o ^ "|" ^ reason
      | Error e -> "ERR " ^ esc e);
  (* interrupt/active/pending *)
  runner.Session_runner.active := [ "s1" ];
  runner.Session_runner.pending_counts := [ ("s1", 3) ];
  Runner_multistep.interrupt t "s1";
  line
    (Printf.sprintf "misc active=%s pending=%d interrupts=[%s]"
       (if Runner_multistep.is_active t "s1" then "1" else "0")
       (Runner_multistep.pending t "s1")
       (String.concat "," (List.rev_map esc !(runner.Session_runner.interrupt_log))))
