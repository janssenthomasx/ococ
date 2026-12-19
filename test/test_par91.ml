(* par91: codemode/subagent experimental.job.updated + job.list.
   Original: schema/job.ts (five Job.Kind, Event.Updated info),
   core job.ts (publish on background start / move to background /
   settle / cancel), core job/list.ts (listed shapes; codemode
   title "Code Mode script", subagent title = description).
   Before par91 only shell/image/video published and job.list
   returned only those kinds. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par91: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let events : Codemode_exec.job_event list ref = ref []
let events_mutex = Mutex.create ()

let record event =
  Mutex.lock events_mutex;
  events := event :: !events;
  Mutex.unlock events_mutex

let statuses_for id =
  Mutex.lock events_mutex;
  let mine =
    List.filter (fun (e : Codemode_exec.job_event) -> e.id = id) !events
    |> List.rev
    |> List.map (fun (e : Codemode_exec.job_event) -> e.status)
  in
  Mutex.unlock events_mutex;
  mine

let wait_statuses id expected =
  let deadline = Unix.gettimeofday () +. 10. in
  let rec loop () =
    if statuses_for id = expected then ()
    else if Unix.gettimeofday () > deadline then
      failwith
        (Printf.sprintf "par91: events for %s = [%s], want [%s]" id
           (String.concat "," (statuses_for id))
           (String.concat "," expected))
    else begin
      Thread.delay 0.02;
      loop ()
    end
  in
  loop ()

let handler =
  {
    Codemode_exec.call_tool = (fun _ _ -> Ok Message.Null);
    agents = None;
  }

let call state method_ path =
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\n\r\n" method_
           path)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler:(Server_gap.handler state) request

let () =
  Codemode_exec.set_updated_handler record;
  let host = Codemode_exec.spawn ~entries:[] ~handler () in
  let full_mode = { Codemode.plain_mode with full = true } in
  (* background start publishes running, settle publishes completed *)
  let job_id =
    match
      Codemode_exec.execute_tool host ~session_id:"ses_par91"
        ~mode:full_mode
        (Message.Object
           [
             ("code", Message.String "let x = 9 in return x");
             ("background", Message.Bool true);
           ])
    with
    | Ok (_, Some job_id, _) -> job_id
    | _ -> failwith "par91: background execute"
  in
  wait_statuses job_id [ "running"; "completed" ];
  (* listed shape: kind/title/sessionID/time.completed *)
  let listed =
    Codemode_exec.all_job_snapshots ()
    |> List.find_opt (fun (j : Codemode_exec.job_snapshot) -> j.id = job_id)
  in
  check "background job listed" (Option.is_some listed);
  let json =
    Server_gap.codemode_job_json ~id:job_id ~session_id:"ses_par91"
      ~status:"completed" ~started_at:1.0 ~completed_at:(Some 2.0)
  in
  let text = Json.to_string json in
  check "codemode kind" (contains text "\"kind\":\"codemode\"");
  check "codemode title" (contains text "\"title\":\"Code Mode script\"");
  check "codemode session" (contains text "\"sessionID\":\"ses_par91\"");
  check "codemode completed time" (contains text "\"completed\":2000");
  (* job.list merges codemode + subagent (extra hook) and filters *)
  Server_gap.extra_job_items :=
    (fun () ->
      [
        Json.Object
          [
            ("kind", Json.String "subagent");
            ("id", Json.String "ses_child_par91");
            ("sessionID", Json.String "ses_par91");
            ("status", Json.String "running");
            ("title", Json.String "explore");
            ("childSessionID", Json.String "ses_child_par91");
            ("agent", Json.String "explore");
            ("description", Json.String "explore");
          ];
      ]);
  let dir = Filename.temp_file "par91" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let state = Server_gap.make_state ~directory:dir () in
  let response = call state "GET" "/api/experimental/job?kind=codemode" in
  check "job.list codemode 200" (response.status = 200);
  check "job.list codemode has job" (contains response.body job_id);
  check "job.list codemode excludes subagent"
    (not (contains response.body "ses_child_par91"));
  let response = call state "GET" "/api/experimental/job?kind=subagent" in
  check "job.list subagent has child"
    (contains response.body "ses_child_par91");
  check "job.list subagent excludes codemode"
    (not (contains response.body job_id));
  let response =
    call state "GET" "/api/experimental/job?sessionID=ses_par91"
  in
  check "job.list session filter keeps both"
    (contains response.body job_id
    && contains response.body "ses_child_par91");
  (* job.cancel reaches the codemode registry and publishes cancelled *)
  let slow_id =
    match
      Codemode_exec.execute_tool host ~session_id:"ses_par91"
        ~mode:full_mode
        (Message.Object
           [
             ( "code",
               Message.String
                 "let rec spin n = if n = 0 then 0 else spin (n - 1) in \
                  return spin 200000000" );
             ("background", Message.Bool true);
           ])
    with
    | Ok (_, Some job_id, _) -> job_id
    | _ -> failwith "par91: slow background execute"
  in
  wait_statuses slow_id [ "running" ];
  let response =
    call state "POST" ("/api/experimental/job/" ^ slow_id ^ "/cancel")
  in
  check "job.cancel 204" (response.status = 204);
  wait_statuses slow_id [ "running"; "cancelled" ];
  check "cancelled status in registry"
    (Codemode_exec.job_status slow_id = Some "cancelled");
  Server_gap.extra_job_items := (fun () -> []);
  Codemode_exec.shutdown host;
  print_endline "test_par91 ok"
