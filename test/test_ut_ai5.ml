(* Ported from opencode packages/ai/test (read as text only):
   generation.test.ts (all 11 cases) and adapter.test.ts (all 5
   cases). Effect fibers/TestClock become Generation's virtual
   clock and interruption instant; the HTTP layer becomes the
   adapter pipeline's send function. *)

open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("FAIL: " ^ name)

let contains haystack needle =
  let len = String.length needle in
  let rec go i =
    i + len <= String.length haystack
    && (String.sub haystack i len = needle || go (i + 1))
  in
  go 0

module G = Generation

let job_failed =
  G.make_error ~tag:"InvalidOutput" ~message:"Generation ended failed" ()

(* scriptedRoute: status advances through [statuses] on every poll;
   the first poll observes statuses[0]. *)
let scripted_route statuses result =
  let polls = ref 0 in
  let status_of count =
    let current =
      List.nth statuses
        (min (max (count - 1) 0) (List.length statuses - 1))
    in
    match current with
    | "failed" -> G.Failed job_failed
    | "completed" -> G.Completed
    | "cancelled" -> G.Cancelled
    | "expired" -> G.Expired
    | _ ->
        G.Running
          (G.running
             ~progress:(float_of_int count /. float_of_int (List.length statuses))
             ())
  in
  let route : string G.route =
    {
      status =
        (fun () ->
          incr polls;
          G.Ready (status_of !polls));
      result =
        (fun () ->
          G.Ready
            (match status_of !polls with
             | G.Completed -> Ok result
             | G.Failed error -> Error error
             | current ->
                 Error
                   (G.make_error ~tag:"InvalidOutput"
                      ~message:
                        ("Generation ended " ^ G.status_name current)
                      ())));
      cancel = None;
    }
  in
  (route, polls)

let running_status = G.Running (G.running ())

let polling interval timeout =
  match G.polling ?interval ?timeout () with
  | Ok polling -> polling
  | Error error -> failwith error.message

(* generation polling: polls running -> completed, 3 polls. *)
let () =
  let route, polls = scripted_route [ "running"; "running"; "completed" ] "done" in
  (match
     G.wait
       ~poll:(polling (Some "1 second") None)
       { G.id = "gen_1"; status = running_status; route }
   with
   | G.Done "done" -> ()
   | _ -> check "polls to completed" false);
  check "three polls" (!polls = 3)

(* Already finished at submission: result without polling. *)
let () =
  let route, polls = scripted_route [ "completed" ] "done" in
  polls := 1;
  (match G.wait { G.id = "gen_1"; status = G.Completed; route } with
   | G.Done "done" -> ()
   | _ -> check "finished result" false);
  check "no extra poll" (!polls = 1)

(* Never finishes: Timeout reason, timeoutMs, id in message; a
   sub-millisecond timeout rounds timeoutMs up to 1, scope poll,
   not retryable. *)
let () =
  let route, polls = scripted_route [ "running" ] "never" in
  let started = { G.id = "gen_1"; status = running_status; route } in
  (match
     G.wait ~poll:(polling (Some "1 second") (Some "5 seconds")) started
   with
   | G.Failed_with error ->
       check "timeout tag" (error.tag = "Timeout");
       check "timeoutMs" (error.timeout_ms = Some 5000);
       check "timeout message id" (contains error.message "gen_1")
   | _ -> check "timeout fails" false);
  check "polled more than once" (!polls > 1);
  match
    G.wait ~poll:(polling (Some "1 second") (Some "500 micros")) started
  with
  | G.Failed_with error ->
      check "sub-milli timeout"
        (error.tag = "Timeout" && error.scope = Some "poll"
        && error.timeout_ms = Some 1 && not error.retryable)
  | _ -> check "sub-milli timeout fails" false

(* Event stream fails at the deadline even when a poll hangs. *)
let () =
  let route : string G.route =
    {
      status = (fun () -> G.Hang);
      result = (fun () -> G.Ready (Ok "never"));
      cancel = None;
    }
  in
  match
    G.result_events
      ~poll:(polling (Some "1 second") (Some "5 seconds"))
      { G.id = "gen_1"; status = running_status; route }
      (fun result -> [ result ])
  with
  | _, G.Failed_with error -> check "hanging poll timeout" (error.tag = "Timeout")
  | _ -> check "hanging poll fails" false

(* Interval longer than timeout: deadline wins, exactly one poll. *)
let () =
  let route, polls = scripted_route [ "running" ] "never" in
  (match
     G.result_events
       ~poll:(polling (Some "30 seconds") (Some "10 seconds"))
       { G.id = "gen_1"; status = running_status; route }
       (fun result -> [ result ])
   with
   | _, G.Failed_with error ->
       check "long interval timeout" (error.tag = "Timeout")
   | _ -> check "long interval fails" false);
  check "one poll only" (!polls = 1)

(* Failed generation surfaces the route failure body. *)
let () =
  let route, _ = scripted_route [ "running"; "failed" ] "unused" in
  match
    G.wait
      ~poll:(polling (Some "1 second") None)
      { G.id = "gen_1"; status = running_status; route }
  with
  | G.Failed_with error ->
      check "failed tag" (error.tag = "InvalidOutput");
      check "failed message" (contains error.message "Generation ended failed")
  | _ -> check "failed surfaces" false

(* Progress event per running poll, then the expanded result. *)
let () =
  let route, _ =
    scripted_route [ "running"; "running"; "completed" ] "done"
  in
  match
    G.result_events
      ~poll:(polling (Some "1 second") None)
      { G.id = "gen_1"; status = running_status; route }
      (fun result -> [ result ])
  with
  | observations, G.Done [ "done" ] ->
      check "progress events"
        (List.map
           (fun (observation : G.observation) ->
             (observation.id, observation.progress))
           observations
        = [ ("gen_1", Some (1. /. 3.)); ("gen_1", Some (2. /. 3.)) ]);
      check "progress json type"
        (Json.find "type" (G.observation_json (List.hd observations))
        = Some (Json.String "generation-progress"))
  | _ -> check "progress stream" false

(* Interrupt during polling cancels the upstream job once. *)
let () =
  let cancelled = ref 0 in
  let route : string G.route =
    {
      status = (fun () -> G.Ready running_status);
      result = (fun () -> G.Ready (Ok "unused"));
      cancel =
        Some
          (fun () ->
            incr cancelled;
            G.Ready (Ok ()));
    }
  in
  (match
     G.wait
       ~poll:(polling (Some "10 seconds") None)
       ~interrupt_at_ms:1000.
       { G.id = "gen_1"; status = running_status; route }
   with
   | G.Interrupted -> ()
   | _ -> check "interrupt outcome" false);
  check "cancelled once" (!cancelled = 1)

(* A failing or hung cancel does not mask interruption (hung cancel
   is bounded by the 5 second cancel timeout). *)
let () =
  let failing : string G.route =
    {
      status = (fun () -> G.Ready running_status);
      result = (fun () -> G.Ready (Ok "unused"));
      cancel =
        Some
          (fun () ->
            G.Ready
              (Error
                 (G.make_error ~tag:"Provider" ~message:"boom"
                    ~problem:"internal" ())));
    }
  in
  check "failing cancel still interrupts"
    (G.wait
       ~poll:(polling (Some "10 seconds") None)
       ~interrupt_at_ms:1000.
       { G.id = "gen_fail"; status = running_status; route = failing }
    = G.Interrupted);
  let hanging : string G.route =
    { failing with cancel = Some (fun () -> G.Hang) }
  in
  check "hung cancel still interrupts"
    (G.wait
       ~poll:(polling (Some "10 seconds") None)
       ~interrupt_at_ms:1000.
       { G.id = "gen_hang"; status = running_status; route = hanging }
    = G.Interrupted)

(* No cancel when interrupted after reaching a terminal status. *)
let () =
  let cancelled = ref 0 in
  let route : string G.route =
    {
      status = (fun () -> G.Ready G.Completed);
      result = (fun () -> G.Hang);
      cancel =
        Some
          (fun () ->
            incr cancelled;
            G.Ready (Ok ()));
    }
  in
  check "terminal interrupt"
    (G.wait
       ~poll:(polling (Some "1 second") None)
       ~interrupt_at_ms:500.
       { G.id = "gen_done"; status = running_status; route }
    = G.Interrupted);
  check "no cancel after terminal" (!cancelled = 0)

(* resultEvents closed early or interrupted while running cancels;
   a poll timeout does not send a spurious cancel. *)
let () =
  let cancelled = ref 0 in
  let route : string G.route =
    {
      status =
        (fun () -> G.Ready (G.Running (G.running ~progress:0.25 ())));
      result = (fun () -> G.Ready (Ok "unused"));
      cancel =
        Some
          (fun () ->
            incr cancelled;
            G.Ready (Ok ()));
    }
  in
  (match
     G.result_events
       ~poll:(polling (Some "10 seconds") None)
       ~take:1
       { G.id = "gen_stream"; status = running_status; route }
       (fun result -> [ result ])
   with
   | [ observation ], G.Interrupted ->
       check "early close progress"
         (observation.id = "gen_stream"
         && observation.progress = Some 0.25)
   | _ -> check "early close" false);
  check "early close cancels" (!cancelled = 1);
  (match
     G.result_events
       ~poll:(polling (Some "10 seconds") None)
       ~interrupt_at_ms:1000.
       { G.id = "gen_stream_int"; status = running_status; route }
       (fun result -> [ result ])
   with
   | _, G.Interrupted -> ()
   | _ -> check "stream interrupt" false);
  check "stream interrupt cancels" (!cancelled = 2);
  (match
     G.result_events
       ~poll:(polling (Some "10 seconds") (Some "5 seconds"))
       { G.id = "gen_stream_to"; status = running_status; route }
       (fun result -> [ result ])
   with
   | _, G.Failed_with error ->
       check "stream timeout" (error.tag = "Timeout")
   | _ -> check "stream timeout fails" false);
  check "timeout does not cancel" (!cancelled = 2)

(* polling defaults and invalid duration wording. *)
let () =
  check "polling defaults"
    (G.default_polling.interval_ms = 5000.
    && G.default_polling.timeout_ms = 600_000.);
  match G.polling ~interval:"soon" () with
  | Error error ->
      check "invalid duration"
        (error.tag = "InvalidRequest"
        && error.message = "poll.interval is not a valid duration: soon")
  | Ok _ -> check "invalid duration fails" false

(* ---------- adapter.test.ts ---------- *)

module A = Ai_core.Route_adapter

type fake_body = { body : string }
type fake_event = Text_event of string | Finish_event

let fake_protocol : (fake_body, fake_event, unit) A.protocol =
  {
    id = "fake";
    body_from =
      (fun messages tools ->
        {
          body =
            String.concat "\n"
              (List.concat_map
                 (fun (message : A.message) ->
                   List.filter_map
                     (function A.Text text -> Some text | A.Other _ -> None)
                     message.content)
                 messages
              @ List.map
                  (fun (tool : A.tool) ->
                    "tool:" ^ tool.name ^ ":" ^ tool.description)
                  tools);
        });
    body_json =
      (fun fake -> Json.Object [ ("body", Json.String fake.body) ]);
    frame =
      (fun bytes ->
        match Json.parse bytes with
        | Ok (Json.Array items) ->
            List.filter_map
              (fun item ->
                match (Json.find "type" item, Json.find "text" item) with
                | Some (Json.String "text"), Some (Json.String text) ->
                    Some (Text_event text)
                | Some (Json.String "finish"), _ -> Some Finish_event
                | _ -> None)
              items
        | _ -> []);
    initial = (fun () -> ());
    step =
      (fun () event ->
        ( (),
          [
            (match event with
             | Finish_event ->
                 Turn.Finish
                   {
                     finish =
                       { Turn.reason = Turn.Stop; detail = None; raw = None };
                     usage = None;
                     native = None;
                   }
             | Text_event text ->
                 Turn.Text_delta { id = "text-0"; text; native = None });
          ] ));
  }

let fake_api name =
  A.with_base_url
    (A.http ~name ~kind:"language" ~protocol:fake_protocol ~path:"/chat")
    "https://fake.local"

let fake_request api =
  A.request
    ~model:{ A.id = "fake-model"; provider = "fake-provider"; api }
    ~prompt:"hello"

let echo_send ~url:_ ~body =
  Json.to_string
    (Json.Array
       [
         Json.Object
           [
             ("type", Json.String "text");
             ("text", Json.String ("echo:" ^ body));
           ];
         Json.Object
           [ ("type", Json.String "finish"); ("reason", Json.String "stop") ];
       ])

(* Stream and generate use the route pipeline; the folded stream
   and generate agree. *)
let () =
  let request = fake_request (fake_api "fake") in
  let events =
    match A.stream ~send:echo_send request with
    | Ok events -> events
    | Error error -> failwith error.message
  in
  check "event types"
    (List.map Turn.event_type events = [ "text-delta"; "finish" ]);
  let reduced =
    match Turn.complete (Turn.fold events) with
    | Ok response -> response
    | Error message -> failwith message
  in
  let response =
    match A.generate ~send:echo_send request with
    | Ok response -> response
    | Error error -> failwith error.message
  in
  check "generate content equals reduced" (response.content = reduced.content);
  check "generate usage equals reduced" (response.usage = reduced.usage);
  check "generate finish equals reduced" (response.finish = reduced.finish);
  check "echo content"
    (match response.content with
     | [ Message.Text { text; _ } ] -> text = {|echo:{"body":"hello"}|}
     | _ -> false)

(* Unterminated normalized stream: Provider incomplete-stream. *)
let () =
  let send ~url:_ ~body:_ =
    Json.to_string
      (Json.Array
         [
           Json.Object
             [ ("type", Json.String "text"); ("text", Json.String "partial") ];
         ])
  in
  match A.stream ~send (fake_request (fake_api "fake")) with
  | Error error ->
      check "incomplete stream"
        (error.tag = "Provider"
        && error.problem = Some "incomplete-stream"
        && contains error.message "The provider response ended unexpectedly.")
  | Ok _ -> check "unterminated fails" false

(* Routes are selected by the model route value. *)
let () =
  match A.compile (fake_request (fake_api "gemini-fake")) with
  | Ok prepared -> check "route by value" (prepared.api = "gemini-fake")
  | Error error -> failwith error.message

(* Models are built from configured routes. *)
let () =
  let model : (fake_body, fake_event, unit) A.model =
    { id = "fake-model"; provider = "fake-provider"; api = fake_api "fake" }
  in
  check "model provider" (model.provider = "fake-provider")

(* Duplicate route ids are not registered globally: the duplicate
   compiles with its own protocol body. *)
let () =
  let duplicate_protocol =
    {
      fake_protocol with
      body_from = (fun _ _ -> { body = "late-default" });
    }
  in
  let duplicate =
    A.with_base_url
      (A.http ~name:"fake" ~kind:"language" ~protocol:duplicate_protocol
         ~path:"/chat")
      "https://fake.local"
  in
  match A.compile (fake_request duplicate) with
  | Ok prepared ->
      check "duplicate route body" (prepared.body = { body = "late-default" })
  | Error error -> failwith error.message

let () = print_endline "test_ut_ai5 ok"
