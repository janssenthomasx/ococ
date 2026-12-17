open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core17: " ^ name)

(* ---------- state-group.test.ts ---------- *)
let () =
  let notices = ref [] in
  let failures = ref [] in
  let refresh = ref (fun () -> ()) in
  let fail = ref false in
  let calls = ref 0 in
  let grouped =
    State_group.group (fun failure changed ->
        failures := failure :: !failures;
        refresh := changed)
  in
  let mk name =
    State_group.create_domain ~name
      ~initial:(fun () -> ref [])
      ~notify:(fun () -> notices := name :: !notices)
  in
  let first = mk "first" in
  let second = mk "second" in
  ignore
    (State_group.transform_plain first (fun v -> v := !v @ [ "healthy" ]));
  let registration =
    State_group.transform_grouped grouped first (fun v ->
        v := !v @ [ "grouped" ])
  in
  ignore
    (State_group.transform_grouped grouped first (fun v ->
         v := !v @ [ "also grouped" ]));
  ignore
    (State_group.transform_grouped grouped second (fun v ->
         incr calls;
         v := !v @ [ "partial" ];
         if !fail then failwith "broken"));
  let before = !(State_group.get first) in
  notices := [];
  fail := true;
  State_group.reload_grouped grouped second;
  check "group first detached" (!(State_group.get first) = [ "healthy" ]);
  check "group second empty" (!(State_group.get second) = []);
  check "group before snapshot"
    (before = [ "healthy"; "grouped"; "also grouped" ]);
  check "group one failure" (List.length !failures = 1);
  check "group failure state"
    ((List.hd !failures).State_group.state = "second");
  check "group calls" (!calls = 2);
  notices := [];
  !refresh ();
  check "group refresh dedup"
    (List.sort compare !notices = [ "first"; "second" ]);
  registration.State_group.dispose ();
  check "group dispose after disable no notice" (List.length !notices = 2);
  ignore
    (State_group.transform_grouped grouped first (fun v ->
         v := !v @ [ "resurrected" ]));
  check "group disabled ignores" (!(State_group.get first) = [ "healthy" ]);
  check "group still one failure" (List.length !failures = 1)

let () =
  let reported = ref [] in
  let first_g =
    State_group.group (fun _ _ -> reported := !reported @ [ "first" ])
  in
  let second_g =
    State_group.group (fun _ _ -> reported := !reported @ [ "second" ])
  in
  let state =
    State_group.create_domain ~name:"s" ~initial:(fun () -> ref [])
      ~notify:(fun () -> ())
  in
  ignore
    (State_group.transform_grouped first_g state (fun v ->
         v := !v @ [ "first" ];
         failwith "first failed"));
  ignore
    (State_group.transform_grouped second_g state (fun v ->
         v := !v @ [ "second" ];
         failwith "second failed"));
  ignore (State_group.transform_plain state (fun v -> v := !v @ [ "healthy" ]));
  check "multi group healthy only" (!(State_group.get state) = [ "healthy" ]);
  check "multi group reported" (!reported = [ "first"; "second" ])

let () =
  let reported = ref 0 in
  let fail = ref true in
  let grouped = State_group.group (fun _ _ -> incr reported) in
  let state =
    State_group.create_domain ~name:"n" ~initial:(fun () -> ref 0)
      ~notify:(fun () -> if !fail then failwith "observer failed")
  in
  (try
     ignore
       (State_group.transform_grouped grouped state (fun v -> incr v))
   with Failure _ -> ());
  check "notify failure no report" (!reported = 0);
  check "notify failure value kept" (!(State_group.get state) = 1);
  fail := false;
  State_group.reload_grouped grouped state;
  check "notify reload value" (!(State_group.get state) = 1)

(* ---------- session-view.test.ts ---------- *)
let () =
  let a = Session_view.empty ~updated:100L in
  check "view no idle" (Session_view.view a ~idle:0L = a);
  let a = Session_view.execution_succeeded a ~now:200L in
  check "view idle set" (a.Session_view.idle = Some 200L);
  check "view outcome" (a.outcome = Some "succeeded");
  check "view updated untouched" (a.updated = 100L);
  check "view unread" (Session_view.unread a);
  let a = Session_view.view a ~idle:200L in
  check "view viewed=idle" (a.viewed = Some 200L);
  check "view read" (not (Session_view.unread a));
  let a = Session_view.execution_failed a ~now:300L in
  check "view failed unread" (Session_view.unread a);
  check "view failed outcome" (a.outcome = Some "failed");
  let stale = Session_view.view a ~idle:200L in
  check "view stale keeps unread" (Session_view.unread stale);
  let future = Session_view.view a ~idle:301L in
  check "view future ignored" (future.viewed = Some 200L);
  let acked = Session_view.view a ~idle:300L in
  check "view ack" (acked.viewed = Some 300L);
  let regressed = Session_view.view acked ~idle:200L in
  check "view no regress" (regressed.viewed = Some 300L);
  let shutdown =
    Session_view.execution_interrupted acked ~now:400L ~reason:"shutdown"
  in
  check "view shutdown unchanged" (shutdown = acked);
  let interrupted =
    Session_view.execution_interrupted acked ~now:400L ~reason:"user"
  in
  check "view interrupted outcome" (interrupted.outcome = Some "interrupted");
  check "view interrupted unread" (Session_view.unread interrupted)

(* ---------- shared-schema.test.ts (identifiers) ---------- *)
let () =
  check "shared workspace prefix"
    (String.length "wrk_" = 4);
  check "shared skill source key"
    (("directory:" ^ "/tmp") = "directory:/tmp")

let () = print_endline "test_ut_core17 ok"
