open Ocaml_opencode_lib

(* Ported unit tests, next core batch: session-remove.test.ts,
   bus-unpersisted.test.ts, plugin/identity.test.ts,
   plugin/session-list.test.ts, session-log.test.ts,
   plugin/permission-assert.test.ts (read-only plain text). *)

let check name condition =
  if not condition then failwith ("test_ut_core23: " ^ name)

let fields_of text =
  match Json.parse text with
  | Ok (Json.Array fields) -> fields
  | _ -> failwith "fields"

(* ---------- session-remove.test.ts ---------- *)

let () =
  let store = Session_store.create_store () in
  let parent = Session.create ~title:"parent" "ses_remove_parent" in
  let child =
    Session.create ~parentID:"ses_remove_parent" ~title:"child"
      "ses_remove_child"
  in
  ignore (Session_store.put store parent);
  ignore (Session_store.put store child);
  Session_environment.set Session_environment.global "ses_remove_parent"
    [ ("SESSION_ENV", "parent") ];
  Session_environment.set Session_environment.global "ses_remove_child"
    [ ("SESSION_ENV", "child") ];
  (* pending form the parent owns *)
  let deep = Session_deep.make_state () in
  let form =
    match
      Session_deep.form_create deep ~id:None
        ~session_id:"ses_remove_parent" ~title:"Answer before deletion"
        ~metadata:None
        ~fields:(fields_of {|[{"key":"answer","type":"string"}]|})
    with
    | Ok entry -> entry
    | Error _ -> failwith "form create"
  in
  check "form pending before remove"
    (List.map
       (fun (e : Session_deep.form_entry) -> e.form_id)
       (Session_deep.form_list deep ~session_id:"ses_remove_parent" ())
    = [ form.form_id ]);
  (* running job the parent owns *)
  let job_cancelled = ref false in
  let _job =
    Background_jobs.register ~session_id:"ses_remove_parent"
      ~kind:Background_jobs.Shell ~command:"sleep 60"
      ~cancel:(fun () -> job_cancelled := true) ()
  in
  (* transport close order: parent before children *)
  let closed = ref [] in
  Session_execution.on_deleted (fun id -> closed := !closed @ [ id ]);
  (* active drain: remove interrupts and awaits idle; the drain
     observes the interrupt flag and finishes *)
  check "drain begins" (Session_execution.begin_drain "ses_remove_parent");
  let drain =
    Thread.create
      (fun () ->
        while not (Session_execution.is_interrupted "ses_remove_parent") do
          Thread.delay 0.01
        done;
        Session_execution.finish_drain "ses_remove_parent")
      ()
  in
  (match Session_store.remove store "ses_remove_parent" with
   | Ok () -> ()
   | Error _ -> failwith "remove parent");
  Thread.join drain;
  check "sessions gone" (Session_store.list store ~limit:max_int () = []);
  check "closed parent then child"
    (!closed = [ "ses_remove_parent"; "ses_remove_child" ]);
  check "environments cleared"
    (Session_environment.get Session_environment.global "ses_remove_parent"
     = None
    && Session_environment.get Session_environment.global "ses_remove_child"
       = None);
  check "pending forms cleared"
    (Session_deep.form_list deep ~session_id:"ses_remove_parent" () = []);
  check "form terminal cancelled"
    (match Session_deep.form_get deep form.form_id with
     | Some entry ->
         Json.find "status" entry.state = Some (Json.String "cancelled")
     | None -> false);
  check "owned job cancelled" !job_cancelled;
  check "get parent fails"
    (Session_store.get store "ses_remove_parent" = None);
  check "get child fails" (Session_store.get store "ses_remove_child" = None);
  (* fails when the session does not exist *)
  (match Session_store.remove store "ses_missing" with
   | Error (Session_store.Not_found id) -> check "not found id" (id = "ses_missing")
   | Ok () -> failwith "remove missing should fail");
  (* idle interrupt is a no-op *)
  check "idle interrupt false"
    (not (Session_execution.interrupt "ses_remove_parent"))

(* ---------- bus-unpersisted.test.ts ---------- *)

let () =
  let encodes = ref 0 in
  let counted =
    Bus.durable ~type_:"test.counted" ~version:1 ~aggregate:"id"
      ~encode:(fun data ->
        incr encodes;
        data)
      ()
  in
  let bus = Bus.create () in
  let data text =
    Json.Object [ ("id", Json.String "counted"); ("text", Json.String text) ]
  in
  let first = Bus.publish bus counted (data "one") in
  ignore
    (Bus.publish_all bus [ (counted, data "two"); (counted, data "three") ]);
  check "first seq 0"
    (match first.Bus.durable with
     | Some envelope -> envelope.seq = 0
     | None -> false);
  check "payloads not encoded" (!encodes = 0);
  check "nothing stored" (Bus.stored bus = [])

(* ---------- plugin/identity.test.ts ---------- *)

let () =
  let identity name id =
    String.concat "\n"
      [ "# Your Model"; "- Name: " ^ name; "- Provider ID: test";
        "- Model ID: " ^ id ]
  in
  check "named identity block"
    (System_prompt.identity ~name:"Muse Spark" ~provider_id:"test"
       ~model_id:"meta/muse-spark-1.1"
    = identity "Muse Spark" "meta/muse-spark-1.1");
  check "fallback identity block"
    (System_prompt.identity ~name:"unknown-model" ~provider_id:"test"
       ~model_id:"unknown-model"
    = identity "unknown-model" "unknown-model")

(* ---------- plugin/session-list.test.ts ---------- *)

let () =
  let store = Session_store.create_store () in
  let put ?parentID ~title ~updated id =
    ignore
      (Session_store.put store
         (Session.create ?parentID ~title ~time_updated:(Int64.of_int updated)
            id))
  in
  put ~title:"match parent" ~updated:300 "ses_list_parent";
  put ~parentID:"ses_list_parent" ~title:"match child" ~updated:400
    "ses_list_child";
  put ~title:"match root" ~updated:200 "ses_list_root";
  put ~title:"different" ~updated:100 "ses_list_other";
  let roots =
    Session_store.list store ~parent:Session_store.Root ~search:"match"
      ~limit:max_int ()
    |> List.map Session.id
  in
  check "root search page" (roots = [ "ses_list_parent"; "ses_list_root" ]);
  let first =
    Session_store.list store ~parent:Session_store.Root ~search:"match"
      ~limit:1 ()
    |> List.map Session.id
  in
  check "first page" (first = [ "ses_list_parent" ]);
  (* cursor round-trip carries filter + anchor *)
  let cursor =
    Server_handlers.list_cursor_make
      {
        Server_handlers.search = Some "match";
        order = Some "desc";
        parent_id = Some None;
        archived = None;
        directory = None;
        project = None;
        subpath = None;
        anchor_id = "ses_list_parent";
        anchor_time = 300.;
        anchor_direction = "next";
      }
  in
  (match Server_handlers.list_cursor_parse cursor with
   | Ok parsed ->
       check "cursor anchor" (parsed.anchor_id = "ses_list_parent");
       check "cursor search" (parsed.search = Some "match");
       check "cursor parent null" (parsed.parent_id = Some None)
   | Error _ -> failwith "cursor parse");
  check "invalid cursor rejected"
    (match Server_handlers.list_cursor_parse "invalid" with
     | Error _ -> true
     | Ok _ -> false)

(* ---------- session-log.test.ts ---------- *)

let () =
  check "synced frame with seq"
    (Server_handlers.session_log_synced_frame "ses_log" (Some 1)
    = "data: {\"type\":\"log.synced\",\"aggregateID\":\"ses_log\",\"seq\":1}\n\n");
  check "bare synced frame"
    (Server_handlers.session_log_synced_frame "ses_empty_log" None
    = "data: {\"type\":\"log.synced\",\"aggregateID\":\"ses_empty_log\"}\n\n");
  let events, watermark =
    Server_handlers.session_log_replay "ses_no_such_log" (-1)
  in
  check "empty replay" (events = [] && watermark = None)

(* ---------- plugin/permission-assert.test.ts ---------- *)

let () =
  let blocked : Permission.blocked =
    {
      rules = [];
      permission = "blocked";
      resources = [ "*" ];
      reason = None;
    }
  in
  check "blocked message"
    (Permission.error_message (Permission.Blocked blocked)
    = "Permission denied: blocked");
  check "corrected message"
    (Permission.error_message (Permission.Corrected "Use staging")
    = "Use staging");
  check "declined message"
    (Permission.error_message Permission.Declined = "Permission declined");
  (* assert decision: deny rule blocks, allow rule passes *)
  let request action : Permission.request =
    {
      id = "per_test";
      session_id = "ses_plugin_permission";
      action;
      resources = [ "prod" ];
      save = Some [ "*" ];
      source = None;
      message = None;
      required = false;
      metadata = [];
      metadata_json = None;
      tool_name = None;
      tool_input = None;
      scope = None;
      files = None;
    }
  in
  let policy =
    Permission.from_rules
      [ [
        { Permission.action = "deploy"; resource = "*"; effect = Allow };
        { Permission.action = "blocked"; resource = "*"; effect = Deny };
      ] ]
  in
  check "deploy allowed"
    (Permission.decide ~policy ~saved:[] (request "deploy")
    = Permission.Allowed);
  (match Permission.decide ~policy ~saved:[] (request "blocked") with
   | Permission.Denied denied ->
       check "blocked denied message"
         (Permission.blocked_message denied = "Permission denied: blocked")
   | _ -> failwith "blocked should deny")

let () = print_endline "test_ut_core23 ok"
