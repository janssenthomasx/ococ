open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("test_ut_core18: " ^ name)

let loc directory = { Session.directory; workspaceID = None }

(* ---------- session-archive.test.ts ---------- *)
let () =
  let store = Session_store.create_store () in
  let created =
    match Session_store.create store ~location:(loc "/project") () with
    | Ok s -> s
    | Error _ -> failwith "create"
  in
  check "archive initially none" (created.Session.time_archived = None);
  ignore (Session_store.archive store created.Session.id);
  let stamp = created.Session.time_archived in
  check "archived stamp" (stamp <> None);
  ignore (Session_store.archive store created.Session.id);
  check "archive idempotent stamp" (created.Session.time_archived = stamp);
  ignore (Session_store.unarchive store created.Session.id);
  ignore (Session_store.unarchive store created.Session.id);
  check "unarchived" (created.Session.time_archived = None);
  (* filter by archive state *)
  let active =
    match Session_store.create store ~location:(loc "/project") () with
    | Ok s -> s
    | Error _ -> failwith "create active"
  in
  ignore (Session_store.archive store created.Session.id);
  let ids archived =
    Session_store.list store ?archived ~limit:50 ()
    |> List.map (fun s -> s.Session.id)
    |> List.sort String.compare
  in
  check "list all"
    (ids None
    = List.sort String.compare [ active.Session.id; created.Session.id ]);
  check "list active" (ids (Some false) = [ active.Session.id ]);
  check "list archived" (ids (Some true) = [ created.Session.id ]);
  check "archive unknown"
    (Session_store.archive store "ses_missing_archive"
    = Error (Session_store.Not_found "ses_missing_archive"));
  check "unarchive unknown"
    (Session_store.unarchive store "ses_missing_archive"
    = Error (Session_store.Not_found "ses_missing_archive"))

(* ---------- session-list.test.ts ---------- *)
let () =
  let store = Session_store.create_store () in
  List.iter
    (fun title ->
      ignore
        (Session_store.create store ~location:(loc "/project") ~title ()))
    [ "match one"; "match two"; "match three" ];
  ignore
    (Session_store.create store ~location:(loc "/project") ~title:"different"
       ());
  ignore
    (Session_store.create store ~location:(loc "/other")
       ~title:"match elsewhere" ());
  let filtered =
    Session_store.list store ~order:Session_store.Asc ~directory:"/project"
      ~search:"match" ~limit:50 ()
  in
  check "list filter count" (List.length filtered = 3);
  check "list search case-insensitive"
    (List.length
       (Session_store.list store ~search:"MATCH" ~limit:50 ())
     = 4);
  (* default limit 50 *)
  let store2 = Session_store.create_store () in
  for _ = 1 to 51 do
    ignore (Session_store.create store2 ~location:(loc "/project") ())
  done;
  check "list default limit 50"
    (List.length (Session_store.list store2 ()) = 50)

(* ---------- state-group nested read + batch ---------- *)
let () =
  let fail = ref false in
  let grouped = State_group.group (fun _ _ -> ()) in
  let inner =
    State_group.create_domain ~name:"inner" ~initial:(fun () -> ref 0)
      ~notify:(fun () -> ())
  in
  let outer =
    State_group.create_domain ~name:"outer" ~initial:(fun () -> ref 0)
      ~notify:(fun () -> ())
  in
  ignore
    (State_group.transform_grouped grouped outer (fun v -> v := !v + 10));
  ignore
    (State_group.transform_grouped grouped inner (fun v ->
         v := 5;
         if !fail then failwith "inner failed"));
  ignore
    (State_group.transform_plain outer (fun v ->
         v := !v + !(State_group.get inner) + 1));
  check "nested before" (!(State_group.get outer) = 16);
  fail := true;
  State_group.batch (fun () ->
      State_group.reload_grouped grouped inner;
      State_group.reload_grouped grouped outer;
      check "nested outer restarted" (!(State_group.get outer) = 1);
      check "nested inner cleared" (!(State_group.get inner) = 0))

(* ---------- session-view wiring on Session.t ---------- *)
let () =
  let session = Session.create "ses_view" in
  session.Session.time_idle <- Some 100L;
  let updated = session.Session.time_updated in
  Session_view.apply_view session ~idle:100L;
  check "view copies idle" (session.Session.time_viewed = Some 100L);
  check "view leaves updated" (session.Session.time_updated = updated);
  Session_view.apply_view session ~idle:50L;
  check "view stale no regress" (session.Session.time_viewed = Some 100L);
  Session_view.apply_view session ~idle:200L;
  check "view future ignored" (session.Session.time_viewed = Some 100L);
  Session_view.apply_execution session ~now:300L ~outcome:"interrupted"
    ~reason:"shutdown";
  check "shutdown keeps idle" (session.Session.time_idle = Some 100L);
  Session_view.apply_execution session ~now:300L ~outcome:"succeeded"
    ~reason:"";
  check "succeeded sets idle+outcome"
    (session.Session.time_idle = Some 300L
    && session.Session.outcome = Some "succeeded")

let () = print_endline "test_ut_core18 ok"
