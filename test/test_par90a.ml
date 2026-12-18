(* par90a (security review 2026-12-19, item 1): Always approvals
   are bound to the project they were granted in.

   Original: the Permission service is a per-location node
   (packages/core/src/permission.ts), saved approvals load/add by
   location.project.id (permission/saved.ts, sql.ts project_id),
   and the pending set the Always cascade re-evaluates lives in
   that location instance. Our pending registry is process-global,
   so requests carry an internal project scope and the cascade
   only settles same-session or same-scope asks; the serve
   permission-create route only applies saved rows of its own
   location project (legacy rows without projectID fail closed;
   DB rows always carry project_id and keep working in-project). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par90a: " ^ name)

let req ?scope id session_id =
  Permission.make_request ~id ~session_id ~action:"read"
    ~resources:[ "src/a.ml" ] ~save:[ "src/*" ] ?scope ()

let pending id = Permission.find_pending id <> None

let () =
  (* --- resolve_pending cascade: same scope, other session --- *)
  check "register a1"
    (Permission.register_pending (req ~scope:"prj_a" "per_90a1" "ses_1"));
  check "register a2"
    (Permission.register_pending (req ~scope:"prj_a" "per_90a2" "ses_2"));
  check "resolve always a1"
    (Permission.resolve_pending ~request_id:"per_90a1"
       ~reply:Permission.Always ());
  check "same project cascade settles" (not (pending "per_90a2"));

  (* --- cross project: not settled, stays answerable --- *)
  check "register b1"
    (Permission.register_pending (req ~scope:"prj_a" "per_90b1" "ses_1"));
  check "register b2"
    (Permission.register_pending (req ~scope:"prj_b" "per_90b2" "ses_2"));
  check "resolve always b1"
    (Permission.resolve_pending ~request_id:"per_90b1"
       ~reply:Permission.Always ());
  check "cross project not settled" (pending "per_90b2");
  check "cross project still answerable"
    (Permission.resolve_pending ~request_id:"per_90b2"
       ~reply:Permission.Once ());

  (* --- unscoped legacy asks: same session cascades, other
         sessions fail closed --- *)
  check "register c1" (Permission.register_pending (req "per_90c1" "ses_1"));
  check "register c2" (Permission.register_pending (req "per_90c2" "ses_1"));
  check "register c3" (Permission.register_pending (req "per_90c3" "ses_2"));
  check "resolve always c1"
    (Permission.resolve_pending ~request_id:"per_90c1"
       ~reply:Permission.Always ());
  check "same session cascade settles" (not (pending "per_90c2"));
  check "unscoped other session not settled" (pending "per_90c3");
  Permission.remove_pending "per_90c3";

  (* same session, different scopes (session moved): no cascade *)
  check "register c4"
    (Permission.register_pending (req ~scope:"prj_a" "per_90c4" "ses_1"));
  check "register c5"
    (Permission.register_pending (req ~scope:"prj_b" "per_90c5" "ses_1"));
  check "resolve always c4"
    (Permission.resolve_pending ~request_id:"per_90c4"
       ~reply:Permission.Always ());
  check "moved session cross scope not settled" (pending "per_90c5");
  Permission.remove_pending "per_90c5";

  (* scoped answer does not settle unscoped other-session ask *)
  check "register d1"
    (Permission.register_pending (req ~scope:"prj_a" "per_90d1" "ses_1"));
  check "register d2" (Permission.register_pending (req "per_90d2" "ses_2"));
  check "resolve always d1"
    (Permission.resolve_pending ~request_id:"per_90d1"
       ~reply:Permission.Always ());
  check "unscoped ask not settled by scoped always" (pending "per_90d2");
  Permission.remove_pending "per_90d2";

  (* --- store reply cascade obeys the same scope rule --- *)
  let store = Permission.create_store ~policy:(Permission.from_rules [ [] ]) in
  ignore (Permission.ask store (req ~scope:"prj_a" "per_90e1" "ses_1"));
  ignore (Permission.ask store (req ~scope:"prj_b" "per_90e2" "ses_2"));
  ignore (Permission.ask store (req ~scope:"prj_a" "per_90e3" "ses_3"));
  ignore
    (Permission.reply store ~request_id:"per_90e1" ~reply:Permission.Always
       ());
  let left =
    List.map (fun (r : Permission.request) -> r.id) (Permission.list_pending store)
  in
  check "store cascade settles same project only" (left = [ "per_90e2" ]);
  check "store saved the rule" (store.Permission.saved = [ ("read", "src/*") ]);

  (* --- serve permission create: saved rows apply only in their
         own project; legacy unscoped rows fail closed --- *)
  let row ?project id action =
    Json.Object
      ((match project with
        | Some project -> [ ("projectID", Json.String project) ]
        | None -> [])
      @ [
          ("id", Json.String id);
          ("action", Json.String action);
          ("resource", Json.String "*");
        ])
  in
  Server_gap.seed Server_gap.default_state "permission_saved"
    [
      row ~project:"prj_other" "psv_other" "read";
      row ~project:"prj_here" "psv_here" "edit";
      row "psv_legacy" "shell";
    ];
  let store = Session_store.create_store () in
  let session =
    match Session_store.create store () with
    | Ok session -> session
    | Error _ -> failwith "par90a: create session"
  in
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"prj_here"
      store
  in
  let create action =
    let body =
      Printf.sprintf {|{"action":"%s","resources":["src/a.ml"]}|} action
    in
    let http_request =
      match
        Http_server.parse_request
          (Printf.sprintf
             "POST /api/session/%s/permission HTTP/1.1\r\nhost: \
              localhost\r\ncontent-length: %d\r\n\r\n%s"
             session.Session.id (String.length body) body)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    let response =
      Http_server.handle ~handler:(Server_handlers.handler ctx) http_request
    in
    check ("create " ^ action ^ " ok") (response.Http_server.status < 300);
    match Json.parse response.Http_server.body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> (
            match Json.find "effect" data with
            | Some (Json.String effect) -> effect
            | _ -> failwith "par90a: effect missing")
        | None -> failwith "par90a: data missing")
    | Error _ -> failwith "par90a: body not json"
  in
  check "other project saved rule does not allow" (create "read" = "ask");
  check "own project saved rule still allows" (create "edit" = "allow");
  check "legacy unscoped saved row fails closed" (create "shell" = "ask");
  (* the pending ask carries the location scope for the cascade *)
  let scoped =
    List.find_opt
      (fun (r : Permission.request) -> r.session_id = session.Session.id)
      (Permission.pending_requests ())
  in
  (match scoped with
   | Some r ->
       check "pending ask scoped to location project"
         (r.scope = Some "prj_here");
       check "scope not on the wire"
         (Json.find "scope" (Server_handlers.permission_request_json r)
         = None)
   | None -> check "pending ask exists" false);
  List.iter
    (fun (r : Permission.request) -> Permission.remove_pending r.id)
    (Permission.pending_requests ());
  Server_gap.seed Server_gap.default_state "permission_saved" []
