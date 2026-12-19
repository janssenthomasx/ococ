(* par114: session Info wire key order, dual-serve vs original
   v2.5.1 (fresh HOME/XDG, OPENCODE_SERVER_PASSWORD, same script
   both sides; POST/PATCH/GET-one/GET-list/fork/child/subdir):
   - original wire order is PublicSessionInfo
     (protocol/src/groups/session.ts: Session.Info fields with
     location omitted, then location appended):
     id,parentID?,fork?,projectID,agent?,model?,cost,tokens,
     outcome?,time,title?,subpath?,metadata?,permissions?,
     revert?,location.
   - measured: rich session id,projectID,agent,model,cost,tokens,
     time,title,metadata,permissions,location; subdir session
     ...,time,title,subpath,metadata,permissions,location; child
     id,parentID,projectID,...; fork id,fork,projectID,...
   - ours previously emitted schema order with location before
     subpath/metadata/permissions/revert. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par114: " ^ name)

let keys = function Json.Object fields -> List.map fst fields | _ -> []

let wire_order =
  [
    "id"; "parentID"; "fork"; "projectID"; "agent"; "model"; "cost";
    "tokens"; "outcome"; "time"; "title"; "subpath"; "metadata";
    "permissions"; "revert"; "location";
  ]

let () =
  (* full-field Session.info_json *)
  let session =
    Session.create ~parentID:"ses_parent"
      ~fork:
        {
          Session.sessionID = "ses_parent";
          boundary_type = "through";
          boundary_messageID = "msg_1";
        }
      ~projectID:"proj_1" ~agent:"build"
      ~model:
        { Message.id = "m1"; providerID = "p1"; variant = Some "default" }
      ~cost:1.5 ~outcome:"succeeded" ~title:"hello"
      ~location:{ Session.directory = "/tmp/proj/sub"; workspaceID = None }
      ~subpath:"sub" ~metadata:[ ("k", Json.String "v") ]
      ~permissions:
        (Json.Array
           [
             Json.Object
               [
                 ("action", Json.String "bash");
                 ("resource", Json.String "*");
                 ("effect", Json.String "allow");
               ];
           ])
      ~revert:
        {
          Session.messageID = "msg_1";
          partID = None;
          snapshot = None;
          files = None;
        }
      "ses_par114"
  in
  check "full info_json key order"
    (keys (Session.info_json session) = wire_order);
  (* minimal session: location still last *)
  let minimal =
    Session.create ~projectID:"proj_1"
      ~location:{ Session.directory = "/tmp/proj"; workspaceID = None }
      "ses_par114_min"
  in
  check "minimal info_json key order"
    (keys (Session.info_json minimal)
    = [ "id"; "projectID"; "cost"; "tokens"; "time"; "location" ]);

  (* handler wire: create rich, GET one, list, child *)
  let dir = Filename.temp_file "par114" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = Session_store.create_store () in
  let deep = Session_deep.make_state () in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" ~deep store
  in
  let request_of method_ path ?(body = "") () =
    match
      Http_server.parse_request
        (Printf.sprintf
           "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
           method_ path (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ~body ())
  in
  let data_keys response =
    match Json.parse response.Http_server.body with
    | Ok json -> (
        match Json.find "data" json with
        | Some data -> keys data
        | None -> [])
    | Error e -> failwith (Json.error_to_string e)
  in
  let created =
    call "POST" "/api/session"
      ~body:
        {|{"id":"ses_par114_wire","title":"t","agent":"build","model":{"id":"m1","providerID":"p1","variant":"default"},"metadata":{"k":"v"},"permissions":[{"action":"bash","resource":"*","effect":"allow"}]}|}
      ()
  in
  check "create status" (created.status < 300);
  check "create key order"
    (data_keys created
    = [
        "id"; "projectID"; "agent"; "model"; "cost"; "tokens"; "time";
        "title"; "metadata"; "permissions"; "location";
      ]);
  let patched =
    call "PATCH" "/api/session/ses_par114_wire"
      ~body:
        {|{"title":"t2","metadata":{"k2":"v2"},"permissions":[{"action":"edit","resource":"*","effect":"deny"}]}|}
      ()
  in
  check "patch status" (patched.status = 204);
  (* deep-store subpath/fork/revert must land at their wire slots,
     not after location *)
  Session_deep.set_location deep "ses_par114_wire"
    {
      Session_deep.directory = dir;
      workspace_id = None;
      project_id = "proj_1";
      subpath = Some "sub/deep";
    };
  Hashtbl.replace deep.Session_deep.forks "ses_par114_wire"
    ("ses_parent", "through", "msg_1");
  Hashtbl.replace deep.Session_deep.reverts "ses_par114_wire"
    { Session_deep.message_id = "msg_1"; snapshot = None; files = [] };
  let got = call "GET" "/api/session/ses_par114_wire" () in
  check "get status" (got.status = 200);
  check "get key order with deep extra"
    (data_keys got
    = [
        "id"; "fork"; "projectID"; "agent"; "model"; "cost"; "tokens";
        "time"; "title"; "subpath"; "metadata"; "permissions"; "revert";
        "location";
      ]);
  let listed = call "GET" "/api/session" () in
  check "list status" (listed.status = 200);
  (match Json.parse listed.Http_server.body with
   | Ok json -> (
       match Json.find "data" json with
       | Some (Json.Array (first :: _)) ->
           check "list[0] key order" (keys first = data_keys got)
       | _ -> failwith "par114: list data")
   | Error e -> failwith (Json.error_to_string e));
  let child =
    call "POST" "/api/session"
      ~body:
        {|{"id":"ses_par114_child","parentID":"ses_par114_wire","title":"child","metadata":{"c":1},"permissions":[]}|}
      ()
  in
  check "child status" (child.status < 300);
  check "child key order"
    (data_keys child
    = [
        "id"; "parentID"; "projectID"; "cost"; "tokens"; "time"; "title";
        "metadata"; "permissions"; "location";
      ]);
  print_endline "par114 ok"
