open Ocaml_opencode_lib

let () =
  (* Route table transcribed from packages/protocol/src/groups *)
  assert (List.length Protocol.routes = 210);
  let check operation method_ path =
    match Protocol.find_operation operation with
    | Some r -> assert (r.method_ = method_ && r.path = path)
    | None -> assert false
  in
  check "session.list" "GET" "/api/session";
  check "session.create" "POST" "/api/session";
  check "session.prompt" "POST" "/api/session/:sessionID/prompt";
  check "session.interrupt" "POST" "/api/session/:sessionID/interrupt";
  check "session.messages" "GET" "/api/session/:sessionID/message";
  check "event.subscribe" "GET" "/api/event";
  check "model.list" "GET" "/api/model";
  check "model.default" "GET" "/api/model/default";
  check "provider.list" "GET" "/api/provider";
  check "provider.get" "GET" "/api/provider/:providerID";
  check "server.info" "GET" "/api/info";
  check "project.list" "GET" "/api/project";
  check "worktree.create" "POST" "/api/worktree";
  (* Experimental prefix *)
  (match Protocol.find_operation "experimental.session.stats" with
   | Some r -> assert r.experimental
   | None -> assert false);
  (match Protocol.find_operation "session.list" with
   | Some r -> assert (not r.experimental)
   | None -> assert false);
  (* No duplicate method+path *)
  let keys = List.map (fun r -> r.Protocol.method_ ^ " " ^ r.path) Protocol.routes in
  assert (List.length (List.sort_uniq compare keys) = List.length keys);
  (* Matching with params and wildcard *)
  (match Protocol.match_route ~method_:"POST" ~path:"/api/session/ses_1/prompt" with
   | Some (r, params) ->
       assert (r.operation = "session.prompt");
       assert (params = [ ("sessionID", "ses_1") ])
   | None -> assert false);
  (match Protocol.match_route ~method_:"GET" ~path:"/api/fs/read/src/main.ml" with
   | Some (r, params) ->
       assert (r.operation = "fs.read");
       assert (params = [ ("*", "src/main.ml") ])
   | None -> assert false);
  assert (Protocol.match_route ~method_:"DELETE" ~path:"/api/session" = None);
  assert (Protocol.match_route ~method_:"GET" ~path:"/nope" = None);
  (* Event types *)
  assert (List.length Protocol.session_event_types = 55);
  assert (Protocol.is_event_type "server.connected");
  assert (Protocol.is_event_type "session.text.delta");
  assert (Protocol.is_event_type "session.tool.called");
  assert (Protocol.is_event_type "permission.asked");
  assert (Protocol.is_event_type "rpc.my.plugin.event");
  assert (not (Protocol.is_event_type "session.nope"));
  assert (not (Protocol.is_event_type "message.part.updated"));
  (* Errors *)
  assert (Protocol.error_status "SessionNotFoundError" = Some 404);
  assert (Protocol.error_status "SessionBusyError" = Some 409);
  assert (Protocol.error_status "UnauthorizedError" = Some 401);
  assert (Protocol.error_status "NopeError" = None);
  print_endline "test_protocol ok"
