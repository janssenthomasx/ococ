(* par115: fork inherits permissions, subdir create subpath,
   HTTP import preserves agent/model/cost/tokens/metadata/
   permissions/messages. Dual-serve vs original v2.5.1:
   - create location <proj>/sub/deep -> subpath "sub/deep";
     root create -> no subpath in Info.
   - fork of imported session -> permissions/metadata/agent/model
     inherited, cost/tokens reset, subpath kept.
   - import -> agent/model(variant)/cost/tokens/metadata/
     permissions/time.created preserved, messages present,
     subpath from import location.
   - import location = payload location else server directory;
     info.location/info.projectID ignored (info in subdir or
     elsewhere still lands at server root with server project);
     payload location in another project carries that project's
     id and no subpath. Create outside the server project
     likewise. Fork without permissions stays absent. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par115: " ^ name)

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf
         "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let json_of response =
  match Json.parse response.Http_server.body with
  | Ok value -> value
  | Error e -> failwith (Json.error_to_string e)

let data response =
  match Json.find "data" (json_of response) with
  | Some value -> value
  | None -> failwith "par115: no data"

let field name json = Json.find name json

let () =
  let root = Filename.temp_file "par115" "" in
  Sys.remove root;
  Unix.mkdir root 0o755;
  Unix.mkdir (Filename.concat root ".git") 0o755;
  let sub = Filename.concat root "sub" in
  Unix.mkdir sub 0o755;
  let deep = Filename.concat sub "deep" in
  Unix.mkdir deep 0o755;
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:root ~project_id:"proj_115"
      ~version:"2.5.1" store
  in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ~body ())
  in
  let perms = {|[{"action":"bash","resource":"ls *","effect":"allow"}]|} in
  (* subdir create subpath *)
  let created =
    call "POST" "/api/session"
      ~body:
        (Printf.sprintf
           {|{"title":"par115","agent":"build","location":{"directory":%S},"metadata":{"k":"v"},"permissions":%s}|}
           deep perms)
      ()
  in
  check "create status" (created.status < 300);
  let created = data created in
  check "create subpath"
    (field "subpath" created = Some (Json.String "sub/deep"));
  check "create permissions" (field "permissions" created <> None);
  (* root create: no subpath in Info *)
  let root_created =
    data
      (call "POST" "/api/session"
         ~body:
           (Printf.sprintf {|{"title":"root","location":{"directory":%S}}|}
              root)
         ())
  in
  check "root no subpath" (field "subpath" root_created = None);
  (* import preserves everything *)
  let import_body =
    Printf.sprintf
      {|{"info":{"id":"ses_import115test0000000001","projectID":"prj_x","agent":"plan","model":{"id":"iceman-free","providerID":"opencode","variant":"high"},"cost":1.25,"tokens":{"input":11,"output":22,"reasoning":33,"cache":{"read":44,"write":55}},"title":"imported","metadata":{"a":1},"permissions":%s,"location":{"directory":%S},"time":{"created":1700000000000,"updated":1700000001000}},"messages":[{"id":"msg_import11500000000000001","type":"user","text":"imported hello","time":{"created":1700000000000}}],"location":{"directory":%S}}|}
      perms deep deep
  in
  let imported =
    call "POST" "/api/experimental/session/import" ~body:import_body ()
  in
  check "import status" (imported.status < 300);
  let imported = data imported in
  check "import agent" (field "agent" imported = Some (Json.String "plan"));
  check "import model variant"
    (match field "model" imported with
    | Some model -> field "variant" model = Some (Json.String "high")
    | None -> false);
  check "import cost"
    (match field "cost" imported with
    | Some (Json.Number raw) -> float_of_string raw = 1.25
    | _ -> false);
  check "import tokens"
    (match field "tokens" imported with
    | Some tokens ->
        field "input" tokens = Some (Json.Number "11")
        && field "output" tokens = Some (Json.Number "22")
        && field "reasoning" tokens = Some (Json.Number "33")
        &&
        (match field "cache" tokens with
        | Some cache ->
            field "read" cache = Some (Json.Number "44")
            && field "write" cache = Some (Json.Number "55")
        | None -> false)
    | None -> false);
  check "import metadata" (field "metadata" imported <> None);
  check "import permissions" (field "permissions" imported <> None);
  check "import subpath"
    (field "subpath" imported = Some (Json.String "sub/deep"));
  check "import time.created"
    (match field "time" imported with
    | Some time -> field "created" time = Some (Json.Number "1700000000000")
    | None -> false);
  let messages =
    data
      (call "GET" "/api/session/ses_import115test0000000001/message" ())
  in
  check "import messages"
    (match messages with
    | Json.Array [ message ] ->
        field "text" message = Some (Json.String "imported hello")
    | _ -> false);
  (* fork inherits permissions *)
  let forked =
    call "POST" "/api/session/ses_import115test0000000001/fork" ~body:"{}" ()
  in
  check "fork status" (forked.status < 300);
  let forked = data forked in
  check "fork permissions" (field "permissions" forked <> None);
  check "fork metadata" (field "metadata" forked <> None);
  check "fork agent" (field "agent" forked = Some (Json.String "plan"));
  check "fork subpath"
    (field "subpath" forked = Some (Json.String "sub/deep"));
  check "fork cost reset"
    (match field "cost" forked with
    | Some (Json.Number raw) -> float_of_string raw = 0.
    | _ -> false);
  (* import without payload location: info.location ignored *)
  let elsewhere = root ^ "-elsewhere" in
  Unix.mkdir elsewhere 0o755;
  let import2 =
    Printf.sprintf
      {|{"info":{"id":"ses_import115test0000000002","projectID":"prj_y","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"title":"imp2","location":{"directory":%S},"time":{"created":1700000000000,"updated":1700000001000}},"messages":[]}|}
      deep
  in
  let imported2 =
    data (call "POST" "/api/experimental/session/import" ~body:import2 ())
  in
  check "import info.location ignored subpath"
    (field "subpath" imported2 = None);
  check "import info.projectID ignored"
    (field "projectID" imported2 = Some (Json.String "proj_115"));
  check "import location is server root"
    (match field "location" imported2 with
    | Some loc -> field "directory" loc = Some (Json.String root)
    | None -> false);
  (* import payload location in another project *)
  let import3 =
    Printf.sprintf
      {|{"info":{"id":"ses_import115test0000000003","projectID":"global","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"title":"imp3","location":{"directory":%S},"time":{"created":1700000000000,"updated":1700000001000}},"messages":[],"location":{"directory":%S}}|}
      root elsewhere
  in
  let imported3 =
    data (call "POST" "/api/experimental/session/import" ~body:import3 ())
  in
  check "import outside project id"
    (match field "projectID" imported3 with
    | Some (Json.String id) -> id <> "proj_115" && id <> "global"
    | _ -> false);
  check "import outside no subpath" (field "subpath" imported3 = None);
  (* create outside the server project *)
  let out_created =
    data
      (call "POST" "/api/session"
         ~body:
           (Printf.sprintf {|{"title":"out","location":{"directory":%S}}|}
              elsewhere)
         ())
  in
  check "create outside project id"
    (field "projectID" out_created = field "projectID" imported3);
  check "create outside no subpath" (field "subpath" out_created = None);
  (* fork of a session without permissions: stays absent *)
  let import4 =
    Printf.sprintf
      {|{"info":{"id":"ses_import115test0000000004","projectID":"global","cost":0,"tokens":{"input":0,"output":0,"reasoning":0,"cache":{"read":0,"write":0}},"title":"np","location":{"directory":%S},"time":{"created":1700000000000,"updated":1700000001000}},"messages":[{"id":"msg_import11500000000000004","type":"user","text":"hi","time":{"created":1700000000000}}],"location":{"directory":%S}}|}
      sub sub
  in
  ignore (call "POST" "/api/experimental/session/import" ~body:import4 ());
  let forked_np =
    data
      (call "POST" "/api/session/ses_import115test0000000004/fork"
         ~body:"{}" ())
  in
  check "fork no permissions absent" (field "permissions" forked_np = None);
  check "fork subpath kept"
    (field "subpath" forked_np = Some (Json.String "sub"));
  print_endline "test_par115 ok"
