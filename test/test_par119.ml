(* par119: permission/question(form) dual-serve vs original
   v2.5.1 (fresh HOME, ask-rule session):
   - list/get/reply once/always/reject, saved patch/delete,
     validation wording, dup id 409, form create/list/get/
     reply/cancel, settled 409 mostly matched already.
   - Diffs fixed: requestID/formID params and permission/form
     create id payloads lacked branded-prefix decode (400
     Params/Payload "a string starting with ..."); an always
     reply to an API-created ask never persisted the saved
     approval (saved list empty, re-ask), and create evaluate
     ignored permission-table rows; permission metadata dropped
     non-string values and serialized after source (original:
     Record<string,unknown> verbatim, metadata before source);
     form field wire order was input order (original schema
     order: base keys, type, variant keys). *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par119: " ^ name)

let contains haystack needle =
  let hl = String.length haystack and nl = String.length needle in
  let rec go i =
    i + nl <= hl && (String.sub haystack i nl = needle || go (i + 1))
  in
  nl = 0 || go 0

let request_of method_ path ?(body = "") () =
  match
    Http_server.parse_request
      (Printf.sprintf
         "%s %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: %d\r\n\r\n%s"
         method_ path (String.length body) body)
  with
  | Ok request -> request
  | Error message -> failwith message

let () =
  let dir = Filename.temp_file "par119" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let db =
    match Sqlite_store.open_store (Filename.concat dir "test.db") with
    | Ok db -> db
    | Error error -> failwith (Sqlite_store.error_to_string error)
  in
  ignore
    (Sqlite_store.exec db
       (Printf.sprintf
          "INSERT OR IGNORE INTO project (id, worktree, sandboxes, \
           time_created, time_updated) VALUES ('proj_1', %s, '[]', 1, 1);"
          (Sqlite_store.sql_text dir)));
  Server_gap.attach_db Server_gap.default_state db;
  Server_gap.default_state.Server_gap.project_id <- "proj_1";
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let bus = Server_sse.create_bus () in
  let producer = Server_events.of_context ctx bus in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx producer)
      (request_of method_ path ~body ())
  in
  let sid = "ses_par119" in
  let response =
    call "POST" "/api/session"
      ~body:
        (Printf.sprintf
           {|{"id":"%s","permissions":[{"action":"bash","resource":"*","effect":"ask"}]}|}
           sid)
      ()
  in
  check "create session" (response.status < 300);
  (* branded param decode *)
  let response =
    call "GET" ("/api/session/" ^ sid ^ "/permission/xyz") ()
  in
  check "requestID prefix" (response.status = 400);
  check "requestID wording"
    (contains response.body {|a string starting with \"per\"|});
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/permission/xyz/reply")
      ~body:{|{"decision":"once"}|} ()
  in
  check "reply requestID prefix" (response.status = 400);
  let response = call "GET" ("/api/session/" ^ sid ^ "/form/xyz") () in
  check "formID prefix" (response.status = 400);
  check "formID wording"
    (contains response.body {|a string starting with \"frm_\"|});
  (* branded payload id decode *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/permission")
      ~body:{|{"id":"xyz","action":"bash","resources":["ls"]}|} ()
  in
  check "permission id prefix" (response.status = 400);
  check "permission id wording"
    (contains response.body {|a string starting with \"per\"|});
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/form")
      ~body:
        {|{"id":"xyz","title":"T","fields":[{"type":"string","key":"k"}]}|}
      ()
  in
  check "form id prefix" (response.status = 400);
  (* ask + metadata verbatim/order *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/permission")
      ~body:
        {|{"id":"per_par119a","action":"bash","resources":["pwd"],"save":["pwd"],"metadata":{"z":1,"a":"b"},"source":{"type":"tool","messageID":"msg_1","id":"call1"}}|}
      ()
  in
  check "create ask" (contains response.body {|"effect":"ask"|});
  let response =
    call "GET" ("/api/session/" ^ sid ^ "/permission/per_par119a") ()
  in
  check "metadata native" (contains response.body {|"metadata":{"z":1,"a":"b"}|});
  let metadata_at =
    let rec find i =
      if i + 10 <= String.length response.body
         && String.sub response.body i 10 = {|"metadata"|}
      then i
      else find (i + 1)
    in
    find 0
  in
  let source_at =
    let rec find i =
      if i + 8 <= String.length response.body
         && String.sub response.body i 8 = {|"source"|}
      then i
      else find (i + 1)
    in
    find 0
  in
  check "metadata before source" (metadata_at < source_at);
  (* always persists saved; re-create allows *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/permission/per_par119a/reply")
      ~body:{|{"decision":"always"}|} ()
  in
  check "reply always" (response.status = 204);
  let response = call "GET" "/api/permission/saved" () in
  check "saved listed"
    (contains response.body {|"action":"bash"|}
    && contains response.body {|"resource":"pwd"|});
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/permission")
      ~body:{|{"action":"bash","resources":["pwd"],"save":["pwd"]}|} ()
  in
  check "saved allows" (contains response.body {|"effect":"allow"|});
  (* form field wire order *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/form")
      ~body:
        {|{"id":"frm_par119","title":"T","fields":[{"type":"string","key":"k1","title":"K1","options":[{"value":"a","label":"A"}],"custom":true,"default":"dv"}]}|}
      ()
  in
  check "form create" (response.status < 300);
  check "form field order"
    (contains response.body
       {|{"key":"k1","title":"K1","type":"string","default":"dv","options":[{"value":"a","label":"A"}],"custom":true}|});
  print_endline "par119 ok"
