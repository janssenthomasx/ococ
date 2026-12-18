(* par30: serve/API deep sweep vs v2.5.1 dual-serve differential.
   OPTIONS/HEAD/CORS/Vary, 415 content-type, empty-body payload,
   Params/Query decode shapes, usage.limits, automation default,
   blob cursor, permission saved idempotent delete, location
   project, session form 404, directory filter. *)
open Ocaml_opencode_lib

let store = Session_store.create_store ()

let ctx =
  Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
    ~version:"2.5.1" ~urls:[ "http://127.0.0.1:4096" ] ~tmp:"/tmp/opencode"
    ~hostname:"host" store

let call method_ path ?(headers = []) ?(body = "") () =
  let header_lines =
    String.concat ""
      (List.map (fun (k, v) -> Printf.sprintf "%s: %s\r\n" k v) headers)
  in
  let request =
    match
      Http_server.parse_request
        (Printf.sprintf "%s %s HTTP/1.1\r\nhost: localhost\r\n%scontent-length: %d\r\n\r\n%s"
           method_ path header_lines (String.length body) body)
    with
    | Ok request -> request
    | Error message -> failwith message
  in
  Http_server.handle ~handler:(Server_handlers.handler ctx) request

let contains haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i = i + n <= m && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let () =
  Server_gap.configure ~directory:"/work" ~project_id:"proj_1" ();
  (* OPTIONS preflight + plain *)
  let r =
    call "OPTIONS" "/api/session"
      ~headers:
        [ ("origin", "http://example.com");
          ("access-control-request-method", "POST");
          ("access-control-request-headers", "content-type, authorization") ]
      ()
  in
  check "options 204" (r.status = 204 && r.body = "");
  check "options methods"
    (List.assoc_opt "access-control-allow-methods" r.headers
     = Some "GET, HEAD, PUT, PATCH, POST, DELETE");
  check "options max-age"
    (List.assoc_opt "access-control-max-age" r.headers = Some "86400");
  check "options no acao for foreign origin"
    (List.assoc_opt "access-control-allow-origin" r.headers = None);
  let r =
    call "OPTIONS" "/api/session"
      ~headers:[ ("origin", "http://localhost:3000") ] ()
  in
  check "options acao localhost"
    (List.assoc_opt "access-control-allow-origin" r.headers
     = Some "http://localhost:3000");
  (* HEAD routes as GET, body stripped, length kept *)
  let get = call "GET" "/api/info" () in
  let head = call "HEAD" "/api/info" () in
  check "head 200 empty" (head.status = 200 && head.body = "");
  check "head content-length"
    (List.assoc_opt "content-length" head.headers
     = Some (string_of_int (String.length get.body)));
  check "info hostname+urls"
    (contains get.body "\"hostname\":\"host\""
     && contains get.body "\"urls\":[\"http://127.0.0.1:4096\"]");
  check "vary" (List.assoc_opt "vary" get.headers = Some "Origin, Accept-Encoding");
  (* 415 + empty body *)
  let r =
    call "POST" "/api/session"
      ~headers:[ ("content-type", "text/plain") ] ~body:"{}" ()
  in
  check "415" (r.status = 415 && r.body = "Unsupported content-type: text/plain");
  let r =
    call "POST" "/api/session"
      ~headers:[ ("content-type", "application/json") ] ~body:"" ()
  in
  check "empty body Expected object"
    (r.status = 400 && contains r.body "\"message\":\"Expected object\""
     && contains r.body "\"kind\":\"Payload\"");
  let r = call "POST" "/api/location/reload" () in
  check "bodyless route empty ok" (r.status = 204);
  (* Params decode *)
  let cases =
    [ ("/api/shell/nope", "sh_", "id");
      ("/api/experimental/automation/nope", "aut_", "automationID");
      ("/api/experimental/artifacts/nope", "art_", "artifactID");
      ("/api/pty/nope/connect-token", "pty", "ptyID") ]
  in
  List.iter
    (fun (path, prefix, field) ->
      let method_ =
        if contains path "connect-token" then "POST" else "GET"
      in
      let r = call method_ path () in
      check ("params " ^ path)
        (r.status = 400
         && contains r.body
              (Printf.sprintf "starting with \\\"%s\\\"" prefix)
         && contains r.body (Printf.sprintf "at [\\\"%s\\\"]" field)
         && contains r.body "\"kind\":\"Params\""))
    cases;
  let r = call "GET" "/api/experimental/blob/nope" () in
  check "blob params regex"
    (r.status = 400 && contains r.body "^blob_[0-9a-f]{12}");
  let r = call "GET" "/api/experimental/media/abc" () in
  check "media hash params"
    (r.status = 400 && contains r.body "^[0-9a-f]{64}$");
  (* Query decode *)
  let r = call "GET" "/api/plugin/gui" () in
  check "plugin gui missing id"
    (r.status = 400 && contains r.body "Missing key"
     && contains r.body "\"kind\":\"Query\"");
  let r = call "GET" "/api/worktree" () in
  check "worktree missing projectID" (r.status = 400);
  let r = call "GET" "/api/fs/find" () in
  check "fs find missing query" (r.status = 400);
  let r = call "GET" "/api/vcs/diff?mode=bogus" () in
  check "vcs mode enum"
    (r.status = 400 && contains r.body "Expected Vcs.Mode");
  let r = call "GET" "/api/session?limit=abc" () in
  check "session limit integer"
    (r.status = 400 && contains r.body "Expected an integer"
     && contains r.body "\"kind\":\"Query\"");
  let r = call "GET" "/api/session?limit=0" () in
  check "session limit positive"
    (r.status = 400 && contains r.body "greater than 0");
  (* usage limits + automation default + flag ui *)
  let r = call "GET" "/api/experimental/usage/limits" () in
  check "usage limits null" (r.status = 200 && contains r.body "\"data\":null");
  let r = call "GET" "/api/experimental/automation" () in
  check "automation list" (r.status = 200);
  let r = call "GET" "/api/experimental/flag" () in
  check "flag ui three keys"
    (r.status = 200 && not (contains r.body "sidebar_multi_select"));
  (* blob cursor nulls + limit validation *)
  let r = call "GET" "/api/experimental/blob" () in
  check "blob cursor nulls"
    (contains r.body "\"cursor\":{\"previous\":null,\"next\":null}");
  let r = call "GET" "/api/experimental/blob?limit=abc" () in
  check "blob limit query" (r.status = 400);
  let r = call "GET" "/api/experimental/blob?cursor=garbage" () in
  check "blob cursor invalid"
    (r.status = 400 && contains r.body "InvalidCursorError");
  (* permission saved idempotent delete *)
  let r = call "DELETE" "/api/permission/saved/nope" () in
  check "permission saved delete 204" (r.status = 204);
  (* location project *)
  let r = call "GET" "/api/location" () in
  check "location project"
    (contains r.body "\"project\":{\"id\":\"proj_1\"");
  (* session form list unknown session *)
  let r =
    call "GET" "/api/session/ses_00000000000000000000000000/form" ()
  in
  check "session form 404"
    (r.status = 404 && contains r.body "SessionNotFoundError");
  (* directory filter *)
  let r = call "GET" "/api/session?directory=/nonexistent-xyz" () in
  check "session directory filter" (contains r.body "\"data\":[]");
  print_endline "test_par30 ok"
