(* par74: serve/headless live differential vs v2.5.1 original.
   session.diff is the turn snapshot diff (not worktree status),
   /favicon.ico serves an icon, empty 404s vary on Origin only,
   ACP parse errors carry no data, run --server unreachable
   carries the ECONNREFUSED cause. *)
open Ocaml_opencode_lib

let check name cond = if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length needle and m = String.length haystack in
  let rec go i = i + n <= m && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

let () =
  let store = Session_store.create_store () in
  let session =
    Session.create ~location:{ Session.directory = "/work"; workspaceID = None }
      "ses_par74"
  in
  ignore (Session_store.put store session);
  let ctx =
    Server_handlers.make_context ~directory:"/work" ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let call path =
    let request =
      match
        Http_server.parse_request
          (Printf.sprintf
             "GET %s HTTP/1.1\r\nhost: localhost\r\ncontent-length: 0\r\n\r\n"
             path)
      with
      | Ok request -> request
      | Error message -> failwith message
    in
    Http_server.handle ~handler:(Server_handlers.handler ctx) request
  in
  (* no user message: diff is [], not the worktree status *)
  let r = call "/api/session/ses_par74/diff" in
  check "diff empty session" (r.status = 200 && r.body = "{\"data\":[]}");
  (* to= with no anchor resolves nothing (original returns []) *)
  let r = call "/api/session/ses_par74/diff?to=msg_missing" in
  check "diff to no anchor" (r.status = 200 && r.body = "{\"data\":[]}");
  (* from= missing message: MessageNotFoundError *)
  let r = call "/api/session/ses_par74/diff?from=msg_missing" in
  check "diff from missing 404" (r.status = 404);
  check "diff from missing tag" (contains r.body "\"MessageNotFoundError\"");
  check "diff from missing message"
    (contains r.body "\"message\":\"Message not found: msg_missing\"");
  (* user + assistant without snapshots: still [] *)
  ignore (Session.add_message session (Message.user ~id:"msg_user1" "hi"));
  ignore
    (Session.add_message session
       (Message.assistant ~id:"msg_asst1" ~agent:"build"
          ~model:{ Message.id = "m"; providerID = "p"; variant = None }
          []));
  let r = call "/api/session/ses_par74/diff" in
  check "diff no snapshots" (r.status = 200 && r.body = "{\"data\":[]}");
  (* from= an assistant message: TurnRange -> InvalidRequest field=from *)
  let r = call "/api/session/ses_par74/diff?from=msg_asst1" in
  check "diff from assistant 400" (r.status = 400);
  check "diff from assistant wording"
    (contains r.body "Message msg_asst1 is not a user message");
  check "diff from assistant field" (contains r.body "\"field\":\"from\"");
  (* to= before from *)
  ignore (Session.add_message session (Message.user ~id:"msg_user2" "again"));
  let r = call "/api/session/ses_par74/diff?from=msg_user2&to=msg_user1" in
  check "diff to precedes 400" (r.status = 400);
  check "diff to precedes wording"
    (contains r.body "Message msg_user1 precedes msg_user2");
  check "diff to precedes field" (contains r.body "\"field\":\"to\"");

  (* favicon: embedded bundle serves a real ICO, immutable *)
  Http_server.register_web_assets ~files:Web_bundle.files ~brotli:[];
  Http_server.register_web_disk_root "";
  let handler _ _ _ = None in
  let req ?(method_ = "GET") path : Http_server.request =
    { method_; path; query = []; headers = []; body = "" }
  in
  let r = Http_server.handle ~handler (req "/favicon.ico") in
  check "favicon 200" (r.status = 200);
  check "favicon ico magic"
    (String.length r.body > 22
    && r.body.[0] = '\x00' && r.body.[1] = '\x00'
    && r.body.[2] = '\x01' && r.body.[3] = '\x00');
  check "favicon content-type"
    (List.assoc_opt "content-type" r.headers
     = Some "image/vnd.microsoft.icon");
  check "favicon immutable"
    (List.assoc_opt "cache-control" r.headers
     = Some "public, max-age=31536000, immutable");
  let r = Http_server.handle ~handler (req ~method_:"POST" "/favicon.ico") in
  check "favicon POST 405" (r.status = 405);
  (* missing static asset: empty 404 varies on Origin only *)
  let r = Http_server.handle ~handler (req "/_assets/missing.js") in
  check "static 404" (r.status = 404 && r.body = "");
  check "static 404 vary" (List.assoc_opt "vary" r.headers = Some "Origin");

  (* ACP parse error: no data field *)
  let server =
    Acp.create_server
      ~turn:(fun ~session_id:_ ~prompt:_ ~emit:_ ->
        Ok (Acp.prompt_response ~terminal:Acp.Succeeded ~finish:"stop" ()))
      ()
  in
  (match Acp.handle_line server "notjson" with
   | [ response ] ->
       let body = Json.to_string response in
       check "acp parse error shape"
         (body
          = "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"Parse error\"}}")
   | _ -> failwith "acp parse error count");

  (* run --server unreachable: cause suffix in the message *)
  (match
     Service.resolve_connection ~server:"http://127.0.0.1:9"
       (Global_paths.current ()) ()
   with
   | Error message ->
       check "unreachable cause"
         (message
          = "Could not reach server at http://127.0.0.1:9: ECONNREFUSED: \
             Unable to connect. Is the computer able to access the url?")
   | Ok _ -> failwith "dead port resolved");
  print_endline "test_par74 ok"
