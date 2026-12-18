open Ocaml_opencode_lib

(* serve-mode fixes: web bundle absence is explicit (no white
   screen shell), CSP/mime shapes, event envelope, permission/
   form SSE publication, active/interrupt registry, duplicate
   tool-call id rename, session token aggregation. *)

let assert_true name cond =
  if not cond then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let n = String.length haystack and m = String.length needle in
  let rec go i =
    i + m <= n && (String.sub haystack i m = needle || go (i + 1))
  in
  go 0

let req ?(method_ = "GET") path : Http_server.request =
  { method_; path; query = []; headers = []; body = "" }

let () =
  (* CSP: no continuation-indent double spaces *)
  let csp = Server9.web_csp () in
  assert_true "csp no double space" (not (contains csp "  "));
  assert_true "csp img-src" (contains csp "img-src 'self' data: https: blob:");
  (* mime: no charset except overrides *)
  assert_true "mime js"
    (Server9.asset_content_type "/a.js" = "text/javascript");
  assert_true "mime css" (Server9.asset_content_type "/a.css" = "text/css");
  assert_true "mime html" (Server9.asset_content_type "/a.html" = "text/html");

  (* missing web bundle: explicit page, static 404, POST 405 *)
  Http_server.register_web_assets ~files:[] ~brotli:[];
  Http_server.register_web_disk_root "";
  let handler _ _ _ = None in
  if not (Http_server.web_bundle_available ()) then begin
    let response = Http_server.handle ~handler (req "/") in
    assert_true "missing bundle 404" (response.status = 404);
    assert_true "missing bundle explains"
      (contains response.body "web UI assets are not included");
    let response = Http_server.handle ~handler (req "/_assets/app.js") in
    assert_true "missing bundle asset 404 empty"
      (response.status = 404 && response.body = "");
    let response =
      Http_server.handle ~handler (req ~method_:"POST" "/")
    in
    assert_true "missing bundle POST 405" (response.status = 405)
  end;

  (* sibling web/ bundle discovery via explicit root *)
  let dir = Filename.temp_file "srvfixweb" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let write name body =
    let channel = open_out (Filename.concat dir name) in
    output_string channel body;
    close_out channel
  in
  write "index.html" "<html>srvfix shell</html>";
  write "app.js" "srvfix-app";
  Http_server.register_web_disk_root dir;
  assert_true "bundle available" (Http_server.web_bundle_available ());
  let response = Http_server.handle ~handler (req "/") in
  assert_true "bundle shell" (response.body = "<html>srvfix shell</html>");
  let response = Http_server.handle ~handler (req "/app.js") in
  assert_true "bundle asset" (response.body = "srvfix-app");
  Http_server.register_web_disk_root "";
  Http_server.register_web_assets ~files:[] ~brotli:[];

  (* event envelope: created + durable + location *)
  let bus = Server_sse.create_bus () in
  let producer =
    Server_events.create ~directory:"/tmp/proj" ~project_id:"prj_1" bus
  in
  let sub = Server_sse.subscribe bus () in
  let session = Session.create "ses_srvfix" in
  Server_events.session_created producer session;
  let frame =
    match Server_sse.poll sub with
    | Some (Ok frame) -> frame
    | _ -> failwith "no session.created frame"
  in
  let json =
    match Json.parse (String.trim (String.sub frame 5 (String.length frame - 5))) with
    | Ok json -> json
    | Error _ -> failwith "bad frame json"
  in
  assert_true "envelope created" (Json.find "created" json <> None);
  assert_true "envelope location"
    (Json.find "location" json
     = Some (Json.Object [ ("directory", Json.String "/tmp/proj") ]));
  (match Json.find "durable" json with
   | Some durable ->
       assert_true "durable aggregate"
         (Json.find "aggregateID" durable
          = Some (Json.String "ses_srvfix"));
       assert_true "durable seq" (Json.find "seq" durable <> None);
       assert_true "durable version"
         (Json.find "version" durable = Some (Json.Number "1"))
   | None -> failwith "durable missing");
  (match Json.find "data" json with
   | Some data ->
       assert_true "created slug" (Json.find "slug" data <> None)
   | None -> failwith "data missing");
  (* server.connected carries no created *)
  let connected =
    Server_sse.make_event ~type_:"server.connected"
      ~data:(Json.Object []) ()
  in
  assert_true "connected no created" (Json.find "created" connected = None);

  (* permission asked/replied publish on the bus *)
  let request =
    Permission.make_request ~session_id:"ses_srvfix" ~action:"shell"
      ~resources:[ "echo hi" ] ()
  in
  assert_true "register pending" (Permission.register_pending request);
  ignore
    (Permission.resolve_pending ~request_id:request.id
       ~reply:Permission.Once ());
  let types = ref [] in
  let rec drain () =
    match Server_sse.poll sub with
    | Some (Ok frame) ->
        (match
           Json.parse
             (String.trim (String.sub frame 5 (String.length frame - 5)))
         with
         | Ok json -> (
             match Json.find "type" json with
             | Some (Json.String type_) -> types := type_ :: !types
             | _ -> ())
         | Error _ -> ());
        drain ()
    | _ -> ()
  in
  drain ();
  assert_true "permission.asked published"
    (List.mem "permission.asked" !types);
  assert_true "permission.replied published"
    (List.mem "permission.replied" !types);

  (* form created/replied publish *)
  let deep = Session_deep.make_state () in
  (match
     Session_deep.form_create deep ~id:None ~session_id:"ses_srvfix"
       ~title:"Q" ~metadata:None
       ~fields:
         [
           Json.Object
             [
               ("key", Json.String "q");
               ("type", Json.String "string");
               ("label", Json.String "Q");
             ];
         ]
   with
   | Ok entry ->
       ignore
         (Session_deep.form_reply deep ~id:entry.form_id
            ~answer:[ ("q", Json.String "a") ])
   | Error _ -> failwith "form_create failed");
  types := [];
  drain ();
  assert_true "form.created published" (List.mem "form.created" !types);
  assert_true "form.replied published" (List.mem "form.replied" !types);

  (* active / interrupt registry *)
  assert_true "begin drain" (Session_execution.begin_drain "ses_srvfix");
  assert_true "active lists session"
    (List.mem "ses_srvfix" (Session_execution.active ()));
  assert_true "interrupt active"
    (Session_execution.interrupt "ses_srvfix");
  assert_true "is_interrupted"
    (Session_execution.is_interrupted "ses_srvfix");
  Session_execution.finish_drain "ses_srvfix";
  assert_true "interrupt idle false"
    (not (Session_execution.interrupt "ses_srvfix"));

  (* duplicate tool call ids renamed, results kept *)
  let model : Message.model_ref =
    { id = "m"; providerID = "p"; variant = None }
  in
  let tool id text =
    Message.Tool
      {
        id;
        name = "shell";
        executed = None;
        native = None;
        state =
          Message.Completed
            {
              input = [ ("command", Message.String "echo") ];
              content = [ Message.ToolText { text } ];
              metadata = None;
            };
        time_created = 0L;
        time_ran = None;
        time_completed = None;
      }
  in
  let history =
    [
      Message.user "one";
      Message.assistant ~agent:"build" ~model [ tool "call_0" "first" ];
      Message.user "two";
      Message.assistant ~agent:"build" ~model [ tool "call_0" "second" ];
    ]
  in
  let window = Compaction.window_history history in
  let ids =
    List.concat_map
      (function
        | Message.Assistant { content; _ } ->
            List.filter_map
              (function Message.Tool { id; _ } -> Some id | _ -> None)
              content
        | _ -> [])
      window
  in
  assert_true "dup ids unique" (ids = [ "call_0"; "call_0_dup1" ]);

  (* session tokens aggregate assistant usage *)
  let session = Session.create "ses_tokens" in
  ignore
    (Session.add_message session
       (Message.assistant ~agent:"build" ~model
          ~tokens:
            {
              Message.input = 10.;
              output = 5.;
              reasoning = 2.;
              cache_read = 3.;
              cache_write = 1.;
            }
          [ Message.Text { text = "hi"; native = None } ]));
  let info = Session.info_json session in
  (match Json.find "tokens" info with
   | Some tokens ->
       assert_true "tokens input"
         (Json.find "input" tokens = Some (Json.Number "10"));
       assert_true "tokens output"
         (Json.find "output" tokens = Some (Json.Number "5"))
   | None -> failwith "tokens missing");

  print_endline "test_srvfix ok"
