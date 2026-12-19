(* par117: revert/unrevert + share/unshare dual-serve vs original
   v2.5.1 (fresh HOME, shell message, interrupt+wait):
   - stage/clear/commit responses, missing messageID 400 Payload,
     bad message/session 404s all matched already.
   - share/unshare: no such operations in v2.5.1 (sharing removed,
     keybind deprecated); /api/session/:id/share|unshare 404 and
     legacy /session/:id/share|revert|unrevert 405, both sides.
   - Diffs fixed: session.revert.staged/cleared/committed durable
     events were never published. Original: staged data
     {sessionID,revert} + envelope location, cleared {sessionID}
     + location, committed {sessionID,to} no location, all
     durable v1. Clear/commit with nothing staged publish nothing.
   - session.ts clear always wakes execution after (pending inbox
     drains); ours never woke. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par117: " ^ name)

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
  let dir = Filename.temp_file "par117" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = Session_store.create_store () in
  let wakes = ref [] in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1"
      ~prompt_wake:(fun session_id -> wakes := session_id :: !wakes)
      store
  in
  let bus = Server_sse.create_bus () in
  let producer = Server_events.of_context ctx bus in
  let sub = Server_sse.subscribe bus () in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx producer)
      (request_of method_ path ~body ())
  in
  let sid = "ses_par117" in
  let response =
    call "POST" "/api/session"
      ~body:(Printf.sprintf {|{"id":"%s","title":"t"}|} sid) ()
  in
  check "create" (response.status < 300);
  let session =
    match Session_store.get store sid with
    | Some session -> session
    | None -> failwith "par117: missing session"
  in
  (* one user message to stage against *)
  let message =
    Message.User
      {
        base =
          {
            Message.id = "msg_par117_1";
            metadata = None;
            time_created = Message.now_ms ();
          };
        text = "hello";
        files = None;
        agents = None;
        skills = None;
      }
  in
  session.Session.messages_rev <- [ message ];
  let drain () =
    let rec loop acc =
      match Server_sse.poll sub with
      | Some (Ok frame) -> loop (frame :: acc)
      | Some (Error _) -> loop acc
      | None -> List.rev acc
    in
    loop []
  in
  let revert_frames () =
    drain ()
    |> List.filter_map (fun frame ->
           let text = String.trim frame in
           let json =
             if String.length text > 5 && String.sub text 0 5 = "data:"
             then String.sub text 5 (String.length text - 5)
             else text
           in
           match Json.parse json with
           | Ok json -> (
               match Json.find "type" json with
               | Some (Json.String type_)
                 when String.length type_ >= 15
                      && String.sub type_ 0 15 = "session.revert." ->
                   Some json
               | _ -> None)
           | Error _ -> None)
  in
  ignore (drain ());
  (* share/unshare: removed in v2.5.1 *)
  List.iter
    (fun (method_, path, status) ->
      let response = call method_ path ~body:"{}" () in
      check ("share " ^ path) (response.status = status))
    [
      ("POST", "/api/session/" ^ sid ^ "/share", 404);
      ("POST", "/api/session/" ^ sid ^ "/unshare", 404);
      ("DELETE", "/api/session/" ^ sid ^ "/share", 404);
      ("POST", "/session/" ^ sid ^ "/share", 405);
      ("DELETE", "/session/" ^ sid ^ "/share", 405);
      ("POST", "/session/" ^ sid ^ "/revert", 405);
      ("POST", "/session/" ^ sid ^ "/unrevert", 405);
    ];
  (* clear/commit with nothing staged: 204, no event, clear wakes *)
  let response = call "DELETE" ("/api/session/" ^ sid ^ "/revert") () in
  check "clear empty 204" (response.status = 204);
  check "clear wakes" (!wakes = [ sid ]);
  check "clear empty no event" (revert_frames () = []);
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/revert/commit") ~body:"{}" ()
  in
  check "commit empty 204" (response.status = 204);
  check "commit empty no event" (revert_frames () = []);
  (* stage *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/revert/stage")
      ~body:{|{"messageID":"msg_par117_1"}|} ()
  in
  check "stage 200" (response.status = 200);
  (match revert_frames () with
   | [ event ] ->
       check "staged type"
         (Json.find "type" event
          = Some (Json.String "session.revert.staged"));
       check "staged location" (Json.find "location" event <> None);
       check "staged durable" (Json.find "durable" event <> None);
       let data = Option.value (Json.find "data" event) ~default:Json.Null in
       check "staged data session"
         (Json.find "sessionID" data = Some (Json.String sid));
       check "staged data revert" (Json.find "revert" data <> None)
   | _ -> failwith "par117: staged event count");
  (* clear *)
  wakes := [];
  let response = call "DELETE" ("/api/session/" ^ sid ^ "/revert") () in
  check "clear 204" (response.status = 204);
  check "clear wakes again" (!wakes = [ sid ]);
  (match revert_frames () with
   | [ event ] ->
       check "cleared type"
         (Json.find "type" event
          = Some (Json.String "session.revert.cleared"));
       check "cleared location" (Json.find "location" event <> None)
   | _ -> failwith "par117: cleared event count");
  (* stage + commit *)
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/revert/stage")
      ~body:{|{"messageID":"msg_par117_1"}|} ()
  in
  check "stage2 200" (response.status = 200);
  ignore (revert_frames ());
  let response =
    call "POST" ("/api/session/" ^ sid ^ "/revert/commit") ~body:"{}" ()
  in
  check "commit 204" (response.status = 204);
  (match revert_frames () with
   | [ event ] ->
       check "committed type"
         (Json.find "type" event
          = Some (Json.String "session.revert.committed"));
       check "committed no location" (Json.find "location" event = None);
       let data = Option.value (Json.find "data" event) ~default:Json.Null in
       check "committed to"
         (Json.find "to" data = Some (Json.String "msg_par117_1"))
   | _ -> failwith "par117: committed event count");
  check "history truncated" (session.Session.messages_rev = []);
  print_endline "test_par117 ok"
