(* par100 serve session.shell message admission, differential vs
   original v2.5.1 (fresh HOME, dual serve):
   - POST /api/session/:id/shell leaves a type:"shell" message in
     the message list immediately (metadata.background, shellID,
     command, status exited, exit, output preview, time
     created/completed), newest first;
   - payload id is the shell message id and the
     session.shell.started event id is the same id with msg_
     swapped to evt_;
   - signal death settles status exited with no exit field;
   - the synthetic user notification still lands in the inbox and
     session.inbox.enqueued is published for it. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par100: " ^ name)

let contains haystack needle =
  let h = String.length haystack and n = String.length needle in
  let rec go i = i + n <= h && (String.sub haystack i n = needle || go (i + 1)) in
  n = 0 || go 0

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

let data_of response =
  match Json.find "data" (json_of response) with
  | Some data -> data
  | None -> failwith "par100: missing data envelope"

let field name json = Json.find name json

let string_field name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let () =
  let dir = Filename.temp_file "par100" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = Session_store.create_store () in
  let enqueued = ref [] in
  let persisted = ref 0 in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1"
      ~on_inbox_enqueued:(fun ~session_id ~inbox_id ~item ~location:_ ->
        enqueued := (session_id, inbox_id, item) :: !enqueued)
      ~persist_session:(fun _session -> incr persisted)
      store
  in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_handlers.handler ctx)
      (request_of method_ path ~body ())
  in
  let created =
    call "POST" "/api/session" ~body:{|{"id":"ses_par100","title":"t"}|} ()
  in
  check "session created" (created.status < 300);
  let messages () =
    let response = call "GET" "/api/session/ses_par100/message" () in
    check "messages 200" (response.status = 200);
    match data_of response with
    | Json.Array items -> items
    | _ -> failwith "par100: messages not array"
  in
  check "no messages before shell" (messages () = []);
  ignore (Server_gap.drain_events_with_id Server_gap.default_state);
  let response =
    call "POST" "/api/session/ses_par100/shell"
      ~body:
        {|{"id":"msg_par100shell000000000001","command":"echo hello-shell; exit 3"}|}
      ()
  in
  check "shell 204" (response.status = 204);
  (match messages () with
   | [ message ] ->
       check "message id from payload"
         (string_field "id" message = "msg_par100shell000000000001");
       check "type shell" (string_field "type" message = "shell");
       check "command"
         (string_field "command" message = "echo hello-shell; exit 3");
       check "status exited" (string_field "status" message = "exited");
       check "exit 3"
         (field "exit" message = Some (Json.Number "3"));
       check "shellID prefix"
         (contains (string_field "shellID" message) "sh_");
       (match field "metadata" message with
        | Some metadata ->
            check "metadata background"
              (field "background" metadata = Some (Json.Bool true))
        | None -> failwith "par100: shell message metadata missing");
       (match field "output" message with
        | Some output ->
            check "output text"
              (string_field "output" output = "hello-shell\n");
            check "output cursor"
              (field "cursor" output = Some (Json.Number "12"));
            check "output size"
              (field "size" output = Some (Json.Number "12"));
            check "output not truncated"
              (field "truncated" output = Some (Json.Bool false))
        | None -> failwith "par100: shell message output missing");
       (match field "time" message with
        | Some time ->
            check "time created" (field "created" time <> None);
            check "time completed" (field "completed" time <> None)
        | None -> failwith "par100: shell message time missing")
   | _ -> failwith "par100: expected exactly one shell message");
  check "persisted on admit and settle" (!persisted >= 2);
  (* started event id is the message id with msg_ -> evt_ *)
  let events = Server_gap.drain_events_with_id Server_gap.default_state in
  let started =
    List.find_opt (fun (type_, _, _) -> type_ = "session.shell.started")
      events
  in
  (match started with
   | Some (_, _, Some id) ->
       check "started event id" (id = "evt_par100shell000000000001")
   | _ -> failwith "par100: started event id missing");
  check "ended event queued"
    (List.exists
       (fun (type_, _, _) -> type_ = "session.shell.ended")
       events);
  (* synthetic notification in inbox + enqueued publish *)
  let inbox = call "GET" "/api/session/ses_par100/inbox" () in
  check "synthetic admitted"
    (contains inbox.body "hello-shell"
    && contains inbox.body "executed by the user");
  check "inbox.enqueued queued after ended"
    (let types = List.map (fun (type_, _, _) -> type_) events in
     List.mem "session.inbox.enqueued" types);
  ignore enqueued;
  (* second shell: newest first, signal death has no exit *)
  let response =
    call "POST" "/api/session/ses_par100/shell"
      ~body:{|{"command":"kill -SEGV $$"}|} ()
  in
  check "signal shell 204" (response.status = 204);
  (match messages () with
   | first :: second :: _ ->
       check "newest first"
         (string_field "command" first = "kill -SEGV $$"
         && string_field "command" second = "echo hello-shell; exit 3");
       check "signal status exited"
         (string_field "status" first = "exited");
       check "signal no exit field" (field "exit" first = None);
       (match field "output" first with
        | Some output ->
            check "signal empty output"
              (string_field "output" output = ""
              && field "size" output = Some (Json.Number "0"))
        | None -> failwith "par100: signal shell output missing")
   | _ -> failwith "par100: expected two shell messages");
  (* asc order is transcript order *)
  let response =
    call "GET" "/api/session/ses_par100/message?order=asc" ()
  in
  (match data_of response with
   | Json.Array (first :: second :: _) ->
       check "asc transcript order"
         (string_field "command" first = "echo hello-shell; exit 3"
         && string_field "command" second = "kill -SEGV $$")
   | _ -> failwith "par100: asc messages shape");
  print_endline "par100 ok"
