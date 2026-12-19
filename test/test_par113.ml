(* par113: session archive/unarchive durable-event counts +
   session-list cursor pagination, dual-serve vs original v2.5.1
   (fresh HOME, same script both sides):
   - PATCH archived:true stamps time.archived (= time.updated),
     bumps list order, publishes session.archived (no location,
     data {sessionID}, durable v1, next seq); repeating it is a
     no-op: no stamp change, no event, no seq consumed. Same for
     unarchive of a live session; unarchive clears the stamp.
   - session.update publish order renamed -> metadata.updated ->
     permissions -> archived; rename/metadata/permissions publish
     on every present field even when unchanged (each consumes a
     durable seq); archived:null / wrong type / missing session
     match the original (204 / 400 Payload / 404).
   - session.created data key order sessionID,slug,version,
     projectID,location,subpath("" at root),title.
   - list cursor: {data,cursor:{previous,next}} always, empty page
     both null; cursor carries filters (archived/order/parentID)
     and wins over query filters; next/previous walk covers all
     rows once; garbage cursor 400 InvalidCursorError; limit
     validation unchanged. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("par113: " ^ name)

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

let field name json = Json.find name json

let string_field name json =
  match field name json with Some (Json.String s) -> s | _ -> ""

let keys = function Json.Object fields -> List.map fst fields | _ -> []

let () =
  let dir = Filename.temp_file "par113" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o755;
  let store = Session_store.create_store () in
  let ctx =
    Server_handlers.make_context ~directory:dir ~project_id:"proj_1"
      ~version:"2.5.1" store
  in
  let bus = Server_sse.create_bus () in
  let producer = Server_events.of_context ctx bus in
  let sub = Server_sse.subscribe bus () in
  let call method_ path ?(body = "") () =
    Http_server.handle ~handler:(Server_events.handler ctx producer)
      (request_of method_ path ~body ())
  in
  let ids =
    List.init 5 (fun i -> Printf.sprintf "ses_par113_%d" i)
  in
  List.iteri
    (fun i id ->
      let response =
        call "POST" "/api/session"
          ~body:(Printf.sprintf {|{"id":"%s","title":"s%d"}|} id i)
          ()
      in
      check "create" (response.status < 300))
    ids;
  let session id =
    match Session_store.get store id with
    | Some session -> session
    | None -> failwith ("par113: missing " ^ id)
  in
  let patch id body =
    call "PATCH" ("/api/session/" ^ id) ~body ()
  in
  let a = List.nth ids 0 and b = List.nth ids 1 and c = List.nth ids 2 in
  check "unarchive live 204" ((patch a {|{"archived":false}|}).status = 204);
  check "archive 204" ((patch a {|{"archived":true}|}).status = 204);
  let stamp = (session a).Session.time_archived in
  check "archived stamped" (stamp <> None);
  check "archived = updated"
    (stamp = Some (session a).Session.time_updated);
  check "archive again 204" ((patch a {|{"archived":true}|}).status = 204);
  check "stamp unchanged on repeat"
    ((session a).Session.time_archived = stamp);
  check "archive b" ((patch b {|{"archived":true}|}).status = 204);
  check "unarchive a" ((patch a {|{"archived":false}|}).status = 204);
  check "stamp cleared" ((session a).Session.time_archived = None);
  check "unarchive again" ((patch a {|{"archived":false}|}).status = 204);
  check "combo c"
    ((patch c
        {|{"title":"combo","metadata":{"k":1},"permissions":[],"archived":true}|})
       .status
     = 204);
  check "same title/metadata/permissions republish"
    ((patch c {|{"title":"combo","metadata":{"k":1},"permissions":[]}|}).status
     = 204);
  check "archived null 204"
    ((patch (List.nth ids 3) {|{"archived":null}|}).status = 204);
  check "archived wrong type 400"
    ((patch (List.nth ids 3) {|{"archived":"yes"}|}).status = 400);
  check "archive missing 404"
    ((patch "ses_par113_missing" {|{"archived":true}|}).status = 404);
  (* events *)
  let rec drain acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> drain (frame :: acc)
    | _ -> List.rev acc
  in
  let events =
    List.map
      (fun frame ->
        let text = String.trim frame in
        let json = String.sub text 5 (String.length text - 5) in
        match Json.parse json with
        | Ok value -> value
        | Error e -> failwith (Json.error_to_string e))
      (drain [])
    |> List.filter (fun event ->
           let type_ = string_field "type" event in
           String.length type_ >= 8 && String.sub type_ 0 8 = "session.")
  in
  let summary =
    List.map
      (fun event ->
        let data =
          match field "data" event with Some data -> data | None -> Json.Null
        in
        let durable =
          match field "durable" event with
          | Some durable -> durable
          | None -> Json.Null
        in
        ( string_field "type" event,
          string_field "sessionID" data,
          (match field "seq" durable with
           | Some (Json.Number n) -> int_of_string n
           | _ -> -1),
          (match field "version" durable with
           | Some (Json.Number n) -> int_of_string n
           | _ -> -1),
          field "location" event <> None ))
      events
  in
  let expected =
    List.map (fun id -> ("session.created", id, 0, 1, true)) ids
    @ [
        ("session.archived", a, 1, 1, false);
        ("session.archived", b, 1, 1, false);
        ("session.unarchived", a, 2, 1, false);
        ("session.renamed", c, 1, 1, false);
        ("session.metadata.updated", c, 2, 1, false);
        ("session.permissions", c, 3, 1, false);
        ("session.archived", c, 4, 1, false);
        ("session.renamed", c, 5, 1, false);
        ("session.metadata.updated", c, 6, 1, false);
        ("session.permissions", c, 7, 1, false);
      ]
  in
  check
    (Printf.sprintf "event sequence (%d vs %d)" (List.length summary)
       (List.length expected))
    (summary = expected);
  (match events with
   | created :: _ ->
       let data =
         match field "data" created with Some data -> data | None -> Json.Null
       in
       check "created data key order"
         (keys data
          = [
              "sessionID";
              "slug";
              "version";
              "projectID";
              "location";
              "subpath";
              "title";
            ]);
       check "created subpath root" (field "subpath" data = Some (Json.String ""))
   | [] -> failwith "par113: no events");
  (* cursor pagination: deterministic updated times, b and c archived *)
  List.iteri
    (fun i id ->
      (session id).Session.time_updated <- Int64.of_int (1000 + (i * 10)))
    ids;
  let list path =
    let response = call "GET" path () in
    check ("list 200 " ^ path) (response.status = 200);
    json_of response
  in
  let page_ids page =
    match field "data" page with
    | Some (Json.Array items) -> List.map (string_field "id") items
    | _ -> failwith "par113: list data"
  in
  let cursor page direction =
    match field "cursor" page with
    | Some cursor -> (
        match field direction cursor with
        | Some (Json.String value) -> Some value
        | Some Json.Null -> None
        | _ -> failwith "par113: cursor shape")
    | None -> failwith "par113: cursor missing"
  in
  let page1 = list "/api/session?limit=2" in
  check "page1 desc" (page_ids page1 = [ List.nth ids 4; List.nth ids 3 ]);
  let next1 = Option.get (cursor page1 "next") in
  let page2 = list ("/api/session?limit=2&cursor=" ^ next1) in
  check "page2" (page_ids page2 = [ c; b ]);
  let next2 = Option.get (cursor page2 "next") in
  let page3 = list ("/api/session?limit=2&cursor=" ^ next2) in
  check "page3" (page_ids page3 = [ a ]);
  let next3 = Option.get (cursor page3 "next") in
  let page4 = list ("/api/session?limit=2&cursor=" ^ next3) in
  check "page beyond empty" (page_ids page4 = []);
  check "empty cursors null"
    (cursor page4 "previous" = None && cursor page4 "next" = None);
  let prev2 = Option.get (cursor page2 "previous") in
  let back = list ("/api/session?limit=2&cursor=" ^ prev2) in
  check "previous page" (page_ids back = page_ids page1);
  (* cursor filters win over query filters *)
  let conflict =
    list ("/api/session?limit=2&archived=true&cursor=" ^ next1)
  in
  check "cursor wins" (page_ids conflict = page_ids page2);
  let archived = list "/api/session?archived=true" in
  check "archived filter" (page_ids archived = [ c; b ]);
  let live1 = list "/api/session?archived=false&limit=2" in
  check "live page1" (page_ids live1 = [ List.nth ids 4; List.nth ids 3 ]);
  let live_next = Option.get (cursor live1 "next") in
  let live2 = list ("/api/session?limit=2&cursor=" ^ live_next) in
  check "live page2 keeps filter" (page_ids live2 = [ a ]);
  let asc = list "/api/session?order=asc&limit=2" in
  check "asc page1" (page_ids asc = [ a; b ]);
  let garbage = call "GET" "/api/session?cursor=!!!garbage!!!" () in
  check "garbage cursor 400" (garbage.status = 400);
  check "garbage cursor tag"
    (string_field "_tag" (json_of garbage) = "InvalidCursorError");
  check "limit 0 400" ((call "GET" "/api/session?limit=0" ()).status = 400);
  print_endline "par113 ok"
