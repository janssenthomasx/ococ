open Ocaml_opencode_lib

(* par108: serve event envelope key order + location presence,
   dual-serve v2.5.1: id,created,metadata?,type,location?,data,
   durable?; server.connected is id,type,data. Location stamps
   only location-context publishes. *)

let keys = function
  | Json.Object fields -> List.map fst fields
  | _ -> []

let assert_keys name expected event =
  if keys event <> expected then
    failwith
      (Printf.sprintf "%s: keys [%s] <> [%s]" name
         (String.concat "," (keys event))
         (String.concat "," expected))

let () =
  let data = Json.Object [ ("sessionID", Json.String "ses_1") ] in
  assert_keys "connected" [ "id"; "type"; "data" ]
    (Server_sse.make_event ~type_:"server.connected" ~data ());
  assert_keys "plain" [ "id"; "created"; "type"; "data" ]
    (Server_sse.make_event ~type_:"models-dev.refreshed"
       ~data:(Json.Object []) ());
  assert_keys "full"
    [ "id"; "created"; "metadata"; "type"; "location"; "data"; "durable" ]
    (Server_sse.make_event ~type_:"session.instructions.updated" ~data
       ~metadata:
         (Json.Object
            [ ("instructions", Json.Object [ ("initial", Json.Bool true) ]) ])
       ~location:(Json.Object [ ("directory", Json.String "/work") ])
       ~durable:
         (Json.Object
            [
              ("aggregateID", Json.String "ses_1");
              ("seq", Json.Number "0");
              ("version", Json.Number "1");
            ])
       ());
  (* publish-site location presence *)
  let bus = Server_sse.create_bus () in
  let producer =
    Server_events.create ~directory:"/work" ~project_id:"proj_1" bus
  in
  let sub = Server_sse.subscribe bus () in
  let publish type_ =
    Server_events.publish producer ~type_
      ~data:
        (Json.Object
           [
             ("sessionID", Json.String "ses_1");
             ("location", Json.Object [ ("directory", Json.String "/work") ]);
           ])
  in
  List.iter publish
    [
      "session.created";
      "session.renamed";
      "session.agent.selected";
      "session.model.selected";
      "session.forked";
      "session.moved";
      "session.archived";
      "session.deleted";
      "session.execution.started";
      "session.execution.failed";
      "session.inbox.enqueued";
      "session.inbox.delivered";
      "session.step.started";
      "session.text.delta";
      "session.shell.started";
      "shell.created";
      "provider.updated";
      "models-dev.refreshed";
    ];
  let rec drain acc =
    match Server_sse.poll sub with
    | Some (Ok frame) -> drain (frame :: acc)
    | _ -> List.rev acc
  in
  let frames = drain [] in
  let events =
    List.map
      (fun frame ->
        let text = String.trim frame in
        let json = String.sub text 5 (String.length text - 5) in
        match Json.parse json with
        | Ok event -> event
        | Error _ -> failwith ("bad frame " ^ frame))
      frames
  in
  let expected =
    [
      ("session.created", true);
      ("session.renamed", false);
      ("session.agent.selected", false);
      ("session.model.selected", false);
      ("session.forked", false);
      ("session.moved", false);
      ("session.archived", false);
      ("session.deleted", false);
      ("session.execution.started", false);
      ("session.execution.failed", false);
      ("session.inbox.enqueued", true);
      ("session.inbox.delivered", true);
      ("session.step.started", true);
      ("session.text.delta", true);
      ("session.shell.started", true);
      ("shell.created", true);
      ("provider.updated", true);
      ("models-dev.refreshed", false);
    ]
  in
  if List.length events <> List.length expected then
    failwith "event count";
  List.iter2
    (fun event (type_, with_location) ->
      let actual_type =
        match Json.find "type" event with
        | Some (Json.String t) -> t
        | _ -> "?"
      in
      if actual_type <> type_ then failwith ("type " ^ actual_type);
      let has_location = Json.find "location" event <> None in
      if has_location <> with_location then
        failwith (type_ ^ " location presence");
      let expected_keys =
        [ "id"; "created"; "type" ]
        @ (if with_location then [ "location" ] else [])
        @ [ "data" ]
        @ (if Protocol.is_durable_event_type type_ then [ "durable" ]
           else [])
      in
      assert_keys type_ expected_keys event)
    events expected;
  print_endline "test_par108 ok"
