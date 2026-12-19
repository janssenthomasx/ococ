open Ocaml_opencode_lib

(* par110: dual-serve v2.5.1 event envelope fixes.
   - durable version 2 for session.deleted / session.forked /
     session.instructions.updated / session.tool.success /
     session.tool.failed, version 1 otherwise
     (schema/session-event.ts).
   - session.instructions.updated publish shape: initial baseline
     carries metadata {instructions:{initial:true}}, location,
     durable v2, data {sessionID, delta} with no text; a later
     delta carries text and no metadata.
   - synthetic enqueued location by publish site: the synthetic
     (and compact) endpoint publishes globally (no location),
     prompt/shell synthetic publish inside a location context. *)

let keys = function Json.Object fields -> List.map fst fields | _ -> []

let assert_keys name expected event =
  if keys event <> expected then
    failwith
      (Printf.sprintf "%s: keys [%s] <> [%s]" name
         (String.concat "," (keys event))
         (String.concat "," expected))

let () =
  List.iter
    (fun type_ ->
      if Protocol.durable_version type_ <> 2 then
        failwith (type_ ^ " durable version"))
    [
      "session.deleted";
      "session.forked";
      "session.instructions.updated";
      "session.tool.success";
      "session.tool.failed";
    ];
  List.iter
    (fun type_ ->
      if Protocol.durable_version type_ <> 1 then
        failwith (type_ ^ " durable version 1"))
    [ "session.created"; "session.inbox.enqueued"; "session.renamed" ];
  let bus = Server_sse.create_bus () in
  let producer =
    Server_events.create ~directory:"/work" ~project_id:"proj_1" bus
  in
  let sub = Server_sse.subscribe bus () in
  let synthetic_item =
    Json.Object
      [
        ("type", Json.String "synthetic");
        ("delivery", Json.String "steer");
        ("payload", Json.Object [ ("text", Json.String "hi") ]);
      ]
  in
  (* synthetic endpoint site: no location *)
  Server_events.inbox_enqueued producer ~location:false ~session_id:"ses_1"
    ~inbox_id:"msg_1" ~item:synthetic_item;
  (* shell synthetic site: location *)
  Server_events.inbox_enqueued producer ~location:true ~session_id:"ses_1"
    ~inbox_id:"msg_2" ~item:synthetic_item;
  Server_events.instructions_updated producer ~session_id:"ses_1"
    ~delta:
      (Json.Object
         [ ("core/codemode", Json.String (String.make 64 'a')) ])
    ~text:"" ~initial:true;
  Server_events.instructions_updated producer ~session_id:"ses_1"
    ~delta:(Json.Object [ ("core/codemode", Json.String "removed") ])
    ~text:"Instructions updated" ~initial:false;
  Server_events.session_deleted producer ~session_id:"ses_1";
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
        | Ok event -> event
        | Error _ -> failwith ("bad frame " ^ frame))
      (drain [])
  in
  (match events with
   | [ enq_global; enq_located; initial; delta; deleted ] ->
       assert_keys "synthetic endpoint enqueued"
         [ "id"; "created"; "type"; "data"; "durable" ]
         enq_global;
       assert_keys "shell synthetic enqueued"
         [ "id"; "created"; "type"; "location"; "data"; "durable" ]
         enq_located;
       assert_keys "instructions initial"
         [ "id"; "created"; "metadata"; "type"; "location"; "data"; "durable" ]
         initial;
       (match Json.find "metadata" initial with
        | Some metadata ->
            if
              Json.to_string metadata
              <> {|{"instructions":{"initial":true}}|}
            then failwith "initial metadata"
        | None -> failwith "initial metadata missing");
       (match Json.find "data" initial with
        | Some data ->
            assert_keys "instructions initial data" [ "sessionID"; "delta" ]
              data
        | None -> failwith "initial data missing");
       assert_keys "instructions delta"
         [ "id"; "created"; "type"; "location"; "data"; "durable" ]
         delta;
       (match Json.find "data" delta with
        | Some data ->
            assert_keys "instructions delta data"
              [ "sessionID"; "delta"; "text" ] data
        | None -> failwith "delta data missing");
       assert_keys "deleted" [ "id"; "created"; "type"; "data"; "durable" ]
         deleted;
       let version event =
         match Json.find "durable" event with
         | Some durable -> (
             match Json.find "version" durable with
             | Some (Json.Number n) -> n
             | _ -> "?")
         | None -> "none"
       in
       if version enq_global <> "1" then failwith "enqueued version";
       if version initial <> "2" then failwith "instructions version";
       if version deleted <> "2" then failwith "deleted version"
   | _ -> failwith "event count");
  print_endline "test_par110 ok"
