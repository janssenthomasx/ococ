(* Differential oracle for bus: real lib/bus.ml + lib/json.ml. *)

let esc s =
  let buf = Buffer.create (String.length s + 8) in
  String.iter
    (fun c ->
      let code = Char.code c in
      if c = '\\' then Buffer.add_string buf "\\\\"
      else if code >= 32 && code <= 126 then Buffer.add_char buf c
      else Buffer.add_string buf (Printf.sprintf "\\x%02x" code))
    s;
  Buffer.contents buf

let line label value = Printf.printf "%s=%s\n" label (esc value)
let bool_s b = if b then "true" else "false"

let payload_s (p : Bus.payload) =
  let envelope =
    match p.durable with
    | None -> "<none>"
    | Some e ->
        Printf.sprintf "%s/%d/v%d" e.aggregate_id e.seq e.version
  in
  Printf.sprintf "%s|%s|%s" p.type_ envelope (Json.to_string p.data)

let try_publish label bus definition data =
  match (try Ok (Bus.publish bus definition data) with Failure m -> Error m) with
  | Ok payload -> line label (payload_s payload)
  | Error message -> line label ("err:" ^ message)

let obj fields = Json.Object fields
let str s = Json.String s
let num n = Json.Number (string_of_int n)

let () =
  let trace = ref [] in
  let bus1 = Bus.create () in
  let def_created =
    Bus.durable ~type_:"session.created" ~version:1 ~aggregate:"sessionID" ()
  in
  let def_ping = Bus.ephemeral ~type_:"ping" () in
  let l1 p = trace := ("L1:" ^ p.Bus.type_) :: !trace in
  let l2 p = trace := ("L2:" ^ p.Bus.type_) :: !trace in
  let unsub1 = Bus.listen bus1 l1 in
  let _ = Bus.listen bus1 l2 in
  try_publish "p1" bus1 def_created (obj [ ("sessionID", str "s1"); ("n", num 1) ]);
  try_publish "p2" bus1 def_created (obj [ ("sessionID", str "s1"); ("n", num 2) ]);
  try_publish "p3" bus1 def_created (obj [ ("sessionID", str "s2") ]);
  try_publish "p4" bus1 def_created (obj [ ("n", num 3) ]);
  try_publish "p5" bus1 def_created (obj [ ("sessionID", num 5) ]);
  try_publish "p6" bus1 def_ping (obj [ ("x", Json.Bool true) ]);
  line "trace1" (String.concat "," (List.rev !trace));
  trace := [];
  unsub1 ();
  try_publish "p7" bus1 def_ping (obj []);
  line "trace2" (String.concat "," (List.rev !trace));
  trace := [];
  let _ = Bus.listen bus1 l1 in
  let unsub_dup = Bus.listen bus1 l1 in
  unsub_dup ();
  try_publish "p8" bus1 def_ping (obj []);
  line "trace3" (String.concat "," (List.rev !trace));
  line "stored1" (string_of_int (List.length (Bus.stored bus1)));
  let bus2 = Bus.create ~persist:true () in
  let def_wrap =
    Bus.durable ~type_:"doc.saved" ~version:2 ~aggregate:"docID"
      ~encode:(fun d -> Json.Object [ ("wrapped", d) ])
      ()
  in
  try_publish "w1" bus2 def_wrap (obj [ ("docID", str "d1"); ("v", num 1) ]);
  try_publish "w2" bus2 def_wrap (obj [ ("docID", str "d1"); ("v", num 2) ]);
  try_publish "w3" bus2 def_ping (obj [ ("x", Json.Bool false) ]);
  let stored_s entries =
    String.concat ";"
      (List.map (fun (t, d) -> t ^ ":" ^ Json.to_string d) entries)
  in
  line "stored2" (stored_s (Bus.stored bus2));
  (match
     (try
        Ok
          (Bus.publish_all bus2
             [ (def_wrap, obj [ ("docID", str "d2") ]);
               (def_wrap, obj [ ("v", num 9) ]);
               (def_wrap, obj [ ("docID", str "d3") ]) ])
      with Failure m -> Error m)
   with
   | Ok _ -> line "all1" "ok"
   | Error m -> line "all1" ("err:" ^ m));
  line "stored3" (stored_s (Bus.stored bus2));
  try_publish "w4" bus2 def_wrap (obj [ ("docID", str "d2") ]);
  (match
     Bus.publish_all bus1
       [ (def_ping, obj [ ("a", num 1) ]);
         (def_created, obj [ ("sessionID", str "s9") ]) ]
   with
   | payloads ->
       line "all2" (String.concat ";" (List.map payload_s payloads)));
  (* Routing *)
  let loc_a : Bus.Routing.location =
    { directory = "/a"; workspace_id = Some "w1" }
  in
  let loc_b : Bus.Routing.location =
    { directory = "/b"; workspace_id = None }
  in
  let loc_json directory workspace =
    obj
      (("directory", str directory)
       ::
       (match workspace with
        | Some w -> [ ("workspaceID", str w) ]
        | None -> []))
  in
  let rtrace = ref [] in
  let rt = Bus.Routing.create () in
  Bus.Routing.seed rt "s1" loc_a;
  Bus.Routing.seed rt "s2" loc_b;
  Bus.Routing.listen rt (fun e -> rtrace := ("RL:" ^ e.Bus.Routing.id) :: !rtrace);
  let sub_all = Bus.Routing.subscribe rt in
  let sub_a = Bus.Routing.subscribe ~scope:loc_a rt in
  let sub_b = Bus.Routing.subscribe ~scope:loc_b rt in
  let sub_at =
    Bus.Routing.subscribe ~scope:loc_a ~types:[ "session.updated" ] rt
  in
  let sub_t = Bus.Routing.subscribe ~types:[ "ping" ] rt in
  let received_ids sub =
    String.concat ","
      (List.map (fun e -> e.Bus.Routing.id) (Bus.Routing.received sub))
  in
  let print_received label =
    line (label ^ ":all") (received_ids sub_all);
    line (label ^ ":a") (received_ids sub_a);
    line (label ^ ":b") (received_ids sub_b);
    line (label ^ ":at") (received_ids sub_at);
    line (label ^ ":t") (received_ids sub_t)
  in
  let rpub label ?id ?location type_ data =
    let event = Bus.Routing.publish ?id ?location rt ~type_ data in
    line label event.Bus.Routing.id;
    print_received label
  in
  rpub "r1" "ping" (obj [ ("n", num 1) ]);
  rpub "r2" "session.updated" (obj [ ("sessionID", str "s1") ]);
  rpub "r3" "session.updated" (obj [ ("sessionID", str "ghost") ]);
  rpub "r4" "session.created"
    (obj [ ("sessionID", str "s3"); ("location", loc_json "/b" None) ]);
  rpub "r5" "session.updated" (obj [ ("sessionID", str "s3") ]);
  rpub "r6" "session.moved"
    (obj
       [ ("sessionID", str "s1"); ("location", loc_json "/c" (Some "w2")) ]);
  rpub "r7" "session.updated" (obj [ ("sessionID", str "s1") ]);
  rpub "r8" ~location:loc_b "session.moved"
    (obj
       [ ("sessionID", str "s1"); ("location", loc_json "/c" (Some "w2")) ]);
  rpub "r9" "session.forked"
    (obj [ ("sessionID", str "s4"); ("parentID", str "s2") ]);
  rpub "r10" "session.updated" (obj [ ("sessionID", str "s4") ]);
  rpub "r11" "session.deleted" (obj [ ("sessionID", str "s2") ]);
  rpub "r12" "session.updated" (obj [ ("sessionID", str "s2") ]);
  rpub "r13" ~location:loc_b "session.updated"
    (obj [ ("sessionID", str "s1") ]);
  rpub "r14" ~id:"custom1" "ping" (obj []);
  rpub "r15" "ping" (obj []);
  line "rtrace" (String.concat "," (List.rev !rtrace));
  (* route / scope_matches on a fresh routing *)
  let rt2 = Bus.Routing.create () in
  Bus.Routing.seed rt2 "s1" loc_a;
  let scopes_s scopes =
    String.concat ","
      (List.map
         (function
           | None -> "<bcast>"
           | Some (l : Bus.Routing.location) ->
               l.directory ^ "|"
               ^ (match l.workspace_id with Some w -> w | None -> "-"))
         scopes)
  in
  line "route1"
    (scopes_s
       (Bus.Routing.route rt2 ~type_:"session.moved"
          (obj
             [ ("sessionID", str "s1");
               ("location", loc_json "/a" (Some "w1")) ])));
  line "route2"
    (scopes_s
       (Bus.Routing.route rt2 ~type_:"session.created"
          (obj [ ("sessionID", str "s9") ])));
  line "route3"
    (scopes_s
       (Bus.Routing.route rt2 ~type_:"session.forked"
          (obj [ ("sessionID", str "s8"); ("parentID", str "ghost") ])));
  line "route4"
    (scopes_s
       (Bus.Routing.route rt2 ~type_:"session.updated"
          (obj [ ("sessionID", str "s1") ])));
  line "route5"
    (scopes_s
       (Bus.Routing.route ~location:loc_b rt2 ~type_:"session.moved"
          (obj
             [ ("sessionID", str "s1"); ("location", loc_json "/b" None) ])));
  line "route6"
    (scopes_s (Bus.Routing.route rt2 ~type_:"other.event" (obj [])));
  line "match1"
    (bool_s (Bus.Routing.scope_matches [ None ] (Some loc_a)));
  line "match2"
    (bool_s (Bus.Routing.scope_matches [ Some loc_a ] None));
  line "match3"
    (bool_s (Bus.Routing.scope_matches [ Some loc_a ] (Some loc_b)));
  line "match4" (bool_s (Bus.Routing.scope_matches [] (Some loc_a)));
  (* replay *)
  let rt3 = Bus.Routing.create () in
  Bus.Routing.seed rt3 "s1" loc_a;
  let sub_a3 = Bus.Routing.subscribe ~scope:loc_a rt3 in
  let sub_b3 = Bus.Routing.subscribe ~scope:loc_b rt3 in
  let sub_all3 = Bus.Routing.subscribe rt3 in
  let received3 label =
    line (label ^ ":a") (received_ids sub_a3);
    line (label ^ ":b") (received_ids sub_b3);
    line (label ^ ":all") (received_ids sub_all3)
  in
  let e1 =
    Bus.Routing.replay rt3 ~id:"r1" ~type_:"session.created"
      (obj
         [ ("sessionID", str "s5");
           ("location", loc_json "/a" (Some "w1")) ])
  in
  line "replay1" (e1.Bus.Routing.id ^ "|" ^ bool_s (e1.location = None));
  received3 "replay1";
  let _ =
    Bus.Routing.publish rt3 ~type_:"session.updated"
      (obj [ ("sessionID", str "s5") ])
  in
  received3 "replay2";
  let _ =
    Bus.Routing.replay rt3 ~id:"r2" ~type_:"session.deleted"
      (obj [ ("sessionID", str "s5") ])
  in
  let _ =
    Bus.Routing.publish rt3 ~type_:"session.updated"
      (obj [ ("sessionID", str "s5") ])
  in
  received3 "replay3";
  let _ =
    Bus.Routing.replay rt3 ~id:"r3" ~type_:"session.forked"
      (obj [ ("sessionID", str "s6"); ("parentID", str "s1") ])
  in
  let _ =
    Bus.Routing.publish rt3 ~type_:"session.updated"
      (obj [ ("sessionID", str "s6") ])
  in
  received3 "replay4";
  let e4 =
    Bus.Routing.replay ~publish_event:true rt3 ~id:"r4"
      ~type_:"session.created"
      (obj [ ("sessionID", str "s7"); ("location", loc_json "/b" None) ])
  in
  line "replay5" e4.Bus.Routing.id;
  received3 "replay5";
  let _ =
    Bus.Routing.publish rt3 ~type_:"session.updated"
      (obj [ ("sessionID", str "s7") ])
  in
  received3 "replay6";
  (* routing publish_all *)
  let rt4 = Bus.Routing.create () in
  let events =
    Bus.Routing.publish_all rt4
      [ ("ping", obj []); ("session.updated", obj [ ("sessionID", str "x") ]) ]
  in
  line "rall"
    (String.concat "," (List.map (fun e -> e.Bus.Routing.id) events))
