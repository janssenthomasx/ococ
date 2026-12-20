(* Differential oracle for the server_sse crate. Mirrors
   server_sse_harness.sla line for line, driving the real
   lib/server_sse.ml over stub Http_server/Protocol/Bus/
   Message surfaces (deterministic ascending/ms feeds, fixed
   http date, seeded Random for uuid shape checks). *)
open Server_sse

let esc s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '\n' -> Buffer.add_string buf "<LF>"
      | '\r' -> Buffer.add_string buf "<CR>"
      | '\t' -> Buffer.add_string buf "<TAB>"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let pline label value = Printf.printf "%s %s\n" label value
let pbool label b = pline label (if b then "true" else "false")
let pint label v = pline label (string_of_int v)

let replace_all s needle repl =
  if needle = "" then s
  else
    let buf = Buffer.create (String.length s) in
    let n = String.length needle in
    let i = ref 0 in
    while !i < String.length s do
      if !i + n <= String.length s && String.sub s !i n = needle then begin
        Buffer.add_string buf repl;
        i := !i + n
      end
      else begin
        Buffer.add_char buf s.[!i];
        incr i
      end
    done;
    Buffer.contents buf

let uuid_shape u =
  String.length u = 36
  && u.[8] = '-' && u.[13] = '-' && u.[18] = '-' && u.[23] = '-'
  && u.[14] = '4'
  && (u.[19] = '8' || u.[19] = '9' || u.[19] = 'a' || u.[19] = 'b')
  &&
  let ok = ref true in
  for i = 0 to 35 do
    if not (i = 8 || i = 13 || i = 18 || i = 23) then
      let c = u.[i] in
      if not ((c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) then ok := false
  done;
  !ok

let ev id type_ data = make_event ~id ~type_ ~data ()

let drain bus sub label =
  let rec go () =
    match poll sub with
    | Some (Ok text) ->
        pline (label ^ " ok") (esc text);
        go ()
    | Some (Error e) -> pline (label ^ " err") (error_to_string e)
    | None -> pline (label ^ " none") "-"
  in
  ignore bus;
  go ()

let loc dir : Bus.Routing.location = { directory = dir; workspace_id = None }

let loc_ws dir ws : Bus.Routing.location =
  { directory = dir; workspace_id = Some ws }

let req_with query headers : Http_server.request =
  { method_ = "GET"; path = "/api/event"; query; headers; body = "" }

let print_headers label headers =
  List.iter (fun (n, v) -> Printf.printf "%s h %s=%s\n" label n v) headers

let encode_mode1 e =
  if event_type e = Some "rpc.boom" then failwith "boom" else frame e

let encode_mode2 _ = failwith "always"

let section_a () =
  pint "capacity" subscriber_capacity;
  pbool "heartbeat-interval-15" (heartbeat_interval = 15.0);
  pline "heartbeat-frame" (esc heartbeat_frame);
  pline "err-overflow" (error_to_string (Subscriber_overflow { capacity = 4096 }));
  pline "err-overflow3" (error_to_string (Subscriber_overflow { capacity = 3 }));
  pline "err-encoding"
    (error_to_string (Encoding_error { event_id = "evt_9"; event_type = "session.created" }));
  pline "err-encoding-empty"
    (error_to_string (Encoding_error { event_id = ""; event_type = "" }))

let type_case label event =
  (match event_type event with
   | Some x -> pline (label ^ " type") x
   | None -> pline (label ^ " type") "none");
  pline (label ^ " id") (event_id event);
  pbool (label ^ " public") (is_public_event event)

let section_b () =
  let m1 =
    make_event ~type_:"session.created"
      ~data:(Json.Object [ ("sessionID", Json.String "s1"); ("n", Json.Number "1") ])
      ()
  in
  pline "mk-basic" (esc (frame m1));
  let m2 = make_event ~id:"evt_fixed" ~type_:"session.created" ~data:(Json.Object []) () in
  pline "mk-fixed-id" (esc (frame m2));
  let m3 =
    make_event
      ~metadata:(Json.Object [ ("a", Json.Bool true) ])
      ~location:(Json.Object [ ("directory", Json.String "/tmp/x") ])
      ~durable:(Json.Object [ ("v", Json.Number "2") ])
      ~type_:"session.moved"
      ~data:(Json.Object [ ("sessionID", Json.String "s1") ])
      ()
  in
  pline "mk-full" (esc (frame m3));
  let m4 =
    make_event ~type_:"server.connected"
      ~data:(Json.Object [ ("stream", Json.String "abc") ])
      ()
  in
  pline "mk-connected" (esc (frame m4));
  let m5 =
    make_event ~id:"evt_conn"
      ~metadata:(Json.Object [ ("m", Json.Null) ])
      ~durable:(Json.Object [])
      ~type_:"server.connected" ~data:(Json.Object []) ()
  in
  pline "mk-connected-full" (esc (frame m5));
  let tricky = "a\"b\nc\\d\x01e\tf" in
  let m6 =
    make_event ~id:"evt_esc" ~type_:"session.text.delta"
      ~data:(Json.Object [ ("s", Json.String tricky) ])
      ()
  in
  pline "mk-escapes" (esc (frame m6));
  type_case "tc-made" m1;
  type_case "tc-string" (Json.String "x");
  type_case "tc-notype" (Json.Object [ ("id", Json.String "evt_1") ]);
  type_case "tc-numtype"
    (Json.Object [ ("type", Json.Number "5"); ("id", Json.Number "7") ]);
  type_case "tc-rpc" (Json.Object [ ("type", Json.String "rpc.custom") ]);
  type_case "tc-rpcdot" (Json.Object [ ("type", Json.String "rpc.") ]);
  type_case "tc-rpcbare" (Json.Object [ ("type", Json.String "rpc") ]);
  type_case "tc-unknown" (Json.Object [ ("type", Json.String "unknown.thing") ]);
  type_case "tc-connected" (Json.Object [ ("type", Json.String "server.connected") ]);
  type_case "tc-null" Json.Null

let section_c () =
  for _ = 1 to 3 do
    let u = random_uuid () in
    pbool "uuid-shape" (uuid_shape u);
    pint "uuid-len" (String.length u)
  done

let section_d () =
  let bus = create_bus () in
  let s0 = subscribe bus () in
  pint "d count" (subscriber_count bus);
  pbool "d sub-id-shape" (uuid_shape (subscription_id s0));
  publish bus
    (ev "evt_a" "session.created"
       (Json.Object
          [ ("sessionID", Json.String "s1");
            ("location", Json.Object [ ("directory", Json.String "/a") ]) ]));
  publish bus (ev "evt_x" "unknown.thing" (Json.Object []));
  publish bus
    (ev "evt_b" "session.text.delta"
       (Json.Object [ ("sessionID", Json.String "s1"); ("text", Json.String "hi") ]));
  publish bus (ev "evt_c" "rpc.custom" (Json.Object [ ("k", Json.Bool false) ]));
  pint "d pending" (pending s0);
  drain bus s0 "d poll";
  pint "d pending-after" (pending s0)

let section_e () =
  let bus = create_bus () in
  let sa = subscribe bus ~types:[ "session.created"; "session.deleted" ] () in
  let sb = subscribe bus ~types:[] () in
  let sc = subscribe bus ~types:[ "rpc.custom" ] () in
  publish bus (ev "evt_e1" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  publish bus (ev "evt_e2" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s1") ]));
  publish bus (ev "evt_e3" "rpc.custom" (Json.Object []));
  publish bus (ev "evt_e4" "session.deleted" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain bus sa "e A";
  drain bus sb "e B";
  drain bus sc "e C"

let drain4 bus g a b b2 tag =
  drain bus g (tag ^ " G");
  drain bus a (tag ^ " A");
  drain bus b (tag ^ " B");
  drain bus b2 (tag ^ " B2")

let section_f () =
  let bus = create_bus () in
  let sg = subscribe bus () in
  let sa = subscribe bus ~scope:(loc "/a") () in
  let sb = subscribe bus ~scope:(loc "/b") () in
  let sb2 = subscribe bus ~scope:(loc_ws "/b" "w1") () in
  seed_session bus "s0" (loc "/b");
  publish bus
    (ev "evt_f1" "session.created"
       (Json.Object
          [ ("sessionID", Json.String "s1");
            ("location", Json.Object [ ("directory", Json.String "/a") ]) ]));
  drain4 bus sg sa sb sb2 "f1";
  publish bus (ev "evt_f2" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain4 bus sg sa sb sb2 "f2";
  publish bus (ev "evt_f3" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s0") ]));
  drain4 bus sg sa sb sb2 "f3";
  publish bus (ev "evt_f4" "session.text.delta" (Json.Object [ ("sessionID", Json.String "ghost") ]));
  drain4 bus sg sa sb sb2 "f4";
  publish bus
    (ev "evt_f5" "session.moved"
       (Json.Object
          [ ("sessionID", Json.String "s1");
            ("location", Json.Object [ ("directory", Json.String "/b") ]) ]));
  drain4 bus sg sa sb sb2 "f5";
  publish bus (ev "evt_f6" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain4 bus sg sa sb sb2 "f6";
  publish bus
    (ev "evt_f7" "session.forked"
       (Json.Object [ ("sessionID", Json.String "s2"); ("parentID", Json.String "s1") ]));
  drain4 bus sg sa sb sb2 "f7";
  publish bus (ev "evt_f8" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s2") ]));
  drain4 bus sg sa sb sb2 "f8";
  publish bus (ev "evt_f9" "session.deleted" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain4 bus sg sa sb sb2 "f9";
  publish bus (ev "evt_f10" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain4 bus sg sa sb sb2 "f10";
  publish bus (ev "evt_f11" "model.updated" (Json.Object []));
  drain4 bus sg sa sb sb2 "f11";
  publish bus (ev "evt_f12" "session.created" (Json.Object [ ("sessionID", Json.String "s3") ]));
  drain4 bus sg sa sb sb2 "f12";
  publish bus (ev "evt_f13" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s3") ]));
  drain4 bus sg sa sb sb2 "f13";
  publish bus
    (make_event ~id:"evt_f14"
       ~location:(Json.Object [ ("directory", Json.String "/a") ])
       ~type_:"session.text.delta"
       ~data:(Json.Object [ ("sessionID", Json.String "s0") ])
       ());
  drain4 bus sg sa sb sb2 "f14";
  publish bus
    (make_event ~id:"evt_f15"
       ~location:(Json.Object [ ("directory", Json.String "/a") ])
       ~type_:"session.moved"
       ~data:
         (Json.Object
            [ ("sessionID", Json.String "s9");
              ( "location",
                Json.Object
                  [ ("directory", Json.String "/b"); ("workspaceID", Json.String "w1") ] ) ])
       ());
  drain4 bus sg sa sb sb2 "f15";
  publish bus (ev "evt_f16" "session.text.delta" (Json.Object [ ("sessionID", Json.String "s9") ]));
  drain4 bus sg sa sb sb2 "f16";
  publish bus (Json.Object [ ("data", Json.Object []) ]);
  drain4 bus sg sa sb sb2 "f17"

let section_g () =
  let bus = create_bus ~capacity:3 () in
  let s0 = subscribe bus () in
  let s1 = subscribe bus () in
  for i = 1 to 3 do
    publish bus
      (ev (Printf.sprintf "evt_g%d" i) "session.created"
         (Json.Object [ ("sessionID", Json.String "s1") ]))
  done;
  pint "g pending0" (pending s0);
  pint "g count" (subscriber_count bus);
  publish bus (ev "evt_g4" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  pint "g count-after-overflow" (subscriber_count bus);
  drain bus s0 "g0";
  drain bus s1 "g1";
  publish bus (ev "evt_g5" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  let s2 = subscribe bus () in
  publish bus (ev "evt_g6" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  pint "g count-final" (subscriber_count bus);
  drain bus s2 "g2";
  let bus0 = create_bus ~capacity:0 () in
  let sz = subscribe bus0 () in
  publish bus0 (ev "evt_gz" "session.created" (Json.Object []));
  pint "g0 count" (subscriber_count bus0);
  drain bus0 sz "gz"

let section_h () =
  let bus = create_bus ~encode:encode_mode1 () in
  let sa = subscribe bus ~types:[ "session.created" ] () in
  let sb = subscribe bus () in
  publish bus (ev "evt_h1" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  publish bus (ev "evt_boom" "rpc.boom" (Json.Object []));
  pint "h count" (subscriber_count bus);
  drain bus sa "h A";
  drain bus sb "h B";
  let bus2 = create_bus ~encode:encode_mode1 () in
  let sf = subscribe bus2 ~types:[ "session.created" ] () in
  publish bus2 (ev "evt_boom2" "rpc.boom" (Json.Object []));
  pint "h2 count" (subscriber_count bus2);
  pbool "h2 failure" (failure sf <> None);
  drain bus2 sf "h2";
  publish bus2 (ev "evt_h4" "session.created" (Json.Object []));
  drain bus2 sf "h2b";
  let bus3 = create_bus ~encode:encode_mode2 () in
  let s3 = subscribe bus3 () in
  publish bus3 (ev "evt_h5" "session.created" (Json.Object []));
  drain bus3 s3 "h3";
  let bus4 = create_bus ~encode:encode_mode1 () in
  let s4 = subscribe bus4 () in
  publish bus4
    (Json.Object [ ("type", Json.String "rpc.boom"); ("data", Json.Object []) ]);
  drain bus4 s4 "h4"

let section_i () =
  let ext_open_id = ref "" in
  let xe1 = ev "evt_e1" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]) in
  let xe2 = ev "evt_e2" "internal.thing" (Json.Object []) in
  let xe3 = ev "evt_e3" "rpc.custom" (Json.Object []) in
  let evs1 = [ xe1; xe2; xe3 ] in
  let evs2 = [ ev "evt_e4" "session.created" (Json.Object []) ] in
  let exts =
    [ { open_ = (fun id send -> ext_open_id := id; List.iter send evs1) };
      { open_ = (fun _ _ -> failwith "open fail") } ]
  in
  ignore evs2;
  let bus = create_bus ~extensions:exts () in
  let s0 = subscribe bus ~types:[ "session.deleted" ] () in
  pbool "i ext-open-id-shape" (uuid_shape !ext_open_id);
  pint "i pending" (pending s0);
  publish bus (ev "evt_d1" "session.deleted" (Json.Object [ ("sessionID", Json.String "s1") ]));
  publish bus (ev "evt_c1" "session.created" (Json.Object [ ("sessionID", Json.String "s1") ]));
  drain bus s0 "i";
  let evs3 =
    List.init 4 (fun i -> ev (Printf.sprintf "evt_x%d" (i + 1)) "session.created" (Json.Object []))
  in
  let exts3 = [ { open_ = (fun _ send -> List.iter send evs3) } ] in
  let bus3 = create_bus ~capacity:2 ~extensions:exts3 () in
  let s3 = subscribe bus3 () in
  pint "i3 count" (subscriber_count bus3);
  drain bus3 s3 "i3";
  let yb = ev "evt_eb" "rpc.boom" (Json.Object []) in
  let yc = ev "evt_ec" "session.created" (Json.Object []) in
  let evs4 = [ yb; yc ] in
  let exts4 = [ { open_ = (fun _ send -> List.iter send evs4) } ] in
  let bus4 = create_bus ~encode:encode_mode1 ~extensions:exts4 () in
  let s4 = subscribe bus4 () in
  pbool "i4 failure" (failure s4 <> None);
  drain bus4 s4 "i4"

let section_j () =
  let bus = create_bus () in
  let s0 = subscribe bus () in
  let s1 = subscribe bus () in
  publish bus (ev "evt_j1" "session.created" (Json.Object []));
  close bus s0;
  pint "j count" (subscriber_count bus);
  publish bus (ev "evt_j2" "session.created" (Json.Object []));
  drain bus s0 "j0";
  drain bus s1 "j1";
  close bus s0;
  pint "j count-after-reclose" (subscriber_count bus);
  pbool "j0 failure" (failure s0 <> None)

let types_case label query =
  let req = req_with query [] in
  match types_of_request req with
  | Some types -> Printf.printf "%s some %s\n" label (String.concat " " types)
  | None -> pline label "none"

let section_k () =
  types_case "k empty" [];
  types_case "k one" [ ("types", "session.created") ];
  types_case "k multi"
    [ ("types", "a"); ("types", "b"); ("x", "1"); ("types", "c") ];
  types_case "k value-only" [ ("x", "types") ];
  types_case "k case" [ ("Types", "session.created") ];
  let inv =
    invalid_types
      [ "session.created"; "server.connected"; "bogus"; "rpc.x"; "rpc.";
        "session.deleted" ]
  in
  Printf.printf "k invalid %s\n" (String.concat " " inv);
  let r1 = invalid_types_response (req_with [] []) in
  pint "k resp status" r1.Http_server.status;
  print_headers "k resp" r1.Http_server.headers;
  pline "k resp body" (esc r1.Http_server.body);
  let r2 =
    invalid_types_response (req_with [] [ ("origin", "https://opencode.ai") ])
  in
  print_headers "k resp-cors" r2.Http_server.headers;
  let r3 =
    invalid_types_response (req_with [] [ ("origin", "https://evil.example") ])
  in
  print_headers "k resp-nocors" r3.Http_server.headers

let head_case label req = pline label (esc (response_head_for req))

let section_l () =
  pline "l head-default" (esc response_head);
  head_case "l head-localhost" (req_with [] [ ("origin", "http://localhost:3000") ]);
  head_case "l head-sub" (req_with [] [ ("origin", "https://sub.opencode.ai") ]);
  head_case "l head-evil" (req_with [] [ ("origin", "https://opencode.ai.evil.com") ]);
  head_case "l head-oc" (req_with [] [ ("origin", "oc://renderer") ]);
  head_case "l head-tauri" (req_with [] [ ("origin", "tauri://localhost") ]);
  Http_server.set_cors_origins [ "https://extra.example" ];
  head_case "l head-extra" (req_with [] [ ("origin", "https://extra.example") ]);
  Http_server.set_cors_origins [];
  head_case "l head-case" (req_with [] [ ("Origin", "https://opencode.ai") ]);
  head_case "l head-labels" (req_with [] [ ("origin", "https://a-b.c.opencode.ai") ]);
  head_case "l head-upper" (req_with [] [ ("origin", "https://UP.opencode.ai") ]);
  pline "l chunk-empty" (esc (chunk_frame ""));
  pline "l chunk-abc" (esc (chunk_frame "abc"));
  pline "l chunk-16" (esc (chunk_frame "0123456789abcdef"));
  pline "l chunk-255" (esc (chunk_frame (String.make 255 'a')));
  let bus = create_bus () in
  let s0 = subscribe bus () in
  let cf = connected_frame s0 in
  pline "l connected" (esc (replace_all cf (subscription_id s0) "UUID"));
  let s1 = subscribe bus () in
  let cf2 = connected_frame s1 in
  pbool "l connected-normalized-eq"
    (replace_all cf (subscription_id s0) "UUID"
     = replace_all cf2 (subscription_id s1) "UUID")

let section_m () =
  let bus = create_bus () in
  let s0 = subscribe bus () in
  let fd, _peer = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let conn : connection =
    { fd; sub = s0; out = ""; out_offset = 0; next_heartbeat = 0.0; done_ = false }
  in
  queue_out conn (response_head_for (req_with [] []));
  queue_out conn (chunk_frame (connected_frame s0));
  queue_out conn (chunk_frame heartbeat_frame);
  publish bus (ev "evt_m1" "session.created" (Json.Object []));
  publish bus (ev "evt_m2" "session.deleted" (Json.Object []));
  pump conn;
  pline "m out" (esc (replace_all conn.out (subscription_id s0) "UUID"));
  pbool "m done" conn.done_;
  pbool "m drained" (out_drained conn);
  conn.out_offset <- 10;
  queue_out conn "XYZ";
  pline "m compacted" (esc (replace_all conn.out (subscription_id s0) "UUID"));
  pint "m offset" conn.out_offset;
  pump conn;
  pbool "m done2" conn.done_;
  let bus2 = create_bus ~capacity:1 () in
  let sz = subscribe bus2 () in
  publish bus2 (ev "evt_m3" "session.created" (Json.Object []));
  publish bus2 (ev "evt_m4" "session.created" (Json.Object []));
  let connz : connection =
    { fd; sub = sz; out = ""; out_offset = 0; next_heartbeat = 0.0; done_ = false }
  in
  pump connz;
  pline "m overflow-out" (esc connz.out);
  pbool "m overflow-done" connz.done_;
  pbool "m overflow-drained" (out_drained connz);
  connz.out_offset <- String.length connz.out;
  pbool "m overflow-drained2" (out_drained connz)

let () =
  Random.init 42;
  section_a ();
  section_b ();
  section_c ();
  section_d ();
  section_e ();
  section_f ();
  section_g ();
  section_h ();
  section_i ();
  section_j ();
  section_k ();
  section_l ();
  section_m ()
