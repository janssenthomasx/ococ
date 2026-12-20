(* Differential oracle for the machine_iroh crate: runs the
   original lib/machine_iroh.ml (against the scripted
   Machine_link stub) over the same vectors as
   machine_iroh_harness.sla. *)

open Machine_iroh

let rec render = function
  | Json.Null -> "null"
  | Json.Bool b -> if b then "true" else "false"
  | Json.Number n -> "n:" ^ n
  | Json.String s -> "[" ^ s ^ "]"
  | Json.Array items -> "[" ^ String.concat "," (List.map render items) ^ "]"
  | Json.Object fields ->
      "{" ^ String.concat "," (List.map (fun (k, v) -> k ^ "=" ^ render v) fields) ^ "}"

let b = function true -> "true" | false -> "false"
let opt_s = function Some s -> "[" ^ s ^ "]" | None -> "none"

let render_step = function
  | Apply_minimal -> "apply_minimal"
  | Bind_addr a -> "bind_addr(" ^ a ^ ")"
  | Apply_n0_disable_relay -> "apply_n0_disable_relay"
  | Apply_n0 -> "apply_n0"
  | Relay_mode_custom urls -> "relay_mode_custom[" ^ String.concat "," urls ^ "]"
  | Secret_key -> "secret_key"
  | Alpns names -> "alpns[" ^ String.concat "," names ^ "]"

let plan name offline relays =
  Printf.printf "%s %s\n" name
    (String.concat ";" (List.map render_step (builder_plan ~offline relays)))

let mode name offline relays =
  Printf.printf "%s %s\n" name
    (match relay_mode_of ~offline relays with
     | Machine_link.Custom_relays -> "custom"
     | Machine_link.Public_relays -> "public")

let path is_relay rtt_ms is_selected = { is_relay; rtt_ms; is_selected }
let desc name paths = Printf.printf "%s %s\n" name (render (describe paths))
let eid name pk =
  Printf.printf "%s [%s]\n" name (endpoint_id { Machine_link.seed = ""; public_key = pk })

let hex_of s =
  let buf = Buffer.create (String.length s * 2) in
  String.iter (fun c -> Buffer.add_string buf (Printf.sprintf "%02x" (Char.code c))) s;
  Buffer.contents buf

let unhex h =
  let n = String.length h / 2 in
  String.init n (fun i -> Char.chr (int_of_string ("0x" ^ String.sub h (2 * i) 2)))

(* scripted carrier *)
let scripted_carrier chunks raises write_fails paths =
  let pos = ref 0 in
  let written = ref [] in
  let drops = ref 0 in
  let carrier =
    carrier
      ~read:(fun _ ->
        if !pos >= List.length chunks then ""
        else
          let i = !pos in
          incr pos;
          if List.nth raises i then failwith "read failed" else List.nth chunks i)
      ~write:(fun bytes ->
        if write_fails then failwith "write failed" else written := bytes :: !written)
      ~drop:(fun () -> incr drops)
      ?paths ()
  in
  (carrier, written, drops)

let recv name carrier =
  Printf.printf "%s %s\n" name
    (match carrier.Machine_link.receive () with
     | Some m -> "[" ^ hex_of m ^ "]"
     | None -> "none")

let () =
  (* constants *)
  Printf.printf "alpn [%s]\n" alpn;
  Printf.printf "chunk %d\n" chunk;
  Printf.printf "max_handshakes %d\n" max_handshakes;
  Printf.printf "deadline_s [%s]\n" (string_of_float deadline_s);
  Printf.printf "stall_s [%s]\n" (string_of_float stall_s);
  Printf.printf "closing_s [%s]\n" (string_of_float closing_s);
  Printf.printf "close_code %d\n" close_code;
  Printf.printf "keep_alive_s [%s]\n" (string_of_float keep_alive_s);
  Printf.printf "idle_timeout_s [%s]\n" (string_of_float idle_timeout_s);
  Printf.printf "load_binding %s\n" (b (load_binding () <> None));
  Printf.printf "no_binding_error [%s]\n" no_binding_error;
  (* builder plans *)
  plan "plan_offline" true None;
  plan "plan_offline_relays" true (Some [ "https://r1" ]);
  plan "plan_no_relays" false (Some []);
  plan "plan_custom" false (Some [ "https://r1"; "http://r2" ]);
  plan "plan_public" false None;
  mode "mode_offline_custom" true (Some [ "https://r1" ]);
  mode "mode_online_custom" false (Some [ "https://r1" ]);
  mode "mode_online_empty" false (Some []);
  mode "mode_online_none" false None;
  (* endpoint id *)
  eid "eid_empty" "";
  eid "eid_zero" "\x00";
  eid "eid_ff" "\xff\xff";
  eid "eid_hello" "hello";
  eid "eid_key" (unhex "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f");
  (* describe *)
  desc "desc_none" [];
  desc "desc_selected_relay" [ path true 12.5 true; path false 3.0 false ];
  desc "desc_direct_first" [ path true 10.0 false; path false 50.0 false ];
  desc "desc_lowest_rtt" [ path false 50.0 false; path false 20.0 false; path false 30.0 false ];
  desc "desc_rtt_int" [ path false 3.0 false ];
  desc "desc_rtt_quarter" [ path false 0.25 false ];
  desc "desc_rtt_hundred" [ path false 100.0 false ];
  desc "desc_rtt_big" [ path false 1e20 false ];
  desc "desc_rtt_small" [ path false 0.0001 false ];
  desc "desc_rtt_tiny" [ path false 0.00001 false ];
  desc "desc_rtt_frac" [ path false 123456.789 false ];
  desc "desc_rtt_zero" [ path false 0.0 false ];
  (* carrier receive *)
  let c1, _, _ = scripted_carrier [ "\x00"; "\x03ab"; "c\x00\x01z" ] [ false; false; false ] false None in
  recv "recv1_a" c1;
  recv "recv1_b" c1;
  recv "recv1_c" c1;
  let c2, _, _ = scripted_carrier [ "\x00\x05ab" ] [ false ] false None in
  recv "recv2_trunc" c2;
  let c3, _, _ = scripted_carrier [ "\x00\x02ab"; "zz" ] [ false; true ] false None in
  recv "recv3_a" c3;
  recv "recv3_raise" c3;
  let c4, _, _ = scripted_carrier [] [] false None in
  recv "recv4_empty" c4;
  let c5, _, _ = scripted_carrier [ "\x01\x00" ^ String.make 256 'x' ] [ false ] false None in
  recv "recv5_big" c5;
  let c6, _, _ = scripted_carrier [ "\x00\x00\x00\x00" ] [ false ] false None in
  recv "recv6_a" c6;
  recv "recv6_b" c6;
  (* carrier send *)
  let s1, w1, d1 = scripted_carrier [] [] false None in
  s1.Machine_link.send "hi";
  Printf.printf "send1 %s drops=%d\n" (hex_of (List.hd !w1)) !d1;
  s1.Machine_link.send (String.make 300 'y');
  Printf.printf "send2 %s drops=%d\n" (hex_of (List.hd !w1)) !d1;
  let s2, _w2, d2 = scripted_carrier [] [] true None in
  s2.Machine_link.send "hi";
  Printf.printf "send_fail drops=%d\n" !d2;
  (* carrier describe *)
  let cd1, _, _ = scripted_carrier [] [] false None in
  Printf.printf "cdesc_none %s\n"
    (match cd1.Machine_link.describe with Some f -> render (f ()) | None -> "nodesc");
  let cd2, _, _ =
    scripted_carrier [] [] false (Some (fun () -> [ path true 7.5 true ]))
  in
  Printf.printf "cdesc_paths %s\n"
    (match cd2.Machine_link.describe with Some f -> render (f ()) | None -> "nodesc");
  (* carrier_of_fd over a socketpair *)
  let local, peer = Unix.socketpair Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  ignore (Unix.write peer (Bytes.of_string "\x00\x03abc\x00\x01z") 0 8);
  let fdc = carrier_of_fd local () in
  recv "fd_recv_a" fdc;
  recv "fd_recv_b" fdc;
  fdc.Machine_link.send "yo";
  let buf = Bytes.create 4 in
  let n = Unix.read peer buf 0 4 in
  Printf.printf "fd_written %s\n" (hex_of (Bytes.sub_string buf 0 n));
  Unix.close peer;
  recv "fd_recv_closed" fdc;
  (* serve_stream *)
  let registry : Machine_link.registry = { relay_mode = Public_relays; configure_count = 0 } in
  let dummy_carrier, _, _ = scripted_carrier [] [] false None in
  let flushes = ref 0 in
  let flush () = incr flushes in
  Machine_link.serve_script := (true, false, 7);
  Printf.printf "ss_admit_no %s\n"
    (match serve_stream registry ~admit:(fun () -> false) ~carrier:dummy_carrier ~flush with
     | Some _ -> "some" | None -> "none");
  Printf.printf "ss_ok %s\n"
    (match serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush with
     | Some c -> "some:" ^ string_of_int c.Machine_link.id | None -> "none");
  Machine_link.serve_script := (false, true, 0);
  flushes := 0;
  let ss_refused =
    serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush
  in
  Printf.printf "ss_refused %s flushes=%d\n"
    (match ss_refused with Some _ -> "some" | None -> "none")
    !flushes;
  Machine_link.serve_script := (false, false, 0);
  flushes := 0;
  let ss_failed =
    serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush
  in
  Printf.printf "ss_failed %s flushes=%d\n"
    (match ss_failed with Some _ -> "some" | None -> "none")
    !flushes;
  (* budget: 32 in flight, 33rd refused *)
  Machine_link.serve_script := (true, false, 9);
  Machine_link.serve_gate := false;
  Machine_link.serve_entered := 0;
  let threads =
    List.init 32 (fun _ ->
        Thread.create
          (fun () ->
            ignore (serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush))
          ())
  in
  while !Machine_link.serve_entered < 32 do
    Thread.delay 0.001
  done;
  Printf.printf "ss_budget %s\n"
    (match serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush with
     | Some _ -> "some" | None -> "none");
  Machine_link.serve_gate := true;
  List.iter Thread.join threads;
  Printf.printf "ss_after_budget %s\n"
    (match serve_stream registry ~admit:(fun () -> true) ~carrier:dummy_carrier ~flush with
     | Some c -> "some:" ^ string_of_int c.Machine_link.id | None -> "none");
  (* with_timeout *)
  Printf.printf "wt_ok %s\n"
    (match with_timeout 1.0 (fun () -> 42) with
     | Some (Ok v) -> "ok:" ^ string_of_int v | Some (Error _) -> "err" | None -> "none");
  Printf.printf "wt_err %s\n"
    (match with_timeout 1.0 (fun () -> failwith "boom") with
     | Some (Ok _) -> "ok" | Some (Error _) -> "err" | None -> "none");
  Printf.printf "wt_timeout %s\n"
    (match with_timeout 0.05 (fun () -> Thread.delay 0.3; 1) with
     | Some (Ok _) -> "ok" | Some (Error _) -> "err" | None -> "none");
  (* flush_stream *)
  let finish_calls = ref 0 and stopped_calls = ref 0 in
  let stream_ok : stream =
    {
      read = (fun _ -> "");
      write_all = (fun _ -> ());
      finish = (fun () -> incr finish_calls);
      stopped = (fun () -> incr stopped_calls);
    }
  in
  flush_stream stream_ok;
  Printf.printf "flush_ok finish=%d stopped=%d\n" !finish_calls !stopped_calls;
  let stream_bad : stream =
    { stream_ok with finish = (fun () -> incr finish_calls; failwith "no") }
  in
  finish_calls := 0;
  stopped_calls := 0;
  flush_stream stream_bad;
  Printf.printf "flush_bad finish=%d stopped=%d\n" !finish_calls !stopped_calls;
  (* serve_incoming *)
  let run_incoming name ~admit ~accept_kind ~stream_kind ~serve_ok ~refused =
    let refuse_calls = ref 0 in
    let close_calls = ref [] in
    let connected = ref 0 in
    let finish_calls = ref 0 in
    let stream : stream =
      {
        read = (fun _ -> "");
        write_all = (fun _ -> ());
        finish = (fun () -> incr finish_calls);
        stopped = (fun () -> ());
      }
    in
    let connection : connection =
      {
        accept_bi =
          (fun () ->
            match stream_kind with
            | 1 -> failwith "no stream"
            | 2 -> Thread.delay 0.3; stream
            | _ -> stream);
        paths = (fun () -> []);
        close = (fun code -> close_calls := code :: !close_calls);
      }
    in
    let incoming : incoming =
      {
        refuse = (fun () -> incr refuse_calls);
        accept =
          (fun () () ->
            match accept_kind with
            | 1 -> failwith "no accept"
            | 2 -> Thread.delay 0.3; connection
            | _ -> connection);
      }
    in
    Machine_link.serve_script := (serve_ok, refused, 11);
    let result =
      serve_incoming ~deadline:0.05 registry ~admit:(fun () -> admit)
        ~connect:(fun _ -> incr connected) incoming
    in
    Printf.printf "%s served=%s refused=%d closes=[%s] flush=%d connected=%d\n" name
      (match result with Some c -> "some:" ^ string_of_int c.Machine_link.id | None -> "none")
      !refuse_calls
      (String.concat "," (List.map string_of_int (List.rev !close_calls)))
      !finish_calls !connected
  in
  run_incoming "si_no_admit" ~admit:false ~accept_kind:0 ~stream_kind:0 ~serve_ok:true ~refused:false;
  run_incoming "si_accept_raise" ~admit:true ~accept_kind:1 ~stream_kind:0 ~serve_ok:true ~refused:false;
  run_incoming "si_accept_timeout" ~admit:true ~accept_kind:2 ~stream_kind:0 ~serve_ok:true ~refused:false;
  run_incoming "si_stream_raise" ~admit:true ~accept_kind:0 ~stream_kind:1 ~serve_ok:true ~refused:false;
  run_incoming "si_stream_timeout" ~admit:true ~accept_kind:0 ~stream_kind:2 ~serve_ok:true ~refused:false;
  run_incoming "si_ok" ~admit:true ~accept_kind:0 ~stream_kind:0 ~serve_ok:true ~refused:false;
  run_incoming "si_refused" ~admit:true ~accept_kind:0 ~stream_kind:0 ~serve_ok:false ~refused:true;
  run_incoming "si_failed" ~admit:true ~accept_kind:0 ~stream_kind:0 ~serve_ok:false ~refused:false;
  (* listen_with *)
  let bind_plan = ref [] in
  let mk_incoming serve_ok =
    let stream : stream =
      {
        read = (fun _ -> "");
        write_all = (fun _ -> ());
        finish = (fun () -> ());
        stopped = (fun () -> ());
      }
    in
    let connection : connection =
      { accept_bi = (fun () -> stream); paths = (fun () -> []); close = (fun _ -> ()) }
    in
    { refuse = (fun () -> ()); accept = (fun () () -> connection) }
  in
  let incomings = ref [ mk_incoming true; mk_incoming true ] in
  let endpoint : endpoint =
    {
      accept_next =
        (fun () ->
          match !incomings with
          | [] -> None
          | inc :: rest ->
              incomings := rest;
              Some inc);
      close_endpoint = (fun () -> ());
      endpoint_id = "ep1";
    }
  in
  let builder : endpoint_builder =
    {
      bind =
        (fun plan seed ->
          bind_plan := plan;
          if seed = "bad" then Error "bind failed" else Ok endpoint);
    }
  in
  let connected = ref 0 in
  Machine_link.serve_script := (true, false, 5);
  (match
     listen_with builder registry ~admit:(fun () -> true)
       ~connect:(fun _ -> incr connected) ~seed:"seed1" ()
   with
   | Error e -> Printf.printf "lw_ok error %s\n" e
   | Ok ep ->
       let deadline = Unix.gettimeofday () +. 5.0 in
       while !connected < 2 && Unix.gettimeofday () < deadline do
         Thread.delay 0.005
       done;
       Printf.printf "lw_ok ep=%s connected=%d mode=%s plan=%s\n" ep.endpoint_id
         !connected
         (match registry.Machine_link.relay_mode with
          | Machine_link.Custom_relays -> "custom" | Machine_link.Public_relays -> "public")
         (String.concat ";" (List.map render_step !bind_plan)));
  (match
     listen_with builder registry ~admit:(fun () -> true)
       ~connect:(fun _ -> ()) ~seed:"bad" ()
   with
   | Error e -> Printf.printf "lw_bind_error [%s]\n" e
   | Ok _ -> Printf.printf "lw_bind_error ok\n");
  (* listen *)
  Printf.printf "listen_err %s\n"
    (match listen registry ~admit:(fun () -> true) () with
     | Error e -> "[" ^ e ^ "]" | Ok _ -> "ok");
  Printf.printf "listen_err_offline %s\n"
    (match listen registry ~admit:(fun () -> true) ~offline:true ~relays:(Some [ "https://r" ]) () with
     | Error e -> "[" ^ e ^ "]" | Ok _ -> "ok")
