open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let contains haystack needle =
  let rec go i =
    i + String.length needle <= String.length haystack
    && (String.sub haystack i (String.length needle) = needle || go (i + 1))
  in
  go 0

let wait_until name condition =
  let rec go tries =
    if condition () then ()
    else if tries = 0 then failwith ("timeout: " ^ name)
    else begin
      Thread.delay 0.02;
      go (tries - 1)
    end
  in
  go 500

let () =
  (* --- Iroh carrier framing (machine-iroh.test.ts) --- *)
  let messages =
    List.init 900 (fun index ->
        let message = Bytes.make 70 (Char.chr (index mod 256)) in
        Bytes.set message 0 (Char.chr ((index lsr 8) land 0xff));
        Bytes.set message 1 (Char.chr (index land 0xff));
        Bytes.to_string message)
  in
  let framed =
    String.concat ""
      (List.map
         (fun message ->
           String.make 1 (Char.chr ((String.length message lsr 8) land 0xff))
           ^ String.make 1 (Char.chr (String.length message land 0xff))
           ^ message)
         messages)
  in
  let chunks = ref [ framed ] in
  let carrier =
    Machine_iroh.carrier
      ~read:(fun _ ->
        match !chunks with
        | [] -> ""
        | chunk :: rest ->
            chunks := rest;
            chunk)
      ~write:(fun _ -> ()) ~drop:(fun () -> ()) ()
  in
  List.iter
    (fun message ->
      assert_eq "iroh many in one read" message
        (Option.get (carrier.Machine_link.receive ())))
    messages;
  assert_true "iroh closed" (carrier.Machine_link.receive () = None);
  let chunks = ref [ "\000\003\001\002\003\000\004\004"; "\005\006\007" ] in
  let carrier =
    Machine_iroh.carrier
      ~read:(fun _ ->
        match !chunks with
        | [] -> ""
        | chunk :: rest ->
            chunks := rest;
            chunk)
      ~write:(fun _ -> ()) ~drop:(fun () -> ()) ()
  in
  assert_eq "iroh split first" "\001\002\003"
    (Option.get (carrier.Machine_link.receive ()));
  assert_eq "iroh split second" "\004\005\006\007"
    (Option.get (carrier.Machine_link.receive ()));
  assert_true "iroh split closed" (carrier.Machine_link.receive () = None);
  (* send framing + drop on write failure *)
  let written = ref "" in
  let dropped = ref false in
  let carrier =
    Machine_iroh.carrier ~read:(fun _ -> "")
      ~write:(fun bytes -> written := bytes)
      ~drop:(fun () -> dropped := true)
      ()
  in
  carrier.Machine_link.send "abc";
  assert_eq "iroh send frame" "\000\003abc" !written;
  let carrier =
    Machine_iroh.carrier ~read:(fun _ -> "")
      ~write:(fun _ -> failwith "stall")
      ~drop:(fun () -> dropped := true)
      ()
  in
  carrier.Machine_link.send "abc";
  assert_true "iroh send failure drops" !dropped;
  (* builder / relay configuration *)
  assert_true "iroh offline plan"
    (Machine_iroh.builder_plan ~offline:true None
     = [
         Machine_iroh.Apply_minimal;
         Machine_iroh.Bind_addr "127.0.0.1:0";
         Machine_iroh.Secret_key;
         Machine_iroh.Alpns [ "opencode-link/1" ];
       ]);
  assert_true "iroh disabled relays plan"
    (Machine_iroh.configure_builder ~offline:false (Some [])
     = [ Machine_iroh.Apply_n0_disable_relay ]);
  assert_true "iroh custom relays after applyN0"
    (Machine_iroh.configure_builder ~offline:false
       (Some [ "https://relay.example" ])
     = [
         Machine_iroh.Apply_n0;
         Machine_iroh.Relay_mode_custom [ "https://relay.example" ];
       ]);
  assert_true "iroh relay mode custom"
    (Machine_iroh.relay_mode_of ~offline:false
       (Some [ "https://relay.example" ])
     = Machine_link.Custom_relays);
  assert_true "iroh relay mode public offline"
    (Machine_iroh.relay_mode_of ~offline:true
       (Some [ "https://relay.example" ])
     = Machine_link.Public_relays);
  assert_true "relay policy direct"
    (Machine_link.relay_policy ~relayed:false Machine_link.Public_relays
     = (4 * 1024 * 1024, None));
  assert_true "relay policy public"
    (Machine_link.relay_policy ~relayed:true Machine_link.Public_relays
     = (64 * 1024, Some 1));
  assert_true "relay policy custom"
    (Machine_link.relay_policy ~relayed:true Machine_link.Custom_relays
     = (256 * 1024, Some 4));
  (* describe: selected wins, else direct before relayed, then rtt *)
  let describe =
    Machine_iroh.describe
      [
        { Machine_iroh.is_relay = true; rtt_ms = 5.0; is_selected = false };
        { Machine_iroh.is_relay = false; rtt_ms = 50.0; is_selected = false };
      ]
  in
  assert_true "describe direct fallback"
    (contains (Json.to_string describe) "\"path\":\"direct\"");
  let describe =
    Machine_iroh.describe
      [
        { Machine_iroh.is_relay = false; rtt_ms = 5.0; is_selected = false };
        { Machine_iroh.is_relay = true; rtt_ms = 50.0; is_selected = true };
      ]
  in
  assert_true "describe selected relayed"
    (contains (Json.to_string describe) "\"path\":\"relayed\"");
  assert_eq "describe no path" "{\"type\":\"iroh\"}"
    (Json.to_string (Machine_iroh.describe []));

  (* --- link over Iroh carrier + hibernation persist/resume --- *)
  (* daemon socket path must fit sun_path; keep temp root short *)
  let dir = Filename.temp_file ~temp_dir:"/tmp" "machine2-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let file = Filename.concat dir "hello.txt" in
  let oc = open_out_bin file in
  output_string oc "hibernated contents";
  close_out oc;
  let home_identity = Option.get (Machine_link.identity_generate ()) in
  let registry = Machine_link.make_registry home_identity in
  Machine_link.configure_relays registry Machine_link.Custom_relays;
  assert_eq "endpoint id is home key"
    (Machine_link.base64url_encode home_identity.public_key)
    (Machine_iroh.endpoint_id home_identity);
  (match Machine_iroh.listen registry ~admit:(fun () -> true) () with
   | Error message ->
       assert_eq "listen no binding" "no Iroh build for this platform" message
   | Ok _ -> failwith "listen should fail without binding");
  let join, _expires =
    match
      Machine_link.invite registry ~name:"iroh-box"
        ~reach:[ Json.Object [ ("type", Json.String "iroh") ] ]
        ~replace:false
    with
    | Ok value -> value
    | Error _ -> failwith "invite"
  in
  let decoded = Option.get (Machine_link.Join.decode join) in
  (* Byte-stream pair with a generation gate on the home side, so the
     hibernated copy stops reading before the resumed copy starts. *)
  let queues = [| Queue.create (); Queue.create () |] in
  let mutex = Mutex.create () in
  let generation = ref 0 in
  let stream_read mine gate =
    let rec go () =
      Mutex.lock mutex;
      let stale = gate <> None && gate <> Some !generation in
      if stale then begin
        Mutex.unlock mutex;
        Thread.delay 0.05;
        go ()
      end
      else if Queue.is_empty queues.(mine) then begin
        Mutex.unlock mutex;
        Thread.delay 0.005;
        go ()
      end
      else begin
        let chunk = Queue.take queues.(mine) in
        Mutex.unlock mutex;
        chunk
      end
    in
    go ()
  in
  let stream_write theirs bytes =
    Mutex.lock mutex;
    Queue.add bytes queues.(theirs);
    Mutex.unlock mutex
  in
  let home_carrier () =
    Machine_iroh.carrier
      ~read:(fun _ -> stream_read 0 (Some !generation))
      ~write:(stream_write 1) ~drop:(fun () -> ())
      ~paths:(fun () ->
        [
          {
            Machine_iroh.is_relay = true;
            rtt_ms = 12.0;
            is_selected = true;
          };
        ])
      ()
  in
  let worker_carrier =
    Machine_iroh.carrier ~read:(fun _ -> stream_read 1 None)
      ~write:(stream_write 0) ~drop:(fun () -> ()) ()
  in
  let worker_identity = Option.get (Machine_link.identity_generate ()) in
  let hello =
    Machine_link.hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:dir
      ~instance:"inst-iroh-1" ~version:"0.2.0" ()
  in
  ignore
    (Thread.create
       (fun () ->
         let worker =
           Machine_link.worker_connect_mux worker_carrier ~home:decoded.home
             ~identity:worker_identity ~secret:decoded.secret ~hello ()
         in
         Machine_link.worker_serve_fs worker ~on_message:(fun _ -> ()))
       ());
  (* admit=false refuses before reading *)
  assert_true "iroh admit refused"
    (Machine_iroh.serve_stream registry ~admit:(fun () -> false)
       ~carrier:(home_carrier ()) ~flush:(fun () -> ())
     = None);
  let persisted = ref None in
  let flushed = ref false in
  let connection =
    match
      Machine_iroh.serve_stream registry ~admit:(fun () -> true)
        ~carrier:(home_carrier ()) ~flush:(fun () -> flushed := true)
    with
    | Some connection -> connection
    | None -> failwith "iroh serve"
  in
  (* serve_stream has no persist hook; re-serve is not possible on the
     same link, so capture persist through a second registry link
     below. This link proves carrier + describe + relay policy. *)
  ignore persisted;
  ignore flushed;
  assert_true "iroh online" (Machine_link.is_online registry "iroh-box");
  let status = Json.to_string (Machine_link.list_json registry) in
  assert_true "iroh status route"
    (contains status "\"type\":\"iroh\"" && contains status "\"relayed\"");
  assert_true "iroh relayed" (Machine_link.connection_relayed connection);
  assert_eq "iroh custom chunk" "262144"
    (string_of_int (Machine_link.transfer_chunk_bytes registry connection));
  (match Machine_link.remote_read connection file with
   | Ok (_info, bytes) -> assert_eq "iroh bulk read" "hibernated contents" bytes
   | Error error -> failwith ("iroh read: " ^ error.Machine_link.message));

  (* Hibernation on a fresh protocol-4 link with persist. *)
  let registry2 = Machine_link.make_registry home_identity in
  let join2, _ =
    match
      Machine_link.invite registry2 ~name:"hib-box"
        ~reach:[ Json.Object [ ("type", Json.String "iroh") ] ]
        ~replace:false
    with
    | Ok value -> value
    | Error _ -> failwith "invite2"
  in
  let decoded2 = Option.get (Machine_link.Join.decode join2) in
  let queues2 = [| Queue.create (); Queue.create () |] in
  let mutex2 = Mutex.create () in
  let generation2 = ref 0 in
  let read2 mine gate =
    let rec go () =
      Mutex.lock mutex2;
      if gate <> None && gate <> Some !generation2 then begin
        Mutex.unlock mutex2;
        Thread.delay 0.05;
        go ()
      end
      else if Queue.is_empty queues2.(mine) then begin
        Mutex.unlock mutex2;
        Thread.delay 0.005;
        go ()
      end
      else begin
        let chunk = Queue.take queues2.(mine) in
        Mutex.unlock mutex2;
        chunk
      end
    in
    go ()
  in
  let write2 theirs bytes =
    Mutex.lock mutex2;
    Queue.add bytes queues2.(theirs);
    Mutex.unlock mutex2
  in
  let home2 () =
    Machine_iroh.carrier ~read:(fun _ -> read2 0 (Some !generation2))
      ~write:(write2 1) ~drop:(fun () -> ()) ()
  in
  let worker2 =
    Machine_iroh.carrier ~read:(fun _ -> read2 1 None) ~write:(write2 0)
      ~drop:(fun () -> ()) ()
  in
  ignore
    (Thread.create
       (fun () ->
         let worker =
           Machine_link.worker_connect_mux worker2 ~home:decoded2.home
             ~identity:worker_identity ~secret:decoded2.secret ~hello ()
         in
         Machine_link.worker_serve_fs worker ~on_message:(fun _ -> ()))
       ());
  let persisted = ref None in
  let persist state = persisted := state in
  let connection2 =
    Machine_link.serve ~persist registry2 (home2 ())
  in
  wait_until "persist after hello" (fun () -> !persisted <> None);
  (match Machine_link.remote_read connection2 file with
   | Ok (_info, bytes) -> assert_eq "pre-hibernate read" "hibernated contents" bytes
   | Error error -> failwith ("pre-hibernate read: " ^ error.Machine_link.message));
  wait_until "persist idle after rpc" (fun () -> !persisted <> None);
  let state = Option.get !persisted in
  assert_eq "resumable machine" "hib-box" state.Machine_link.res_machine;
  assert_true "resumable mux present" (state.Machine_link.mux_state <> None);
  assert_true "resumable key present" (state.Machine_link.res_key <> None);
  let attachment = Machine_link.attachment_json state in
  let attachment_text = Json.to_string attachment in
  assert_true "attachment fits DO limit" (String.length attachment_text < 2048);
  let parsed =
    match Json.parse attachment_text with
    | Ok json -> Option.get (Machine_link.parse_attachment json)
    | Error _ -> failwith "attachment parse"
  in
  assert_eq "attachment machine" "hib-box" parsed.Machine_link.res_machine;
  assert_eq "attachment protocol" "4"
    (string_of_int parsed.Machine_link.res_hello.Machine_link.protocol);
  assert_true "attachment wrong version refused"
    (match Json.parse "{\"v\":2}" with
     | Ok json -> Machine_link.parse_attachment json = None
     | Error _ -> false);
  assert_true "claim socket once"
    (Machine_link.claim_socket ~state_id:"do-1" ~socket_id:"sock-1");
  assert_true "claim socket twice refused"
    (not (Machine_link.claim_socket ~state_id:"do-1" ~socket_id:"sock-1"));
  Machine_link.release_socket ~state_id:"do-1" ~socket_id:"sock-1";
  assert_true "claim after release"
    (Machine_link.claim_socket ~state_id:"do-1" ~socket_id:"sock-1");
  (* Hibernate: stop the old copy, resume from the attachment over the
     same carrier. The worker sees nothing happen. *)
  incr generation2;
  (match connection2.Machine_link.mux with
   | Some mux -> Machine_link.Mux.close_session mux
   | None -> failwith "mux missing");
  Thread.delay 0.1;
  let persisted2 = ref None in
  let resumed =
    Machine_link.resume
      ~persist:(fun state -> persisted2 := state)
      registry2 (home2 ()) parsed
  in
  assert_true "resumed online" (Machine_link.is_online registry2 "hib-box");
  wait_until "persist after resume" (fun () -> !persisted2 <> None);
  (match Machine_link.remote_read resumed file with
   | Ok (_info, bytes) -> assert_eq "resumed read" "hibernated contents" bytes
   | Error error -> failwith ("resumed read: " ^ error.Machine_link.message));
  wait_until "persist idle after resumed rpc" (fun () -> !persisted2 <> None);
  (* Protocol 4 without mux state is refused. *)
  assert_true "resume without mux refused"
    (try
       ignore
         (Machine_link.resume registry2 (home2 ())
            { parsed with Machine_link.mux_state = None });
       false
     with Machine_link.Refused -> true);

  (* --- persistent PTY daemon + handoff + pipes --- *)
  let root = Filename.concat dir "pty-root" in
  (match
     List.find_opt Sys.file_exists
       [
         Filename.concat (Sys.getcwd ()) "_build/default/bin/pty_daemon_main.exe";
         Filename.concat (Sys.getcwd ()) "../bin/pty_daemon_main.exe";
       ]
   with
   | Some binary -> Unix.putenv "OPENCODE_PTY_BIN" binary
   | None -> ());
  let registry_a = Pty.Persistent.make ~root () in
  let terminal =
    match
      Pty.Persistent.create registry_a ~session_id:"ses_1"
        {
          Pty.Persistent.command = Some "/bin/sh";
          args = [ "-c"; "stty -echo; printf 'one\\ntwo\\n'; exec cat" ];
          cwd = Some dir;
          title = "first";
          env = [];
          cols = Some 40;
          rows = Some 4;
        }
    with
    | Ok info -> info
    | Error (`Invalid_cwd (_, m)) -> failwith ("daemon create cwd: " ^ m)
    | Error (`Unavailable m) -> failwith ("daemon create: " ^ m)
  in
  let terminal_id =
    Option.get (Machine_link.string_field terminal "id")
  in
  assert_true "daemon terminal id" (contains terminal_id "pty_persistent_");
  wait_until "daemon snapshot output" (fun () ->
      match Pty.Persistent.snapshot registry_a terminal_id with
      | Some snapshot ->
          contains
            (Option.value (Machine_link.string_field snapshot "text")
               ~default:"")
            "two"
      | None -> false);
  (* registration on disk, protocol 9 *)
  let registrations =
    Sys.readdir root |> Array.to_list
    |> List.filter (fun name ->
           Sys.file_exists (Filename.concat (Filename.concat root name) "service.json"))
  in
  assert_eq "one daemon registration" "1"
    (string_of_int (List.length registrations));
  let registration_text =
    let ic =
      open_in_bin
        (Filename.concat
           (Filename.concat root (List.hd registrations))
           "service.json")
    in
    let text = really_input_string ic (in_channel_length ic) in
    close_in ic;
    text
  in
  assert_true "registration protocol 9" (contains registration_text "\"protocol\":9");
  (* attach + input through the daemon *)
  let seen = Buffer.create 256 in
  let attachment =
    match
      Pty.Persistent.attach registry_a terminal_id ~cursor:0
        ~attachment_id:"att-1" ~role:Pty.Persistent.Controller
        ~takeover:false
        ~on_event:(function
          | Pty.Persistent.Output { data; _ } -> Buffer.add_string seen data
          | _ -> ())
        ~on_end:(fun () -> ())
    with
    | Ok attachment -> attachment
    | Error _ -> failwith "daemon attach"
  in
  assert_true "daemon replay" (contains attachment.replay_data "one");
  attachment.activate ();
  ignore
    (Pty.Persistent.input registry_a terminal_id ~attachment_id:"att-1"
       ~cols:40 ~rows:4 "daemon-input\n");
  wait_until "daemon input echo" (fun () ->
      contains (Buffer.contents seen) "daemon-input");
  attachment.detach ();
  (* pipe process through the daemon *)
  let output_path = Filename.concat dir "pipe-out.txt" in
  let pipe =
    match
      Pty.Persistent.create_pipe registry_a
        {
          Pty.Persistent.program = "/bin/sh";
          args = [ "-c"; "printf 'a\\nb\\n'; printf err >&2" ];
          cwd = dir;
          env = [ ("PATH", "/usr/bin:/bin") ];
          group_id = "ses_1";
          output_path;
          metadata = Json.Object [ ("kind", Json.String "test") ];
        }
    with
    | Ok info -> info
    | Error (`Unavailable message) -> failwith ("pipe unavailable: " ^ message)
    | Error (`Request message) -> failwith ("pipe request: " ^ message)
  in
  let pipe_id = Option.get (Json.find "id" pipe |> Option.map Json.as_int |> Option.join) in
  (match Pty.Persistent.wait_pipe registry_a pipe_id with
   | Ok exited ->
       assert_true "pipe exit code"
         (Json.find "exit_code" exited = Some (Json.Number "0"));
       assert_true "pipe lines"
         (Json.find "output_lines" exited = Some (Json.Number "2"))
   | Error _ -> failwith "pipe wait");
  (match Pty.Persistent.list_pipes registry_a with
   | Ok pipes -> assert_eq "pipe listed" "1" (string_of_int (List.length pipes))
   | Error _ -> failwith "pipe list");
  assert_true "pipe metadata"
    (match Pty.Persistent.set_pipe_metadata registry_a pipe_id
             (Json.Object [ ("kind", Json.String "done") ]) with
     | Ok () -> true
     | Error _ -> false);
  assert_true "pipe terminate"
    (match Pty.Persistent.terminate_pipe registry_a pipe_id with
     | Ok () -> true
     | Error _ -> false);
  (* handoff: prepare, owner goes away, replacement claims *)
  let handoff =
    match Pty.Persistent.handoff registry_a with
    | Some handoff -> handoff
    | None -> failwith "handoff none"
  in
  assert_true "handoff prepared" (Pty.Persistent.handoff_prepared registry_a);
  assert_true "handoff ticket"
    (Machine_link.string_field handoff "ticket" <> None);
  Pty.Persistent.detach_daemon registry_a;
  Thread.delay 0.2;
  let registry_b = Pty.Persistent.make ~root ~handoff () in
  assert_eq "terminal survives handoff" "1"
    (string_of_int
       (List.length (Pty.Persistent.list registry_b (Some "ses_1"))));
  wait_until "snapshot after handoff" (fun () ->
      match Pty.Persistent.snapshot registry_b terminal_id with
      | Some snapshot ->
          contains
            (Option.value (Machine_link.string_field snapshot "text")
               ~default:"")
            "two"
      | None -> false);
  assert_true "remove after handoff"
    (Pty.Persistent.remove registry_b terminal_id);
  Pty.Persistent.shutdown registry_b;
  assert_eq "daemon gone after shutdown" "0"
    (string_of_int
       (List.length (Pty.Persistent.list registry_b (Some "ses_1"))));
  (* expired handoff is discarded, fresh daemon still works *)
  let expired =
    Json.Object
      [
        ("directory", Json.String (Filename.concat root "gone"));
        ("instanceID", Json.String "gone");
        ("ticket", Json.String "gone");
        ("expiresAt", Json.Number "1");
      ]
  in
  let registry_c = Pty.Persistent.make ~root ~handoff:expired () in
  (match
     Pty.Persistent.create registry_c ~session_id:"ses_2"
       {
         Pty.Persistent.command = Some "/bin/sh";
         args = [ "-c"; "exec cat" ];
         cwd = Some dir;
         title = "fresh";
         env = [];
         cols = None;
         rows = None;
       }
   with
   | Ok _ -> ()
   | Error _ -> failwith "fresh after expired handoff");
  Pty.Persistent.shutdown registry_c;
  print_endline "test_machine2 ok"
