open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

let hex text =
  let buf = Buffer.create (String.length text * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) text;
  Buffer.contents buf

let carrier_pair () =
  let queues = [| Queue.create (); Queue.create () |] in
  let mutex = Mutex.create () in
  let condition = Condition.create () in
  let make mine theirs =
    {
      Machine_link.send =
        (fun message ->
          Mutex.lock mutex;
          Queue.add message queues.(theirs);
          Condition.broadcast condition;
          Mutex.unlock mutex);
      receive =
        (fun () ->
          Mutex.lock mutex;
          while Queue.is_empty queues.(mine) do
            Condition.wait condition mutex
          done;
          let message = Queue.take queues.(mine) in
          Mutex.unlock mutex;
          Some message);
      describe = None;
    }
  in
  (make 0 1, make 1 0)

let () =
  let module Mux = Machine_link.Mux in
  (* Pinned mux-v1 vectors *)
  let settings =
    Mux.Settings
      {
        Mux.control_credit = 524288;
        max_bulk_payload = Some 65514;
        channels = [ "bulk-read"; "bulk-write" ];
      }
  in
  (match Mux.encode_frame settings with
   | Ok bytes ->
       assert_eq "settings vector"
         "10000000007b2276657273696f6e223a312c22636f6e74726f6c437265646974223a3532343238382c226d617842756c6b5061796c6f6164223a36353531342c226368616e6e656c73223a5b2262756c6b2d72656164222c2262756c6b2d7772697465225d7d"
         (hex bytes);
       assert_true "is mux" (Mux.is_mux_frame bytes)
   | Error _ -> failwith "settings encode");
  (match
     Mux.encode_frame
       (Mux.Open
          ( 3,
            Mux.Bulk_read
              {
                path = "/work/data.bin";
                range = Some (0, 1048576);
                initial_credit = 4194304;
              } ))
   with
   | Ok bytes ->
       assert_eq "open vector"
         "20000000037b226b696e64223a2262756c6b2d72656164222c2270617468223a222f776f726b2f646174612e62696e222c2272616e6765223a7b226f6666736574223a302c226c656e677468223a313034383537367d2c22696e697469616c437265646974223a343139343330347d"
         (hex bytes)
   | Error _ -> failwith "open encode");
  (match
     Mux.encode_frame
       (Mux.Data
          { channel = 1; fin = false; msg_end = true; payload = "{\"type\":\"fs\"}" })
   with
   | Ok bytes ->
       assert_eq "data vector" "42000000017b2274797065223a226673227d" (hex bytes);
       assert_true "continues false" (not (Mux.continues bytes))
   | Error _ -> failwith "data encode");
  assert_true "bad channel 0 data"
    (Mux.decode_frame (Machine_link.hex_bytes "4000000000") = Error Mux.Bad_frame);
  assert_true "control fin refused"
    (Mux.encode_frame
       (Mux.Data { channel = 1; fin = true; msg_end = false; payload = "" })
     = Error Mux.Bad_frame);

  (* Protocol 4 end to end: bulk read/write + driver processes *)
  let dir = Filename.temp_file "machine-mux-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let source = Filename.concat dir "source.bin" in
  let big = String.init (400 * 1024) (fun i -> Char.chr ((i * 31 + 7) land 0xff)) in
  let oc = open_out_bin source in
  output_string oc big;
  close_out oc;
  let home = Option.get (Machine_link.identity_generate ()) in
  let registry = Machine_link.make_registry home in
  let reach =
    [
      Json.Object
        [
          ("type", Json.String "url");
          ("url", Json.String "ws://127.0.0.1:4096/api/experimental/machine/link");
        ];
    ]
  in
  let join, _expires =
    match Machine_link.invite registry ~name:"mux-box" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "invite"
  in
  let decoded = Option.get (Machine_link.Join.decode join) in
  let home_carrier, worker_carrier = carrier_pair () in
  let worker_identity = Option.get (Machine_link.identity_generate ()) in
  let hello =
    Machine_link.hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:dir
      ~instance:"inst-mux-1" ~version:"0.2.0" ()
  in
  let worker_thread =
    Thread.create
      (fun () ->
        let worker =
          Machine_link.worker_connect_mux worker_carrier ~home:decoded.home
            ~identity:worker_identity ~secret:decoded.secret ~hello ()
        in
        Machine_link.worker_serve_fs worker ~on_message:(fun _ -> ()))
      ()
  in
  ignore worker_thread;
  let driver = Machine_link.driver_create registry "mux-box" in
  let connection = Machine_link.serve registry home_carrier in
  assert_true "mux present" (connection.Machine_link.mux <> None);
  assert_true "online" (Machine_link.is_online registry "mux-box");

  (* bulk read > threshold, byte exact *)
  (match Machine_link.remote_read connection source with
   | Ok (_info, bytes) -> assert_eq "bulk read len" (string_of_int (String.length big)) (string_of_int (String.length bytes)); assert_true "bulk read" (bytes = big)
   | Error error -> failwith ("bulk read: " ^ error.Machine_link.message));
  (* bulk read range *)
  (match Machine_link.bulk_read connection source ~range:(100, 1000) () with
   | Ok (_info, bytes) ->
       assert_eq "bulk range" (String.sub big 100 1000) bytes
   | Error error -> failwith ("bulk range: " ^ error.Machine_link.message));
  (* bulk read missing -> not_found fsError *)
  (match Machine_link.bulk_read connection (Filename.concat dir "nope") () with
   | Error error -> assert_eq "bulk not found" "not_found" error.Machine_link.kind
   | Ok _ -> failwith "bulk missing should fail");
  (* bulk write + append *)
  let target = Filename.concat dir "out.bin" in
  (match Machine_link.remote_write connection target ~mode:"write" big with
   | Ok () -> ()
   | Error error -> failwith ("bulk write: " ^ error.Machine_link.message));
  (match Machine_link.remote_write connection target ~mode:"append" "tail" with
   | Ok () -> ()
   | Error error -> failwith ("bulk append: " ^ error.Machine_link.message));
  let ic = open_in_bin target in
  let written = really_input_string ic (in_channel_length ic) in
  close_in ic;
  assert_true "bulk written" (written = big ^ "tail");

  (* driver start/output/exit *)
  let id, pid =
    match
      Machine_link.driver_start driver
        ~argv:[ "/bin/sh"; "-c"; "printf hello; printf err >&2" ]
        ~cwd:dir ()
    with
    | Ok value -> value
    | Error message -> failwith ("driver start: " ^ message)
  in
  assert_true "pid positive" (pid > 0);
  (match Machine_link.driver_wait_exit driver id with
   | Some exit ->
       assert_true "exit code 0"
         (Json.find "code" exit = Some (Json.Number "0"))
   | None -> failwith "no exit");
  let output = Machine_link.driver_output driver id in
  (* merged stdout+stderr (wire.ts offset): pump order between
     the two pipes is not guaranteed, so hello/err may swap *)
  assert_true "output has hello and err"
    (output = "helloerr" || output = "errhello");

  (* driver stdin + kill *)
  let id2, _pid2 =
    match
      Machine_link.driver_start driver ~argv:[ "/bin/cat" ] ~cwd:dir
        ~stdin:true ()
    with
    | Ok value -> value
    | Error message -> failwith ("driver cat: " ^ message)
  in
  (match Machine_link.driver_stdin driver id2 (Some "ping\n") with
   | Ok () -> ()
   | Error message -> failwith ("stdin: " ^ message));
  let rec wait_output tries =
    if Machine_link.driver_output driver id2 = "ping\n" then ()
    else if tries = 0 then failwith "cat output timeout"
    else begin
      Thread.delay 0.01;
      wait_output (tries - 1)
    end
  in
  wait_output 200;
  assert_true "attach" (Machine_link.driver_attach driver id2);
  assert_true "kill" (Machine_link.driver_kill driver id2 "SIGTERM");
  (match Machine_link.driver_wait_exit driver id2 with
   | Some exit ->
       assert_true "killed signal"
         (Json.find "signal" exit = Some (Json.String "SIGTERM"))
   | None -> failwith "no kill exit");
  assert_true "bad signal" (not (Machine_link.driver_kill driver id2 "SIGHUP"));

  (* snapshot when idle *)
  (match connection.Machine_link.mux with
   | Some mux ->
       let rec wait_snapshot tries =
         match Machine_link.Mux.snapshot mux with
         | Some state ->
             assert_true "snapshot nc odd" (state.Machine_link.Mux.nc mod 2 = 1);
             assert_true "snapshot ps" state.Machine_link.Mux.ps
         | None ->
             if tries = 0 then failwith "no snapshot"
             else begin
               Thread.delay 0.01;
               wait_snapshot (tries - 1)
             end
       in
       wait_snapshot 200
   | None -> failwith "mux missing");
  print_endline "test_machine_mux ok"
