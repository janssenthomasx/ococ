open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name expected actual)

let assert_true name value = if not value then failwith ("assert failed: " ^ name)

let hex text =
  let buf = Buffer.create (String.length text * 2) in
  String.iter (fun c -> Printf.bprintf buf "%02x" (Char.code c)) text;
  Buffer.contents buf

let unhex text = Machine_link.hex_bytes text

(* In-memory carrier pair. *)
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
  (* AES-256-GCM known vector (NIST): zero key/nonce, empty ad/plain *)
  let tag_only =
    Machine_link.aes_gcm_encrypt ~key:(String.make 32 '\000')
      ~nonce:(String.make 12 '\000') ~ad:"" ""
  in
  assert_eq "gcm empty tag" "530f8afbc74536b9a963b4f1c4cb738b" (hex tag_only);
  let sealed =
    Machine_link.aes_gcm_encrypt ~key:(String.make 32 '\000')
      ~nonce:(String.make 12 '\000') ~ad:"" (String.make 16 '\000')
  in
  assert_eq "gcm zero block" "cea7403d4d606b6e074ec5d3baf39d18d0d1c8a799996bf0265b98b5d48ab919"
    (hex sealed);
  assert_eq "gcm roundtrip" "hello machine"
    (Option.get
       (Machine_link.aes_gcm_decrypt ~key:(String.make 32 '\001')
          ~nonce:(String.make 12 '\002') ~ad:"ad"
          (Machine_link.aes_gcm_encrypt ~key:(String.make 32 '\001')
             ~nonce:(String.make 12 '\002') ~ad:"ad" "hello machine")));
  assert_true "gcm tamper refused"
    (Machine_link.aes_gcm_decrypt ~key:(String.make 32 '\001')
       ~nonce:(String.make 12 '\002') ~ad:"ad"
       (Machine_link.aes_gcm_encrypt ~key:(String.make 32 '\001')
          ~nonce:(String.make 12 '\002') ~ad:"ad" "hello" ^ "x")
     = None);
  (* SHA-1 / WS accept RFC 6455 vector *)
  assert_eq "ws accept" "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="
    (Machine_link.ws_accept_key "dGhlIHNhbXBsZSBub25jZQ==");
  (* X25519 RFC 7748 *)
  let alice =
    Option.get
      (Machine_link.x25519_key_pair
         (unhex "77076d0a7318a57d3c16c17251b26645df4c2f87ebc0992ab177fba51db92c2a"))
  in
  assert_eq "x25519 alice public"
    "8520f0098930a754748b7ddcb43ef75a0dbf3a0d26381af4eba4a98eaa9b4e6a"
    (hex alice.public_key);
  assert_eq "x25519 shared" "4a5d9d5ba4ce2de1728e3bf480350f25e07e21c947d19e3376f09b3c1e161742"
    (hex
       (Option.get
          (Machine_link.x25519_shared ~private_key:alice.private_key
             ~public_key:
               (unhex "de9edb7d7b7dc1b4d35b61c2ece435373f8343c85b78674dadfc7e146f882b4f"))));
  (* Ed25519 sign/verify *)
  let signer = Option.get (Machine_link.identity_generate ()) in
  let signature = Option.get (Machine_link.identity_sign signer "message") in
  assert_true "ed25519 verify"
    (Machine_link.identity_verify ~public_key:signer.public_key "message" signature);
  assert_true "ed25519 reject"
    (not (Machine_link.identity_verify ~public_key:signer.public_key "other" signature));

  (* Join encode/decode canonical *)
  let home = Option.get (Machine_link.identity_generate ()) in
  let registry = Machine_link.make_registry home in
  let reach =
    [ Json.Object [ ("type", Json.String "url"); ("url", Json.String "ws://127.0.0.1:4096/api/experimental/machine/link") ] ]
  in
  let join, expires =
    match Machine_link.invite registry ~name:"gpu" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "invite"
  in
  assert_true "join prefix" (String.sub join 0 7 = "ocjoin_");
  let decoded = Option.get (Machine_link.Join.decode join) in
  assert_eq "join home" (hex home.public_key) (hex decoded.home);
  assert_eq "join expires" (string_of_int expires) (string_of_int decoded.expires);
  assert_true "join reach kept" (List.length decoded.reach = 1);
  assert_true "join junk refused" (Machine_link.Join.decode (join ^ "A") = None);
  assert_true "join too long refused"
    (Machine_link.Join.decode ("ocjoin_" ^ String.make 5000 'A') = None);
  assert_true "invalid name"
    (match Machine_link.invite registry ~name:"GPU" ~reach ~replace:false with
     | Error (Machine_link.Invalid_name _) -> true
     | _ -> false);

  (* Full link over in-memory carrier: worker joins, fs read/list *)
  let dir = Filename.temp_file "machine-link-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
  let file = Filename.concat dir "hello.txt" in
  let oc = open_out_bin file in
  output_string oc "remote contents";
  close_out oc;
  Unix.mkdir (Filename.concat dir "sub") 0o755;
  let home_carrier, worker_carrier = carrier_pair () in
  let worker_identity = Option.get (Machine_link.identity_generate ()) in
  let hello =
    Machine_link.hello_json ~protocol:3 ~os:"linux" ~arch:"x64" ~home:dir
      ~instance:"inst-1" ~version:"0.2.0" ()
  in
  let worker_ref = ref None in
  let worker_thread =
    Thread.create
      (fun () ->
        let worker =
          Machine_link.worker_connect worker_carrier ~home:decoded.home
            ~identity:worker_identity ~secret:decoded.secret ~hello ()
        in
        worker_ref := Some worker;
        Machine_link.worker_serve_fs worker ~on_message:(fun json ->
            if Machine_link.string_field json "type" = Some "update" then
              Machine_link.worker_send worker
                (Json.Object
                   [
                     ("type", Json.String "update");
                     ( "req",
                       Option.value (Json.find "req" json) ~default:Json.Null );
                     ("ok", Json.Bool true);
                     ("state", Json.String "downloading");
                   ])))
      ()
  in
  let connection = Machine_link.serve registry home_carrier in
  assert_eq "welcomed machine" "gpu" connection.machine;
  assert_true "online" (Machine_link.is_online registry "gpu");
  assert_true "paired" (Machine_link.is_paired registry "gpu");
  (* secret spent: second invite without replace refused *)
  assert_true "already paired"
    (match Machine_link.invite registry ~name:"gpu" ~reach ~replace:false with
     | Error (Machine_link.Already_paired _) -> true
     | _ -> false);
  (match Machine_link.remote_read connection file with
   | Ok (_info, bytes) -> assert_eq "remote read" "remote contents" bytes
   | Error error -> failwith ("remote read: " ^ error.message));
  (match Machine_link.remote_list connection dir with
   | Ok items ->
       assert_true "remote list"
         (List.mem ("hello.txt", "file") items
          && List.mem ("sub", "directory") items)
   | Error error -> failwith ("remote list: " ^ error.message));
  (match Machine_link.remote_read connection (Filename.concat dir "missing") with
   | Error error -> assert_eq "remote not_found" "not_found" error.kind
   | Ok _ -> failwith "missing file read succeeded");
  (match Machine_link.remote_update connection ~version:"0.2.0" ~mode:(Some "drain") with
   | Some reply ->
       assert_eq "update state" "downloading"
         (Option.value (Machine_link.string_field reply "state") ~default:"")
   | None -> failwith "update no reply");
  let list = Machine_link.list_json registry in
  assert_true "list online"
    (String.length (Json.to_string list) > 0
     && Machine_link.string_field
          (match list with Json.Array [ entry ] -> entry | _ -> Json.Null)
          "id"
        = Some "gpu");
  ignore worker_thread;
  ignore worker_ref;

  (* Wrong home key: worker refuses before sending secret *)
  let home2 = Option.get (Machine_link.identity_generate ()) in
  let registry2 = Machine_link.make_registry home2 in
  let join2, _ =
    match Machine_link.invite registry2 ~name:"box" ~reach ~replace:false with
    | Ok value -> value
    | Error _ -> failwith "invite2"
  in
  let decoded2 = Option.get (Machine_link.Join.decode join2) in
  let home_carrier2, worker_carrier2 = carrier_pair () in
  let refused = ref false in
  let t2 =
    Thread.create
      (fun () ->
        try
          ignore
            (Machine_link.dial_handshake worker_carrier2
               ~home:(String.make 32 '\007') ~identity:worker_identity
               ~secret:decoded2.secret ())
        with Machine_link.Refused ->
          refused := true;
          (* unblock the home side, as a socket close would *)
          worker_carrier2.send (String.make 193 '\000'))
      ()
  in
  (try ignore (Machine_link.serve registry2 home_carrier2)
   with Machine_link.Refused -> ());
  Thread.join t2;
  assert_true "wrong home refused" !refused;
  assert_true "secret unspent after refusal"
    (not (Machine_link.is_paired registry2 "box"));

  (* Hello protocol mismatch refused with hint *)
  let home_carrier3, worker_carrier3 = carrier_pair () in
  let t3 =
    Thread.create
      (fun () ->
        let machine, ciphers =
          Machine_link.dial_handshake worker_carrier3 ~home:decoded2.home
            ~identity:worker_identity ~secret:decoded2.secret ()
        in
        assert_eq "mismatch welcome" "box" machine;
        Machine_link.write_frames worker_carrier3 ciphers
          (Json.to_string
             (Machine_link.hello_json ~protocol:2 ~os:"linux" ~arch:"x64"
                ~home:dir ~instance:"i" ()));
        let hint = Machine_link.read_frames worker_carrier3 ciphers in
        assert_true "hello-refused hint"
          (match Json.parse hint with
           | Ok json ->
               Machine_link.string_field json "type" = Some "hello-refused"
           | Error _ -> false))
      ()
  in
  (try ignore (Machine_link.serve registry2 home_carrier3)
   with Machine_link.Refused -> ());
  Thread.join t3;

  (* WebSocket end-to-end through Http_server upgrade hook *)
  let state =
    Server_gap.make_state ~machines_enabled:true ~directory:dir ()
  in
  Server_gap.set_registry state registry;
  Http_server.upgrade_hook := Server_gap.machine_link_upgrade state;
  let listen_fd = Http_server.listen ~port:0 () in
  let port = Http_server.port_of_socket listen_fd in
  let server_thread =
    Thread.create
      (fun () ->
        Http_server.serve_n
          ~handler:(fun request route params ->
            Server_gap.handler state request route params)
          listen_fd 2)
      ()
  in
  (* re-invite gpu with replace for a fresh worker *)
  let join3, _ =
    match Machine_link.invite registry ~name:"gpu" ~reach ~replace:true with
    | Ok value -> value
    | Error _ -> failwith "reinvite"
  in
  let decoded3 = Option.get (Machine_link.Join.decode join3) in
  let ws_worker_identity = Option.get (Machine_link.identity_generate ()) in
  let ws_carrier =
    Machine_link.ws_client_carrier ~host:"127.0.0.1" ~port
      ~path:Machine_link.link_path
  in
  let ws_thread =
    Thread.create
      (fun () ->
        let worker =
          Machine_link.worker_connect ws_carrier ~home:decoded3.home
            ~identity:ws_worker_identity ~secret:decoded3.secret ~hello ()
        in
        Machine_link.worker_serve_fs worker ~on_message:(fun _ -> ()))
      ()
  in
  (* poll until online, then file read through server_gap handler *)
  let rec wait_online tries =
    if Machine_link.is_online registry "gpu" then ()
    else if tries = 0 then failwith "ws worker never came online"
    else begin
      ignore (Unix.select [] [] [] 0.05);
      wait_online (tries - 1)
    end
  in
  wait_online 100;
  let request =
    {
      Http_server.method_ = "GET";
      path = "/api/experimental/machine/file/read";
      query = [ ("path", "gpu:" ^ file) ];
      headers = [];
      body = "";
    }
  in
  let route =
    match
      Protocol.match_route ~method_:"GET"
        ~path:"/api/experimental/machine/file/read"
    with
    | Some (route, _) -> route
    | None -> failwith "route"
  in
  (match Server_gap.handler state request route [] with
   | Some response ->
       assert_eq "handler file read status" "200" (string_of_int response.status);
       assert_eq "handler file read body" "remote contents" response.body
   | None -> failwith "handler file read none");
  let list_request =
    { request with path = "/api/experimental/machine/file/list"; query = [ ("path", "gpu:" ^ dir) ] }
  in
  let list_route =
    match
      Protocol.match_route ~method_:"GET"
        ~path:"/api/experimental/machine/file/list"
    with
    | Some (route, _) -> route
    | None -> failwith "list route"
  in
  (match Server_gap.handler state list_request list_route [] with
   | Some response ->
       assert_eq "handler file list status" "200" (string_of_int response.status);
       assert_true "handler file list body"
         (String.length response.body > 0)
   | None -> failwith "handler file list none");
  ignore server_thread;
  ignore ws_thread;
  print_endline "test_machine_link ok"
