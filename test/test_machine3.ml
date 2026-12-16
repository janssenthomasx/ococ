open Ocaml_opencode_lib

let assert_eq name expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "assert failed: %s\nexpected: %s\nactual:   %s" name
         expected actual)

let assert_true name value =
  if not value then failwith ("assert failed: " ^ name)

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
  (* --- push crypto (push/crypto.ts) --- *)
  let phone_der, phone_point =
    match Push_crypto.new_server_key () with
    | Some pair -> pair
    | None -> failwith "phone keypair"
  in
  let phone_key = Machine_link.base64_encode phone_point in
  let agreement =
    match Push_crypto.agree ~phone_key ~id:"device-1" with
    | Some agreement -> agreement
    | None -> failwith "agree"
  in
  assert_true "server key is a point"
    (match Machine_link.base64_decode agreement.server_key with
     | Some point -> String.length point = 65 && point.[0] = '\004'
     | None -> false);
  (* The phone derives the same secret from the server point. *)
  let server_point = Option.get (Machine_link.base64_decode agreement.server_key) in
  let shared = Option.get (Push_crypto.compute_secret phone_der server_point) in
  let phone_secret =
    Machine_link.base64_encode
      (Push_crypto.hkdf_sha256 ~ikm:shared ~salt:"device-1"
         ~info:Push_crypto.context 32)
  in
  assert_eq "shared secret" agreement.secret phone_secret;
  (* A different device id salts a different secret. *)
  let other =
    match Push_crypto.agree ~phone_key ~id:"device-2" with
    | Some agreement -> agreement
    | None -> failwith "agree other"
  in
  assert_true "salt matters" (other.secret <> agreement.secret);
  (* Invalid phone keys agree to nothing. *)
  assert_true "short key"
    (Push_crypto.agree ~phone_key:"pk" ~id:"d" = None);
  assert_true "non-canonical base64"
    (Push_crypto.agree ~phone_key:(phone_key ^ "\n") ~id:"d" = None);
  assert_true "compressed point"
    (Push_crypto.agree
       ~phone_key:
         (Machine_link.base64_encode
            ("\002" ^ String.sub phone_point 1 32))
       ~id:"d"
     = None);
  assert_true "off-curve point"
    (Push_crypto.agree
       ~phone_key:
         (Machine_link.base64_encode ("\004" ^ String.make 64 '\001'))
       ~id:"d"
     = None);
  (* Seal/open round trip, AAD bound to the device id. *)
  let sealed =
    match
      Push_crypto.seal ~nonce:(String.make 12 '\007')
        ~secret:agreement.secret ~id:"device-1" "hello phone"
    with
    | Some sealed -> sealed
    | None -> failwith "seal"
  in
  assert_eq "sealed length" "39"
    (string_of_int
       (String.length (Option.get (Machine_link.base64_decode sealed))));
  assert_eq "open" "hello phone"
    (Option.value
       (Push_crypto.open_sealed ~secret:agreement.secret ~id:"device-1"
          sealed)
       ~default:"<none>");
  assert_true "wrong id fails"
    (Push_crypto.open_sealed ~secret:agreement.secret ~id:"device-2" sealed
     = None);
  assert_true "wrong secret fails"
    (Push_crypto.open_sealed ~secret:other.secret ~id:"device-1" sealed
     = None);

  (* --- mux channel classes (mux.ts ChannelClass) --- *)
  let module Mux = Machine_link.Mux in
  assert_eq "pty quantum" "16384"
    (string_of_int (Mux.quantum_of_class Mux.Pty false));
  assert_eq "forward quantum" "16384"
    (string_of_int (Mux.quantum_of_class Mux.Forward true));
  assert_eq "mcp quantum" "32768"
    (string_of_int (Mux.quantum_of_class Mux.Mcp false));
  assert_eq "bulk quantum" (string_of_int Mux.max_payload)
    (string_of_int (Mux.quantum_of_class Mux.Bulk false));
  assert_eq "relayed bulk quantum" "16384"
    (string_of_int (Mux.quantum_of_class Mux.Bulk true));
  assert_eq "class names" "pty/mcp/forward/bulk"
    (String.concat "/"
       (List.map Mux.channel_class_name [ Mux.Pty; Mux.Mcp; Mux.Forward; Mux.Bulk ]));

  (* --- forward RPC over peer links (machines.ts) --- *)
  let dir = Filename.temp_file "machine3-" "" in
  Unix.unlink dir;
  Unix.mkdir dir 0o755;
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
  let connect_worker name =
    let join, _expires =
      match Machine_link.invite registry ~name ~reach ~replace:false with
      | Ok value -> value
      | Error _ -> failwith ("invite " ^ name)
    in
    let decoded = Option.get (Machine_link.Join.decode join) in
    let home_carrier, worker_carrier = carrier_pair () in
    let worker_identity = Option.get (Machine_link.identity_generate ()) in
    let hello =
      Machine_link.hello_json ~protocol:4 ~os:"linux" ~arch:"x64" ~home:dir
        ~instance:("inst-" ^ name) ~version:"0.2.0" ()
    in
    ignore
      (Thread.create
         (fun () ->
           let worker =
             Machine_link.worker_connect_mux worker_carrier
               ~home:decoded.home ~identity:worker_identity
               ~secret:decoded.secret ~hello ()
           in
           Machine_link.worker_serve_fs worker ~on_message:(fun _ -> ()))
         ());
    Machine_link.serve registry home_carrier
  in
  let _from_connection = connect_worker "from-box" in
  let _to_connection = connect_worker "to-box" in
  assert_true "both online"
    (Machine_link.is_online registry "from-box"
    && Machine_link.is_online registry "to-box");

  (* Same machine and unknown machine fail before any peer call. *)
  (match
     Machine_link.forward registry ~from:("from-box", 8080)
       ~to_:("from-box", 80)
   with
   | Error error ->
       assert_eq "same machine" "both ends are on the same machine"
         (Machine_link.peer_error_message error)
   | Ok _ -> failwith "same machine forward");
  assert_true "unforward unknown" (not (Machine_link.unforward registry "nope"));

  (* Without a peer transport the workers refuse the link, as a
     worker built without Iroh does. *)
  (match
     Machine_link.forward registry ~from:("from-box", 8080) ~to_:("to-box", 80)
   with
   | Error error ->
       assert_eq "no iroh" "no Iroh build for this platform"
         (Machine_link.peer_error_message error)
   | Ok _ -> failwith "forward without iroh");
  assert_eq "no forwards recorded" "0"
    (string_of_int (Machine_link.active_forwards registry));

  (* With a peer transport answering, the grant sequence is
     accept+connect, allow, forward; unforward revokes both ends and
     a second forward reuses the link. *)
  let calls = ref [] in
  let calls_mutex = Mutex.create () in
  Machine_link.worker_peer_hook :=
    (fun json ->
      let kind =
        Option.value (Machine_link.string_field json "type") ~default:"?"
      in
      Mutex.lock calls_mutex;
      calls := kind :: !calls;
      Mutex.unlock calls_mutex;
      let req = Json.find "req" json in
      Some
        (Json.Object
           (( "type", Json.String "peer")
            :: (match req with Some req -> [ ("req", req) ] | None -> [])
            @ [ ("ok", Json.Bool true) ])));
  let forward_id =
    match
      Machine_link.forward registry ~from:("from-box", 8080)
        ~to_:("to-box", 80)
    with
    | Ok id -> id
    | Error error ->
        failwith ("forward: " ^ Machine_link.peer_error_message error)
  in
  assert_true "forward id" (String.length forward_id = 36);
  assert_eq "one forward" "1"
    (string_of_int (Machine_link.active_forwards registry));
  let sorted_calls () =
    Mutex.lock calls_mutex;
    let snapshot = List.sort String.compare !calls in
    Mutex.unlock calls_mutex;
    String.concat "," snapshot
  in
  assert_eq "grant sequence"
    "peer-accept,peer-allow,peer-connect,peer-forward" (sorted_calls ());
  let second_id =
    match
      Machine_link.forward registry ~from:("from-box", 9090)
        ~to_:("to-box", 90)
    with
    | Ok id -> id
    | Error error ->
        failwith ("second forward: " ^ Machine_link.peer_error_message error)
  in
  assert_true "distinct ids" (second_id <> forward_id);
  assert_eq "link reused"
    "peer-accept,peer-allow,peer-allow,peer-connect,peer-forward,peer-forward"
    (sorted_calls ());
  assert_true "unforward" (Machine_link.unforward registry forward_id);
  assert_true "unforward again" (not (Machine_link.unforward registry forward_id));
  assert_true "unforward second" (Machine_link.unforward registry second_id);
  assert_eq "forwards drained" "0"
    (string_of_int (Machine_link.active_forwards registry));
  (* Revokes are best-effort threads; give them a moment to land. *)
  let rec wait_revokes attempts =
    if attempts = 0 then ()
    else begin
      Mutex.lock calls_mutex;
      let revokes =
        List.length (List.filter (fun kind -> kind = "peer-revoke") !calls)
      in
      Mutex.unlock calls_mutex;
      if revokes >= 4 then ()
      else begin
        Thread.delay 0.05;
        wait_revokes (attempts - 1)
      end
    end
  in
  wait_revokes 40;
  Mutex.lock calls_mutex;
  let revokes =
    List.length (List.filter (fun kind -> kind = "peer-revoke") !calls)
  in
  Mutex.unlock calls_mutex;
  assert_eq "revokes both ends" "4" (string_of_int revokes);
  Machine_link.worker_peer_hook := (fun _ -> None);
  print_endline "test_machine3 ok"
