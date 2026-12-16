(* Machine command formatting/client tests, aligned with
   cli handlers/machine/common.ts + update.ts. *)

open Ocaml_opencode_lib

let check name condition =
  if not condition then failwith ("machine check failed: " ^ name)

let () =
  (* formatMachineList *)
  check "empty list" (Machine.format_list [] = "No machines added.");
  let machines =
    [
      { Machine.id = "gpu"; status = Machine.Offline };
      {
        Machine.id = "workstation";
        status =
          Machine.Online
            {
              os = "linux";
              arch = "x64";
              version = Some "0.2.0";
              connection =
                Some
                  {
                    Machine.kind = "iroh";
                    route_path = Some "direct";
                    rtt = Some 12.4;
                  };
            };
      };
      {
        Machine.id = "old";
        status =
          Machine.Incompatible
            (Machine.Protocol_mismatch { worker = 1; server = 2 });
      };
    ]
  in
  check "list format"
    (Machine.format_list machines
     = "gpu          offline\n\
        workstation  online        linux/x64  v0.2.0  iroh direct 12ms\n\
        old          incompatible  worker speaks protocol 1, this server \
        needs 2; update opencode-worker on that machine");
  check "protocol error details"
    (Machine.format_details (Machine.Incompatible Machine.Protocol_error)
     = Some
         "worker sent a first message this server can't read; update \
          opencode-worker on that machine");
  (* machineReach: non-loopback first, ws/wss, dedupe *)
  check "reach"
    (Machine.machine_reach
       [
         "http://127.0.0.1:4096";
         "https://example.com:8443/path";
         "http://127.0.0.1:4096/";
       ]
     = [
         Machine.Url "wss://example.com:8443/api/experimental/machine/link";
         Machine.Url "ws://127.0.0.1:4096/api/experimental/machine/link";
       ]);
  (* formatMachineAdd *)
  check "add non-tty"
    (Machine.format_add ~name:"gpu" ~join:"join-string" ~expires:0
       ~reach:[] ~tty:false ~now:0
     = "join-string\n");
  let tty =
    Machine.format_add ~name:"gpu" ~join:"join-string" ~expires:600_000
      ~reach:[ Machine.Url "ws://127.0.0.1:4096/api/experimental/machine/link" ]
      ~tty:true ~now:0
  in
  check "add tty local"
    (String.starts_with ~prefix:"Machine: gpu\nExpires in 10 minutes (at " tty
     && String.ends_with
          ~suffix:
            "Only works on this computer. Pass --url with an address other \
             computers can reach.\n\
             Addresses:\n\
            \  ws://127.0.0.1:4096/api/experimental/machine/link\n"
          tty);
  (* formatMachineError *)
  let err tag ?kind ?resource ?machine message =
    { Machine.tag; message; kind; resource; machine }
  in
  check "forbidden"
    (Machine.format_error (err "ForbiddenError" "no")
     = "Machines are experimental and disabled on this server. Turn them \
        on with OPENCODE_FLAGS=machines or experimental.machines: true in \
        your config.");
  check "invalid name"
    (Machine.format_error ~name:"GPU!"
       (err "InvalidRequestError" ~kind:"invalid_name" "bad")
     = "\"GPU!\" is not a valid machine name. Use lowercase letters, \
        digits, and hyphens, starting with a letter, 2 to 63 characters, \
        and not \"local\".");
  check "not found"
    (Machine.format_error
       (err "MachineNotFoundError" ~machine:"gpu" "missing")
     = "No machine named \"gpu\".");
  check "conflict"
    (Machine.format_error ~name:"gpu" (err "ConflictError" "paired")
     = "Machine \"gpu\" is already paired. Pass --replace to issue a new \
        join string; once the new computer joins, the computer currently \
        paired stops being able to connect.");
  check "update conflict passthrough"
    (Machine.format_update_error ~name:"gpu"
       (err "ConflictError" "worker refused")
     = "worker refused");
  check "update invalid version passthrough"
    (Machine.format_update_error ~name:"gpu"
       (err "InvalidRequestError" ~kind:"invalid_version" "bad version")
     = "bad version");
  (* formatMachineUpdate *)
  let result state =
    {
      Machine.machine = "gpu";
      version = "0.2.0";
      state;
      running_processes = Some 1;
      active_forwards = Some 2;
    }
  in
  check "update up-to-date"
    (Machine.format_update (result "up-to-date")
     = "gpu already runs worker 0.2.0.");
  check "update draining"
    (Machine.format_update (result "draining")
     = "gpu has worker 0.2.0 ready and restarts once 1 running command \
        and 2 port forwards finish.");
  (* client operations against a mock transport *)
  let requests = ref [] in
  let client =
    {
      Machine.request =
        (fun ~method_name ~path ~body ->
          requests := (method_name, path, body) :: !requests;
          match (method_name, path) with
          | "GET", "/api/experimental/machine" ->
              Ok
                ( 200,
                  {|{"data":[{"id":"gpu","status":{"type":"online","os":"linux","arch":"arm64","version":"0.1.0","connection":{"type":"websocket"}}},{"id":"box","status":{"type":"unpaired"}}]}|}
                )
          | "GET", "/api/info" ->
              Ok (200, {|{"version":"2.5.1","urls":["http://127.0.0.1:4096"]}|})
          | "POST", "/api/experimental/machine" ->
              Ok
                ( 200,
                  {|{"data":{"name":"gpu","join":"join-string","expires":123,"reach":[{"type":"iroh"}]}}|}
                )
          | "DELETE", "/api/experimental/machine/gpu" -> Ok (204, "")
          | "POST", "/api/experimental/machine/gpu/update" ->
              Ok
                ( 200,
                  {|{"data":{"machine":"gpu","version":"0.2.0","state":"restarting"}}|}
                )
          | "DELETE", _ ->
              Ok
                ( 404,
                  {|{"_tag":"MachineNotFoundError","machine":"nope","message":"missing"}|}
                )
          | _ -> Ok (500, {|{"_tag":"UnknownError","message":"boom"}|}));
    }
  in
  (match Machine.list client with
   | Ok [ gpu; box ] ->
       check "list decode" (gpu.id = "gpu" && box.status = Machine.Unpaired)
   | _ -> check "list decode" false);
  (match Machine.info_urls client with
   | Ok [ url ] -> check "info urls" (url = "http://127.0.0.1:4096")
   | _ -> check "info urls" false);
  (match
     Machine.add client ~name:"gpu"
       ~reach:[ Machine.Url "ws://127.0.0.1:4096/api/experimental/machine/link" ]
       ~replace:true
   with
   | Ok invited ->
       check "add decode"
         (invited.join = "join-string" && invited.reach = Some [ Machine.Iroh ])
   | Error _ -> check "add decode" false);
  check "add payload"
    (match !requests with
     | ("POST", "/api/experimental/machine", Some body) :: _ ->
         Json.to_string body
         = {|{"name":"gpu","reach":[{"type":"url","url":"ws://127.0.0.1:4096/api/experimental/machine/link"}],"replace":true}|}
     | _ -> false);
  check "remove ok" (Machine.remove client ~name:"gpu" = Ok ());
  (match Machine.remove client ~name:"nope" with
   | Error error ->
       check "remove error"
         (Machine.format_error ~name:"nope" error
          = "No machine named \"nope\".")
   | Ok () -> check "remove error" false);
  (* update flow: --all skips offline, --wait polls until online *)
  let list_calls = ref 0 in
  let update_client =
    {
      Machine.request =
        (fun ~method_name ~path ~body:_ ->
          match (method_name, path) with
          | "GET", "/api/experimental/machine" ->
              incr list_calls;
              if !list_calls = 1 then
                Ok
                  ( 200,
                    {|{"data":[{"id":"gpu","status":{"type":"online","os":"linux","arch":"x64","version":"0.1.0"}},{"id":"box","status":{"type":"offline"}}]}|}
                  )
              else
                Ok
                  ( 200,
                    {|{"data":[{"id":"gpu","status":{"type":"online","os":"linux","arch":"x64","version":"0.2.0"}}]}|}
                  )
          | "POST", "/api/experimental/machine/gpu/update" ->
              Ok
                ( 200,
                  {|{"data":{"machine":"gpu","version":"0.2.0","state":"restarting"}}|}
                )
          | _ -> Ok (500, {|{"_tag":"UnknownError","message":"boom"}|}));
    }
  in
  let out = ref [] in
  let output =
    {
      Machine.stdout = (fun line -> out := line :: !out);
      stderr = (fun line -> out := ("ERR " ^ line) :: !out);
    }
  in
  (match
     Machine.run_update update_client ~name:None ~all:true ~version:None
       ~force:false ~wait:true ~output ~interval_ms:1 ~attempts:3
       ~sleep:(fun _ -> ()) ()
   with
   | Ok false -> ()
   | _ -> check "update flow" false);
  check "update flow output"
    (List.rev !out
     = [
         "Skipping box: offline.";
         "gpu is restarting on worker 0.2.0.";
         "gpu is online on worker 0.2.0.";
       ]);
  (* update argument validation *)
  (match
     Machine.run_update client ~name:(Some "gpu") ~all:true ~version:None
       ~force:false ~wait:false ~output ()
   with
   | Error error ->
       check "name+all" (error.message = "Pass a machine name or --all, not both.")
   | Ok _ -> check "name+all" false);
  (match
     Machine.run_update client ~name:None ~all:false ~version:None
       ~force:false ~wait:false ~output ()
   with
   | Error error ->
       check "neither"
         (error.message
          = "Pass a machine name, or --all to update every online machine.")
   | Ok _ -> check "neither" false);
  print_endline "test_machine ok"
