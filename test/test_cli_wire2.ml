(* cli wiring: machine_relays config, pty handoff env decode,
   release channel/version identity, handler error stack shape,
   codemode handoff refused + snapshot store round-trip. *)
open Ocaml_opencode_lib

let check name cond =
  if not cond then failwith ("test_cli_wire2: " ^ name)

let entry experimental =
  Config_load.Document
    {
      path = None;
      info =
        {
          Config.empty with
          Config.extra = [ ("experimental", Json.Object experimental) ];
        };
    }

let () =
  (* machine_relays: absent -> public, false/[] -> disabled,
     custom list, last document wins, invalid -> defaults *)
  check "relays absent" (Cli_wire.machine_relays_of_entries [] = None);
  check "relays false"
    (Cli_wire.machine_relays_of_entries
       [ entry [ ("machine_relays", Json.Bool false) ] ]
     = Some []);
  check "relays empty"
    (Cli_wire.machine_relays_of_entries
       [ entry [ ("machine_relays", Json.Array []) ] ]
     = Some []);
  check "relays custom"
    (Cli_wire.machine_relays_of_entries
       [
         entry
           [
             ( "machine_relays",
               Json.Array [ Json.String "https://relay.example.com" ] );
           ];
       ]
     = Some [ "https://relay.example.com" ]);
  check "relays last wins"
    (Cli_wire.machine_relays_of_entries
       [
         entry [ ("machine_relays", Json.Bool false) ];
         entry
           [
             ( "machine_relays",
               Json.Array [ Json.String "http://127.0.0.1:8080" ] );
           ];
       ]
     = Some [ "http://127.0.0.1:8080" ]);
  check "relays invalid url defaults"
    (Cli_wire.machine_relays_of_entries
       [
         entry
           [
             ( "machine_relays",
               Json.Array [ Json.String "ftp://relay.example.com" ] );
           ];
       ]
     = None);
  check "relay url userinfo rejected"
    (not (Cli_wire.relay_url_valid "https://user@relay.example.com"));
  check "relay url bad port rejected"
    (not (Cli_wire.relay_url_valid "https://relay.example.com:99999"));
  check "relay url ipv6 ok"
    (Cli_wire.relay_url_valid "https://[::1]:8443/relay");
  (* relay mode recorded from config *)
  check "custom relay mode"
    (Machine_iroh.relay_mode_of ~offline:false
       (Some [ "https://relay.example.com" ])
     = Machine_link.Custom_relays);
  check "disabled relay mode public policy"
    (Machine_iroh.relay_mode_of ~offline:false (Some [])
     = Machine_link.Public_relays);
  (* pty handoff decode *)
  check "handoff valid"
    (Cli_wire.pty_handoff_of_string
       {|{"directory":"/tmp","instanceID":"i1","ticket":"t1","expiresAt":123}|}
     <> None);
  check "handoff invalid json"
    (Cli_wire.pty_handoff_of_string "nope" = None);
  check "handoff missing ticket"
    (Cli_wire.pty_handoff_of_string
       {|{"directory":"/tmp","instanceID":"i1","expiresAt":123}|}
     = None);
  (* release identity defaults + preview *)
  check "identity default"
    (Cli_wire.release_identity () = ("latest", "2.5.1"));
  check "identity env version"
    (Cli_wire.release_identity ~env_version:"3.0.0" ()
     = ("latest", "3.0.0"));
  check "identity preview channel"
    (Cli_wire.release_identity ~env_channel:"feature-x"
       ~run_number:"42" ()
     = ("feature-x", "0.0.0-feature-x-42"));
  (* handler error pretty *)
  let pretty =
    Cli_wire.handler_error_pretty (Failure "boom")
      "Raised at Foo.bar in file \"foo.ml\", line 1\nCalled from Baz.qux"
  in
  check "pretty head"
    (String.length pretty > 12
    && String.sub pretty 0 12 = "Error: boom\n");
  check "pretty frames"
    (let needle = "    at Raised at Foo.bar" in
     let rec find i =
       i + String.length needle <= String.length pretty
       && (String.sub pretty i (String.length needle) = needle
          || find (i + 1))
     in
     find 0);
  (* codemode handoff: full execute refused while active *)
  let handler : Codemode_exec.handler =
    {
      call_tool = (fun _ _ -> Ok (Message.String "ok"));
      agents = None;
    }
  in
  let host =
    Codemode_exec.spawn ~entries:[] ~handler ()
  in
  let full_mode = { Codemode.plain_mode with full = true } in
  ignore (Codemode_exec.begin_handoff ());
  check "handoff active" (Codemode_exec.handoff_active ());
  (match
     Codemode_exec.execute_tool host ~session_id:"ses_test"
       ~mode:full_mode
       (Message.Object [ ("code", Message.String "return 1") ])
   with
  | Error message -> check "refused wording" (message = Handoff_signal.refused)
  | Ok _ -> check "refused wording" false);
  Codemode_exec.clear_handoff ();
  check "handoff cleared" (not (Codemode_exec.handoff_active ()));
  Codemode_exec.shutdown host;
  print_endline "test_cli_wire2 ok"
